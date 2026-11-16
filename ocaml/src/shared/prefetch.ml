(* Contents are kept for the lifetime of the prefetcher.

   (A port of ui/prefetch.js.) *)

type bytes = Brr.Tarray.uint8

type t = {
  download : string -> bool -> bytes option Fut.or_error;
  jobs : int;
  mutable active : int;                         (* background downloads running *)
  queue : string Queue.t;
  queued : unit Js.Strings.t;
  files : bytes option Fut.t Js.Strings.t;      (* name → future of the contents *)
  done_ : bytes Js.Strings.t;                   (* name → contents, once downloaded *)
  mutable asked : string list;                  (* names asked for and downloading, in order *)
  mutable on_change : (name:string option -> count:int -> unit) option;
}

let create ?(jobs = 8) download =
  { download; jobs; active = 0; queue = Queue.create (); queued = Js.Strings.create 64;
    files = Js.Strings.create 256; done_ = Js.Strings.create 256; asked = []; on_change = None }


let on_change t f = t.on_change <- Some f

let changed t =
  match t.on_change with
  | None -> ()
  | Some f ->
    let name = match List.rev t.asked with last :: _ -> Some last | [] -> None in
    f ~name ~count:(t.active + Queue.length t.queue + List.length t.asked)

let rec start t name background =
  if background then t.active <- t.active + 1;
  let self = ref None in
  let p =
    Fut.map (fun data ->
        (match data with
         | Ok (Some d) -> Js.Strings.replace t.done_ name d
         | _ ->
           (match Js.Strings.find_opt t.files name, !self with
            | Some f, Some p when f == p -> Js.Strings.remove t.files name
            | _ -> ()));
        if background then begin
          t.active <- t.active - 1;
          pump t;
          changed t
        end;
        match data with Ok d -> d | Error _ -> None)
      (try t.download name background with Js_error.Error e -> Fut.return (Error e)) in
  self := Some p;
  Js.Strings.replace t.files name p;
  p

and pump t =
  while t.active < t.jobs && not (Queue.is_empty t.queue) do
    let name = Queue.pop t.queue in
    (* Not when asked for meanwhile (get started it) *)
    if Js.Strings.mem t.queued name then begin
      Js.Strings.remove t.queued name;
      if not (Js.Strings.mem t.files name) then ignore (start t name true)
    end
  done;
  changed t

let want t names =
  List.iter (fun name ->
      if not (Js.Strings.mem t.files name) && not (Js.Strings.mem t.queued name) then begin
        Queue.push name t.queue;
        Js.Strings.replace t.queued name ()
      end)
    names;
  pump t

let remove_first x l =
  let rec go = function [] -> [] | y :: rest -> if String.equal y x then rest else y :: go rest in
  go l

let get t name : bytes option Fut.t =
  match Js.Strings.find_opt t.done_ name with
  | Some ready -> Fut.return (Some ready)
  | None ->
    t.asked <- t.asked @ [name];
    changed t;
    let finally data =
      t.asked <- remove_first name t.asked;
      changed t;
      data in
    let foreground () =
      Js.Strings.remove t.queued name;
      start t name false in
    match Js.Strings.find_opt t.files name with
    | Some pending ->
      Fut.bind pending (function
          | Some _ as data -> Fut.return (finally data)
          | None ->
            (* A background download that failed: try in the foreground *)
            Js.Strings.remove t.files name;
            Fut.map finally (foreground ()))
    | None -> Fut.map finally (foreground ())

(* Contents obtained elsewhere (synchronous downloads) *)
let put t name data =
  Js.Strings.remove t.queued name;
  Js.Strings.replace t.done_ name data;
  Js.Strings.replace t.files name (Fut.return (Some data))

(* Failures (an exception, HTTP 0, 429 or 5xx) are tried again after these
   delays (ms). *)
let retry_delays = [250; 1000; 3000]
(* For what the engine cannot start without (its list, format and wasm):
   longer, over an unstable connection *)
let startup_delays = [250; 1000; 3000; 5000; 10000; 20000]
let retryable status = status = 0 || status = 429 || status >= 500

let hash_line = 65 (* 64 hex digits and \n *)

(* The bytes as a string of OCaml (latin-1) *)
let to_string (b : bytes) = String.init (Brr.Tarray.length b) (fun i -> Char.chr (Js.byte b i))

let unhash_async bytes : bytes option Fut.or_error =
  if Brr.Tarray.length bytes < hash_line || Js.byte bytes (hash_line - 1) <> 10 then Fut.return (Ok None)
  else begin
    let data = Brr.Tarray.sub ~start:hash_line bytes in
    let subtle = Brr_webcrypto.Crypto.(subtle crypto) in
    Fut.map (Result.map (fun digest ->
        let d = Brr.Tarray.of_buffer Brr.Tarray.Uint8 digest in
        let hex = Uint8.hex d in
        if hex = to_string (Brr.Tarray.sub ~start:0 ~stop:(hash_line - 1) bytes) then Some data else None))
      (Brr_webcrypto.Subtle_crypto.digest subtle (Brr_webcrypto.Crypto_algo.v (Jstr.v "SHA-256")) data)
  end

(* A copy that failed its check: out of the service worker's cache (see
   sw.js), and asked for again under another address, which no cache has *)
let forget address =
  (* (no Cache API: nothing to forget; caches.open throws) *)
  let open Brr_io.Fetch in
  try
    ignore (Fut.bind (Cache.Storage.open' (caches ()) (Jstr.v "texpresso")) (function
        | Ok cache -> Fut.map ignore (Cache.delete cache (Request.v (Jstr.v address)))
        | Error _ -> Fut.return ()))
  with Js_error.Error _ -> ()

let retry_url url attempt = if attempt > 0 then Printf.sprintf "%s?retry=%d" url attempt else url

type fetched = { data : bytes option; detail : string option }

let fetch_retrying ?(hashed = false) ?(delays = retry_delays) url : fetched Fut.t =
  let n = List.length delays in
  let rec attempt k =
    let url_k = retry_url url k in
    (* `Done of the result, or `Retry of a detail *)
    let try_once () : [ `Done of fetched | `Retry of string ] Fut.or_error =
      let open Fut.Result_syntax in
      let* resp = Fetch_now.url (Jstr.v url_k) in
      if Brr_io.Fetch.Response.ok resp then begin
        let* buffer = Brr_io.Fetch.Body.array_buffer (Brr_io.Fetch.Response.as_body resp) in
        let bytes = Brr.Tarray.of_buffer Brr.Tarray.Uint8 buffer in
        if not hashed then Fut.return (Ok (`Done { data = Some bytes; detail = None }))
        else
          let+ data = unhash_async bytes in
          match data with
          | Some _ -> `Done { data; detail = None }
          | None ->
            forget url_k;
            `Retry (Printf.sprintf "contents (%d bytes) do not match their sha256" (Brr.Tarray.length bytes))
      end else begin
        let status = Brr_io.Fetch.Response.status resp in
        if not (retryable status) then Fut.return (Ok (`Done { data = None; detail = None }))
        else Fut.return (Ok (`Retry (Printf.sprintf "HTTP %d" status)))
      end in
    Fut.bind (try try_once () with Js_error.Error e -> Fut.return (Error e)) (fun r ->
        let detail = match r with
          | Ok (`Done d) -> Error d
          | Ok (`Retry detail) -> Ok detail
          | Error e ->
            (* Also a body cut short: arrayBuffer() rejects *)
            Ok (Jstr.to_string (Option.value (Js_error.name e) ~default:Jstr.empty) ^ ": " ^ Jstr.to_string (Js_error.message e)) in
        match detail with
        | Error d -> Fut.return d
        | Ok detail ->
          if k = n then Fut.return { data = None; detail = Some detail }
          else begin
            Brr.Console.warn [Jstr.v (Printf.sprintf "%s: %s, trying again" url detail)];
            Fut.bind (Fut.tick ~ms:(List.nth delays k)) (fun () -> attempt (k + 1))
          end) in
  attempt 0

(* The list of a bundle: names, one per line. Deployed, a bundle stores
   once the files it shares with the bundles before it (see deploy.sh): an
   '@folder' line says that the names after it are in that folder of the
   files' address. '#' lines are comments; the first, '# NAME SHA256SUM
   SUFFIX', says how the files are stored: under their name and SUFFIX,
   '~h' for files starting with their sha256 (none: as they are). '~'
   needs no encoding in addresses. Files can be in packs (see
   bundles/make-packs.py): after an '@folder' line, a line per pack, '='
   and the numbers of its files in the list (their order of first
   appearance), delta-coded; pack N is N~h in the folder: its sha256 on a
   line, the lengths of its files on a line, then the files, in the order
   of their names. *)
type list = {
  folders : string Js.Strings.t;
  names : string array; (* in the order of the list *)
  suffix : string;
  hashed : bool;
  packs : (string * int) Js.Strings.t; (* name → address of its pack, rank in it *)
}

let suffixes = ["", false; "~h", true] (* suffix → hashed *)

let parse_list text files : (list, string) result =
  let header =
    if String.length text > 0 && text.[0] = '#' then
      let line = match String.index_opt text '\n' with Some i -> String.sub text 0 i | None -> text in
      String.split_on_char ' ' line
    else [] in
  let suffix = match List.nth_opt header 3 with Some s -> s | None -> "" in
  match List.find_map (fun (s, hashed) -> if String.equal s suffix then Some hashed else None) suffixes with
  | None -> Error (Printf.sprintf "files stored as NAME%s, which this app does not read" suffix)
  | Some hashed ->
    let folders = Js.Strings.create 4096 and names = ref [] and packs = Js.Strings.create 1024 in
    let base = ref files and count = ref 0 and listed = ref [||] in
    List.iter (fun line ->
        if line = "" || line.[0] = '#' then ()
        else if line.[0] = '@' then base := files ^ String.sub line 1 (String.length line - 1) ^ "/"
        else if line.[0] = '=' then begin
          (* (the names so far, once: the packs come after them) *)
          if Array.length !listed = 0 then listed := Array.of_list (List.rev !names);
          let pack = Printf.sprintf "%s%d~h" !base !count in
          incr count;
          let at = ref 0 in
          let members = List.filter_map (fun d ->
              at := !at + int_of_string d;
              if !at >= 0 && !at < Array.length !listed then Some !listed.(!at) else None)
              (String.split_on_char ' ' (String.sub line 1 (String.length line - 1))) in
          (* (in the pack, in the order of their names) *)
          List.iteri (fun rank name -> Js.Strings.replace packs name (pack, rank)) (List.sort String.compare members)
        end
        else begin
          if not (Js.Strings.mem folders line) then names := line :: !names;
          Js.Strings.replace folders line !base
        end)
      (String.split_on_char '\n' text);
    Ok { folders; names = Array.of_list (List.rev !names); suffix; hashed; packs }

let pack_of list name = Js.Strings.find_opt list.packs name

(* The address of a file of the list: its folder, its name, the suffix (of
   its pack, for a file in one) *)
(* The address of a file of the list alone (also there when it is in a
   pack) *)
let alone_url list name =
  (match Js.Strings.find_opt list.folders name with Some f -> f | None -> "undefined") ^ name ^ list.suffix

(* The address of a file of the list: its folder, its name, the suffix (of
   its pack, for a file in one) *)
let file_url list name =
  match pack_of list name with
  | Some (pack, _) -> pack
  | None -> alone_url list name

(* A pack downloaded: its files, the offsets of their starts and of its
   end (from the line of their lengths), or why not *)
type pack = { bytes : bytes; offsets : int array }

let read_pack (d : bytes) : (pack, string) result =
  let n = Brr.Tarray.length d in
  let nl = ref 0 in
  while !nl < n && Js.byte d !nl <> 10 do incr nl done;
  if !nl >= n then Error "no line of lengths"
  else
    match List.map int_of_string (String.split_on_char ' ' (to_string (Brr.Tarray.sub ~start:0 ~stop:!nl d))) with
    | exception Failure _ -> Error "not a line of lengths"
    | lengths ->
      let offsets = Array.make (List.length lengths + 1) (!nl + 1) in
      List.iteri (fun i l -> offsets.(i + 1) <- offsets.(i) + l) lengths;
      if offsets.(Array.length offsets - 1) <> n then Error (Printf.sprintf "%d bytes, not %d" n offsets.(Array.length offsets - 1))
      else Ok { bytes = d; offsets }

(* The packs downloading or downloaded: address → its files, kept *)
let pack_cache : (pack, string) result Fut.t Js.Strings.t = Js.Strings.create 64

(* Packs that could not be fetched: their files are fetched alone, and
   after two, packs are no longer tried (a download manager, as IDM, may
   take the requests of large binary files from the browser, which then
   fails them) *)
let packs_failed = ref 0

let fetch_file list name =
  match pack_of list name with
  | Some _ when !packs_failed >= 2 -> fetch_retrying ~hashed:list.hashed (alone_url list name)
  | None -> fetch_retrying ~hashed:list.hashed (file_url list name)
  | Some (address, rank) ->
    let p = match Js.Strings.find_opt pack_cache address with
      | Some p -> p
      | None ->
        let p = Fut.map (fun (f : fetched) -> match f.data with
            | Some d -> read_pack d
            | None -> Error (Option.value f.detail ~default:"not found"))
            (fetch_retrying ~hashed:true ~delays:[ 250 ] address) in
        Js.Strings.replace pack_cache address p; p in
    Fut.bind p (function
        | Ok { bytes; offsets } when rank + 1 < Array.length offsets ->
          (* (a copy: the files leave for the engine and the page) *)
          Fut.return { data = Some (Brr.Tarray.slice ~start:offsets.(rank) ~stop:offsets.(rank + 1) bytes); detail = None }
        | r ->
          (* (tried again at the next file of the pack; this one alone) *)
          (match Js.Strings.find_opt pack_cache address with
           | Some q when q == p -> Js.Strings.remove pack_cache address; incr packs_failed
           | _ -> ());
          Brr.Console.warn [ Jstr.v (Printf.sprintf "%s: %s, %s fetched alone" address
                                   (match r with Error e -> e | Ok _ -> Printf.sprintf "no file %d" rank) name) ];
          fetch_retrying ~hashed:list.hashed (alone_url list name))

let load_list ?(delays = retry_delays) ~list ~files () : (list, string) result Fut.t =
  Fut.map (fun { data; detail } ->
      match data with
      | None -> Error (Printf.sprintf "%s: %s" list (Option.value detail ~default:"not found"))
      | Some data ->
        match parse_list (Jstr.to_string (Js.decode data)) files with
        | Ok l -> Ok l
        | Error msg -> Error (Printf.sprintf "%s: %s" list msg))
    (fetch_retrying ~delays list)

let parse_deps text =
  let deps = Js.Strings.create 1024 and order = ref [] in
  List.iter (fun line ->
      if line <> "" && line.[0] <> '#' then
        match String.split_on_char ' ' line with
        | name :: files ->
          if not (Js.Strings.mem deps name) then order := name :: !order;
          Js.Strings.replace deps name files
        | [] -> ())
    (String.split_on_char '\n' text);
  (* (in the order of the names, as a Map) *)
  List.rev_map (fun name -> name, Js.Strings.find deps name) !order

let preamble_files tex =
  let end_ = Brr.Regexp.search (Js.re {|\\begin\s*\{document\}|}) tex in
  let head = Js.replace (Js.re ~flags:"g" {|(^|[^\\])%.*|}) ~by:"$1"
      (if end_ < 0 then tex else Jstr.slice ~stop:end_ tex) in
  let re = Js.re ~flags:"g" {|\\(documentclass|usepackage|RequirePackage)\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}|} in
  let files = ref [] in
  let rec loop () =
    match Js.exec re head with
    | None -> ()
    | Some m ->
      let ext = if Js.Str.equal (Option.get (Js.group m 1)) (Jstr.v "documentclass") then ".cls" else ".sty" in
      List.iter (fun arg ->
          let arg = Jstr.trim arg in
          if not (Jstr.is_empty arg) then files := (Jstr.to_string arg ^ ext) :: !files)
        (Jstr.cuts ~sep:(Jstr.v ",") (Option.get (Js.group m 2)));
      loop () in
  loop ();
  List.rev !files
