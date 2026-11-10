(* Downloads of bundle files ahead of their use, shared by the engine worker
   and the page (the renderer). TeX asks for files one at a time, each a
   round trip: the lists made by make-prefetch.py say what else to download
   at the same time.

     let files = Prefetch.create download ~jobs
     Prefetch.want files names    (* download in the background, in order *)
     Prefetch.get files name      (* its contents (None: missing), now *)
     Prefetch.ready files name    (* its contents if downloaded already *)
     Prefetch.idle files          (* until no background download is left *)
     files.on_change <- Some (fun ~name ~count -> ...)  (* downloads in progress:
                                     count of them, name: the latest one asked for now *)

   download name background: a future of the contents (None, or an error:
   missing). Contents are kept for the lifetime of the prefetcher: later runs
   use them again.

     fetch_retrying url ~hashed   (* → { data; detail }: the contents (None when
       missing), tried again after network failures; detail says why it failed.
       hashed: the file starts with the sha256 of the rest, on a line, checked
       and removed (see deploy.sh), so that a body cut short is not taken for
       the file. *)
     unhash bytes ~sha256         (* → the contents, or None when they do not match *)

     load_list ~list ~files       (* the files of a bundle of config.js (its list
       and the address of its files), from its list (see parse_list); file_url
       list name is the address of one, list.hashed whether it has a hash line *)
     parse_deps text              (* name → files: the lists, "*" for the startup set *)
     preamble_files tex           (* files named by \documentclass and \usepackage *)

   (A port of ui/prefetch.js.) *)

type bytes = Brr.Tarray.uint8

type t = {
  download : string -> bool -> bytes option Fut.or_error;
  jobs : int;
  mutable active : int;                         (* background downloads running *)
  queue : string Queue.t;
  queued : (string, unit) Hashtbl.t;
  files : (string, bytes option Fut.t) Hashtbl.t; (* name → future of the contents *)
  done_ : (string, bytes) Hashtbl.t;            (* name → contents, once downloaded *)
  mutable asked : string list;                  (* names asked for and downloading, in order *)
  mutable on_change : (name:string option -> count:int -> unit) option;
  mutable idlers : (unit -> unit) list;
}

let create ?(jobs = 8) download =
  { download; jobs; active = 0; queue = Queue.create (); queued = Hashtbl.create 64;
    files = Hashtbl.create 256; done_ = Hashtbl.create 256; asked = []; on_change = None; idlers = [] }

let idle t =
  if t.active = 0 && Queue.is_empty t.queue then Fut.return ()
  else begin
    let fut, resolve = Fut.create () in
    t.idlers <- t.idlers @ [resolve];
    fut
  end

let changed t =
  if t.active = 0 && Queue.is_empty t.queue then begin
    let idlers = t.idlers in
    t.idlers <- [];
    List.iter (fun resolve -> resolve ()) idlers
  end;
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
         | Ok (Some d) -> Hashtbl.replace t.done_ name d
         | _ ->
           (match Hashtbl.find_opt t.files name, !self with
            | Some f, Some p when f == p -> Hashtbl.remove t.files name
            | _ -> ()));
        if background then begin
          t.active <- t.active - 1;
          pump t;
          changed t
        end;
        match data with Ok d -> d | Error _ -> None)
      (try t.download name background with Jv.Error e -> Fut.return (Error e)) in
  self := Some p;
  Hashtbl.replace t.files name p;
  p

and pump t =
  while t.active < t.jobs && not (Queue.is_empty t.queue) do
    let name = Queue.pop t.queue in
    (* Not when asked for meanwhile (get started it) *)
    if Hashtbl.mem t.queued name then begin
      Hashtbl.remove t.queued name;
      if not (Hashtbl.mem t.files name) then ignore (start t name true)
    end
  done;
  changed t

let want t names =
  List.iter (fun name ->
      if not (Hashtbl.mem t.files name) && not (Hashtbl.mem t.queued name) then begin
        Queue.push name t.queue;
        Hashtbl.replace t.queued name ()
      end)
    names;
  pump t

let remove_first x l =
  let rec go = function [] -> [] | y :: rest -> if y = x then rest else y :: go rest in
  go l

let get t name : bytes option Fut.t =
  match Hashtbl.find_opt t.done_ name with
  | Some ready -> Fut.return (Some ready)
  | None ->
    t.asked <- t.asked @ [name];
    changed t;
    let finally data =
      t.asked <- remove_first name t.asked;
      changed t;
      data in
    let foreground () =
      Hashtbl.remove t.queued name;
      start t name false in
    match Hashtbl.find_opt t.files name with
    | Some pending ->
      Fut.bind pending (function
          | Some _ as data -> Fut.return (finally data)
          | None ->
            (* A background download that failed: try in the foreground *)
            Hashtbl.remove t.files name;
            Fut.map finally (foreground ()))
    | None -> Fut.map finally (foreground ())

let ready t name = Hashtbl.find_opt t.done_ name

(* Contents obtained elsewhere (synchronous downloads) *)
let put t name data =
  Hashtbl.remove t.queued name;
  Hashtbl.replace t.done_ name data;
  Hashtbl.replace t.files name (Fut.return (Some data))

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

let unhash bytes ~sha256 =
  if Brr.Tarray.length bytes < hash_line || Js.byte bytes (hash_line - 1) <> 10 then None
  else
    let data = Brr.Tarray.sub ~start:hash_line bytes in
    if sha256 data = to_string (Brr.Tarray.sub ~start:0 ~stop:(hash_line - 1) bytes) then Some data else None

let unhash_async bytes : bytes option Fut.or_error =
  if Brr.Tarray.length bytes < hash_line || Js.byte bytes (hash_line - 1) <> 10 then Fut.return (Ok None)
  else begin
    let data = Brr.Tarray.sub ~start:hash_line bytes in
    let subtle = Jv.get (Jv.get Jv.global "crypto") "subtle" in
    Fut.map (Result.map (fun digest ->
        let d = Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv digest) in
        let hex = String.concat "" (List.init (Brr.Tarray.length d) (fun i -> Printf.sprintf "%02x" (Js.byte d i))) in
        if hex = to_string (Brr.Tarray.sub ~start:0 ~stop:(hash_line - 1) bytes) then Some data else None))
      (Js.await_js (Jv.call subtle "digest" [| Jv.of_string "SHA-256"; Brr.Tarray.to_jv data |]))
  end

(* A copy that failed its check: out of the service worker's cache (see
   sw.js), and asked for again under another address, which no cache has *)
let forget url =
  let caches = Jv.get Jv.global "caches" in
  if not (Jv.is_none caches) then
    ignore (Fut.bind (Js.await_js (Jv.call caches "open" [| Jv.of_string "texpresso" |])) (function
        | Ok cache -> Fut.map ignore (Js.await_js (Jv.call cache "delete" [| Jv.of_string url |]))
        | Error _ -> Fut.return ()))

let retry_url url attempt = if attempt > 0 then Printf.sprintf "%s?retry=%d" url attempt else url

type fetched = { data : bytes option; detail : string option }

let fetch_retrying ?(hashed = false) ?(delays = retry_delays) url : fetched Fut.t =
  let n = List.length delays in
  let rec attempt k =
    let url_k = retry_url url k in
    (* `Done of the result, or `Retry of a detail *)
    let try_once () : [ `Done of fetched | `Retry of string ] Fut.or_error =
      let open Fut.Result_syntax in
      let* resp = Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string url_k |]) in
      if Jv.to_bool (Jv.get resp "ok") then begin
        let* buffer = Js.await_js (Jv.call resp "arrayBuffer" [||]) in
        let bytes = Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv buffer) in
        if not hashed then Fut.return (Ok (`Done { data = Some bytes; detail = None }))
        else
          let+ data = unhash_async bytes in
          match data with
          | Some _ -> `Done { data; detail = None }
          | None ->
            forget url_k;
            `Retry (Printf.sprintf "contents (%d bytes) do not match their sha256" (Brr.Tarray.length bytes))
      end else begin
        let status = Jv.to_int (Jv.get resp "status") in
        if not (retryable status) then Fut.return (Ok (`Done { data = None; detail = None }))
        else Fut.return (Ok (`Retry (Printf.sprintf "HTTP %d" status)))
      end in
    Fut.bind (try try_once () with Jv.Error e -> Fut.return (Error e)) (fun r ->
        let detail = match r with
          | Ok (`Done d) -> Error d
          | Ok (`Retry detail) -> Ok detail
          | Error e ->
            (* Also a body cut short: arrayBuffer() rejects *)
            Ok (Jstr.to_string (Jv.Error.name e) ^ ": " ^ Jstr.to_string (Jv.Error.message e)) in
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
   needs no encoding in addresses. *)
type list = {
  folders : (string, string) Hashtbl.t;
  names : string array; (* in the order of the list *)
  suffix : string;
  hashed : bool;
}

let suffixes = ["", false; "~h", true] (* suffix → hashed *)

let parse_list text files : (list, string) result =
  let header =
    if String.length text > 0 && text.[0] = '#' then
      let line = match String.index_opt text '\n' with Some i -> String.sub text 0 i | None -> text in
      String.split_on_char ' ' line
    else [] in
  let suffix = match List.nth_opt header 3 with Some s -> s | None -> "" in
  match List.assoc_opt suffix suffixes with
  | None -> Error (Printf.sprintf "files stored as NAME%s, which this app does not read" suffix)
  | Some hashed ->
    let folders = Hashtbl.create 4096 and names = ref [] in
    let base = ref files in
    List.iter (fun line ->
        if line = "" || line.[0] = '#' then ()
        else if line.[0] = '@' then base := files ^ String.sub line 1 (String.length line - 1) ^ "/"
        else begin
          if not (Hashtbl.mem folders line) then names := line :: !names;
          Hashtbl.replace folders line !base
        end)
      (String.split_on_char '\n' text);
    Ok { folders; names = Array.of_list (List.rev !names); suffix; hashed }

(* The address of a file of the list: its folder, its name, the suffix *)
let file_url list name =
  (match Hashtbl.find_opt list.folders name with Some f -> f | None -> "undefined") ^ name ^ list.suffix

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
  let deps = Hashtbl.create 1024 and order = ref [] in
  List.iter (fun line ->
      if line <> "" && line.[0] <> '#' then
        match String.split_on_char ' ' line with
        | name :: files ->
          if not (Hashtbl.mem deps name) then order := name :: !order;
          Hashtbl.replace deps name files
        | [] -> ())
    (String.split_on_char '\n' text);
  (* (in the order of the names, as a Map) *)
  List.rev_map (fun name -> name, Hashtbl.find deps name) !order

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
