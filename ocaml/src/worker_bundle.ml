(* The files of the bundle, for the engine's worker (worker.ml): its list
   (where each file is), downloads with prefetching (the startup set, the
   packages named in the preambles of the user files, and with each file
   the files it leads TeX to read), their progress told to the page, fonts
   passed to the page as they arrive. *)

module Msg = Engine_messages

let post = Msg.post

let page_only name = Filename.check_suffix name ".pfb" || Filename.check_suffix name ".enc" || name = "pdftex.map"
let font name =
  let l = String.lowercase_ascii name in
  List.exists (Filename.check_suffix l) [ ".tfm"; ".otf"; ".ttf"; ".ttc"; ".otc" ]

let share_font name data =
  if font name then post (File { name; data })

type t = {
  set : Prefetch.list Fut.or_error;
  prefetch_preambles : (string * Msg.contents) list -> unit;
  fetch : string -> Brr.Tarray.uint8 option Fut.t;
}

let create (bundle : Msg.bundle) =
  (* name → address of its folder. Files are downloaded once it is known:
     TeX starts after it, prefetching waits for it. *)
  let bundle_list = ref (match Prefetch.parse_list "" "" with Ok l -> l | Error _ -> assert false) in
  let bundle_set : Prefetch.list Fut.or_error =
    Fut.map (function
        | Ok l -> bundle_list := l; Ok l
        | Error msg -> Error (Js_error.v (Jstr.v msg)))
      (Prefetch.load_list ~delays:Prefetch.startup_delays ~list:bundle.list ~files:bundle.files ()) in
  let file_url name = Prefetch.file_url !bundle_list name in

  (* Bundle files are listed in the bundle: a failure to download one is a
     network problem, not a missing file. Failures are tried again (see
     fetch_retrying); then the page is told, and the engine sees the file as
     missing. *)
  let download_failed name detail =
    Brr.Console.error [ Jstr.v (Printf.sprintf "Bundle: %s: %s, after %d attempts" (file_url name) detail
                                  (List.length Prefetch.retry_delays + 1)) ];
    post (Network { name; detail }) in

  (* Downloads ahead (see ui/prefetch.js and make-prefetch.py): the startup
     set, the packages named in the preamble, and with each file the files it
     leads TeX to read.

     The page draws, with fonts: those TeX reads too are passed to it as
     they arrive, it downloads the others (Type 1 fonts, encodings,
     pdftex.map). *)
  let prefetcher = Prefetch.create ~jobs:32 (fun name background ->
      Fut.map (fun { Prefetch.data; detail } ->
          (* In the background, a failure is reported when TeX asks *)
          (match detail with Some d when not background -> download_failed name d | _ -> ());
          Option.iter (share_font name) data;
          Ok data)
        (Prefetch.fetch_retrying ~hashed:(!bundle_list).hashed (file_url name))) in
  (* The page shows downloads in progress: at once when the file TeX waits
     for changes, or when they start or end; counts at most every report_ms *)
  let report_ms = 200 in
  let reported = ref (None, 0) and report_timer = ref None in
  let downloads (name, count) =
    Msg.Downloads { name; count } in
  let report_downloads ~name ~count =
    let now_ = not (Option.equal String.equal name (fst !reported)) || (count = 0) <> (snd !reported = 0) in
    reported := (name, count);
    if now_ then begin
      Option.iter Brr.G.stop_timer !report_timer;
      report_timer := None;
      post (downloads (name, count))
    end else if Option.is_none !report_timer then
      report_timer := Some (Brr.G.set_timeout ~ms:report_ms (fun () ->
          report_timer := None;
          post (downloads !reported))) in
  Prefetch.on_change prefetcher report_downloads;

  let deps : string list Js.Strings.t ref = ref (Js.Strings.create 1) in
  let prefetch_list files =
    if not (List.is_empty files) then
      Fut.await bundle_set (function
          | Error _ -> ()
          | Ok set ->
            let files = List.filter (Js.Strings.mem set.folders) files in
            Prefetch.want prefetcher (List.filter (fun f -> not (page_only f)) files);
            let page = List.filter page_only files in
            if not (List.is_empty page) then post (Prefetch page)) in
  let bundle_deps : unit Fut.t =
    let text = match bundle.deps with
      | None -> Fut.return ""
      | Some url ->
        Fut.map (function Ok t -> t | Error _ -> "")
          (Fut.bind (Fetch_now.url (Jstr.v url)) (function
               | Ok resp when Brr_io.Fetch.Response.ok resp ->
                 Fut.map (Result.map Jstr.to_string) (Brr_io.Fetch.Body.text (Brr_io.Fetch.Response.as_body resp))
               | Ok _ -> Fut.return (Ok "")
               | Error e -> Fut.return (Error e))) in
    Fut.map (fun text ->
        let d = Js.Strings.create 1024 in
        List.iter (fun (name, files) -> Js.Strings.replace d name files) (Prefetch.parse_deps text);
        deps := d;
        if text = "" then
          Brr.Console.warn [ Jstr.v (Printf.sprintf "%s: no prefetch lists" (Option.value bundle.deps ~default:"undefined")) ];
        prefetch_list (Option.value (Js.Strings.find_opt d "*") ~default:[]))
      text in

  (* A file TeX reads: download what it leads to, with it *)
  let follow name = Option.iter prefetch_list (Js.Strings.find_opt !deps name) in

  (* The packages of the documents among the user files *)
  let scanned = Js.Strings.create 8 in (* path → files named in its preamble *)
  let tex_re = Js.re ~flags:"i" {|\.(tex|ltx)$|} and documentclass_re = Js.re {|\\documentclass|} in
  let prefetch_preambles put =
    List.iter (fun (path, c) ->
        if Js.test tex_re (Jstr.v path) then begin
          let text = match (c : Msg.contents) with
            | Text t -> t
            | Bytes b -> Js.decode (Brr.Tarray.sub ~start:0 ~stop:(Int.min 65536 (Brr.Tarray.length b)) b) in
          if Js.test documentclass_re text then begin
            let files = Prefetch.preamble_files text in
            let key = String.concat " " files in
            if not (Option.equal String.equal (Js.Strings.find_opt scanned path) (Some key)) then begin
              Js.Strings.replace scanned path key;
              Fut.await bundle_deps (fun () ->
                  prefetch_list files;
                  List.iter follow files)
            end
          end
        end)
      put in

  let fetch_bundle_file name =
    follow name;
    Prefetch.get prefetcher name in
  { set = bundle_set; prefetch_preambles; fetch = fetch_bundle_file }

let set t = t.set
let prefetch_preambles t put = t.prefetch_preambles put
let fetch t name = t.fetch name
