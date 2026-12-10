(* The usage table (JSON) stays a value of JavaScript (Json_value); the
   answers of the engine are their fields (strings).

   (A port of ui/complete.js.) *)

let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok
let text = Json_value.text
open Latex_complete

let v = Jstr.v

(* Where an item is defined, for its hint *)
let where_of it =
  Some { (Hints.defined_in it.path) with primitive = Jstr.equal it.ikind (v "primitive") }

(* How often documents use each package, class, environment and command
   (vendor/usage/usage.json, from a sample of arXiv): the options are ranked
   by it, more used first among the matches as good, as used where the
   cursor is (see rank). CodeMirror's scores are apart by 100 between kinds
   of matches, by 1 per character of length within: a boost below 99 only
   orders the matches as good. *)
let usage = Hints.shared (fun () ->
    Fut.map (function Ok x -> x | Error _ -> Json_value.null)
      (guard (fun () ->
           let* url = Fut.return (Brr.Uri.of_jstr (v (Js.url "vendor/usage/usage.json"))) in
           let* r = Fetch_now.url (Brr.Uri.to_jstr url) in
           if Brr_io.Fetch.Response.ok r then
             Fut.map (Result.map Json_value.of_json) (Brr_io.Fetch.Body.json (Brr_io.Fetch.Response.as_body r))
           else ok Json_value.null)))

(* Where the cursor is, for the ranking: in math, in the preamble (or a
   package), the innermost environment, the command before *)
let context_at state end_ path = context_of (Cm.Text.slice_string (Cm.State.doc state) 0 end_) path

(* How many times the document uses each command (\name) and environment
   (begin{name}): counted again every 2 s at most as it is edited, once the
   typing stops (when_idle: the whole text, 30 MB for a book, at a key) *)
let own_uses = ref (None, 0., Js.Tbl.create 0)
let now = Js_date.now
let when_idle : (string -> (unit -> unit) -> unit) ref = ref (fun _ f -> f ())
let count doc =
  let counts = count_uses (Cm.Text.to_string doc) in
  own_uses := (Some doc, now (), counts);
  counts
let uses_of doc =
  let d, time, counts = !own_uses in
  match d with
  | None -> count doc
  | Some d when Cm.Text.equal d doc || now () -. time < 2000. -> counts
  | Some _ -> !when_idle "uses" (fun () -> ignore (count doc)); counts

let hint_info f = Some (fun () ->
    guard (fun () ->
        let* h = f () in
        ok (Option.map Hints.hint_element h)))

(* A \label{NAME} of a source *)
type label = { label : Jstr.t; file : Jstr.t; line : int }

let tex_completion ?(citations = fun _ -> []) ~ask ~path ~labels ~files () =
  let module C = Cm.Completion in
  let option ?boost ?info ?picked label type_ detail = { C.label; type_; detail; boost; info; picked } in
  let source context : C.result option Fut.or_error =
    let state = C.state context and pos = C.pos context in
    let doc = Cm.State.doc state in
    let line = Cm.Text.line_at doc pos in
    let line_from = line.from and line_text = Cm.Text.slice_string doc line.from line.to_ in
    let col = pos - line_from in
    let before = Js.Str.slice line_text 0 col in
    match path () with
    | None -> ok None
    | Some path_text ->
      let question ?flag kind arg =
        { Engine_messages.Page.kind; path = path_text; line = line.number; column = col; arg = Some arg; flag } in
      let ask question = Fut.map Result.ok (ask question) in
      begin
      let arg = argument_context line_text col in
      let* table = Fut.map (fun x -> Ok x) (usage ()) in
      let uses = uses_of doc in
      match arg with
      | Some arg ->
        let prefix = Js.Str.slice line_text arg.start col in
        let to_ = ref col in
        while !to_ < Js.Str.length line_text && not (Js.test name_end_re (Js.Str.char_at line_text !to_)) do incr to_ done;
        let result options =
          if List.is_empty options then None
          else Some { C.from = line_from + arg.start; to_ = Some (line_from + !to_); options; valid_for = Some valid_argument_re } in
        begin match arg.kind with
          | "environment" ->
            let* fields = ask (question Environments prefix) in
            begin match fields with
            | None -> ok None
            | Some fields ->
              let open_ =
                if Js.Str.equal arg.command (v "end") then open_environment (Cm.Text.slice_string doc 0 pos) pos
                else None in
              let ctx = context_at state (line_from + arg.start) path_text in
              ok (result (List.map (fun it ->
                  let is_open = match open_ with Some o -> Jstr.equal it.name o | None -> false in
                  option it.name "class"
                    (if is_open then v "open environment" else Jstr.append (v "environment, ") (place it))
                    ~boost:(if is_open then 99. else rank table ctx uses "environments" it.name)
                    ?info:(hint_info (fun () -> Hints.hint_for ~kind:"environments" it.name (where_of it))))
                  (items fields)))
            end
          | "label" | "citation" ->
            let label = arg.kind = "label" in
            let pre = if label then "r@" else "b@" in
            let* fields = ask (question Prefix (Jstr.append (v pre) prefix) ~flag:1) in
            let seen = Js.Tbl.create 64 and options = ref [] in
            List.iter (fun it ->
                let name = Jstr.slice ~start:2 it.name in
                (* cleveref also defines \r@NAME@cref; \ref of an unknown
                   label makes it \relax *)
                if not (Jstr.ends_with ~suffix:(v "@cref") name || not (Jstr.equal it.ikind (v "macro"))
                        || Js.Tbl.mem seen name) then begin
                  Js.Tbl.replace seen name ();
                  options := option name (if label then "variable" else "text") (label_detail arg.kind it.itext) :: !options
                end)
              (items (Option.value fields ~default:[]));
            (* the labels of the sources, not in the .aux read yet *)
            if label then
              List.iter (fun { label = name; file; line } ->
                  if not (Js.Tbl.mem seen name) && Jstr.starts_with ~prefix name then begin
                    Js.Tbl.replace seen name ();
                    options := option name "variable" (Jstr.concat [ v "label, "; base file; v ":"; v (string_of_int line) ])
                               :: !options
                  end)
                (labels ())
            else
              (* the citations of elsewhere (Zotero), not in the .bib yet:
                 added to it once picked *)
              List.iter (fun (name, detail, picked) ->
                  if not (Js.Tbl.mem seen name) then begin
                    Js.Tbl.replace seen name ();
                    options := option name "text" detail ~boost:(-1.) ~picked :: !options
                  end)
                (citations prefix);
            ok (result (List.rev !options))
          | "package" | "class" ->
            let package = arg.kind = "package" in
            let suffix = v (if package then ".sty" else ".cls") in
            let* all = Fut.map Result.ok (files ()) in
            let names = Js.Tbl.create 64 and order = ref [] in
            Array.iter (fun name ->
                let name = Jstr.v name in
                if Jstr.ends_with ~suffix name && Jstr.starts_with ~prefix name then begin
                  let n = Jstr.slice ~stop:(Js.Str.length name - Js.Str.length suffix) name in
                  if not (Js.Tbl.mem names n) then begin Js.Tbl.replace names n (); order := n :: !order end
                end)
              all;
            let kind = if package then "packages" else "classes" in
            let ranked = List.stable_sort (fun a b ->
                let d = share table kind b -. share table kind a in
                if d <> 0. && not (Float.is_nan d) then (if d < 0. then -1 else 1)
                else Js.Str.compare a b) (List.rev !order) in
            ok (result (List.filteri (fun i _ -> i < max_options) ranked |> List.map (fun name ->
                option name "namespace" (v arg.kind) ~boost:(boost table kind name)
                  ?info:(hint_info (fun () -> Fut.map (fun h -> Ok (Some h)) (Hints.package_hint ~kind:arg.kind name))))))
          | _ -> ok None
        end
      | None ->
        (* A control sequence: after a backslash (the engine checks the
           catcodes there) *)
        if not (Js.test control_before_re before) && not (C.explicit context) then ok None
        else begin
          let* fields = ask (question Complete before) in
          match fields with
          | None | Some [] -> ok None
          | Some _ when C.aborted context -> ok None
          | Some (prefix :: _ as fields) ->
            let found = items ~from:1 fields in
            if List.is_empty found then ok None
            else begin
              let* symbol = Fut.map (fun x -> Ok x) (Hints.symbols ()) in
              (* (the context before the backslash) *)
              let prefix_length = Js.Str.length prefix in
              let ctx = context_at state (Int.max 0 (pos - prefix_length - 1)) path_text in
              let detail it =
                let place = place it in
                let kind_place = List.filter (fun s -> not (Jstr.is_empty s))
                    [ it.ikind; place ] in
                let sym = Json_value.get' symbol it.name in
                Jstr.concat ~sep:(v "  ")
                  (List.filter (fun s -> not (Jstr.is_empty s))
                     [ (if Json_value.truthy sym then text sym else Jstr.empty); Jstr.concat ~sep:(v ", ") kind_place ]) in
              ok (Some {
                  C.from = pos - prefix_length; to_ = None;
                  options = List.map (fun it ->
                      option it.name (types it.ikind) (detail it)
                        ~boost:(rank table ctx uses "commands" it.name)
                        ?info:(hint_info (fun () -> Hints.hint_for it.name (where_of it)))) found;
                  (* (the whole list: filtered as the name is typed; more, asked again) *)
                  valid_for = (if List.length found < max_options then Some valid_command_re else None) })
            end
        end
    end in
  fun context -> guard (fun () -> source context)

(* The definition of a control sequence, as the engine has it *)
type definition = {
  name : Jstr.t; (* (empty: no control sequence there) *)
  defined : [ `At of Jstr.t * int * int (* path (bundle://NAME: of the bundle), line, column in bytes *)
            | `Not of Jstr.t (* why: undefined, primitive... *) ];
}

let definition_at state pos ask path : definition option Fut.t =
  let doc = Cm.State.doc state in
  let line = Cm.Text.line_at doc pos in
  let line_text = Cm.Text.slice_string doc line.from line.to_ in
  let head = Js.Str.slice line_text 0 (pos - line.from) in
  let column = Array.length (Js.chars head) in
  Fut.map (fun fields ->
      match fields with
      | None -> None
      | Some fields ->
        let fields = Array.of_list fields in
        let str i = if i < Array.length fields then fields.(i) else Jstr.empty in
        (* (Number(undefined) is NaN: 0 as an integer) *)
        let number i = if i < Array.length fields then Float.to_int (Js.number fields.(i)) else 0 in
        Some { name = str 0;
               defined = (if not (Jstr.is_empty (str 1)) then `At (str 1, number 2, number 3) else `Not (str 2)) })
    (ask { Engine_messages.Page.kind = Definition; path; line = line.number; column; arg = Some line_text; flag = None })
