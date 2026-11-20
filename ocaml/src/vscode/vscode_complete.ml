(* Completion in VS Code's editor, as in the app (complete.ml, the shared
   part latex_complete.ml): the control sequences the engine has at the
   cursor (after a backslash), the arguments of \begin and \end (the
   environments it has), \ref and the like (the labels of the .aux it read,
   then those of the sources), \cite and the like (the citations of the
   .bbl), \usepackage and \documentclass (the packages and classes of the
   distribution). Ranked by the usage table (media/app/vendor/usage/), where
   the cursor is. The engine may answer late: a question about a place the
   run has passed makes it go back there (log-free completion, tex_query in
   rmain.c); VS Code drops the answer if the question was cancelled. *)

module A = Vscode_api
module L = Latex_complete
module P = Vscode_protocol

let v = Jstr.v

(* A \label{NAME} of a source *)
type label = { label : Jstr.t; file : Jstr.t; line : int }

let label_re = Js.re ~flags:"g" {|\\label\{([^}\n]+)\}|}
let labels_of file text =
  List.concat (List.mapi (fun i line ->
      List.map (fun m -> { label = Option.get (Js.group m 1); file; line = i + 1 })
        (Array.to_list (Js.match_all label_re line)))
      (Jstr.cuts ~sep:(v "\n") text))

(* How many times the document uses each command and environment: counted
   again every 2 s at most as it is edited *)
let own_uses = ref (None, 0., Js.Tbl.create 0)
let uses_of doc ~now =
  let d, time, counts = !own_uses in
  if (match d with Some d -> A.same_document d doc && now -. time < 2000. | None -> false) then counts
  else begin
    let counts = L.count_uses (A.text doc) in
    own_uses := (Some doc, now, counts);
    counts
  end

(* A hint (hint_tables.ml), in markdown: the command and its arguments,
   what it does, the package to load for it, its documentation *)
let hint_markdown (h : Hint_tables.hint) =
  let t = Json_value.text and truthy = Json_value.truthy in
  let symbol = match h.symbol with Some s -> s | None -> Json_value.undefined in
  let b = Buffer.create 256 in
  let add = Buffer.add_string b in
  if not (Jstr.is_empty h.name) && (truthy h.text || truthy h.args || truthy symbol) then begin
    if truthy symbol then add (Jstr.to_string (t symbol) ^ " ");
    let args = Jstr.to_string (t h.args) in
    let space = if args <> "" && (match args.[0] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) then " " else "" in
    add (Printf.sprintf "`%s%s%s`\n\n" (Jstr.to_string h.name) space args)
  end;
  if truthy h.text && not (Json_value.equal h.text symbol) then add (Jstr.to_string (t h.text) ^ "\n\n");
  Option.iter (fun suggest ->
      add (Printf.sprintf "Not defined here: `\\usepackage{%s}` defines it" (Jstr.to_string (List.hd suggest)));
      (match suggest with
       | _ :: (_ :: _ as others) -> add (" (also " ^ String.concat ", " (List.map Jstr.to_string others) ^ ")")
       | _ -> ());
      add ".\n\n")
    h.suggest;
  Option.iter (fun (p : Hint_tables.package) ->
      add (Printf.sprintf "%s: [documentation](%s) · [CTAN](%s)" (Jstr.to_string p.pname) (Jstr.to_string p.docs)
             (Jstr.to_string p.ctan)))
    h.package;
  let s = Buffer.contents b in
  if String.trim s = "" then None else Some (String.trim s)

let hint_doc f () = Fut.map (function Ok (Some h) -> hint_markdown h | _ -> None) (f ())

(* Where an item is defined, for its hint *)
let where_of (it : L.item) =
  Some { (Hint_tables.defined_in it.path) with primitive = Jstr.equal it.ikind (v "primitive") }

let kind_of_type = function
  | "function" -> A.Function | "variable" -> A.Variable | "text" -> A.Reference | "class" -> A.Class
  | "namespace" -> A.Module | _ -> A.Keyword

(* The order among the matches as good: the higher the boost, the first *)
let sort boost name =
  let b = Int.max 0 (Int.min 99 (int_of_float (Float.round boost))) in
  Jstr.append (v (Printf.sprintf "%02d" (99 - b))) name

type env = {
  ask : P.question -> P.answer option Fut.t;  (** None: no pages open *)
  path : A.document -> Jstr.t option;  (** the path of a document, as the engine has it *)
  labels : unit -> label list;  (** those of the sources *)
  packages : unit -> Jstr.t list Fut.t;  (** the .sty and .cls of the distribution *)
  usage : unit -> Json_value.t Fut.t;
  now : unit -> float;
}

let fields = function Some (P.Fields f) -> f | _ -> None

let provide env doc (pos : A.position) token : (A.completion list * bool) option Fut.t =
  match env.path doc with
  | None -> Fut.return None
  | Some path ->
    let line_text = A.line_text doc pos.line in
    let col = Int.min pos.character (Jstr.length line_text) in
    let before = Js.Str.slice line_text 0 col in
    let question ?(flag = 0) kind arg =
      P.Query { kind; path; line = pos.line + 1; column = col; arg; flag } in
    let ask q = Fut.map fields (env.ask q) in
    let item ?(boost = 0.) ?range ?resolve label type_ detail =
      { A.label; ckind = kind_of_type type_; detail; sort = sort boost label; range; documentation = None; resolve } in
    let done_ items incomplete =
      if A.cancelled token || List.is_empty items then None else Some (items, incomplete) in
    Fut.bind (env.usage ()) (fun table ->
        let uses = uses_of doc ~now:(env.now ()) in
        let text_to offset_line offset_col =
          A.text_to doc { A.line = offset_line; character = offset_col } in
        match L.argument_context line_text col with
        | Some arg ->
          let prefix = Js.Str.slice line_text arg.start col in
          let to_ = ref col in
          while !to_ < Js.Str.length line_text && not (Js.test L.name_end_re (Js.Str.char_at line_text !to_)) do incr to_ done;
          let range = { A.start = { line = pos.line; character = arg.start }; stop = { line = pos.line; character = !to_ } } in
          begin match arg.kind with
            | "environment" ->
              Fut.map (function
                  | None -> None
                  | Some fields ->
                    let open_ =
                      if Js.Str.equal arg.command (v "end") then
                        let head = text_to pos.line col in
                        L.open_environment head (Jstr.length head)
                      else None in
                    let ctx = L.context_of (text_to pos.line arg.start) path in
                    done_ (List.map (fun (it : L.item) ->
                        let is_open = match open_ with Some o -> Jstr.equal it.name o | None -> false in
                        item ~range it.name "class"
                          ~resolve:(hint_doc (fun () -> Hint_tables.hint_for ~kind:"environments" it.name (where_of it)))
                          (if is_open then v "open environment" else Jstr.append (v "environment, ") (L.place it))
                          ~boost:(if is_open then 99. else L.rank table ctx uses "environments" it.name))
                        (L.items fields)) false)
                (ask (question 2 prefix))
            | "label" | "citation" ->
              let label = arg.kind = "label" in
              let pre = if label then "r@" else "b@" in
              Fut.map (fun fields ->
                  let seen = Js.Tbl.create 64 and options = ref [] in
                  List.iter (fun (it : L.item) ->
                      let name = Jstr.slice ~start:2 it.name in
                      if not (Jstr.ends_with ~suffix:(v "@cref") name || not (Jstr.equal it.ikind (v "macro"))
                              || Js.Tbl.mem seen name) then begin
                        Js.Tbl.replace seen name ();
                        options := item ~range name (if label then "variable" else "text") (L.label_detail arg.kind it.itext)
                                   :: !options
                      end)
                    (L.items (Option.value fields ~default:[]));
                  (* the labels of the sources, not in the .aux read yet *)
                  if label then
                    List.iter (fun { label = name; file; line } ->
                        if not (Js.Tbl.mem seen name) && Jstr.starts_with ~prefix name then begin
                          Js.Tbl.replace seen name ();
                          options := item ~range name "variable" (Jstr.concat [ v "label, "; L.base file; v ":"; v (string_of_int line) ])
                                     :: !options
                        end)
                      (env.labels ());
                  done_ (List.rev !options) false)
                (ask (question ~flag:1 1 (Jstr.append (v pre) prefix)))
            | "package" | "class" ->
              let package = arg.kind = "package" in
              let suffix = v (if package then ".sty" else ".cls") in
              Fut.map (fun all ->
                  let names = Js.Tbl.create 64 and order = ref [] in
                  List.iter (fun name ->
                      if Jstr.ends_with ~suffix name && Jstr.starts_with ~prefix name then begin
                        let n = Jstr.slice ~stop:(Jstr.length name - Jstr.length suffix) name in
                        if not (Js.Tbl.mem names n) then begin Js.Tbl.replace names n (); order := n :: !order end
                      end)
                    all;
                  let kind = if package then "packages" else "classes" in
                  let ranked = List.stable_sort (fun a b ->
                      let d = L.share table kind b -. L.share table kind a in
                      if d <> 0. && not (Float.is_nan d) then (if d < 0. then -1 else 1)
                      else Js.Str.compare a b) (List.rev !order) in
                  done_ (List.filteri (fun i _ -> i < L.max_options) ranked |> List.map (fun name ->
                      item ~range name "namespace" (v arg.kind) ~boost:(L.boost table kind name)
                        ~resolve:(hint_doc (fun () -> Fut.map (fun h -> Ok (Some h)) (Hint_tables.package_hint ~kind:arg.kind name)))))
                    false)
                (env.packages ())
            | _ -> Fut.return None
          end
        | None ->
          (* A control sequence: after a backslash (the engine checks the
             catcodes there) *)
          if not (Js.test L.control_before_re before) then Fut.return None
          else
            Fut.map (function
                | None | Some [] -> None
                | Some (prefix :: _ as fields) ->
                  let found = L.items ~from:1 fields in
                  let prefix_length = Jstr.length prefix in
                  let start = Int.max 0 (col - prefix_length) in
                  let range = { A.start = { line = pos.line; character = start }; stop = { line = pos.line; character = col } } in
                  let ctx = L.context_of (text_to pos.line (Int.max 0 (start - 1))) path in
                  let detail (it : L.item) =
                    Jstr.concat ~sep:(v ", ") (List.filter (fun s -> not (Jstr.is_empty s)) [ it.ikind; L.place it ]) in
                  done_ (List.map (fun (it : L.item) ->
                      item ~range it.name (L.types it.ikind) (detail it) ~boost:(L.rank table ctx uses "commands" it.name)
                        ~resolve:(hint_doc (fun () -> Hint_tables.hint_for it.name (where_of it))))
                      found)
                    (List.length found >= L.max_options))
              (ask (question 0 before))
      )
