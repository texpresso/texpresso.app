(* The polymorphic comparisons and hashes of the app (caml_compare,
   caml_equal, caml_hash: slow in JavaScript, and rarely what is meant),
   from the typed trees (.cmt) of its modules:
   - the comparisons (=, <>, <, compare...) at a type the compiler does not
     specialize (not an int, a float, a string, a constant constructor...),
   - the functions of the stdlib that compare or hash any value (min, max,
     List.mem, List.assoc, those of the generic Hashtbl...), and Jstr.equal
     and compare.
   One meant is marked [@poly]: (a = b) [@poly], or compare [@poly].

     polycheck [-I dir]... file.cmt... *)
open Typedtree

let comparisons = [ "Stdlib.="; "Stdlib.<>"; "Stdlib.<"; "Stdlib.>"; "Stdlib.<="; "Stdlib.>=";
                    "Stdlib.compare" ]
let polymorphic = [ "Stdlib.min"; "Stdlib.max"; "Stdlib.List.mem"; "Stdlib.List.assoc";
                    "Stdlib.List.assoc_opt"; "Stdlib.List.mem_assoc"; "Stdlib.List.remove_assoc";
                    "Stdlib.Array.mem"; "Stdlib.Hashtbl.hash"; "Stdlib.Hashtbl.create";
                    "Brr.Jstr.equal"; "Brr.Jstr.compare" ]
(* (compared by the compiler's specialized primitives) *)
let specialized_types = [ "int"; "char"; "bool"; "unit"; "float"; "string"; "bytes"; "int32"; "int64";
                          "nativeint" ]

let rec specialized env ty =
  match Types.get_desc ty with
  | Tpoly (t, []) -> specialized env t
  | _ ->
    let ty = try Ctype.expand_head env ty with _ -> ty in
    match Types.get_desc ty with
    | Tpoly (t, []) -> specialized env t
    | Tconstr (p, _, _) when List.mem (Path.last p) specialized_types -> true
    | _ -> (try Typeopt.maybe_pointer_type env ty = Lambda.Immediate with _ -> false)

let marked attrs = List.exists (fun a -> a.Parsetree.attr_name.txt = "poly") attrs

let found = ref 0

let report (loc : Location.t) what =
  let p = loc.loc_start in
  incr found;
  Printf.printf "%s:%d:%d: %s\n" p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol) what

let check (e : expression) =
  match e.exp_desc with
  | Texp_ident (path, _, _) ->
    let name = Path.name path in
    if List.mem name polymorphic
    || String.starts_with ~prefix:"Stdlib.Hashtbl." name && not (String.equal name "Stdlib.Hashtbl.hash_param")
    then report e.exp_loc name
    else if List.mem name comparisons then begin
      let env = try Envaux.env_of_only_summary e.exp_env with _ -> e.exp_env in
      match Types.get_desc (try Ctype.expand_head env e.exp_type with _ -> e.exp_type) with
      | Tarrow (_, a, _, _) when not (specialized env a) ->
        report e.exp_loc (Format.asprintf "%s at %a" name Printtyp.type_expr a)
      | _ -> ()
    end
  | _ -> ()

let () =
  let dirs = ref [] and files = ref [] in
  Arg.parse [ "-I", Arg.String (fun d -> dirs := d :: !dirs), "dir  where the .cmi are" ]
    (fun f -> files := f :: !files) "polycheck [-I dir]... file.cmt...";
  Load_path.init ~auto_include:Load_path.no_auto_include ~hidden:[]
    ~visible:(Config.standard_library :: List.rev !dirs);
  List.iter (fun file ->
      match (Cmt_format.read_cmt file).cmt_annots with
      | Implementation str ->
        let expr it (e : expression) =
          match e.exp_desc with
          | Texp_apply (f, args) when marked e.exp_attributes || marked f.exp_attributes ->
            List.iter (function (_, Arg a) -> it.Tast_iterator.expr it a | _ -> ()) args
          | _ when marked e.exp_attributes -> ()
          | _ -> check e; Tast_iterator.default_iterator.expr it e in
        let it = { Tast_iterator.default_iterator with expr } in
        it.structure it str
      | _ -> ())
    (List.rev !files);
  if !found > 0 then exit 1
