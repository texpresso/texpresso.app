(* The project for JavaScript (moved from project.ml: the objects of
   JavaScript of the tests, the console and import.html, made by
   Project_api) *)

open Project

(* (one object per project) *)
let made : (Project.t * Exports.t) list ref = ref []

let to_js t =
  match List.find_opt (fun (p, _) -> p == t) !made with
  | Some (_, o) -> o
  | None ->
    let o = Project_api.project {
        id = (fun () -> t.id);
        name = (fun () -> t.name);
        share = (fun () -> t.share);
        bundle = (fun () -> t.bundle);
        engine = (fun () -> t.engine);
        files = (fun () -> t.files);
        meta = (fun () -> encode_meta t.meta);
        main = (fun () -> main t);
        put = (fun ~silent path data -> put_file ~silent t path data);
        put_all = put_all t;
        remove = remove t;
        paths = (fun () -> paths t);
        folders = (fun () -> folders t);
        set_main = (fun ~silent path -> set_main ~silent t path);
        set_engine = set_engine t;
        flush = (fun () -> flush t);
      } in
    made := (t, o) :: !made;
    o

(* The class Project of JavaScript, with the functions on all projects the
   tests use *)
let class_js = Project_api.projects { list; create = create_raw; update }

let exports = Project_api.import { bring; bring_state }
