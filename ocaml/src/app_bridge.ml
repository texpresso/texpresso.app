(* The sections of the script of index.html moved to OCaml, for the
   script: globalThis.texpresso_ocaml.app (see app.ml) *)

let exports =
  let o = Jv.obj [|
      "init", Jv.callback ~arity:1 (fun o -> App.js := o; Jv.undefined);
      "engine", App_engine.exports;
      "problems", App_problems.exports;
      "projects", App_projects.exports;
      "lock", App_lock.exports;
      "outputs", App_outputs.exports;
      "runs", App_runs.exports;
      "outline", App_outline.exports;
      "layout", App_layout.exports;
      "slides", App_slides.exports;
      "preview", App_preview.exports;
      "menu", App_menu.exports;
      "folder", App_folder.exports;
      "github", App_github.exports;
      "settings", App_settings.exports;
      "sharing", App_sharing.exports;
      "files", App_files.exports;
      "tags", App_tags.exports;
      "spelling", App_spelling.exports;
      "definitions", App_definitions.exports;
      "views", App_views.exports;
      "compile", App_compile.exports;
      "editor", App_editor.exports;
      "assistance", App_assistance.exports;
      "start", App_start.exports;
      "editorView", App_editor_view.exports;
      "main", App_main.exports;
      "main", App_main.exports;
    |] in
  Js.property o "leaving" ~get:(fun () -> Jv.of_bool !App.leaving)
    ~set:(fun x -> App.leaving := Js.truthy x; Jv.undefined);
  o
