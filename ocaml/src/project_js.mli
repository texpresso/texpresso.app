(** A project as an object of JavaScript, for the tests and the console
    (window.texpresso.project), the class Project of the tests, and the
    functions of the import page (import.html): see project.ml and
    Project_api. *)

val to_js : Project.t -> Exports.t
(** The project: put, putAll, remove, paths, folders, setMain, setEngine,
    flush, and the getters id, name, share, bundle, engine, files, meta,
    main. The same object for the same project. *)

val class_js : Exports.t
(** The functions on all projects the tests use: list, create, update. *)

val exports : Exports.t
(** The functions of the import page (import.html): bring (a project
    brought from the app at its former address: false when a project of
    its id is here already), bringState (entries of the state store not
    set here). *)
