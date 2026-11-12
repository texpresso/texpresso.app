(** config.js (which a deployment replaces, and which stays JavaScript): its
    exports, given once by index.html (texpresso_ocaml.config(config)). *)

val get : Jv.prop -> Jv.t
(** An export of config.js (BUNDLES, DEFAULT_BUNDLE...): undefined before
    {!set} ran, or when config.js has none. *)

val set : Jv.t
(** The function of JavaScript that sets config.js. *)
