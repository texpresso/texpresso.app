(** WeakMaps: tables keyed by the identity of values (objects of
    JavaScript, or OCaml values that are not immediate: records, arrays,
    typed arrays, elements...), which do not keep their keys alive. For
    the caches of what is made of a value (the Path2D of a path, the lines
    of a file...). *)

type ('k, 'v) t

val create : unit -> ('k, 'v) t
(** [new WeakMap()] *)

val find_opt : ('k, 'v) t -> 'k -> 'v option

val find_or_add : ('k, 'v) t -> 'k -> ('k -> 'v) -> 'v
(** [find_or_add m k make]: the value of k, or make k, added (nothing
    allocated when it is there). *)

external replace : ('k, 'v) t -> 'k -> 'v -> unit = "texpresso_map_set"
external remove : ('k, 'v) t -> 'k -> unit = "texpresso_map_delete"
