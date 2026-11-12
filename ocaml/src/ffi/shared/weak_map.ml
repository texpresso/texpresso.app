type ('k, 'v) t = Jv.t

let create () = Jv.new' (Jv.get Jv.global "WeakMap") [||]

external get : ('k, 'v) t -> 'k -> Jv.t = "texpresso_map_get"
external replace : ('k, 'v) t -> 'k -> 'v -> unit = "texpresso_map_set"
external remove : ('k, 'v) t -> 'k -> unit = "texpresso_map_delete"

let find_opt m k = let v = get m k in if Jv.is_undefined v then None else Some (Obj.magic v)

let find_or_add m k make =
  let v = get m k in
  if Jv.is_undefined v then begin let v = make k in replace m k v; v end
  else Obj.magic v
