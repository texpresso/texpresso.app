(* (see js.mli; most are direct calls of JavaScript, some through the
   externals of runtime.js) *)

let re ?flags source = Brr.Regexp.create ?flags:(Option.map Jstr.v flags) (Jstr.v source)

let group (r : Brr.Regexp.Result.t) i : Jstr.t option =
  Jv.to_option Jv.to_jstr (Jv.Jarray.get (Jv.repr r) i)

external exec' : Brr.Regexp.t -> Jstr.t -> Jv.t = "texpresso_re_exec"
external test : Brr.Regexp.t -> Jstr.t -> bool = "texpresso_re_test"
let exec r s : Brr.Regexp.Result.t option =
  let m = exec' r s in if Jv.is_null m then None else Some (Obj.magic m)

external replace' : Jstr.t -> Brr.Regexp.t -> Jstr.t -> Jstr.t = "texpresso_str_replace_re"
let replace r ~by s = replace' s r (Jstr.v by)

let int_of s = match Jstr.to_int s with Some n -> n | None -> 0

let nullable f = function None -> Jv.null | Some x -> f x

let decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [||])
let decode (bytes : Brr.Tarray.uint8) =
  Jv.to_jstr (Jv.call (Lazy.force decoder) "decode" [| Brr.Tarray.to_jv bytes |])

let truthy v = Jv.to_bool (Jv.apply (Jv.get Jv.global "Boolean") [| v |])

let encoder = lazy (Jv.new' (Jv.get Jv.global "TextEncoder") [||])
let encode (s : Jstr.t) : Brr.Tarray.uint8 =
  Brr.Tarray.of_jv (Jv.call (Lazy.force encoder) "encode" [| Jv.of_jstr s |])

let chars (s : Jstr.t) : Jstr.t array =
  Jv.to_array Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr s |])

let getter o name get =
  ignore (Jv.call (Jv.get Jv.global "Object") "defineProperty"
            [| o; Jv.of_string name; Jv.obj [| "get", Jv.callback ~arity:1 (fun _ -> get ()) |] |])

let byte (a : Brr.Tarray.uint8) i : int = Jv.to_int (Jv.Jarray.get (Brr.Tarray.to_jv a) i)

type ints = Brr.Tarray.int32
let ints n : ints = Brr.Tarray.create Brr.Tarray.Int32 n
let ints_get (a : ints) i : int = Jv.to_int (Jv.Jarray.get (Brr.Tarray.to_jv a) i)
let ints_set (a : ints) i (x : int) = Jv.Jarray.set (Brr.Tarray.to_jv a) i (Jv.of_int x)
let ints_copy (a : ints) : ints = Brr.Tarray.slice a

let char_at (s : Jstr.t) i : Jstr.t = Jv.to_jstr (Jv.call (Jv.of_jstr s) "charAt" [| Jv.of_int i |])

external import' : Jv.t -> Jv.t = "texpresso_import"
let import path : Jv.Promise.t = import' (Jv.of_string path)

let property o name ~get ~set =
  ignore (Jv.call (Jv.get Jv.global "Object") "defineProperty"
            [| o; Jv.of_string name; Jv.obj [| "get", Jv.callback ~arity:1 (fun _ -> get ());
                                               "set", Jv.callback ~arity:1 set |] |])

let await_js p : Jv.t Fut.or_error = Fut.of_promise ~ok:Fun.id p

let number (s : Jstr.t) = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| Jv.of_jstr s |])

let num_str (x : float) : string = Jv.to_string (Jv.call (Jv.of_float x) "toString" [||])

let round x = let f = Float.floor x in if x -. f >= 0.5 then f +. 1. else f

let slice ?start ?stop a =
  let n = Array.length a in
  let index d = function None -> d | Some i -> if i < 0 then Int.max 0 (n + i) else Int.min n i in
  let start = index 0 start and stop = index n stop in
  if stop <= start then [||] else Array.sub a start (stop - start)

let split re s = Brr.Regexp.split re s

let latin1 (bytes : Brr.Tarray.uint8) : Jstr.t =
  let from = Jv.get (Jv.get Jv.global "String") "fromCharCode" in
  let n = Brr.Tarray.length bytes and parts = ref [] and i = ref 0 in
  if n <= 8192 then Jv.to_jstr (Jv.call from "apply" [| Jv.null; Brr.Tarray.to_jv bytes |]) else begin
  while !i < n do
    let chunk = Brr.Tarray.sub ~start:!i ~stop:(Int.min n (!i + 8192)) bytes in
    parts := Jv.to_jstr (Jv.call from "apply" [| Jv.null; Brr.Tarray.to_jv chunk |]) :: !parts;
    i := !i + 8192
  done;
  Jstr.concat (List.rev !parts) end

let to_integer f = if Float.is_nan f then 0. else Float.trunc f

let char_code (s : Jstr.t) i =
  let c = Jv.to_float (Jv.call (Jv.of_jstr s) "charCodeAt" [| Jv.of_int i |]) in
  if Float.is_nan c then -1 else int_of_float c

external of_bytes : string -> Jstr.t = "caml_jsbytes_of_string"
external to_bytes : Jstr.t -> string = "caml_string_of_jsbytes"

let fatal_decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder")
                            [| Jv.of_string "utf-8"; Jv.obj [| "fatal", Jv.true' |] |])
let decode_fatal (bytes : Brr.Tarray.uint8) =
  try Some (Jv.to_jstr (Jv.call (Lazy.force fatal_decoder) "decode" [| Brr.Tarray.to_jv bytes |]))
  with Jv.Error _ -> None

let uint8_of_bytes (s : string) =
  let a = Brr.Tarray.create Brr.Tarray.Uint8 (String.length s) in
  String.iteri (fun i c -> Jv.Jarray.set (Brr.Tarray.to_jv a) i (Jv.of_int (Char.code c))) s;
  a

external url' : Jv.t -> Jv.t = "texpresso_url"
let url path = Jv.to_string (url' (Jv.of_string path))

let index_of ?(from = 0) (s : Jstr.t) (sub : Jstr.t) =
  Jv.to_int (Jv.call (Jv.of_jstr s) "indexOf" [| Jv.of_jstr sub; Jv.of_int from |])
let last_index_of ?from (s : Jstr.t) (sub : Jstr.t) =
  let from = match from with Some f -> [| Jv.of_int f |] | None -> [||] in
  Jv.to_int (Jv.call (Jv.of_jstr s) "lastIndexOf" (Array.append [| Jv.of_jstr sub |] from))

let starts_with_at (s : Jstr.t) (prefix : Jstr.t) at =
  Jv.to_bool (Jv.call (Jv.of_jstr s) "startsWith" [| Jv.of_jstr prefix; Jv.of_int at |])

let match_all (re : Brr.Regexp.t) (s : Jstr.t) : Brr.Regexp.Result.t array =
  Jv.to_array Obj.magic
    (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (Jv.of_jstr s) "matchAll" [| Brr.Regexp.to_jv re |] |])

let parse_int ?(radix = 10) (s : Jstr.t) =
  Jv.to_float (Jv.apply (Jv.get Jv.global "parseInt") [| Jv.of_jstr s; Jv.of_int radix |])

module Str = struct
  external length : Jstr.t -> int = "texpresso_str_length"
  external equal : Jstr.t -> Jstr.t -> bool = "texpresso_str_equal"
  external slice : Jstr.t -> int -> int -> Jstr.t = "texpresso_str_slice"
  external slice_from : Jstr.t -> int -> Jstr.t = "texpresso_str_slice_from"
  external char_at : Jstr.t -> int -> Jstr.t = "texpresso_str_char_at"
  external code_at : Jstr.t -> int -> int = "texpresso_str_code_at"
  external index_of : Jstr.t -> Jstr.t -> int -> int = "texpresso_str_index_of"
  external lower : Jstr.t -> Jstr.t = "texpresso_str_lower"
  external upper : Jstr.t -> Jstr.t = "texpresso_str_upper"
  external base : Jstr.t -> Jstr.t = "texpresso_str_base"
  external append : Jstr.t -> Jstr.t -> Jstr.t = "texpresso_str_append"
  external less : Jstr.t -> Jstr.t -> bool = "texpresso_less"
  let compare a b = if less a b then -1 else if less b a then 1 else 0
end

module Tbl = struct
  type 'a t = Jv.t
  external create : unit -> 'a t = "texpresso_map_create"
  external get : 'a t -> Jstr.t -> Jv.t = "texpresso_map_get"
  external mem : 'a t -> Jstr.t -> bool = "texpresso_map_has"
  external replace : 'a t -> Jstr.t -> 'a -> unit = "texpresso_map_set"
  external remove : 'a t -> Jstr.t -> unit = "texpresso_map_delete"
  external length : 'a t -> int = "texpresso_map_size"
  external reset : 'a t -> unit = "texpresso_map_clear"
  let create _ = create ()
  (* (no OCaml value is undefined) *)
  let find_opt t k = let v = get t k in if Jv.is_undefined v then None else Some (Obj.magic v)
  let find t k = let v = get t k in if Jv.is_undefined v then raise Not_found else Obj.magic v
  let iter f t =
    Array.iter (fun e -> f (Jv.to_jstr (Jv.Jarray.get e 0)) (Obj.magic (Jv.Jarray.get e 1)))
      (Jv.to_array Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| t |]))
  let fold f t init =
    let acc = ref init in
    iter (fun k v -> acc := f k v !acc) t;
    !acc
end

(* (the tables of Hashtbl compare and hash any value: caml_compare,
   caml_hash) *)
module Ints = Hashtbl.Make (struct
    type t = int
    let equal (a : int) b = a = b
    let hash (x : int) = x land max_int
  end)

module Strings = Hashtbl.Make (String)

external to_int32 : Jv.t -> int = "texpresso_int32"

let merge a b = Jv.call (Jv.get Jv.global "Object") "assign" [| Jv.obj [||]; a; b |]

external less : Jv.t -> Jv.t -> bool = "texpresso_less"
