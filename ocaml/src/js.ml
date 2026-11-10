(* What the ported modules need of JavaScript that Brr does not give as is *)

(* A regular expression, as a literal of JavaScript /source/flags *)
let re ?flags source = Brr.Regexp.create ?flags:(Option.map Jstr.v flags) (Jstr.v source)

(* The group [i] of a match (0: the whole match), or None when it did not
   participate (undefined) *)
let group (r : Brr.Regexp.Result.t) i : Jstr.t option =
  Jv.to_option Jv.to_jstr (Jv.Jarray.get (Jv.repr r) i)

(* [r.exec(s)], [re.test(s)] *)
let exec r s = Brr.Regexp.exec r s
let test r s = Brr.Regexp.test r s

(* [s.replace(re, by)]: the first match, or all of them for a /g re *)
let replace r ~by s = Brr.Regexp.replace r ~by:(Jstr.v by) s

(* Number(s), for strings of digits *)
let int_of s = match Jstr.to_int s with Some n -> n | None -> 0

(* A value of JavaScript: null, or the value *)
let nullable f = function None -> Jv.null | Some x -> f x

(* [new TextDecoder().decode(bytes)]: UTF-8, invalid bytes replaced *)
let decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [||])
let decode (bytes : Brr.Tarray.uint8) =
  Jv.to_jstr (Jv.call (Lazy.force decoder) "decode" [| Brr.Tarray.to_jv bytes |])

(* [!!v], the truthiness of JavaScript *)
let truthy v = Jv.to_bool (Jv.apply (Jv.get Jv.global "Boolean") [| v |])
