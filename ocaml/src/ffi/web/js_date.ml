(* Date *)

let date = Jv.get Jv.global "Date"
let now () = Jv.to_float (Jv.call date "now" [||])
let of_time at = Jv.new' date [| Jv.of_float at |]
let time at = Jv.to_jstr (Jv.call (of_time at) "toLocaleTimeString"
                            [| Jv.of_list Fun.id []; Jv.obj [| "hour", Jv.of_string "2-digit"; "minute", Jv.of_string "2-digit" |] |])
let day at = Jv.to_jstr (Jv.call (of_time at) "toLocaleDateString"
                           [| Jv.of_list Fun.id []; Jv.obj [| "weekday", Jv.of_string "short"; "day", Jv.of_string "numeric";
                                                             "month", Jv.of_string "short" |] |])
