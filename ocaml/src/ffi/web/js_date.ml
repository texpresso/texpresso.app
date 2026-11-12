(* Date *)

let date () = Jv.get Jv.global "Date"
let now () = Jv.to_float (Jv.call (date ()) "now" [||])

type local_time = { year : int; month : int; day : int; hours : int; minutes : int; seconds : int }

let local_time () =
  let date = Jv.new' (date ()) [||] in
  let f m = Jv.to_int (Jv.call date m [||]) in
  { year = f "getFullYear"; month = f "getMonth"; day = f "getDate";
    hours = f "getHours"; minutes = f "getMinutes"; seconds = f "getSeconds" }

let of_time at = Jv.new' (date ()) [| Jv.of_float at |]
let time at = Jv.to_jstr (Jv.call (of_time at) "toLocaleTimeString"
                            [| Jv.of_list Fun.id []; Jv.obj [| "hour", Jv.of_string "2-digit"; "minute", Jv.of_string "2-digit" |] |])
let day at = Jv.to_jstr (Jv.call (of_time at) "toLocaleDateString"
                           [| Jv.of_list Fun.id []; Jv.obj [| "weekday", Jv.of_string "short"; "day", Jv.of_string "numeric";
                                                             "month", Jv.of_string "short" |] |])

(* B2 group 4: the chat *)

let date at = Jv.to_jstr (Jv.call (of_time at) "toLocaleDateString" [||])
