let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
