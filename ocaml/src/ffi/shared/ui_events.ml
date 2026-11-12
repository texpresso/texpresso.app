let detail e = Jv.to_int (Jv.get (Brr.Ev.to_jv e) "detail")

let list e k =
  let v = Jv.get (Brr.Ev.to_jv e) k in
  if Jv.is_none v then []
  else Jv.to_list (fun p -> Jv.to_float (Jv.get p "clientX"), Jv.to_float (Jv.get p "clientY")) v

let touches e = list e "touches"
let changed_touches e = list e "changedTouches"
