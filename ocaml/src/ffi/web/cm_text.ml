let to_string (d : Cm.Text.t) = Jv.to_jstr (Jv.call d "toString" [||])
let slice_string (d : Cm.Text.t) a b = Jv.to_jstr (Jv.call d "sliceString" [| Jv.of_int a; Jv.of_int b |])
let compose (a : Cm.Changes.t) (b : Cm.Changes.t) : Cm.Changes.t = Jv.call a "compose" [| b |]
let invert (c : Cm.Changes.t) (d : Cm.Text.t) : Cm.Changes.t = Jv.call c "invert" [| d |]
let length (c : Cm.Changes.t) = Jv.to_int (Jv.get c "length")
