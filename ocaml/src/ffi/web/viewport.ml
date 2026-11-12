(* (see viewport.mli) *)

let virtual_keyboard f =
  let keyboard = Jv.get (Jv.get Jv.global "navigator") "virtualKeyboard" in
  if not (Js.truthy keyboard) then false
  else begin
    Jv.set keyboard "overlaysContent" Jv.true';
    ignore (Jv.call keyboard "addEventListener" [| Jv.of_string "geometrychange"; Jv.callback ~arity:1 (fun _ ->
        f (Jv.to_float (Jv.get (Jv.get keyboard "boundingRect") "height")); Jv.undefined) |]);
    true
  end

module Visual = struct
  type t = Jv.t
  let get () = let vv = Jv.get Jv.global "visualViewport" in if Js.truthy vv then Some vv else None
  let height vv = Jv.to_float (Jv.get vv "height")
  let offset_top vv = Jv.to_float (Jv.get vv "offsetTop")
  let on_resize vv f =
    ignore (Jv.call vv "addEventListener" [| Jv.of_string "resize"; Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])
end
