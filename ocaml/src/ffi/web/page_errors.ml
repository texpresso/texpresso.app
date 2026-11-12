(* The uncaught errors of the page *)

type error = {
  message : Jstr.t; filename : Jstr.t option; place : Jstr.t; error_message : Jstr.t option; error_stack : Jstr.t option;
}

type rejection = { reason : Jstr.t; stack : Jstr.t }

(* String(x ?? '') *)
let text x = if Jv.is_none x then Jstr.empty else Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let some x = if Jv.is_none x then None else Some (text x)

let listen ev f = ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string ev; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |])

let on_error f =
  listen "error" (fun e ->
      let filename = Jv.get e "filename" and error = Jv.get e "error" in
      f { message = text (Jv.get e "message");
          filename = (if Js.Str.equal (Jv.typeof filename) (Jstr.v "string") then Some (Jv.to_jstr filename) else None);
          place = Jstr.concat [ text filename; Jstr.v ":"; text (Jv.get e "lineno"); Jstr.v ":"; text (Jv.get e "colno") ];
          error_message = some (opt error "message"); error_stack = some (opt error "stack") })

let on_rejection f =
  listen "unhandledrejection" (fun e ->
      let reason = Jv.get e "reason" in
      f { reason = (let m = opt reason "message" in if Jv.is_none m then text reason else text m);
          stack = text (opt reason "stack") })
