(* (see collab_protocol.mli) *)

let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])
let json = Dom.json

module Share = struct
  type t = { room : Jstr.t; key : Jstr.t }
  let to_jv s = Jv.obj [| "room", Jv.of_jstr s.room; "key", Jv.of_jstr s.key |]
  let of_jv x = if Js.truthy x then Some { room = str (Jv.get x "room"); key = str (Jv.get x "key") } else None
end

module User = struct
  type t = Jv.t
  let v ~name ~color = Jv.obj [| "name", Jv.of_jstr name; "color", Jv.of_jstr color |]
  let name u = str (Jv.get u "name")
  let color u = str (Jv.get u "color")
  let basic u = Jv.obj [| "name", Jv.get u "name"; "color", Jv.get u "color" |]
  let with_name u name = Js.merge u (Jv.obj [| "name", Jv.of_jstr name |])
  let with_self u self = Js.merge u (Jv.obj [| "self", Jv.of_bool self |])
  let load key =
    let user = try
        match Local_storage.get_item key with
        | Some s -> Jv.call json "parse" [| Jv.of_jstr s |]
        | None -> Jv.null
      with Jv.Error _ -> Jv.null in
    let field k = if Jv.is_none user then Jv.undefined else Jv.get user k in
    if Js.truthy (field "name") && Js.truthy (field "color") then Some user else None
  let save key u = try Local_storage.set_item key (Jv.to_jstr (Jv.call json "stringify" [| u |])) with Jv.Error _ -> ()
  let state u ~uid =
    let color = Jv.get u "color" in
    Jv.obj [| "name", Jv.get u "name"; "color", color; "colorLight", Jv.of_jstr (Jstr.append (str color) (Jstr.v "33"));
              "uid", Jv.of_jstr uid |]
  let local a u = Yjs.Awareness.set_local_field a "user" u
  let of_state s = let u = Yjs.Awareness.field s "user" in if Js.truthy u then Some u else None
  let to_jv u = u
  let of_jv u = u
end

module Kept = struct
  let local a kept = Yjs.Awareness.set_local_field a "kept" (Jv.of_bool kept)
  let of_state s = Js.truthy (Yjs.Awareness.field s "kept")
end

module Client_users = struct
  type t = Jv.t
  let create () = Jv.new' (Jv.get Jv.global "Map") [||]
  let size t = Jv.to_int (Jv.get t "size")
  let find t client = let u = Jv.call t "get" [| Jv.of_float client |] in if Js.truthy u then Some u else None
  let replace t client u = ignore (Jv.call t "set" [| Jv.of_float client; u |])
  let add_all t from =
    List.iter (fun e -> ignore (Jv.call t "set" [| Jv.Jarray.get e 0; Jv.Jarray.get e 1 |]))
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| from |]))
  let of_jv t = t
end

module Room = struct
  type t = Mailbox_protocol.state
  let to_jv = Mailbox_protocol.state_to_jv
  let missing k = Jv.throw ~name:(Jstr.v "TypeError") (Jstr.concat [ Jstr.v "Cannot read properties of null (reading '"; Jstr.v k; Jstr.v "')" ])
end

module Signal = struct
  type kind =
    | Hello
    | Here
    | Signal of { sdp : Webrtc.Description.t option; candidate : Webrtc.Candidate.t option }
    | Bye
    | Other
  type t = { kind : kind; from : Jstr.t option; to_ : Jstr.t option }

  let encode m =
    let ty = match m.kind with Hello -> "hello" | Here -> "here" | Signal _ -> "signal" | Bye -> "bye" | Other -> "other" in
    let opt k = function Some s -> [ k, Jv.of_jstr s ] | None -> [] in
    let data = match m.kind with
      | Signal { sdp; candidate } ->
        [ "data", Jv.obj (Array.of_list (Option.fold ~none:[] ~some:(fun d -> [ "sdp", Webrtc.Description.to_jv d ]) sdp
                                         @ Option.fold ~none:[] ~some:(fun c -> [ "candidate", Webrtc.Candidate.to_jv c ]) candidate)) ]
      | _ -> [] in
    let o = Jv.obj (Array.of_list ((("type", Jv.of_string ty) :: opt "from" m.from) @ opt "to" m.to_ @ data)) in
    Js.encode (Jv.to_jstr (Jv.call json "stringify" [| o |]))

  let decode bytes =
    let m = Jv.call json "parse" [| Jv.of_jstr (Js.decode bytes) |] in
    let opt k = let x = Jv.get m k in if Js.truthy x then Some (str x) else None in
    let ty = Jv.get m "type" in
    let is s = Jv.strict_equal ty (Jv.of_string s) in
    let kind =
      if is "hello" then Hello
      else if is "here" then Here
      else if is "signal" then begin
        let data = Jv.get m "data" in
        let opt k = let x = Jv.get data k in if Js.truthy x then Some x else None in
        Signal { sdp = Option.map Webrtc.Description.of_jv (opt "sdp"); candidate = Option.map Webrtc.Candidate.of_jv (opt "candidate") }
      end
      else if is "bye" then Bye
      else Other in
    { kind; from = opt "from"; to_ = opt "to" }
end

let random_uuid () = Jv.to_jstr (Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||])
let math_random () = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "random" [||])

(* B2 group 4: sharing, the chat *)

let user_self u = Js.truthy (Jv.get (User.to_jv u) "self")
let user_uid u = let uid = Jv.get (User.to_jv u) "uid" in if Js.truthy uid then Some (Jv.to_jstr uid) else None
let share_of_value v = Share.of_jv (Idb.Value.nullable_to_jv v)
let share_to_value s = Idb.Value.of_jv (Share.to_jv s)
