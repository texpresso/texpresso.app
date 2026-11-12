(* (see spell_messages.mli) *)

type id = Jv.t

type request =
  | Use of { id : id; files : string list }
  | Check of { id : id; words : Jstr.t list }
  | Suggest of { id : id; word : Jstr.t }
  | Other

let request data =
  let id = Jv.get data "id" in
  match Jv.to_string (Jv.get data "type") with
  | "use" -> Use { id; files = Jv.to_list Jv.to_string (Jv.get data "files") }
  | "check" -> Check { id; words = Jv.to_list Jv.to_jstr (Jv.get data "words") }
  | "suggest" -> Suggest { id; word = Jv.to_jstr (Jv.get data "word") }
  | _ -> Other

let on_message f =
  Jv.set Jv.global "onmessage" (Jv.callback ~arity:1 (fun e -> f (request (Jv.get e "data")); Jv.undefined))

let post fields = ignore (Jv.call Jv.global "postMessage" [| Jv.obj fields |])
let missing id files = post [| "id", id; "missing", Jv.of_list Jv.of_string files |]
let bad id words = post [| "id", id; "bad", Jv.of_list Jv.of_jstr words |]
let words id words = post [| "id", id; "words", Jv.of_list Jv.of_jstr words |]
