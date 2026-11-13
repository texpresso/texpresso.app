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

(* B2 group 3: the page's side *)

type client = { worker : Jv.t; pending : Jv.t Pending.t; mutable failed : bool }

let client url =
  let worker = Jv.new' (Jv.get Jv.global "Worker") [| Jv.of_string url; Jv.obj [| "type", Jv.of_string "module" |] |] in
  let c = { worker; pending = Pending.create (); failed = false } in
  Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      Pending.resolve c.pending (Jv.to_int (Jv.get data "id")) data;
      Jv.undefined));
  (* A worker that failed (to load, or crashed) answers nothing: the
     requests waiting, and those after, get empty answers (no checking) *)
  Jv.set worker "onerror" (Jv.callback ~arity:1 (fun e ->
      Brr.Console.warn [ Jstr.v "Spell checker: the worker failed"; e ];
      c.failed <- true;
      Pending.settle_all c.pending (fun _ -> Jv.obj [||]);
      Jv.undefined));
  c

let request c fields key =
  if c.failed then Fut.return []
  else begin
    let id, fut = Pending.add c.pending in
    ignore (Jv.call c.worker "postMessage" [| Jv.obj (Array.append fields [| "id", Jv.of_int id |]) |]);
    Fut.map (fun answer -> match Jv.find answer key with Some l -> Jv.to_list Jv.to_jstr l | None -> []) fut
  end

let use c files = request c [| "type", Jv.of_string "use"; "files", Jv.of_list Jv.of_jstr files |] "missing"
let check c words = request c [| "type", Jv.of_string "check"; "words", Jv.of_list Jv.of_jstr words |] "bad"
let suggest c word = request c [| "type", Jv.of_string "suggest"; "word", Jv.of_jstr word |] "words"
