(* (see stored_account.mli) *)

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

module Make (A : sig
    type t
    val key : string
    val decode : Idb.value -> t option
    val encode : t -> Idb.value
  end) = struct
  let account : A.t option option ref = ref None
  let cached () = !account

  let load () =
    match !account with
    | Some a -> ok a
    | None ->
      let* a = Project.state A.key in
      let a = Option.bind a A.decode in
      account := Some a;
      ok a

  let save a =
    account := Some a;
    Project.set_state A.key (Option.map A.encode a)

  let connected () = let* a = load () in ok (Option.is_some a)
end
