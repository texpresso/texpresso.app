(* (see dialog.mli) *)

let run dialog =
  Dom_more.set_return_value dialog Jstr.empty;
  Dom_more.show_modal dialog;
  let fut, set = Fut.create () in
  Dom.on' ~opts:(Brr.Ev.listen_opts ~once:true ()) dialog Brr.Ev.close (fun _ -> set (Dom_more.return_value dialog));
  fut

let set_part dialog sel text = Option.iter (fun e -> Dom.set_text e text) (Dom.query dialog sel)
let set_title dialog text = set_part dialog ".dlg-title" text
let set_note dialog text = set_part dialog ".dlg-note" text
