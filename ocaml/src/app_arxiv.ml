(* Papers of arXiv opened as new projects: their sources, from
   arxiv.org/src/ID (which any origin may fetch), the paper named by its
   identifier or a link of arXiv: asked (File ▸ Open from arXiv…, the
   dialog of the projects), or in the address (#arxiv=ID: a link that
   opens the paper) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )

(* The identifier of a paper: 2401.12345, 2401.12345v2, hep-th/9901001,
   math.AG/0101001v1; alone, after arXiv:, or in a link (abs/, pdf/, src/,
   e-print/, html/...: .pdf or a / after it) *)
let ids = {|(\d{4}\.\d{4,5}(?:v\d+)?|[a-z][a-z-]*(?:\.[a-z]{2})?/\d{7}(?:v\d+)?)|}
let in_link = Js.re ~flags:"i" ({|arxiv\.org/(?:abs|pdf|src|e-print|html|format)/|} ^ ids ^ {|(?:\.pdf)?(?:[/?#]|$)|})
let alone = Js.re ~flags:"i" ({|^(?:arxiv:\s*)?|} ^ ids ^ "$")

let id_of text =
  let text = Jstr.trim text in
  match Js.exec in_link text with
  | Some m -> Js.group m 1
  | None -> Option.bind (Js.exec alone text) (fun m -> Js.group m 1)

let error text = Fut.return (Error (Js_error.v text))

(* The sources of a paper, a new project *)
let busy = ref false
let import id : unit Fut.t =
  if !busy then Fut.return ()
  else begin
    busy := true;
    notify (Jstr.concat [ v "Downloading the sources of arXiv:"; id; v "…" ]);
    let get () =
      Fut.bind (Fetch_now.url (Jstr.append (v "https://arxiv.org/src/") id)) (function
          (* (a paper arXiv does not have: a 404 without the header that
             lets the page read it, a failed fetch as offline) *)
          | Error _ -> error (v "not found, or no connection")
          | Ok r ->
            let open Brr_io.Fetch in
            let typ = Option.value ~default:Jstr.empty (Headers.find (v "content-type") (Response.headers r)) in
            if not (Response.ok r) then error (Jstr.v (Printf.sprintf "arXiv answered %d" (Response.status r)))
            else if Jstr.starts_with ~prefix:(v "application/pdf") typ then
              error (v "arXiv has only the PDF of this paper, not its TeX sources")
            else
              let* buffer = Body.array_buffer (Response.as_body r) in
              App_files.archive_project ~name:(Jstr.append (v "arXiv ") id) id (Tarray.of_buffer Tarray.Uint8 buffer)) in
    Fut.map (fun r ->
        busy := false;
        match r with
        | Ok () -> ()
        | Error e -> notify_error (Jstr.concat [ v "arXiv:"; id; v ": "; error_text e ]))
      (Fut_result.guard get)
  end

let ask () =
  match Dom_more.prompt (v "The identifier of an arXiv paper (2401.12345), or its link:") Jstr.empty with
  | None -> ()
  | Some text when Jstr.is_empty (Jstr.trim text) -> ()
  | Some text ->
    match id_of text with
    | Some id -> ignore (import id)
    | None -> notify_error (v "This is neither an arXiv identifier (2401.12345, hep-th/9901001) nor a link of arXiv.")

(* #arxiv=ID in the address: the paper, once (the parameter removed) *)
let from_address () =
  let params = hash_params () in
  match Uri.Params.find (v "arxiv") params with
  | None -> ()
  | Some text ->
    Address.params_delete params "arxiv";
    Address.replace (Jstr.append (v "#") (Uri.Params.to_jstr params));
    match id_of text with
    | Some id -> ignore (import id)
    | None -> notify_error (Jstr.append (v "Not an arXiv identifier: ") text)

let setup () =
  Dom.on' (el "projects-arxiv") Ev.click (fun _ ->
      Dom_more.close_with (el "projects-dialog") Jstr.empty;
      ask ());
  Ev.listen (Ev.Type.void (v "hashchange")) (fun _ -> from_address ()) (Window.as_target G.window) |> ignore;
  from_address ()
