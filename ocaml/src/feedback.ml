(* What is kept in the browser (the contact, the messages sent, the place of
   the panel) is JSON, read and written as it is.

   (A port of ui/feedback.js.) *)

open Brr

let uid_key = "texpresso.feedback.uid"
let from_key = "texpresso.feedback.from" (* { name, email } given *)
let log_key = "texpresso.feedback.log" (* [{ text, at }] sent from this browser *)
let log_max = 50
let seen_key = "texpresso.feedback.seen" (* [id] of the news and answers seen *)
let seen_max = 200
let check_every = 12 * 3600 * 1000 (* the answers: at the start, then twice a day *)

type t = { unread : unit -> int; mark_read : unit -> unit }

let greeting = "Hi! TeXpresso is in beta. What works, what doesn’t, what do you miss? A few words are enough."
let ask_contact_text = "Thanks, we read everything! If you would like an answer, leave an e-mail (optional)."

let v = Jstr.v
let browser_uid () = Feedback_data.browser_uid uid_key

let time = Js_date.time
let day = Js_date.day
let now = Js_date.now

let prop_bool name = El.Prop.bool (v name)
let set_disabled e b = El.set_prop (prop_bool "disabled") b e
let value e = El.prop El.Prop.value e
let scroll_to_end log = El.set_prop (El.Prop.float (v "scrollTop")) (El.scroll_h log) log

let prevent e = Ev.prevent_default e
let key e = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e))

let setup_feedback pane ~url ~news ~version ~bundle ~crashes ~settings ~unread_changed ~shown =
  let q sel = Option.get (Dom.query pane sel) in
  let log = q ".log" and form = q ".compose" in
  let input = Option.get (Dom.query form "[name=\"message\"]") in
  let website = Dom.query form "[name=\"website\"]" in
  let send = Option.get (Dom.query form ".send") in
  let from = ref (Feedback_data.load_contact from_key) in
  let has_email () = match !from.email with Some e -> not (Jstr.is_empty e) | None -> false in
  let asked = ref false in (* the contact question, once per page *)
  let scroll () = scroll_to_end log in
  (* The messages in the order of their times (data-at, ms; the greeting
     and the notes without: first), a mark at each day *)
  let at_of e = Option.map Js.number (Dom.data e "at") in
  let days () =
    List.iter El.remove (Dom.query_all log ".day");
    ignore (List.fold_left (fun last e ->
        match at_of e with
        | Some at ->
          let d = day at in
          if not (Option.equal Js.Str.equal (Some d) last) then
            El.insert_siblings `Before e
              [ Dom.el ~cls:"day" ~text:(if Js.Str.equal d (day (now ())) then v "Today" else d) "div" ];
          Some d
        | None -> last)
      None (El.children ~only_els:true log)) in
  let place m at =
    El.set_at (v "data-at") (Some (Jstr.of_float at)) m;
    (match List.find_opt (fun e -> match at_of e with Some a -> a > at | None -> false) (El.children ~only_els:true log) with
     | Some later -> El.insert_siblings `Before later [ m ]
     | None -> El.append_children log [ m ]);
    days () in
  (* Below the messages: what is sent, and where answers go (kept in this
     browser, sent with each message: typed once) *)
  let foot = q ".foot" in
  let rec show_from () =
    Dom.set_text foot (v (Printf.sprintf "Sent with the app’s version (%s) and this project’s TeX Live, never your documents." version));
    match !from.email with
    | Some email when not (Jstr.is_empty email) ->
      let change = Dom.el ~text:(v "change") "a" in
      El.set_at At.Name.href (Some (v "#")) change;
      Dom.on' change Ev.click (fun e -> prevent e; ask_contact ~changing:true ());
      El.append_children foot [ El.br (); El.txt (Jstr.concat [ v "We answer at "; email; v " · " ]); change ]
    | _ -> ()

  and post ?(message = Jstr.empty) contact : Feedback_data.reply Fut.t =
    Feedback_data.post ~url
      { message; contact; uid = browser_uid (); version; bundle = bundle ();
        website = (match website with Some w -> value w | None -> Jstr.empty) }

  and them text =
    let m = Dom.el ~cls:"msg them" ~text "div" in
    El.append_children log [ m ];
    scroll ();
    m

  and me text at =
    let m = Dom.el ~cls:"msg me" ~text "div" in
    let meta = Dom.el ~cls:"meta" ~text:(time at) "span" in
    El.append_children m [ meta ];
    place m at;
    scroll ();
    m, meta

  (* A message: shown at once, then sent; a failed one can be sent again *)
  and deliver ?bubble text =
    let at = now () in
    let m, meta = match bubble with Some b -> b | None -> me text at in
    El.set_class (v "failed") false m;
    Dom.set_text meta (v "sending…");
    Fut.await (post ~message:text !from) (fun reply ->
        if not reply.ok then begin
          El.set_class (v "failed") true m;
          Dom.set_text meta (Option.value reply.error ~default:(v "Not sent."));
          let retry = Dom.el ~text:(v "Retry") "button" in
          El.set_at At.Name.type' (Some (v "button")) retry;
          Dom.on' retry Ev.click (fun _ -> deliver ~bubble:(m, meta) text);
          El.append_children meta [ retry ]
        end else begin
          Dom.set_text meta (Jstr.append (time at) (v " ✓"));
          let sent = Feedback_data.load_log log_key @ [ text, at ] in
          let extra = List.length sent - log_max in
          Feedback_data.save_log log_key (List.filteri (fun i _ -> i >= extra) sent);
          if not (has_email ()) && not !asked then begin
            asked := true;
            ask_contact ()
          end
        end)

  and ask_contact ?(changing = false) () =
    Option.iter (fun f -> Option.iter El.remove (Dom.closest f ".msg")) (Dom.query pane "form.contact");
    let m = them (v (if changing then "Where should we answer?" else ask_contact_text)) in
    let f = Dom.el ~cls:"contact" "form" in
    let field name type_ placeholder max autocomplete =
      let i = Dom.el "input" in
      El.set_at At.Name.name (Some (v name)) i;
      Option.iter (fun t -> El.set_at At.Name.type' (Some (v t)) i) type_;
      El.set_at At.Name.placeholder (Some (v placeholder)) i;
      El.set_at (v "maxlength") (Some (v (string_of_int max))) i;
      El.set_at (v "autocomplete") (Some (v autocomplete)) i;
      let value = if String.equal name "name" then !from.name else !from.email in
      El.set_prop El.Prop.value (Option.value value ~default:Jstr.empty) i;
      i in
    let name = field "name" None "Name" 200 "name" in
    let email = field "email" (Some "email") "E-mail" 254 "email" in
    let buttons = Dom.el "div" in
    let ok = Dom.el ~text:(v "Save") "button" in
    El.append_children buttons [ ok ];
    El.append_children f [ name; email; buttons ];
    El.append_children m [ f ];
    scroll ();
    let value i = Jstr.trim (value i) in
    Dom.on' f Dom.submit (fun e ->
        prevent e;
        let given_name = value name and given_email = value email in
        if Jstr.is_empty given_email && Jstr.is_empty given_name && not (has_email ()) then
          El.set_has_focus true email
        else begin
          set_disabled ok true;
          let given = { Feedback_data.name = Some given_name; email = Some given_email } in
          Fut.await (post given) (fun reply ->
              set_disabled ok false;
              if not reply.ok then begin
                Dom.set_text ok (v "Save again");
                ignore (them (Option.value reply.error ~default:(v "Not saved.")))
              end else begin
                from := given;
                Feedback_data.save_contact from_key !from;
                show_from ();
                El.remove f;
                ignore (them (if not (Jstr.is_empty given_email) then Jstr.concat [ v "Got it, we will answer at "; given_email; v "." ]
                              else if not (Jstr.is_empty given_name) then Jstr.concat [ v "Thanks, "; given_name; v "!" ]
                              else v "Got it, no e-mail."));
                El.set_has_focus true input
              end)
        end) in
  show_from ();
  (* The greeting, then what this browser sent before *)
  ignore (them (v greeting));
  if crashes then begin
    let note = Dom.el ~cls:"note" ~text:(v "Crashes are reported automatically: the error, never your documents. ") "div" in
    let link = Dom.el ~text:(v "Turn off in Settings") "a" in
    El.set_at At.Name.href (Some (v "#")) link;
    Dom.on' link Ev.click (fun e -> prevent e; Option.iter (fun f -> f ()) settings);
    El.append_children note [ link; El.txt' "." ];
    El.append_children log [ note ]
  end;
  List.iter (fun (text, at) ->
      let _, meta = me text at in
      Dom.set_text meta (Jstr.append (time at) (v " ✓")))
    (Feedback_data.load_log log_key);
  let fit () =
    Dom.style input "height" "auto";
    Dom.style input "height" (Dom.px (El.scroll_h input +. 2.));
    set_disabled send (Jstr.is_empty (Jstr.trim (value input))) in
  Dom.on' input Ev.input (fun _ -> fit ());
  Dom.on' input Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if key e = "Enter" && not (Ev.Keyboard.shift_key k) && not (Ev.Keyboard.is_composing k) then begin
        prevent e;
        Brr_io.Form.request_submit (Brr_io.Form.of_el form) None
      end);
  Dom.on' form Dom.submit (fun e ->
      prevent e;
      let text = Jstr.trim (value input) in
      if not (Jstr.is_empty text) then begin
        El.set_prop El.Prop.value Jstr.empty input;
        fit ();
        deliver text
      end)
  ;
  (* What we send: the news, and the answers to this browser (asked only
     once it wrote to us), each at its time; unread until the chat is in
     sight. Seen: never kept (the first visit), the news of then are not
     new. *)
  let shown_ids = Js.Tbl.create 16 and items = ref [] in
  let seen = ref (Feedback_data.load_seen seen_key) in
  let is_seen (i : Feedback_data.item) = match !seen with Some l -> List.exists (Js.Str.equal i.id) l | None -> false in
  let unread () = List.length (List.filter (fun i -> not (is_seen i)) !items) in
  let mark_read () =
    if shown () && unread () > 0 then begin
      let fresh = List.filter (fun i -> not (is_seen i)) !items in
      List.iter (fun (i : Feedback_data.item) ->
          Option.iter (fun m -> El.set_class (v "fresh") true m) (Js.Tbl.find_opt shown_ids i.id)) fresh;
      let ids = List.map (fun (i : Feedback_data.item) -> i.id) fresh @ Option.value !seen ~default:[] in
      seen := Some (List.filteri (fun k _ -> k < seen_max) ids);
      Feedback_data.save_seen seen_key (Option.get !seen);
      unread_changed ()
    end in
  let add kind (i : Feedback_data.item) =
    if not (Js.Tbl.mem shown_ids i.id) then begin
      let m = Dom.el ~cls:("msg them " ^ kind) "div" in
      (* (the news: at their day, no time) *)
      let news = String.equal kind "news" in
      El.append_children m
        ([ Dom.el ~cls:"who" ~text:(v (if news then "News" else "TeXpresso")) "span"; El.txt i.text ]
         @ if news then [] else [ Dom.el ~cls:"meta" ~text:(time i.at) "span" ]);
      Js.Tbl.replace shown_ids i.id m;
      items := i :: !items;
      place m i.at
    end in
  let got kind = function
    | None -> ()
    | Some l ->
      List.iter (add kind) l;
      (* (the first visit: the news there are now are not new) *)
      if Option.is_none !seen && String.equal kind "news" then begin
        seen := Some (List.map (fun (i : Feedback_data.item) -> i.id) l);
        Feedback_data.save_seen seen_key (Option.get !seen)
      end;
      scroll ();
      unread_changed ();
      mark_read () in
  let wrote () = not (List.is_empty (Feedback_data.load_log log_key)) || Option.is_some !from.email || Option.is_some !from.name in
  let timer = Timer.create () in
  let rec check () =
    Fut.await (Feedback_data.get_news ~url:news) (fun n ->
        got "news" n;
        if wrote () then Fut.await (Feedback_data.get_replies ~url (browser_uid ())) (got "reply"));
    Timer.after timer ~ms:check_every check in
  check ();
  { unread; mark_read }
