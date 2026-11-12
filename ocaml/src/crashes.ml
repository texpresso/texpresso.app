(* (A port of ui/crashes.js.) *)

let sent_key = "texpresso.crash.sent" (* signature → { at, repeats } *)
let sent_max = 100
let day = 24. *. 3600e3
let per_page = 5

let v = Jstr.v

(* The app's addresses out of the stacks: shorter, and the same on any host *)
let base = lazy (v (Js.url "./"))
let clean text =
  (* (text.replaceAll(base, '')) *)
  let s = Jstr.concat (Jstr.cuts ~sep:(Lazy.force base) text) in
  Jstr.slice ~stop:4000 s

let frame_re = Js.re "^at |@"
let position_re = Js.re {|:\d+(:\d+)?\)?$|}
let digits_re = Js.re ~flags:"g" {|\d{3,}|}

let signature kind message stack =
  (* A frame: "at f (url:1:2)" (Chrome) or "f@url:1:2" (Firefox, Safari) *)
  let frame = Option.value ~default:Jstr.empty
      (List.find_opt (Js.test frame_re) (List.map Jstr.trim (Jstr.cuts ~sep:(v "\n") stack))) in
  Js.replace digits_re ~by:"#"
    (Jstr.concat ~sep:(v "|") [ v kind; Jstr.slice ~stop:200 message; Js.replace position_re ~by:"" frame ])

let now = Js_date.now

let save log =
  (* (the latest sent_max, by at, latest first) *)
  let sorted = List.stable_sort (fun (_, (a : Crash_report.sent)) (_, (b : Crash_report.sent)) -> Float.compare b.at a.at) log in
  Crash_report.save_sent sent_key (List.filteri (fun i _ -> i < sent_max) sorted)

let setup ~url ~version ~bundle ~enabled =
  let sent = ref 0 in
  let report kind message stack =
    if enabled () then begin
      let message = Jstr.slice ~stop:1000 (clean message) in
      let message = if Jstr.is_empty message then v "unknown error" else message in
      let stack = clean stack in
      let sig_ = signature kind message stack in
      let log = Crash_report.load_sent sent_key in
      let last = List.find_map (fun (k, s) -> if Js.Str.equal k sig_ then Some s else None) log in
      let now = now () in
      if (match last with Some l -> now -. l.Crash_report.at < day | None -> false) || !sent >= per_page then begin
        let log = List.map (fun (k, (s : Crash_report.sent)) ->
            k, if Js.Str.equal k sig_ then { s with repeats = s.repeats +. 1. } else s) log in
        save log
      end else begin
        incr sent;
        let entry = { Crash_report.at = now; repeats = 0. } in
        let log = if Option.is_some last then List.map (fun (k, s) -> k, if Js.Str.equal k sig_ then entry else s) log
          else log @ [ sig_, entry ] in
        save log;
        Brr.Console.warn [ Jstr.concat [ v "Crash report ("; v kind; v "): "; message ] ];
        let repeats = match last with Some l -> l.repeats | None -> 0. in
        Crash_report.send ~url { kind; message; stack; repeats; uid = Feedback.browser_uid (); version; bundle = bundle () }
      end
    end in
  let starts_with_base s = Jstr.starts_with ~prefix:(Lazy.force base) s in
  (* Uncaught errors of the page, from the app's scripts only (not those of
     extensions) (but the browser's notice of a ResizeObserver loop: not an
     error) *)
  Page_errors.on_error (fun e ->
      if not (Jstr.starts_with ~prefix:(v "ResizeObserver loop") e.message) then
        match e.filename with
        | Some filename when starts_with_base filename ->
          let m = Option.value e.error_message ~default:e.message in
          let s = Option.value e.error_stack ~default:e.place in
          report "page" m s
        | _ -> ());
  Page_errors.on_rejection (fun r ->
      if Js.Str.index_of r.stack (Lazy.force base) 0 >= 0 then report "page" r.reason r.stack);
  report
