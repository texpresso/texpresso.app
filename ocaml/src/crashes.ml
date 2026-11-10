(* Crash reports: the engine failing (a wasm trap, an exception of the
   worker), failing to load, and the uncaught errors of the app's own
   scripts, sent to the crash url (config.js; saved by cloudflare/crashes.js).
   TeX's errors are the document's, not crashes. A report has the error and
   its stack, the version of the app, the bundle, the engine's backend, the
   browser (user agent) and the id of this browser (as feedback), never the
   document.

   Throttled: a crash (same kind, message and first frame) is sent once a day
   from a browser, with how many times it happened since; at most per_page
   reports from a page. The server merges repeats too.

     let report = Crashes.setup ~url ~version ~bundle ~backend ~enabled
       bundle (), backend (), enabled () → the current values
     report kind message stack

   (A port of ui/crashes.js.) *)

let sent_key = "texpresso.crash.sent" (* signature → { at, repeats } *)
let sent_max = 100
let day = 24. *. 3600e3
let per_page = 5

let v = Jstr.v

(* The app's addresses out of the stacks: shorter, and the same on any host *)
let base = lazy (v (Js.url "./"))
let clean text =
  let s = Jv.to_jstr (Jv.call (Jv.of_jstr text) "replaceAll" [| Jv.of_jstr (Lazy.force base); Jv.of_string "" |]) in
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

let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])

let save log =
  (* (the latest sent_max: Object.entries, by at, latest first) *)
  let entries = Jv.call (Jv.get Jv.global "Object") "entries" [| log |] in
  let sorted = Jv.call entries "sort" [| Jv.callback ~arity:2 (fun a b ->
      Jv.of_float (Jv.to_float (Jv.get (Jv.Jarray.get b 1) "at") -. Jv.to_float (Jv.get (Jv.Jarray.get a 1) "at"))) |] in
  let kept = Jv.call sorted "slice" [| Jv.of_int 0; Jv.of_int sent_max |] in
  Dom.save sent_key (Jv.call (Jv.get Jv.global "Object") "fromEntries" [| kept |])

let setup ~url ~version ~bundle ~backend ~enabled =
  let sent = ref 0 in
  let report kind message stack =
    if enabled () then begin
      let message = Jstr.slice ~stop:1000 (clean message) in
      let message = if Jstr.is_empty message then v "unknown error" else message in
      let stack = clean stack in
      let sig_ = signature kind message stack in
      let log = Dom.load sent_key (Jv.obj [||]) in
      let last = Jv.get log (Jstr.to_string sig_) in
      let last = if Js.truthy last then Some last else None in
      let now = now () in
      if (match last with Some l -> now -. Jv.to_float (Jv.get l "at") < day | None -> false) || !sent >= per_page then begin
        Option.iter (fun l ->
            let r = Jv.get l "repeats" in
            Jv.set l "repeats" (Jv.of_float ((if Jv.is_none r then 0. else Jv.to_float r) +. 1.))) last;
        save log
      end else begin
        incr sent;
        Jv.set log (Jstr.to_string sig_) (Jv.obj [| "at", Jv.of_float now; "repeats", Jv.of_int 0 |]);
        save log;
        Brr.Console.warn [ Jstr.concat [ v "Crash report ("; v kind; v "): "; message ] ];
        let repeats = match last with
          | Some l -> let r = Jv.get l "repeats" in if Jv.is_none r then Jv.of_int 0 else r
          | None -> Jv.of_int 0 in
        let body = Jv.obj [|
            "kind", Jv.of_string kind; "message", Jv.of_jstr message; "stack", Jv.of_jstr stack; "repeats", repeats;
            "uid", Jv.of_jstr (Feedback.browser_uid ()); "version", Jv.of_string version;
            "bundle", Jv.of_jstr (bundle ()); "backend", backend ();
            "agent", Jv.get (Jv.get Jv.global "navigator") "userAgent" |] in
        let request = Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string url; Jv.obj [|
            "method", Jv.of_string "POST"; "headers", Jv.obj [| "Content-Type", Jv.of_string "application/json" |];
            "body", Jv.call Dom.json "stringify" [| body |]; "keepalive", Jv.true' |] |] in
        ignore (Jv.call request "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])
      end
    end in
  (* String(x ?? '') *)
  let text x = if Jv.is_none x then Jstr.empty else Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |]) in
  let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k in
  let starts_with_base s = Jv.typeof s = v "string" && Jstr.starts_with ~prefix:(Lazy.force base) (Jv.to_jstr s) in
  (* Uncaught errors of the page, from the app's scripts only (not those of
     extensions) (but the browser's notice of a ResizeObserver loop: not an
     error) *)
  let listen ev f = ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string ev; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]) in
  listen "error" (fun e ->
      let message = Jv.get e "message" in
      if not (Jv.typeof message = v "string" && Jstr.starts_with ~prefix:(v "ResizeObserver loop") (Jv.to_jstr message)) then begin
        let filename = Jv.get e "filename" in
        if starts_with_base filename then begin
          let error = Jv.get e "error" in
          let m = let x = opt error "message" in if Jv.is_none x then message else x in
          let s = let x = opt error "stack" in
            if Jv.is_none x then Jstr.concat [ text filename; v ":"; text (Jv.get e "lineno"); v ":"; text (Jv.get e "colno") ]
            else text x in
          report "page" (text m) s
        end
      end);
  listen "unhandledrejection" (fun e ->
      let reason = Jv.get e "reason" in
      let stack = let s = opt reason "stack" in if Jv.is_none s then Jstr.empty else text s in
      if Js.Str.index_of stack (Lazy.force base) 0 >= 0 then
        report "page" (let m = opt reason "message" in if Jv.is_none m then text reason else text m) stack);
  report

(* setupCrashes({ url, version, bundle, backend, enabled }) → { report } *)
let exports =
  Jv.obj [| "setupCrashes", Jv.callback ~arity:1 (fun o ->
      let f k () = Jv.apply (Jv.get o k) [||] in
      let report = setup ~url:(Jv.to_string (Jv.get o "url")) ~version:(Jv.to_string (Jv.call Jv.global "String" [| Jv.get o "version" |]))
          ~bundle:(fun () -> Jv.to_jstr (Jv.call Jv.global "String" [| f "bundle" () |])) ~backend:(f "backend")
          ~enabled:(fun () -> Js.truthy (f "enabled" ())) in
      let text x = if Jv.is_none x then Jstr.empty else Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |]) in
      Jv.obj [| "report", Jv.callback ~arity:3 (fun kind message stack ->
          report (Jv.to_string kind) (text message) (text stack); Jv.undefined) |]) |]
