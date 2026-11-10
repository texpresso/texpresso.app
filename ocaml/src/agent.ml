(* The loop of AI assistance: the conversation with a model, which answers
   or calls tools (assist_tools.ml), their results sent back until it
   answers. Streams from the endpoint of the user's choice (ai.ml), in its
   format: Anthropic Messages or OpenAI chat completions.

     let agent = Agent.create ~system ~tools
     send agent content ~config ~key ~model ?signal on
       content: [{ type: 'text', text }] (Jv); config: Ai.config
       on.text delta           the answer, as it comes
       on.tool name input      a tool called → done result error, once run
       on.usage { input; output; cached }  the tokens of a request
     → when the model answered; fails on errors (Error.message says), or
       with an AbortError when signal aborted: the conversation stays valid
     agent.history             the conversation, in the Anthropic format (Jv:
                               JSON, sent and stored as it is)

   No tool is called beyond max_steps rounds in a turn; the images of the
   tools are sent again with the requests after, the last max_images only.
   A model that takes no images (the endpoint refuses them): the request
   again without, and agent.no_images from then on (reset it for another
   model).

   Malformed answers of an endpoint are read as the JavaScript did, but for
   a few: a block index that is not an integer, a delta of a block not
   started (a TypeError then, its message the browser's), and token counts
   that are not numbers. A tool of JavaScript answering other than a string
   or { text, images } has its text taken as String(text).

   (A port of ui/agent.js.) *)

let max_steps = 30
let max_tokens = 8192
let max_images = 3

let v = Jstr.v
let ( let* ) = Sync.( let* )
let guard = Sync.guard
let ok = Sync.ok
let await_js = Sync.await_js

type usage = { input : float; output : float; cached : float }

type on = {
  text : Jstr.t -> unit;
  tool : name:Jstr.t -> input:Jv.t -> (Jstr.t -> bool -> unit);
  usage : usage -> unit;
}

type t = {
  mutable system : Jstr.t;
  tools : Assist_tools.tool list;
  mutable history : Jv.t; (* an array *)
  mutable no_images : bool;
}

let create ~system ~tools = { system; tools; history = Jv.Jarray.create 0; no_images = false }

let reset t = t.history <- Jv.Jarray.create 0

let json = lazy (Jv.get Jv.global "JSON")
let stringify x = Jv.to_jstr (Jv.call (Lazy.force json) "stringify" [| x |])
let parse s = Jv.call (Lazy.force json) "parse" [| Jv.of_jstr s |]
let str_is x = Jv.typeof x = v "string"
let field o k = if Jv.is_none o then Jv.undefined else Jv.get o k (* o?.k *)
let ( |? ) x d = if Jv.is_none x then d else x
let push a x = ignore (Jv.call a "push" [| x |])
let list a = Jv.to_list Fun.id a
let assign l = Jv.call (Jv.get Jv.global "Object") "assign" (Array.of_list (Jv.obj [||] :: l))
let type_is b ty = Jv.strict_equal (Jv.get b "type") (Jv.of_string ty)
let error msg = Jv.Error.v msg

(* A message of the user: after another one (a turn stopped), in it *)
let add_user t content =
  let n = Jv.Jarray.length t.history in
  let last = if n > 0 then Jv.Jarray.get t.history (n - 1) else Jv.undefined in
  if Jv.strict_equal (field last "role") (Jv.of_string "user") then
    ignore (Jv.call (Jv.get last "content") "push" (Array.of_list (list content)))
  else push t.history (Jv.obj [| "role", Jv.of_string "user"; "content", Jv.of_list Fun.id (list content) |])

(* The conversation with the images of the tools but the last [max]
   replaced by a word *)
let recent_images history max =
  let kept = ref 0 in
  let replace c =
    if not (type_is c "image") || (incr kept; !kept <= max) then c
    else Jv.obj [| "type", Jv.of_string "text";
                   "text", Jv.of_string (if max > 0 then "[an image, no longer sent]"
                                         else "[an image, which this model cannot see: use source_at, place_of and \
                                               read_file instead]") |] in
  let block b =
    let content = Jv.get b "content" in
    if not (type_is b "tool_result") || not (Jv.is_array content) then b
    else assign [ b; Jv.obj [| "content", Jv.of_list Fun.id (List.rev (List.map replace (List.rev (list content)))) |] ] in
  let message m =
    if not (Jv.strict_equal (Jv.get m "role") (Jv.of_string "user")) then m
    else assign [ m; Jv.obj [| "content", Jv.of_list block (list (Jv.get m "content")) |] ] in
  Jv.of_list Fun.id (List.rev (List.map message (List.rev (list history))))

let texts blocks = List.filter_map (fun b -> if type_is b "text" then Some (Jv.to_jstr (Jv.get b "text")) else None)
    (list blocks)
let text_of content = if str_is content then Jv.to_jstr content else Jstr.concat ~sep:(v "\n") (texts content)

(* The conversation in the OpenAI format: tool calls in the assistant's
   message, their results each a message of role tool (text only: their
   images follow, in a message of the user) *)
let to_openai history =
  let messages = ref [] in
  let add m = messages := m :: !messages in
  let text blocks = Jstr.concat ~sep:(v "\n\n") (texts blocks) in
  List.iter (fun m ->
      let content = Jv.get m "content" in
      if Jv.strict_equal (Jv.get m "role") (Jv.of_string "assistant") then begin
        let calls = List.filter (fun b -> type_is b "tool_use") (list content) in
        let said = text content in
        let o = Jv.obj [| "role", Jv.of_string "assistant";
                          "content", if Jstr.is_empty said then Jv.null else Jv.of_jstr said |] in
        if calls <> [] then
          Jv.set o "tool_calls" (Jv.of_list (fun c ->
              Jv.obj [| "id", Jv.get c "id"; "type", Jv.of_string "function";
                        "function", Jv.obj [| "name", Jv.get c "name";
                                              "arguments", Jv.of_jstr (stringify (Jv.get c "input" |? Jv.obj [||])) |] |])
              calls);
        add o
      end else begin
        let images = ref [] in
        List.iter (fun b ->
            let c = Jv.get b "content" in
            add (Jv.obj [| "role", Jv.of_string "tool"; "tool_call_id", Jv.get b "tool_use_id";
                           "content", Jv.of_jstr (text_of c) |]);
            if Jv.is_array c then
              List.iter (fun c ->
                  if type_is c "image" then begin
                    let s = Jv.get c "source" in
                    let url = Jstr.concat [ v "data:"; Jv.to_jstr (Jv.get s "media_type"); v ";base64,";
                                            Jv.to_jstr (Jv.get s "data") ] in
                    images := Jv.obj [| "type", Jv.of_string "image_url";
                                        "image_url", Jv.obj [| "url", Jv.of_jstr url |] |] :: !images
                  end) (list c))
          (List.filter (fun b -> type_is b "tool_result") (list content));
        if !images <> [] then
          add (Jv.obj [| "role", Jv.of_string "user";
                         "content", Jv.of_list Fun.id
                           (Jv.obj [| "type", Jv.of_string "text";
                                      "text", Jv.of_string "The images of the tool results above:" |]
                            :: List.rev !images) |]);
        let said = text content in
        if not (Jstr.is_empty said) then add (Jv.obj [| "role", Jv.of_string "user"; "content", Jv.of_jstr said |])
      end) (list history);
  List.rev !messages

(* The body of a request; no_tools: the last round, an answer is due *)
let request t (config : Ai.config) model no_tools =
  let history = recent_images t.history (if t.no_images then 0 else max_images) in
  let tools = t.tools in
  if config.format = "anthropic" then begin
    (* (cached: the system prompt and the tools, and the conversation up to
       its last message) *)
    let ephemeral () = Jv.obj [| "type", Jv.of_string "ephemeral" |] in
    let n = Jv.Jarray.length history in
    let messages = Jv.of_list Fun.id (List.mapi (fun i m ->
        if i < n - 1 then m
        else
          let content = list (Jv.get m "content") in
          let k = List.length content in
          assign [ m; Jv.obj [| "content", Jv.of_list Fun.id (List.mapi (fun j b ->
              if j < k - 1 then b else assign [ b; Jv.obj [| "cache_control", ephemeral () |] ]) content) |] ])
        (list history)) in
    let o = Jv.obj [|
        "model", model; "max_tokens", Jv.of_int max_tokens; "stream", Jv.true'; "messages", messages;
        "system", Jv.of_list Fun.id [ Jv.obj [| "type", Jv.of_string "text"; "text", Jv.of_jstr t.system;
                                                 "cache_control", ephemeral () |] ] |] in
    if tools <> [] then begin
      Jv.set o "tools" (Jv.of_list (fun (tool : Assist_tools.tool) ->
          Jv.obj [| "name", Jv.of_string tool.name; "description", Jv.of_string tool.description;
                    "input_schema", parse (v tool.input_schema) |]) tools);
      if no_tools then Jv.set o "tool_choice" (Jv.obj [| "type", Jv.of_string "none" |])
    end;
    o
  end else begin
    let o = Jv.obj [|
        "model", model; "stream", Jv.true';
        "messages", Jv.of_list Fun.id
          (Jv.obj [| "role", Jv.of_string "system"; "content", Jv.of_jstr t.system |] :: to_openai history) |] in
    if tools <> [] then begin
      Jv.set o "tools" (Jv.of_list (fun (tool : Assist_tools.tool) ->
          Jv.obj [| "type", Jv.of_string "function";
                    "function", Jv.obj [| "name", Jv.of_string tool.name; "description", Jv.of_string tool.description;
                                          "parameters", parse (v tool.input_schema) |] |]) tools);
      if no_tools then Jv.set o "tool_choice" (Jv.of_string "none")
    end;
    o
  end

(* The answer, streamed into blocks: by index (Anthropic), or in order *)
type call = { id : Jv.t; mutable name : Jstr.t; mutable input : Jv.t; mutable json : Jstr.t; mutable done_ : bool }
type block = Text of { mutable text : Jstr.t } | Tool_use of call

type blocks = { table : (int, block) Hashtbl.t; mutable length : int }

let set blocks i b = Hashtbl.replace blocks.table i b; blocks.length <- max blocks.length (i + 1)
let add blocks b = set blocks blocks.length b
let all blocks = List.filter_map (Hashtbl.find_opt blocks.table) (List.init blocks.length Fun.id)
let calls blocks = List.filter_map (function Tool_use c -> Some c | Text _ -> None) (all blocks)

let finish_call c =
  c.input <- (try if Jstr.is_empty c.json then Jv.obj [||] else parse c.json with Jv.Error _ -> Jv.obj [||]);
  c.done_ <- true

let host_of url = try Jv.to_string (Jv.get (Jv.new' (Jv.get Jv.global "URL") [| Jv.of_string url |]) "host")
  with Jv.Error _ -> url

let aborted = function Some s -> Js.truthy (Jv.get s "aborted") | None -> false
let throw_if_aborted = function Some s -> ignore (Jv.call s "throwIfAborted" [||]) | None -> ()

let num x d = if Jv.is_none x then d else Jv.to_float x

let anthropic_events blocks on =
  let usage = ref { input = 0.; output = 0.; cached = 0. } in
  fun data ->
    match Jv.to_option Jv.to_string (Jv.get data "type") with
    | Some "message_start" ->
      let u = field (Jv.get data "message") "usage" |? Jv.obj [||] in
      let read = num (Jv.get u "cache_read_input_tokens") 0. in
      usage := { !usage with input = num (Jv.get u "input_tokens") 0. +. read
                                     +. num (Jv.get u "cache_creation_input_tokens") 0.; cached = read }
    | Some "content_block_start" ->
      (* (thinking and other blocks are left out: an empty text) *)
      let b = Jv.get data "content_block" in
      set blocks (Jv.to_int (Jv.get data "index"))
        (if type_is b "tool_use" then
           Tool_use { id = Jv.get b "id"; name = Jv.to_jstr (Jv.get b "name"); input = Jv.obj [||]; json = Jstr.empty;
                      done_ = false }
         else Text { text = Jstr.empty })
    | Some "content_block_delta" ->
      let d = Jv.get data "delta" in
      (match Hashtbl.find_opt blocks.table (Jv.to_int (Jv.get data "index")) with
       | None -> (Jv.throw ~name:(v "TypeError") (v "Cannot read properties of undefined (reading 'type')") : unit)
       | Some b ->
         if type_is d "text_delta" then
           (match b with
            | Text t -> let s = Jv.to_jstr (Jv.get d "text") in t.text <- Jstr.append t.text s; on.text s
            | Tool_use _ -> ())
         else if type_is d "input_json_delta" then
           (match b with
            | Tool_use c -> c.json <- Jstr.append c.json (Jv.to_jstr (Jv.get d "partial_json"))
            | Text _ -> ()))
    | Some "content_block_stop" ->
      (match Hashtbl.find_opt blocks.table (Jv.to_int (Jv.get data "index")) with
       | Some (Tool_use c) -> finish_call c
       | _ -> ())
    | Some "message_delta" ->
      usage := { !usage with output = num (field (Jv.get data "usage") "output_tokens") !usage.output };
      on.usage !usage;
      if Jv.strict_equal (field (Jv.get data "delta") "stop_reason") (Jv.of_string "max_tokens") then
        on.text (v "\n\n[The answer reached the length limit.]")
    | Some "error" ->
      Jv.throw (Jv.to_jstr (field (Jv.get data "error") "message" |? Jv.of_string "The endpoint failed."))
    | _ -> ()

let openai_events blocks on =
  let text = ref None in
  let calls = ref [] in (* index → call, as a Map *)
  fun data ->
    let err = Jv.get data "error" in
    if Js.truthy err then
      Jv.throw (match Jv.get err "message" with m when Jv.is_none m -> stringify err | m -> Jv.to_jstr m);
    let u = Jv.get data "usage" in
    if Js.truthy u then
      on.usage { input = num (Jv.get u "prompt_tokens") 0.; output = num (Jv.get u "completion_tokens") 0.;
                 cached = num (field (Jv.get u "prompt_tokens_details") "cached_tokens") 0. };
    let delta = field (field (Jv.get data "choices") "0") "delta" in
    if not (Jv.is_none delta) then begin
      let content = Jv.get delta "content" in
      if Js.truthy content then begin
        let t = match !text with
          | Some t -> t
          | None -> let t = Text { text = Jstr.empty } in add blocks t; text := Some t; t in
        (match t with Text t -> t.text <- Jstr.append t.text (Jv.to_jstr content) | Tool_use _ -> ());
        on.text (Jv.to_jstr content)
      end;
      List.iter (fun c ->
          let index = Jv.get c "index" |? Jv.of_int 0 in
          let b = match List.find_opt (fun (i, _) -> Jv.strict_equal i index) !calls with
            | Some (_, b) -> b
            | None ->
              let id = Jv.get c "id" |? Jv.of_string (Printf.sprintf "call_%d" (List.length !calls)) in
              let b = { id; name = Jstr.empty; input = Jv.obj [||]; json = Jstr.empty; done_ = false } in
              calls := !calls @ [ index, b ];
              add blocks (Tool_use b);
              b in
          let f = Jv.get c "function" in
          let name = field f "name" and args = field f "arguments" in
          if Js.truthy name then b.name <- Jstr.append b.name (Jv.to_jstr name);
          if Js.truthy args then b.json <- Jstr.append b.json (Jv.to_jstr args))
        (list (Jv.get delta "tool_calls" |? Jv.Jarray.create 0))
    end

let re s = Jv.new' (Jv.get Jv.global "RegExp") [| Jv.of_string s |]
let blank_line = lazy (re {|\r?\n\r?\n|})
let leading_blank_line = lazy (re {|^\r?\n\r?\n|})
let newline = lazy (re {|\r?\n|})
let scall s m args = Jv.call (Jv.of_jstr s) m args

(* The data of server-sent events, parsed, each given to handle *)
let events body signal handle : unit Fut.or_error =
  let stream = Jv.call body "pipeThrough" [| Jv.new' (Jv.get Jv.global "TextDecoderStream") [||] |] in
  let reader = Jv.call stream "getReader" [||] in
  let buffer = ref Jstr.empty in
  let rec drain () =
    let end_ = Jv.to_int (scall !buffer "search" [| Lazy.force blank_line |]) in
    if end_ >= 0 then begin
      let event = Jstr.slice ~stop:end_ !buffer in
      buffer := Jv.to_jstr (scall (Jstr.slice ~start:end_ !buffer) "replace"
                              [| Lazy.force leading_blank_line; Jv.of_string "" |]);
      let lines = list (scall event "split" [| Lazy.force newline |]) in
      let data = Jstr.concat ~sep:(v "\n") (List.filter_map (fun l ->
          let l = Jv.to_jstr l in
          if Jstr.starts_with ~prefix:(v "data:") l then
            Some (Jv.to_jstr (scall (Jstr.slice ~start:5 l) "trimStart" [||]))
          else None) lines) in
      (if not (Jstr.is_empty data || Jstr.equal data (v "[DONE]")) then
         match parse data with
         | parsed -> handle parsed
         | exception Jv.Error _ -> ());
      drain ()
    end in
  let rec loop () =
    let* r = await_js (Jv.call reader "read" [||]) in
    if Js.truthy (Jv.get r "done") then ok ()
    else begin
      buffer := Jstr.append !buffer (Jv.to_jstr (Jv.get r "value"));
      drain ();
      loop ()
    end in
  Fut.bind (guard loop) (fun r ->
      guard (fun () ->
          if aborted signal then
            ignore (Jv.call (Jv.call reader "cancel" [||]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |]);
          ignore (Jv.call reader "releaseLock" [||]);
          match r with
          | Error e -> Fut.return (Error e)
          | Ok () -> throw_if_aborted signal; ok ()))

(* A request, its answer streamed into blocks *)
let stream (config : Ai.config) key body signal blocks on : unit Fut.or_error =
  let path = if config.format = "anthropic" then "/messages" else "/chat/completions" in
  let headers = Jv.obj (Array.of_list (("Content-Type", Jv.of_string "application/json")
                                       :: List.map (fun (k, x) -> k, Jv.of_string x) (Ai.auth_headers config key))) in
  let init = Jv.obj [| "method", Jv.of_string "POST"; "signal", (match signal with Some s -> s | None -> Jv.undefined);
                       "body", Jv.of_jstr (stringify body); "headers", headers |] in
  let fetched =
    try await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (config.url ^ path); init |])
    with Jv.Error e -> Fut.return (Error e) in
  let* response = Fut.map (function
      | Ok r -> Ok r
      | Error e -> if aborted signal then Error e else Error (error (v (Ai.no_answer config.url)))) fetched in
  let* () =
    if Js.truthy (Jv.get response "ok") then ok ()
    else
      let* text = Fut.map (function Ok t -> Ok t | Error _ -> Ok (Jv.of_string ""))
          (await_js (Jv.call response "text" [||])) in
      let message =
        try
          let j = parse (Jv.to_jstr text) in
          let e = Jv.get j "error" in
          field e "message" |? Jv.get j "message" |? e
        with Jv.Error _ -> Jv.null in
      let status = Js.num_str (Jv.to_float (Jv.get response "status")) in
      Fut.return (Error (error (Jstr.concat [
          v (host_of config.url); v " answered HTTP "; v status;
          (if Js.truthy message then
             Jstr.append (v ": ") (if str_is message then Jv.to_jstr message else stringify message)
           else v ".") ]))) in
  let handle = if config.format = "anthropic" then anthropic_events blocks on else openai_events blocks on in
  let* () = events (Jv.get response "body") signal handle in
  (* (OpenAI: the arguments of the calls are whole at the end) *)
  List.iter (fun c -> if not c.done_ then finish_call c) (calls blocks);
  ok ()

let image_re = lazy (Js.re ~flags:"i" "image|vision|multimodal|mmproj")

(* The message of a thrown value: e.message || String(e) *)
let message_of e =
  let m = if Jv.is_none e then Jv.undefined else Jv.get e "message" in
  if Js.truthy m then Jv.to_jstr m else Jv.to_jstr (Jv.call Jv.global "String" [| e |])

let run_tool t (c : call) : (Jstr.t * Assist_tools.image list, Jstr.t) result Fut.t =
  let run = guard (fun () ->
      match List.find_opt (fun (tool : Assist_tools.tool) -> Jstr.equal (v tool.name) c.name) t.tools with
      | None -> Fut.return (Error (error (Jstr.concat [ v "No tool "; c.name; v "." ])))
      | Some tool -> tool.run (c.input |? Jv.obj [||])) in
  Fut.map (function
      | Ok (Assist_tools.Text text) -> Ok (text, [])
      | Ok (Text_images (text, images)) -> Ok (text, images)
      | Error e -> Error (message_of (Jv.repr e))) run

let send t content ~(config : Ai.config) ~key ~model ?signal on : unit Fut.or_error =
  add_user t content;
  let rec step n =
    let blocks = { table = Hashtbl.create 4; length = 0 } in
    let attempt () = guard (fun () -> stream config key (request t config model (n >= max_steps)) signal blocks on) in
    let answered = Fut.bind (attempt ()) (function
        | Ok () -> ok ()
        | Error e ->
          let images () = Js.index_of (stringify t.history) (v {|"type":"image"|}) >= 0 in
          if t.no_images || aborted signal || blocks.length > 0
             || not (Js.test (Lazy.force image_re) (Jv.to_jstr (Jv.get (Jv.repr e) "message")))
             || not (images ()) then Fut.return (Error e)
          else begin t.no_images <- true; attempt () end) in
    Fut.bind answered (fun r ->
        guard (fun () ->
            (* What came, even stopped: the text (the calls of an answer cut
               short are left out, they have no results) *)
            let whole = Result.is_ok r in
            let kept = List.filter_map (function
                | Text { text } when not (Jstr.is_empty text) ->
                  (* (a stopped answer may end with a space, which the
                     Messages API refuses) *)
                  Some (Jv.obj [| "type", Jv.of_string "text";
                                  "text", Jv.call (Jv.of_jstr text) "trimEnd" [||] |])
                | Tool_use c when whole && c.done_ ->
                  Some (Jv.obj [| "type", Jv.of_string "tool_use"; "id", c.id; "name", Jv.of_jstr c.name;
                                  "input", c.input |])
                | _ -> None) (all blocks) in
            if kept <> [] then
              push t.history (Jv.obj [| "role", Jv.of_string "assistant"; "content", Jv.of_list Fun.id kept |]);
            let* () = Fut.return r in
            let calls = List.filter (fun c -> c.done_) (calls blocks) in
            if calls = [] then ok ()
            else begin
              let rec results acc = function
                | [] -> ok (List.rev acc)
                | c :: rest ->
                  let shown = on.tool ~name:c.name ~input:c.input in
                  let* out =
                    if aborted signal then Fut.return (Ok (Error (v "Stopped by the user.")))
                    else Fut.map (fun r -> Ok r) (run_tool t c) in
                  let result, error, images = match out with
                    | Ok (text, images) -> text, false, images
                    | Error m -> m, true, [] in
                  shown result error;
                  let content =
                    if images = [] then Jv.of_jstr result
                    else Jv.of_list Fun.id (Jv.obj [| "type", Jv.of_string "text"; "text", Jv.of_jstr result |]
                                            :: List.map (fun (i : Assist_tools.image) ->
                                                Jv.obj [| "type", Jv.of_string "image";
                                                          "source", Jv.obj [| "type", Jv.of_string "base64";
                                                                              "media_type", Jv.of_jstr i.media_type;
                                                                              "data", Jv.of_jstr i.data |] |])
                                              images) in
                  let o = Jv.obj [| "type", Jv.of_string "tool_result"; "tool_use_id", c.id; "content", content |] in
                  if error then Jv.set o "is_error" Jv.true';
                  results (o :: acc) rest in
              let* results = results [] calls in
              push t.history (Jv.obj [| "role", Jv.of_string "user"; "content", Jv.of_list Fun.id results |]);
              throw_if_aborted signal;
              step (n + 1)
            end)) in
  step 0

(* A tool of JavaScript: { name, description, input_schema, run(input) →
   text or { text, images } }, or one of assist_tools.ml *)
let tool_of_js tool : Assist_tools.tool =
  let ml = Jv.get tool "_ml" in
  if not (Jv.is_undefined ml) then Obj.magic ml
  else
    { name = Jv.to_string (Jv.get tool "name"); description = Jv.to_string (Jv.get tool "description");
      input_schema = Jstr.to_string (stringify (Jv.get tool "input_schema"));
      run = (fun input ->
          let* out = await_js (Jv.call tool "run" [| input |]) in
          if Jv.typeof out = v "object" then
            let text = Jv.get out "text" in
            let text = if str_is text then Jv.to_jstr text else Jv.to_jstr (Jv.call Jv.global "String" [| text |]) in
            let images = Jv.get out "images" |? Jv.Jarray.create 0 in
            ok (if Jv.Jarray.length images = 0 then Assist_tools.Text text
                else Text_images (text, List.map (fun i ->
                    { Assist_tools.media_type = Jv.to_jstr (Jv.get i "media_type"); data = Jv.to_jstr (Jv.get i "data") })
                    (list images)))
          else ok (Assist_tools.Text (Jv.to_jstr (Jv.call Jv.global "String" [| out |])))) }

let exports =
  Jv.obj [|
    "Agent", Jv.callback ~arity:1 (fun o ->
        let t = create ~system:(Jv.to_jstr (Jv.get o "system")) ~tools:(List.map tool_of_js (list (Jv.get o "tools"))) in
        let o = Jv.obj [|
            "_ml", Jv.repr t;
            "reset", Jv.callback ~arity:1 (fun _ -> reset t; Jv.undefined);
            "addUser", Jv.callback ~arity:1 (fun content -> add_user t content; Jv.undefined);
            "send", Jv.callback ~arity:2 (fun content o ->
                Fut.to_promise ~ok:(fun () -> Jv.undefined) (guard (fun () ->
                    let on = Jv.get o "on" |? Jv.obj [||] in
                    let call k args = let f = Jv.get on k in if Jv.is_none f then Jv.undefined else Jv.call on k args in
                    let signal = Jv.get o "signal" in
                    send t content ~config:(Ai.config_of_js (Jv.get o "config")) ~key:(Ai.key_of (Jv.get o "key"))
                      ~model:(Jv.get o "model") ?signal:(if Jv.is_none signal then None else Some signal)
                      { text = (fun s -> ignore (call "text" [| Jv.of_jstr s |]));
                        tool = (fun ~name ~input ->
                            let shown = call "tool" [| Jv.obj [| "name", Jv.of_jstr name; "input", input |] |] in
                            fun result error ->
                              if not (Jv.is_none shown) && not (Jv.is_none (Jv.get shown "done")) then
                                ignore (Jv.call shown "done" [| Jv.of_jstr result; Jv.of_bool error |]));
                        usage = (fun u -> ignore (call "usage" [| Jv.obj [| "input", Jv.of_float u.input;
                                                                            "output", Jv.of_float u.output;
                                                                            "cached", Jv.of_float u.cached |] |])) })));
            "request", Jv.callback ~arity:3 (fun config model no_tools ->
                request t (Ai.config_of_js config) model (Js.truthy no_tools));
          |] in
        Js.property o "system" ~get:(fun () -> Jv.of_jstr t.system) ~set:(fun s -> t.system <- Jv.to_jstr s; Jv.undefined);
        Js.property o "history" ~get:(fun () -> t.history) ~set:(fun h -> t.history <- h; Jv.undefined);
        Js.property o "noImages" ~get:(fun () -> Jv.of_bool t.no_images)
          ~set:(fun b -> t.no_images <- Js.truthy b; Jv.undefined);
        o);
  |]
