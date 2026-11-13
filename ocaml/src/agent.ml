(* Malformed answers of an endpoint are read as the JavaScript did, but for
   a few: a block index that is not an integer, a delta of a block not
   started (a TypeError then, its message the browser's), and token counts
   that are not numbers.

   (A port of ui/agent.js.) *)

let max_steps = 30
let max_tokens = 8192
let max_images = 3

type usage = { input : float; output : float; cached : float }

module J = Json_value

type role = User | Assistant

type block =
  | Text of Jstr.t
  | Image of { media_type : Jstr.t; data : Jstr.t }
  | Tool_use of { id : J.t; name : Jstr.t; input : J.t }
  | Tool_result of { tool_use_id : J.t; content : result_content; is_error : bool }
  | Other of J.t
and result_content = Result_text of Jstr.t | Result_blocks of block list

type message = { role : role; mutable content : block list }

type on = {
  text : Jstr.t -> unit;
  tool : name:Jstr.t -> input:J.t -> (Jstr.t -> bool -> unit);
  usage : usage -> unit;
}

type t = {
  mutable system : Jstr.t;
  tools : Assist_tools.tool list;
  mutable history : message list;
  mutable no_images : bool;
}

let create ~system ~tools = { system; tools; history = []; no_images = false }

let reset t = t.history <- []

(* The conversation as JSON (the format of Anthropic), and back: a block
   with other properties than those written here stays as it is (Other); a
   message that is not one is left out *)
let str s = J.of_jstr s
let ostr s = J.of_string s

let rec encode_block = function
  | Text text -> J.obj [ "type", ostr "text"; "text", str text ]
  | Image { media_type; data } ->
    J.obj [ "type", ostr "image";
            "source", J.obj [ "type", ostr "base64"; "media_type", str media_type; "data", str data ] ]
  | Tool_use { id; name; input } -> J.obj [ "type", ostr "tool_use"; "id", id; "name", str name; "input", input ]
  | Tool_result { tool_use_id; content; is_error } ->
    J.obj ([ "type", ostr "tool_result"; "tool_use_id", tool_use_id;
             "content", (match content with
                 | Result_text text -> str text
                 | Result_blocks blocks -> J.array (List.map encode_block blocks)) ]
           @ if is_error then [ "is_error", J.of_bool true ] else [])
  | Other j -> j

let encode_message m =
  J.obj [ "role", ostr (match m.role with User -> "user" | Assistant -> "assistant");
          "content", J.array (List.map encode_block m.content) ]

let encode_history history = J.array (List.map encode_message history)

let keys_are j l =
  let keys = J.keys j in
  List.length keys = List.length l && List.for_all2 (fun k s -> Js.Str.equal k (Jstr.v s)) keys l

let rec decode_block b =
  let ty = J.field b "type" in
  let is s = J.equal_jstr ty (Jstr.v s) in
  let string k = J.string (J.get b k) in
  let decoded =
    if J.is_none b || J.is_array b || not (J.is_string ty) then None
    else if is "text" && keys_are b [ "type"; "text" ] then Option.map (fun t -> Text t) (string "text")
    else if is "image" && keys_are b [ "type"; "source" ] then begin
      let s = J.get b "source" in
      if J.is_none s || not (keys_are s [ "type"; "media_type"; "data" ]) || not (J.equal_jstr (J.get s "type") (Jstr.v "base64"))
      then None
      else match J.string (J.get s "media_type"), J.string (J.get s "data") with
        | Some media_type, Some data -> Some (Image { media_type; data })
        | _ -> None
    end
    else if is "tool_use" && keys_are b [ "type"; "id"; "name"; "input" ] then
      Option.map (fun name -> Tool_use { id = J.get b "id"; name; input = J.get b "input" }) (string "name")
    else if is "tool_result" && (keys_are b [ "type"; "tool_use_id"; "content" ]
                                 || (keys_are b [ "type"; "tool_use_id"; "content"; "is_error" ]
                                     && J.equal (J.get b "is_error") (J.of_bool true))) then begin
      let c = J.get b "content" in
      let content =
        match J.string c with
        | Some text -> Some (Result_text text)
        | None -> if J.is_array c then Some (Result_blocks (List.map decode_block (J.to_list c))) else None in
      Option.map (fun content ->
          Tool_result { tool_use_id = J.get b "tool_use_id"; content; is_error = J.truthy (J.field b "is_error") })
        content
    end
    else None in
  match decoded with Some b -> b | None -> Other b

let decode_history j =
  if not (J.is_array j) then []
  else List.filter_map (fun m ->
      let role = J.field m "role" and content = J.field m "content" in
      let role = if J.equal_jstr role (Jstr.v "user") then Some User
        else if J.equal_jstr role (Jstr.v "assistant") then Some Assistant else None in
      match role with
      | Some role when J.is_array content && keys_are m [ "role"; "content" ] ->
        Some { role; content = List.map decode_block (J.to_list content) }
      | _ -> None)
      (J.to_list j)

(* The type of a block, as its JSON says *)
let type_is b ty = match b with
  | Text _ -> String.equal ty "text"
  | Image _ -> String.equal ty "image"
  | Tool_use _ -> String.equal ty "tool_use"
  | Tool_result _ -> String.equal ty "tool_result"
  | Other j -> J.equal_jstr (J.get j "type") (Jstr.v ty)

let v = Jstr.v
let ( let* ) = Fut_result.( let* )
let guard = Fut_result.guard
let ok = Fut_result.ok
let error msg = Js_error.v msg

(* A message of the user: after another one (a turn stopped), in it *)
let add_user t content =
  match List.rev t.history with
  | ({ role = User; _ } as last) :: _ -> last.content <- last.content @ content
  | _ -> t.history <- t.history @ [ { role = User; content } ]

(* The conversation with the images of the tools but the last [max]
   replaced by a word *)
let recent_images history max =
  let kept = ref 0 in
  let replace c =
    if not (type_is c "image") || (incr kept; !kept <= max) then c
    else Text (v (if max > 0 then "[an image, no longer sent]"
                  else "[an image, which this model cannot see: use source_at, place_of and \
                        read_file instead]")) in
  let block = function
    | Tool_result r -> (match r.content with
        | Result_blocks content -> Tool_result { r with content = Result_blocks (List.rev (List.map replace (List.rev content))) }
        | Result_text _ -> Tool_result r)
    | b -> b in
  let message m = match m.role with
    | Assistant -> m
    | User -> { m with content = List.map block m.content } in
  List.rev (List.map message (List.rev history))

let texts blocks = List.filter_map (function
    | Text text -> Some text
    | Other j when type_is (Other j) "text" -> Some (J.as_jstr (J.get j "text"))
    | _ -> None) blocks
let text_of = function
  | Result_text text -> text
  | Result_blocks blocks -> Jstr.concat ~sep:(v "\n") (texts blocks)

(* The conversation in the OpenAI format: tool calls in the assistant's
   message, their results each a message of role tool (text only: their
   images follow, in a message of the user) *)
let to_openai history =
  let messages = ref [] in
  let add m = messages := m :: !messages in
  let text blocks = Jstr.concat ~sep:(v "\n\n") (texts blocks) in
  List.iter (fun m ->
      let content = m.content in
      match m.role with
      | Assistant ->
        let calls = List.filter_map (function Tool_use c -> Some (c.id, c.name, c.input) | _ -> None) content in
        let said = text content in
        let o = J.obj [ "role", ostr "assistant"; "content", if Jstr.is_empty said then J.null else str said ] in
        if not (List.is_empty calls) then
          J.set o "tool_calls" (J.array (List.map (fun (id, name, input) ->
              J.obj [ "id", id; "type", ostr "function";
                      "function", J.obj [ "name", str name;
                                          "arguments", str (J.stringify J.(input |? obj [])) ] ])
              calls));
        add o
      | User ->
        let images = ref [] in
        List.iter (function
            | Tool_result r ->
              add (J.obj [ "role", ostr "tool"; "tool_call_id", r.tool_use_id; "content", str (text_of r.content) ]);
              (match r.content with
               | Result_blocks c ->
                 List.iter (function
                     | Image i ->
                       let url = Jstr.concat [ v "data:"; i.media_type; v ";base64,"; i.data ] in
                       images := J.obj [ "type", ostr "image_url"; "image_url", J.obj [ "url", str url ] ] :: !images
                     | _ -> ()) c
               | Result_text _ -> ())
            | _ -> ())
          content;
        if not (List.is_empty !images) then
          add (J.obj [ "role", ostr "user";
                       "content", J.array (J.obj [ "type", ostr "text";
                                                   "text", ostr "The images of the tool results above:" ]
                                           :: List.rev !images) ]);
        let said = text content in
        if not (Jstr.is_empty said) then add (J.obj [ "role", ostr "user"; "content", str said ]))
    history;
  List.rev !messages

let parse s = match J.parse s with Some j -> j | None -> Js_error.throw (v "Invalid JSON")

(* The body of a request; no_tools: the last round, an answer is due *)
let request t (config : Ai.config) model no_tools =
  let history = recent_images t.history (if t.no_images then 0 else max_images) in
  let tools = t.tools in
  if (match config.format with Ai.Anthropic -> true | Openai -> false) then begin
    (* (cached: the system prompt and the tools, and the conversation up to
       its last message) *)
    let ephemeral () = J.obj [ "type", ostr "ephemeral" ] in
    let n = List.length history in
    let messages = J.array (List.mapi (fun i m ->
        if i < n - 1 then encode_message m
        else
          let k = List.length m.content in
          J.assign [ encode_message m; J.obj [ "content", J.array (List.mapi (fun j b ->
              if j < k - 1 then encode_block b else J.assign [ encode_block b; J.obj [ "cache_control", ephemeral () ] ])
              m.content) ] ])
        history) in
    let o = J.obj [
        "model", ostr model; "max_tokens", J.of_int max_tokens; "stream", J.of_bool true; "messages", messages;
        "system", J.array [ J.obj [ "type", ostr "text"; "text", str t.system; "cache_control", ephemeral () ] ] ] in
    if not (List.is_empty tools) then begin
      J.set o "tools" (J.array (List.map (fun (tool : Assist_tools.tool) ->
          J.obj [ "name", ostr tool.name; "description", ostr tool.description;
                  "input_schema", parse (v tool.input_schema) ]) tools));
      if no_tools then J.set o "tool_choice" (J.obj [ "type", ostr "none" ])
    end;
    o
  end else begin
    let o = J.obj [
        "model", ostr model; "stream", J.of_bool true;
        "messages", J.array (J.obj [ "role", ostr "system"; "content", str t.system ] :: to_openai history) ] in
    if not (List.is_empty tools) then begin
      J.set o "tools" (J.array (List.map (fun (tool : Assist_tools.tool) ->
          J.obj [ "type", ostr "function";
                  "function", J.obj [ "name", ostr tool.name; "description", ostr tool.description;
                                      "parameters", parse (v tool.input_schema) ] ]) tools));
      if no_tools then J.set o "tool_choice" (ostr "none")
    end;
    o
  end

(* The answer, streamed into blocks: by index (Anthropic), or in order *)
type call = { id : J.t; mutable name : Jstr.t; mutable input : J.t; mutable json : Jstr.t; mutable done_ : bool }
type streamed = Text_block of { mutable text : Jstr.t } | Tool_call of call

type blocks = { table : streamed Js.Ints.t; mutable length : int }

let set blocks i b = Js.Ints.replace blocks.table i b; blocks.length <- Int.max blocks.length (i + 1)
let add blocks b = set blocks blocks.length b
let all blocks = List.filter_map (Js.Ints.find_opt blocks.table) (List.init blocks.length Fun.id)
let calls blocks = List.filter_map (function Tool_call c -> Some c | Text_block _ -> None) (all blocks)

let finish_call c =
  c.input <- (if Jstr.is_empty c.json then J.obj [] else match J.parse c.json with Some j -> j | None -> J.obj []);
  c.done_ <- true

let aborted = function Some s -> Brr.Abort.Signal.aborted s | None -> false
let throw_if_aborted = function Some s -> Js_error.throw_if_aborted s | None -> ()

let num x d = if J.is_none x then d else J.as_float x
let ( |? ) = J.( |? )
let is x s = J.equal_jstr x (v s)

let anthropic_events blocks on =
  let usage = ref { input = 0.; output = 0.; cached = 0. } in
  fun data ->
    let ty = J.get data "type" in
    match if J.is_none ty then None else Some (Jstr.to_string (J.as_jstr ty)) with
    | Some "message_start" ->
      let u = J.field (J.get data "message") "usage" |? J.obj [] in
      let read = num (J.get u "cache_read_input_tokens") 0. in
      usage := { !usage with input = num (J.get u "input_tokens") 0. +. read
                                     +. num (J.get u "cache_creation_input_tokens") 0.; cached = read }
    | Some "content_block_start" ->
      (* (thinking and other blocks are left out: an empty text) *)
      let b = J.get data "content_block" in
      set blocks (J.as_int (J.get data "index"))
        (if is (J.get b "type") "tool_use" then
           Tool_call { id = J.get b "id"; name = J.as_jstr (J.get b "name"); input = J.obj []; json = Jstr.empty;
                       done_ = false }
         else Text_block { text = Jstr.empty })
    | Some "content_block_delta" ->
      let d = J.get data "delta" in
      (match Js.Ints.find_opt blocks.table (J.as_int (J.get data "index")) with
       | None -> (Js_error.throw ~name:(v "TypeError") (v "Cannot read properties of undefined (reading 'type')") : unit)
       | Some b ->
         if is (J.get d "type") "text_delta" then
           (match b with
            | Text_block t -> let s = J.as_jstr (J.get d "text") in t.text <- Jstr.append t.text s; on.text s
            | Tool_call _ -> ())
         else if is (J.get d "type") "input_json_delta" then
           (match b with
            | Tool_call c -> c.json <- Jstr.append c.json (J.as_jstr (J.get d "partial_json"))
            | Text_block _ -> ()))
    | Some "content_block_stop" ->
      (match Js.Ints.find_opt blocks.table (J.as_int (J.get data "index")) with
       | Some (Tool_call c) -> finish_call c
       | _ -> ())
    | Some "message_delta" ->
      usage := { !usage with output = num (J.field (J.get data "usage") "output_tokens") !usage.output };
      on.usage !usage;
      if is (J.field (J.get data "delta") "stop_reason") "max_tokens" then
        on.text (v "\n\n[The answer reached the length limit.]")
    | Some "error" ->
      Js_error.throw (J.as_jstr (J.field (J.get data "error") "message" |? ostr "The endpoint failed."))
    | _ -> ()

let openai_events blocks on =
  let text = ref None in
  let calls = ref [] in (* index → call, as a Map *)
  fun data ->
    let err = J.get data "error" in
    if J.truthy err then
      Js_error.throw (match J.get err "message" with m when J.is_none m -> J.stringify err | m -> J.as_jstr m);
    let u = J.get data "usage" in
    if J.truthy u then
      on.usage { input = num (J.get u "prompt_tokens") 0.; output = num (J.get u "completion_tokens") 0.;
                 cached = num (J.field (J.get u "prompt_tokens_details") "cached_tokens") 0. };
    let delta = J.field (J.field (J.get data "choices") "0") "delta" in
    if not (J.is_none delta) then begin
      let content = J.get delta "content" in
      if J.truthy content then begin
        let t = match !text with
          | Some t -> t
          | None -> let t = Text_block { text = Jstr.empty } in add blocks t; text := Some t; t in
        (match t with Text_block t -> t.text <- Jstr.append t.text (J.as_jstr content) | Tool_call _ -> ());
        on.text (J.as_jstr content)
      end;
      List.iter (fun c ->
          let index = J.get c "index" |? J.of_int 0 in
          let b = match List.find_opt (fun (i, _) -> J.equal i index) !calls with
            | Some (_, b) -> b
            | None ->
              let id = J.get c "id" |? ostr (Printf.sprintf "call_%d" (List.length !calls)) in
              let b = { id; name = Jstr.empty; input = J.obj []; json = Jstr.empty; done_ = false } in
              calls := !calls @ [ index, b ];
              add blocks (Tool_call b);
              b in
          let f = J.get c "function" in
          let name = J.field f "name" and args = J.field f "arguments" in
          if J.truthy name then b.name <- Jstr.append b.name (J.as_jstr name);
          if J.truthy args then b.json <- Jstr.append b.json (J.as_jstr args))
        (J.to_list (J.get delta "tool_calls" |? J.array []))
    end

let blank_line = lazy (Js.re {|\r?\n\r?\n|})
let leading_blank_line = lazy (Js.re {|^\r?\n\r?\n|})
let newline = lazy (Js.re {|\r?\n|})
let leading_spaces = lazy (Js.re {|^\s+|})

(* The data of server-sent events, parsed, each given to handle *)
let events response signal handle : unit Fut.or_error =
  let reader = Text_stream.reader response in
  let buffer = ref Jstr.empty in
  let rec drain () =
    let end_ = match Js.exec (Lazy.force blank_line) !buffer with
      | Some m -> Brr.Regexp.Result.start_index m | None -> -1 in
    if end_ >= 0 then begin
      let event = Jstr.slice ~stop:end_ !buffer in
      buffer := Js.replace (Lazy.force leading_blank_line) ~by:"" (Jstr.slice ~start:end_ !buffer);
      let lines = Array.to_list (Js.split (Lazy.force newline) event) in
      let data = Jstr.concat ~sep:(v "\n") (List.filter_map (fun l ->
          if Jstr.starts_with ~prefix:(v "data:") l then
            Some (Js.replace (Lazy.force leading_spaces) ~by:"" (Jstr.slice ~start:5 l))
          else None) lines) in
      (if not (Jstr.is_empty data || Js.Str.equal data (v "[DONE]")) then
         match J.parse data with
         | Some parsed -> handle parsed
         | None -> ());
      drain ()
    end in
  let rec loop () =
    let* chunk = Text_stream.read reader in
    match chunk with
    | None -> ok ()
    | Some chunk ->
      buffer := Jstr.append !buffer chunk;
      drain ();
      loop () in
  Fut.bind (guard loop) (fun r ->
      guard (fun () ->
          if aborted signal then Text_stream.cancel reader;
          Text_stream.release_lock reader;
          match r with
          | Error e -> Fut.return (Error e)
          | Ok () -> throw_if_aborted signal; ok ()))

module Fetch = Brr_io.Fetch

(* A request, its answer streamed into blocks *)
let stream (config : Ai.config) key body signal blocks on : unit Fut.or_error =
  let path = match config.format with Ai.Anthropic -> "/messages" | Openai -> "/chat/completions" in
  let fetched =
    Http.fetch ~meth:"POST" ?signal ~body:(J.stringify body)
      ~headers:(("Content-Type", "application/json") :: Ai.auth_headers config key) (v (config.url ^ path)) in
  let* response = Fut.map (function
      | Ok r -> Ok r
      | Error e -> if aborted signal then Error e else Error (error (v (Ai.no_answer config.url)))) fetched in
  let* () =
    if Fetch.Response.ok response then ok ()
    else
      let* text = Fut.map (function Ok t -> Ok t | Error _ -> Ok Jstr.empty)
          (Fetch.Body.text (Fetch.Response.as_body response)) in
      let message =
        match Js_error.catch (fun () ->
            match J.parse text with
            | None -> J.null
            | Some j -> let e = J.get j "error" in J.field e "message" |? J.get j "message" |? e) with
        | Ok m -> m
        | Error _ -> J.null in
      let status = string_of_int (Fetch.Response.status response) in
      Fut.return (Error (error (Jstr.concat [
          v (Ai.host config.url); v " answered HTTP "; v status;
          (if J.truthy message then
             Jstr.append (v ": ") (match J.string message with Some m -> m | None -> J.stringify message)
           else v ".") ]))) in
  let handle = match config.format with Ai.Anthropic -> anthropic_events blocks on | Openai -> openai_events blocks on in
  let* () = events response signal handle in
  (* (OpenAI: the arguments of the calls are whole at the end) *)
  List.iter (fun c -> if not c.done_ then finish_call c) (calls blocks);
  ok ()

let image_re = lazy (Js.re ~flags:"i" "image|vision|multimodal|mmproj")
let trailing_spaces = lazy (Js.re {|\s+$|})

let run_tool t (c : call) : (Jstr.t * Assist_tools.image list, Jstr.t) result Fut.t =
  let run = guard (fun () ->
      match List.find_opt (fun (tool : Assist_tools.tool) -> Js.Str.equal (v tool.name) c.name) t.tools with
      | None -> Fut.return (Error (error (Jstr.concat [ v "No tool "; c.name; v "." ])))
      | Some tool -> tool.run (c.input |? J.obj [])) in
  Fut.map (function
      | Ok (Assist_tools.Text text) -> Ok (text, [])
      | Ok (Text_images (text, images)) -> Ok (text, images)
      | Error e -> Error (Js_error.describe e)) run

let send t text ~(config : Ai.config) ~key ~model ?signal on : unit Fut.or_error =
  add_user t [ Text text ];
  let rec step n =
    let blocks = { table = Js.Ints.create 4; length = 0 } in
    let attempt () = guard (fun () -> stream config key (request t config model (n >= max_steps)) signal blocks on) in
    let answered = Fut.bind (attempt ()) (function
        | Ok () -> ok ()
        | Error e ->
          let images () = Js.index_of (J.stringify (encode_history t.history)) (v {|"type":"image"|}) >= 0 in
          let message = Option.value (Js_error.message_opt e) ~default:(v "undefined") in
          if t.no_images || aborted signal || blocks.length > 0
             || not (Js.test (Lazy.force image_re) message)
             || not (images ()) then Fut.return (Error e)
          else begin t.no_images <- true; attempt () end) in
    Fut.bind answered (fun r ->
        guard (fun () ->
            (* What came, even stopped: the text (the calls of an answer cut
               short are left out, they have no results) *)
            let whole = Result.is_ok r in
            let kept = List.filter_map (function
                | Text_block { text } when not (Jstr.is_empty text) ->
                  (* (a stopped answer may end with a space, which the
                     Messages API refuses) *)
                  Some (Text (Js.replace (Lazy.force trailing_spaces) ~by:"" text))
                | Tool_call c when whole && c.done_ -> Some (Tool_use { id = c.id; name = c.name; input = c.input })
                | _ -> None) (all blocks) in
            if not (List.is_empty kept) then t.history <- t.history @ [ { role = Assistant; content = kept } ];
            let* () = Fut.return r in
            let calls = List.filter (fun c -> c.done_) (calls blocks) in
            if List.is_empty calls then ok ()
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
                    if List.is_empty images then Result_text result
                    else Result_blocks (Text result :: List.map (fun (i : Assist_tools.image) ->
                        Image { media_type = i.media_type; data = i.data }) images) in
                  results (Tool_result { tool_use_id = c.id; content; is_error = error } :: acc) rest in
              let* results = results [] calls in
              t.history <- t.history @ [ { role = User; content = results } ];
              throw_if_aborted signal;
              step (n + 1)
            end)) in
  step 0
