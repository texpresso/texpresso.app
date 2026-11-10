(* The provider of AI assistance (Settings, AI assistance): where requests
   go, in which format, with which model and key, all chosen by the user.
   The presets only fill the endpoint and the format: any endpoint speaking
   one of the formats works (Custom). Requests go from this browser to the
   endpoint, never through TeXpresso's servers.

     providers, formats            the presets and the formats
     provider_config ai            { url; format; needs_key; preset } of the
                                   settings (provider, url, format)
     list_models config key        → the model ids of the endpoint, or the
                                   message of what failed
     load_key provider, key_remembered provider, save_key provider key ~remember
                                   the key of a provider (custom for the
                                   custom endpoint): in localStorage if
                                   remembered on this device, else for this
                                   tab only (sessionStorage); never in the
                                   settings

   (A port of ui/ai.js.) *)

type format = { id : string; name : string }

let formats = [
  { id = "anthropic"; name = "Anthropic Messages" };
  { id = "openai"; name = "OpenAI-compatible (chat completions)" };
]

(* (key_url: where to get a key; local: on this computer, no key needed;
   note: what it takes, shown under the key) *)
type provider = {
  id : string;
  name : string;
  format : string;
  url : string;
  key_url : string option;
  local : bool;
  note : string option;
}

let provider ?key_url ?(local = false) ?note id name format url = { id; name; format; url; key_url; local; note }

let providers = [
  provider "anthropic" "Anthropic" "anthropic" "https://api.anthropic.com/v1"
    ~key_url:"https://console.anthropic.com/settings/keys";
  provider "openai" "OpenAI" "openai" "https://api.openai.com/v1"
    ~key_url:"https://platform.openai.com/api-keys";
  provider "google" "Google Gemini" "openai"
    "https://generativelanguage.googleapis.com/v1beta/openai" ~key_url:"https://aistudio.google.com/apikey";
  provider "mistral" "Mistral" "openai" "https://api.mistral.ai/v1"
    ~key_url:"https://console.mistral.ai/api-keys";
  provider "openrouter" "OpenRouter" "openai" "https://openrouter.ai/api/v1"
    ~key_url:"https://openrouter.ai/keys";
  provider "groq" "Groq" "openai" "https://api.groq.com/openai/v1"
    ~key_url:"https://console.groq.com/keys";
  provider "deepseek" "DeepSeek" "openai" "https://api.deepseek.com/v1"
    ~key_url:"https://platform.deepseek.com/api_keys";
  provider "xai" "xAI" "openai" "https://api.x.ai/v1" ~key_url:"https://console.x.ai";
  provider "ollama" "Ollama (this computer)" "openai" "http://localhost:11434/v1" ~local:true
    ~note:"Start Ollama with OLLAMA_ORIGINS set to the address of this site.";
  provider "llamacpp" "llama.cpp (this computer)" "openai" "http://localhost:8080/v1" ~local:true
    ~note:"Start llama-server with a model (it listens on port 8080).";
  provider "lmstudio" "LM Studio (this computer)" "openai" "http://localhost:1234/v1" ~local:true
    ~note:"Enable CORS in the settings of the LM Studio server, then start the server.";
]

let custom = "custom"

let local_re = Js.re {|^(localhost|127\.\d+\.\d+\.\d+|\[::1\])(:|$)|}

(* Why an endpoint did not answer (the browser does not say: no answer, or
   one it may not read) *)
let no_answer url =
  let host = try Jv.to_string (Jv.get (Jv.new' (Jv.get Jv.global "URL") [| Jv.of_string url |]) "host")
    with Jv.Error _ -> url in
  if Js.test local_re (Jstr.v host) then
    Printf.sprintf "No answer from %s, which is the computer of this browser: is the server running here (not on \
                    another machine)? From a website, the browser may also ask to allow it to reach local devices." host
  else
    Printf.sprintf "No answer from %s: offline, a wrong URL, or an endpoint that does not accept requests from a \
                    browser (CORS)." host

type config = { url : string; format : string; needs_key : bool; preset : provider option }

let trailing_slashes_re = Js.re {|\/+$|}

(* The settings: the provider chosen (an id of providers, or custom), and
   for a custom endpoint its url and format *)
let provider_config ?provider ?(url = "") ?(format = "openai") () =
  match List.find_opt (fun (p : provider) -> Some p.id = provider) providers with
  | Some p -> { url = p.url; format = p.format; needs_key = not p.local; preset = Some p }
  | None ->
    (* (a custom endpoint may need no key: a server of one's own) *)
    { url = Jstr.to_string (Js.replace trailing_slashes_re ~by:"" (Jstr.trim (Jstr.v url)));
      format; needs_key = false; preset = None }

(* The headers of a request to the endpoint *)
let auth_headers config key =
  if config.format = "anthropic" then
    (if key <> "" then [ "x-api-key", key ] else [])
    @ [ "anthropic-version", "2023-06-01";
        (* (the API accepts calls from a browser only with this) *)
        "anthropic-dangerous-direct-browser-access", "true" ]
  else if key <> "" then [ "Authorization", "Bearer " ^ key ] else []

let http_re = Js.re {|^https?:\/\/|}

(* Strings in the order of Array.prototype.sort (UTF-16 code units) *)
let sort_strings l = Jv.to_list Jv.to_string (Jv.call (Jv.of_list Jv.of_string l) "sort" [||])

let list_models config key : (string list, string) result Fut.t =
  if not (Js.test http_re (Jstr.v config.url)) then Fut.return (Error "The URL of the endpoint is missing.")
  else if config.needs_key && key = "" then Fut.return (Error "The API key is missing.")
  else begin
    let headers = Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_string v) (auth_headers config key))) in
    let request = try Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (config.url ^ "/models"); Jv.obj [| "headers", headers |] |]
      with Jv.Error e -> Jv.Promise.reject e in
    Fut.bind (Js.await_js request) (function
        | Error _ -> Fut.return (Error (no_answer config.url))
        | Ok response ->
          let status = Jv.to_int (Jv.get response "status") in
          if status = 401 || status = 403 then
            Fut.return (Error (if key <> "" then Printf.sprintf "The endpoint refused the key (HTTP %d)." status
                               else Printf.sprintf "The endpoint asks for a key (HTTP %d)." status))
          else if not (Jv.to_bool (Jv.get response "ok")) then
            Fut.return (Error (Printf.sprintf "The endpoint answered HTTP %d." status))
          else
            Fut.map (fun body ->
                (* (both formats list { data: [{ id }] }; not a list: none) *)
                let data = match body with Ok b when not (Jv.is_none b) -> Jv.get b "data" | _ -> Jv.undefined in
                let models = if Jv.is_array data then Jv.to_list Fun.id data else [] in
                let ids = List.filter_map (fun m ->
                    if Jv.is_none m then None
                    else let id = Jv.get m "id" in if Jv.typeof id = Jstr.v "string" then Some (Jv.to_string id) else None)
                    models in
                Ok (sort_strings ids))
              (Js.await_js (Jv.call response "json" [||])))
  end

let key provider = "texpresso.ai.key." ^ provider

(* localStorage, sessionStorage (they may throw: blocked) *)
let storage name = Jv.get Jv.global name
let get_item s k = Jv.to_option Jv.to_string (Jv.call (storage s) "getItem" [| Jv.of_string k |])

let load_key provider =
  try match get_item "localStorage" (key provider) with
    | Some k -> k
    | None -> Option.value (get_item "sessionStorage" (key provider)) ~default:""
  with Jv.Error _ -> ""

let key_remembered provider = try get_item "localStorage" (key provider) <> None with Jv.Error _ -> false

let save_key provider k ~remember =
  try
    ignore (Jv.call (storage "localStorage") "removeItem" [| Jv.of_string (key provider) |]);
    ignore (Jv.call (storage "sessionStorage") "removeItem" [| Jv.of_string (key provider) |]);
    if k <> "" then
      ignore (Jv.call (storage (if remember then "localStorage" else "sessionStorage")) "setItem"
                [| Jv.of_string (key provider); Jv.of_string k |])
  with Jv.Error _ -> ()

(* The presets as objects, given once (the settings find them in
   PROVIDERS), and the configs of JavaScript (agent.ml takes them too) *)
let provider_js (p : provider) =
  let o = Jv.obj [| "id", Jv.of_string p.id; "name", Jv.of_string p.name; "format", Jv.of_string p.format;
                    "url", Jv.of_string p.url |] in
  Option.iter (fun k -> Jv.set o "keyUrl" (Jv.of_string k)) p.key_url;
  if p.local then Jv.set o "local" Jv.true';
  Option.iter (fun n -> Jv.set o "note" (Jv.of_string n)) p.note;
  o
let providers_js = List.map (fun p -> p, provider_js p) providers
let config_js c =
  Jv.obj [| "url", Jv.of_string c.url; "format", Jv.of_string c.format; "needsKey", Jv.of_bool c.needs_key;
            "preset", (match c.preset with Some p -> List.assq p providers_js | None -> Jv.null) |]
let config_of_js v =
  let preset = Jv.get v "preset" in
  { url = Jv.to_string (Jv.get v "url"); format = Jv.to_string (Jv.get v "format");
    needs_key = Js.truthy (Jv.get v "needsKey");
    preset = (if Jv.is_none preset then None
              else List.find_map (fun (p, js) -> if Jv.strict_equal js preset then Some p else None) providers_js) }
let key_of v = if Js.truthy v then Jv.to_string v else ""

(* The functions of ai.js *)
let exports =
  let str v = if Jv.is_none v then None else Some (Jv.to_string v) in
  Jv.obj [|
    "FORMATS", Jv.of_list (fun (f : format) -> Jv.obj [| "id", Jv.of_string f.id; "name", Jv.of_string f.name |]) formats;
    "PROVIDERS", Jv.of_list snd providers_js;
    "CUSTOM", Jv.of_string custom;
    "noAnswer", Jv.callback ~arity:1 (fun url -> Jv.of_string (no_answer (Jv.to_string url)));
    "providerConfig", Jv.callback ~arity:1 (fun ai ->
        let ai = if Jv.is_undefined ai then Jv.obj [||] else ai in
        config_js (provider_config ?provider:(str (Jv.get ai "provider")) ?url:(str (Jv.get ai "url"))
                     ?format:(str (Jv.get ai "format")) ()));
    "authHeaders", Jv.callback ~arity:2 (fun c k ->
        Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_string v) (auth_headers (config_of_js c) (key_of k)))));
    "listModels", Jv.callback ~arity:2 (fun c k ->
        Fut.to_promise' ~ok:(Jv.of_list Jv.of_string) ~error:(fun m -> Jv.repr (Jv.Error.v (Jstr.v m)))
          (list_models (config_of_js c) (key_of k)));
    "loadKey", Jv.callback ~arity:1 (fun p -> Jv.of_string (load_key (Jv.to_string p)));
    "keyRemembered", Jv.callback ~arity:1 (fun p -> Jv.of_bool (key_remembered (Jv.to_string p)));
    "saveKey", Jv.callback ~arity:3 (fun p k remember ->
        save_key (Jv.to_string p) (key_of k) ~remember:(Js.truthy remember); Jv.undefined);
  |]
