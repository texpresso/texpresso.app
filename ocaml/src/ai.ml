(* (A port of ui/ai.js.) *)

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
let url_host url =
  match Brr.Uri.of_jstr (Jstr.v url) with
  | Error _ -> None
  | Ok u ->
    Some (Jstr.to_string (match Brr.Uri.port u with
        | Some p -> Jstr.concat [ Brr.Uri.host u; Jstr.v ":"; Jstr.of_int p ]
        | None -> Brr.Uri.host u))

let host url = Option.value (url_host url) ~default:url

let no_answer url =
  let host = host url in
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
  match List.find_opt (fun (p : provider) -> Option.equal String.equal (Some p.id) provider) providers with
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
let js_compare a b =
  let la = Js.Str.length a and lb = Js.Str.length b in
  let rec go i =
    if i = la || i = lb then Int.compare la lb
    else let c = Int.compare (Js.Str.code_at a i) (Js.Str.code_at b i) in if c <> 0 then c else go (i + 1) in
  go 0
let sort_strings l = List.map Jstr.to_string (List.stable_sort js_compare (List.map Jstr.v l))


let list_models config key : (string list, string) result Fut.t =
  if not (Js.test http_re (Jstr.v config.url)) then Fut.return (Error "The URL of the endpoint is missing.")
  else if config.needs_key && key = "" then Fut.return (Error "The API key is missing.")
  else begin
    let request = Http.fetch ~headers:(auth_headers config key) (Jstr.v (config.url ^ "/models")) in
    Fut.bind request (function
        | Error _ -> Fut.return (Error (no_answer config.url))
        | Ok response ->
          let status = Brr_io.Fetch.Response.status response in
          if status = 401 || status = 403 then
            Fut.return (Error (if key <> "" then Printf.sprintf "The endpoint refused the key (HTTP %d)." status
                               else Printf.sprintf "The endpoint asks for a key (HTTP %d)." status))
          else if not (Brr_io.Fetch.Response.ok response) then
            Fut.return (Error (Printf.sprintf "The endpoint answered HTTP %d." status))
          else
            Fut.map (fun body ->
                (* (both formats list { data: [{ id }] }; not a list: none) *)
                let module J = Json_value in
                let data = match body with Ok b when not (J.is_none b) -> J.get b "data" | _ -> J.undefined in
                let models = if J.is_array data then J.to_list data else [] in
                let ids = List.filter_map (fun m ->
                    if J.is_none m then None
                    else Option.map Jstr.to_string (J.string (J.get m "id")))
                    models in
                Ok (sort_strings ids))
              (Http.json response))
  end

let key provider = "texpresso.ai.key." ^ provider

(* localStorage, sessionStorage (they may throw: blocked) *)
module Storage = Brr_io.Storage
let local () = Storage.local Brr.G.window
let session () = Storage.session Brr.G.window
let get_item s k = Option.map Jstr.to_string (Storage.get_item (s ()) (Jstr.v k))

let load_key provider =
  match Js_error.catch (fun () ->
      match get_item local (key provider) with
      | Some k -> k
      | None -> Option.value (get_item session (key provider)) ~default:"") with
  | Ok k -> k
  | Error _ -> ""

let key_remembered provider =
  match Js_error.catch (fun () -> Option.is_some (get_item local (key provider))) with Ok b -> b | Error _ -> false

let save_key provider k ~remember =
  ignore (Js_error.catch (fun () ->
      Storage.remove_item (local ()) (Jstr.v (key provider));
      Storage.remove_item (session ()) (Jstr.v (key provider));
      if k <> "" then
        ignore (Storage.set_item (if remember then local () else session ()) (Jstr.v (key provider)) (Jstr.v k))))

(* The config of the settings of AI assistance (JSON: provider, url,
   format) *)
let settings_config ai =
  let ai = Json_value.of_json ai in
  let field k = if Json_value.is_none ai then None else
      let x = Json_value.get ai k in if Json_value.is_none x then None else Some (Jstr.to_string (Json_value.as_jstr x)) in
  provider_config ?provider:(field "provider") ?url:(field "url") ?format:(field "format") ()
