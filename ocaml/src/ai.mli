(** The provider of AI assistance (Settings, AI assistance): where requests
    go, in which format, with which model and key, all chosen by the user.
    The presets only fill the endpoint and the format: any endpoint speaking
    one of the formats works (Custom). Requests go from this browser to the
    endpoint, never through TeXpresso's servers. Used by the settings
    (app_settings), the assistant (assist, agent: the requests) and
    app_assistance. *)

(** A format of requests: id "anthropic" (Messages) or "openai" (chat
    completions); name, as shown *)
type format = { id : string; name : string }

val formats : format list

(** A preset: its endpoint (url, without a trailing /) and format. key_url:
    where to get a key; local: on this computer, no key needed; note: what
    it takes, shown under the key *)
type provider = {
  id : string;
  name : string;
  format : string;
  url : string;
  key_url : string option;
  local : bool;
  note : string option;
}

val providers : provider list
(** The presets (the first one: the default). *)

val custom : string
(** The id of the custom endpoint, as a provider (of the settings and of
    the keys). *)

(** The format of the requests to an endpoint: Anthropic's Messages, or
    OpenAI's chat completions (any other id) *)
type dialect = Anthropic | Openai

(** The endpoint of the settings, preset or custom *)
type config = { url : string; format : dialect; needs_key : bool; preset : provider option }

val settings_config : Brr.Json.t -> config
(** The config of the settings of AI assistance (JSON: provider, url,
    format; null: the default). *)

val lacks : config -> string -> [ `Url | `Key ] option
(** What a request to the endpoint lacks, with a key ("": none): its URL
    (http or https), or the key it needs *)

val auth_headers : config -> string -> (string * string) list
(** The headers of a request to the endpoint, with a key ("": none). *)

val url_host : string -> string option
(** The host of a url ([new URL(url).host]: with its port), None when it
    is not a url. *)

val host : string -> string
(** {!url_host}, or the url when it is not one. *)

val no_answer : string -> string
(** Why the endpoint at a url did not answer (the browser does not say: no
    answer, or one it may not read), as a message. *)

val list_models : config -> string -> (string list, string) result Fut.t
(** [list_models config key]: the model ids of the endpoint, sorted, or the
    message of what failed. *)

(** {1 Keys}

    The key of a provider (custom for the custom endpoint): in localStorage
    if remembered on this device, else for this tab only (sessionStorage);
    never in the settings. *)

val load_key : string -> string
(** The key of a provider, "" if none. *)

val key_remembered : string -> bool

val save_key : string -> string -> remember:bool -> unit
(** [save_key provider key ~remember] ("": forget it). *)
