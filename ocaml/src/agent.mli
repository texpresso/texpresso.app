(** The loop of AI assistance (for assist): the conversation with a model,
    which answers or calls tools (assist_tools), their results sent back
    until it answers. Streams from the endpoint of the user's choice (ai),
    in its format: Anthropic Messages or OpenAI chat completions.

    No tool is called beyond 30 rounds in a turn; the images of the tools
    are sent again with the requests after, the last 3 only. A model that
    takes no images (the endpoint refuses them): the request again without,
    and [no_images] from then on (reset it for another model). *)

(** The tokens of a request *)
type usage = { input : float; output : float; cached : float }

(** What a turn calls as it goes *)
type on = {
  text : Jstr.t -> unit;  (** the answer, as it comes *)
  tool : name:Jstr.t -> input:Jv.t -> (Jstr.t -> bool -> unit);
  (** a tool called → [done_ result error], once run *)
  usage : usage -> unit;
}

(** A conversation *)
type t = {
  mutable system : Jstr.t;  (** the system prompt *)
  tools : Assist_tools.tool list;
  mutable history : Jv.t;
  (** the conversation, an array in the Anthropic format (JSON, sent and
      stored as it is) *)
  mutable no_images : bool;  (** the model takes no images *)
}

val create : system:Jstr.t -> tools:Assist_tools.tool list -> t

val reset : t -> unit
(** An empty conversation. *)

val send : t -> Jv.t -> config:Ai.config -> key:string -> model:string -> ?signal:Jv.t -> on -> unit Fut.or_error
(** [send t content ~config ~key ~model ?signal on]: a turn, from the
    message content ([[{ type: 'text', text }]]) to the model's answer
    (model: its id). Fails on errors (the message says), or with an
    AbortError when signal (an AbortSignal) aborted: the conversation stays
    valid. *)
