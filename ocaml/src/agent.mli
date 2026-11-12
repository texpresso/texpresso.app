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

(** {1 The conversation}

    As the Messages API of Anthropic has it (sent as such, and in the
    OpenAI format converted), and as kept in this browser. *)

type role = User | Assistant

type block =
  | Text of Jstr.t
  | Image of { media_type : Jstr.t; data : Jstr.t }  (** in base64 *)
  | Tool_use of { id : Json_value.t; name : Jstr.t; input : Json_value.t }
  (** a tool called by the model (id: as the endpoint gave it) *)
  | Tool_result of { tool_use_id : Json_value.t; content : result_content; is_error : bool }
  | Other of Json_value.t  (** a block of a conversation kept that is none of these, as it is *)
and result_content = Result_text of Jstr.t | Result_blocks of block list

type message = { role : role; mutable content : block list }

val encode_history : message list -> Json_value.t
(** The conversation as JSON (an array of messages). *)

val decode_history : Json_value.t -> message list
(** The converse of {!encode_history} (a message that is not one is left
    out). *)

(** What a turn calls as it goes *)
type on = {
  text : Jstr.t -> unit;  (** the answer, as it comes *)
  tool : name:Jstr.t -> input:Json_value.t -> (Jstr.t -> bool -> unit);
  (** a tool called → [done_ result error], once run *)
  usage : usage -> unit;
}

(** A conversation *)
type t = {
  mutable system : Jstr.t;  (** the system prompt *)
  tools : Assist_tools.tool list;
  mutable history : message list;  (** the conversation, in order *)
  mutable no_images : bool;  (** the model takes no images *)
}

val create : system:Jstr.t -> tools:Assist_tools.tool list -> t

val reset : t -> unit
(** An empty conversation. *)

val send :
  t -> Jstr.t -> config:Ai.config -> key:string -> model:string -> ?signal:Brr.Abort.Signal.t -> on ->
  unit Fut.or_error
(** [send t text ~config ~key ~model ?signal on]: a turn, from the text of
    a message of the user to the model's answer (model: its id). Fails on
    errors (the message says), or with an AbortError when signal aborted:
    the conversation stays valid. *)
