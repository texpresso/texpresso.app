(** Server-sent events (text/event-stream) of a response: the streamed
    answers of AI endpoints. *)

val json_events :
  Brr_io.Fetch.Response.t -> aborted:(unit -> bool) -> (Json_value.t -> unit) -> unit Fut.or_error
(** The data of each event as JSON, given to f as it comes ("[DONE]" and
    data that is not JSON: left out), until the end; aborted (as it ends):
    the stream cancelled *)
