(** The body of an answer of fetch read as text as it comes (a
    ReadableStream through a TextDecoderStream, UTF-8), chunk by chunk:
    for the streams of server-sent events. *)

type reader
(** A reader of the text of a body (it locks the body). *)

val reader : Brr_io.Fetch.Response.t -> reader
(** [response.body.pipeThrough(new TextDecoderStream()).getReader()]
    (a TypeError when the answer has no body). *)

val read : reader -> Jstr.t option Fut.or_error
(** The next chunk of text, None at the end. *)

val cancel : reader -> unit
(** Cancels the stream (what that fails ignored). *)

val release_lock : reader -> unit
