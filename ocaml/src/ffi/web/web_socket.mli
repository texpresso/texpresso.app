(** WebSockets, as the app uses them: the class WebSocket looked up at each
    use (a page may replace it: the tests fake the signalling server so),
    with handlers as properties (onopen...). Brr_io.Websocket takes the
    class when it starts, and listens with addEventListener. *)

open Brr

type t

val create : Jstr.t -> t
(** [new WebSocket(url)], receiving binary data as ArrayBuffers. *)

val is_open : t -> bool
(** readyState: WebSocket.OPEN. *)

val on_open : t -> (unit -> unit) -> unit
val on_close : t -> (unit -> unit) -> unit

val on_message : t -> ([ `Text of Jstr.t | `Binary of Tarray.uint8 ] -> unit) -> unit
(** The messages: text, or bytes. *)

val send_text : t -> Jstr.t -> unit
val send_bytes : t -> Tarray.uint8 -> unit
val close : t -> unit
