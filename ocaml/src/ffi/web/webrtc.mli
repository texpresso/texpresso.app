(** WebRTC: connections from browser to browser (RTCPeerConnection) and
    their data channels, for the shared projects (collab.ml). The
    descriptions and candidates that set up a connection go through a
    server of the app: here, as the JSON that is sent. *)

open Brr

(** The servers that help peers find a way to each other (iceServers of
    RTCConfiguration). *)
module Ice_servers : sig
  type t

  val of_jv : Jv.t -> t
end

(** A session description (RTCSessionDescriptionInit, its JSON): an offer or
    an answer. *)
module Description : sig
  type t

  val is_offer : t -> bool
  val to_jv : t -> Jv.t
  val of_jv : Jv.t -> t
end

(** A candidate (RTCIceCandidate, its JSON): a way to reach a peer. *)
module Candidate : sig
  type t

  val to_jv : t -> Jv.t
  val of_jv : Jv.t -> t
end

(** A data channel (RTCDataChannel), carrying bytes. *)
module Data_channel : sig
  type t

  val setup :
    t -> low_threshold:int -> on_open:(unit -> unit) -> on_close:(unit -> unit) -> on_low:(unit -> unit) ->
    on_message:(Tarray.uint8 -> unit) -> unit
  (** Receive bytes (binaryType arraybuffer), with these handlers (they
      replace those it has): [on_low] when the bytes waiting to be sent
      fall to [low_threshold]. *)

  val is_open : t -> bool
  (** readyState: open. *)

  val buffered_amount : t -> float
  (** The bytes waiting to be sent. *)

  val send : t -> Tarray.uint8 -> (unit, Jv.Error.t) result
  (** The error, when it is not open or its buffer is full. *)

  val close : t -> unit
  (** (an error ignored) *)
end

(** A connection to a peer (RTCPeerConnection). *)
module Peer_connection : sig
  type t

  val create : ice_servers:Ice_servers.t -> t

  val on_ice_candidate : t -> (Candidate.t -> unit) -> unit
  (** The candidates found here, to send to the peer (onicecandidate,
      replacing a former handler; none at the end). *)

  val on_connection_state_change : t -> (Jstr.t -> unit) -> unit
  (** The new connectionState: "new", "connecting", "connected",
      "disconnected", "failed", "closed". *)

  val on_data_channel : t -> (Data_channel.t -> unit) -> unit
  (** The channels the peer opens. *)

  val create_data_channel : t -> Jstr.t -> ordered:bool -> Data_channel.t

  val create_offer : t -> Description.t Fut.or_error
  val create_answer : t -> Description.t Fut.or_error
  val set_local_description : t -> Description.t -> unit Fut.or_error
  val set_remote_description : t -> Description.t -> unit Fut.or_error
  val add_ice_candidate : t -> Candidate.t -> unit Fut.or_error

  val local_description : t -> Description.t
  (** Its JSON. *)

  val close : t -> unit
  (** (an error ignored) *)
end
