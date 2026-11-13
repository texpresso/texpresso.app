(** The connections of a shared project to its peers: a WebRTC data channel
    to each, carrying the Yjs messages of its document and awareness, found
    through a signalling WebSocket per room (messages encrypted with the
    key of the share). *)

type t

val create :
  Yjs.doc -> Yjs.Awareness.t -> share:Collab_protocol.Share.t -> signaling:Jstr.t ->
  ice_servers:Webrtc.Ice_servers.t -> on_peers:(int -> unit) -> t
(** [create doc awareness ~share ~signaling ~ice_servers ~on_peers]: the
    peers of the room of share, found through the signalling server at
    signaling (its room appended); [on_peers n] as peers come and go, n
    connected. *)

val count : t -> int
(** The peers connected. *)

val destroy : t -> unit Fut.or_error
(** Disconnected: the others are told (our cursor removed), the
    connections closed. *)
