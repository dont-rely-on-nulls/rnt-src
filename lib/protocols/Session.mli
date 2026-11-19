type state = {snapshot: Concepts.Hash.hash}
type t

class type implementation = object
  method state : state
  method pin : state -> unit
  (** To bind the private space of some key or release on none *)
  method place : string -> Handle.t option -> unit
end

val make : #implementation -> Handle.protocol
val from : Handle.t -> t Handle.interface option
val state : t Handle.interface -> state
val pin : t Handle.interface -> state -> unit
val place : t Handle.interface -> string -> Handle.t option -> unit
