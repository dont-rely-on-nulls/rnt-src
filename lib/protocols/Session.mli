open Object_system

type state = {snapshot: Concepts.Hash.hash}
type t

class type implementation = object
  method state : state option
  method pin : state -> unit
  method place : string -> Handle.t option -> unit
end

val make : #implementation -> Handle.protocol
val from : Handle.t -> t Handle.interface option
val state : t Handle.interface -> state option
val pin : t Handle.interface -> state -> unit
val place : t Handle.interface -> string -> Handle.t option -> unit
