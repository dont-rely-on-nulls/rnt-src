open Object_system

(** how a process's program ended *)
type outcome = Returned | Failed of Concepts.Condition.condition

type state = Running | Exited of outcome
type t

class type implementation = object
  (** what the process is doing now, as the process itself reports it *)
  method state : state

  (** block until the process exits, and say how it ended *)
  method wait : outcome

  (** ask the process's program to finish, without waiting for it *)
  method stop : unit
end

val make : #implementation -> Handle.protocol
val from : Handle.t -> t Handle.interface option
val require : Handle.t -> (t Handle.interface, Concepts.Condition.condition) result
val state : t Handle.interface -> state
val wait : t Handle.interface -> outcome
val stop : t Handle.interface -> unit
