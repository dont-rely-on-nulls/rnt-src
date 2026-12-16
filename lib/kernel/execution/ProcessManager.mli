open Object_system
open Abstract.ProcessManager

(** Copy all capabilities before launch. The worker borrows the copies until
    it returns. Release every copy on partial acquisition or launch failure. *)
val spawn_with :
  (module PROCESS_MANAGER) ->
  Protocols.Handle.t list ->
  (Protocols.Handle.t list -> entry_point) ->
  (process, Concepts.Condition.condition) result

val name : process -> string

(** Publish the process under its object identity until the owner withdraws it.
    Both handles must remain valid until withdrawal. *)
val register : Protocols.Handle.t -> process -> (unit -> unit, Concepts.Condition.condition) result
