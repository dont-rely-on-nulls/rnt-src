open Kernel.Object_system

module Make (_ : Kernel.Object_system.Process.PROCESS_MANAGER) : sig
  (** Register all services before starting workers. Signal all workers
      before waiting for any on shutdown or rollback. *)
  val start :
    root:Protocols.Handle.t ->
    Service.t BatFingerTree.t ->
    (unit -> unit, Concepts.Condition.condition) result
end
