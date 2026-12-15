open Object_system

module Make (_ : Abstract.ProcessManager.PROCESS_MANAGER) : sig
  (** Register all services before starting workers. Signal all workers
      before waiting for any on shutdown or rollback. *)
  val start :
    root:Handle.t ->
    Service.t BatFingerTree.t ->
    (unit -> unit, Concepts.Condition.condition) result
end
