open Object_system
open Protocols

(** Adapt a scoped invocation to a process entry point. The caller must keep
    the executable, its root, inputs and directory alive until the process exits.
    The consumer borrows the result for the duration of the callback.
    The evaluator itself has no cancellation parameter. *)
val entry_point :
  Executable.t Protocols.Handle.interface ->
  Protocols.Handle.t list ->
  within:Protocols.Handle.t ->
  consume:(stop:Abstract.Stop.t -> Protocols.Handle.t -> (unit, Concepts.Condition.condition) result) ->
  Abstract.ProcessManager.entry_point

(** Launch with independent references to the executable, directory and
    inputs. An evaluator root captured by a program remains system-owned. *)
val spawn :
  (module Abstract.ProcessManager.PROCESS_MANAGER) ->
  Executable.t Protocols.Handle.interface ->
  Protocols.Handle.t list ->
  within:Protocols.Handle.t ->
  consume:(stop:Abstract.Stop.t -> Protocols.Handle.t -> (unit, Concepts.Condition.condition) result) ->
  (Abstract.ProcessManager.process, Concepts.Condition.condition) result
