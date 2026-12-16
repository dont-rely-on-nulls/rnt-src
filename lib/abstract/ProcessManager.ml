open Kernel.Object_system

type entry_point = stop:Stop.t -> (unit, Concepts.Condition.condition) result
type process = Protocols.Process.t Protocols.Handle.interface

module type PROCESS_MANAGER = sig
  (** A successful spawn runs the entry point once and gives the caller its
      own process handle. On error no worker has started. *)
  val spawn : entry_point -> (process, Concepts.Condition.condition) result
end
