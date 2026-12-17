type entry_point = stop:Abstract.Stop.t -> (unit, Concepts.Condition.condition) result
type process = Protocols.Process.t Protocols.Handle.interface

module type PROCESS_MANAGER = sig
  (** A successful spawn runs the entry point once and gives the caller its
      own process handle. On error no worker has started. *)
  val spawn : entry_point -> (process, Concepts.Condition.condition) result
end

(** Thread-backed processes. The entry point receives a signal that
    becomes ready when asked to stop and must then finish. *)
module Make (_ : Abstract.Stop.SOURCE) : PROCESS_MANAGER
