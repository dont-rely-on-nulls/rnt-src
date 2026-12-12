val bind :
  Protocols.Handle.t -> string * Protocols.Handle.t -> (unit, Concepts.Condition.condition) result

(** a subsystem's root, \[name], holding \[name]\evaluator for the
    evaluators it registers. Mounting it again keeps the one there. *)
val mount : Protocols.Handle.t -> string -> (unit, Concepts.Condition.condition) result

val system :
  ?evaluators:(string * Protocols.Handle.t) list ->
  unit ->
  (Protocols.Handle.t, Concepts.Condition.condition) result

module Make (S : Abstract.Storage.STORAGE) : sig
  val drive :
    Protocols.Handle.t -> string -> S.connection -> (unit, Concepts.Condition.condition) result
end
