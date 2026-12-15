open Object_system

(** Binding follows the target registry's ownership rules. A namespace moves
    the supplied handle on success. *)
val bind : Handle.t -> string * Handle.t -> (unit, Concepts.Condition.condition) result

val namespace : (string * Handle.t) list -> (Handle.t, Concepts.Condition.condition) result

(** a subsystem's root, \[name], holding \[name]\evaluator for the
    evaluators it registers. Mounting it again keeps the one there. *)
val mount : Handle.t -> string -> (unit, Concepts.Condition.condition) result

(** Create a fresh root with independent system directories. The caller owns the returned handle. *)
val create :
  ?evaluators:(string * Handle.t) list -> unit -> (Handle.t, Concepts.Condition.condition) result

(** Open the service and process directories of this system. The caller
    owns each returned handle. *)
val services : Handle.t -> (Handle.t, Concepts.Condition.condition) result

val processes : Handle.t -> (Handle.t, Concepts.Condition.condition) result

(** Publish a copy in a namespace. Keep the directory and original handle
    alive until withdrawal. Withdrawal preserves a binding to a different object. *)
val publish : Handle.t -> string -> Handle.t -> (unit -> unit, Concepts.Condition.condition) result
