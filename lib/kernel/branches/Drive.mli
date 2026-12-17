open Object_system

module Make (S : Abstract.Storage.STORAGE) : sig
  val mount :
    Protocols.Handle.t -> string -> S.connection -> (unit, Concepts.Condition.condition) result
end
