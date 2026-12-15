open Object_system

val current : unit -> Handle.t option
val within : Handle.t -> (unit -> 'a) -> 'a
val ephemeral : unit -> Handle.t

module Make (S : Abstract.Storage.STORAGE) : sig
  val make : S.connection -> Protocols.Session.state -> Handle.t
end
