val current : unit -> Protocols.Handle.t option
val within : Protocols.Handle.t -> (unit -> 'a) -> 'a
val ephemeral : unit -> Protocols.Handle.t

module Make (S : Abstract.Storage.STORAGE) : sig
  val make : S.connection -> Protocols.Session.state -> Protocols.Handle.t
end
