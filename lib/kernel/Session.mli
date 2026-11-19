(** The session in which the current context called in, if any. *)
val current : unit -> Protocols.Handle.t option

(** Runs a lambda in a session. *)
val within : Protocols.Handle.t -> (unit -> 'a) -> 'a

(** A session that has nothing stored *)
val ephemeral : unit -> Protocols.Handle.t

(* FIXME: we have right now two types of sessions. We should likely
   eliminate the stored one, in favor of an ephemeral, built with the
   member above. *)
module Make (S : Abstract.Storage.STORAGE) : sig
  val make : S.connection -> Protocols.Session.state -> Protocols.Handle.t
end
