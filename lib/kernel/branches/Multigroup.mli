open Object_system

(** A multigroup: its schemas, \multigroup\[m]\schema\[s], and its denials,
    \multigroup\[m]\denial\[d]. *)
module Make (S : Abstract.Storage.STORAGE) : sig
  include Persistence.Merkle.VALUE

  val load :
    ?bind:Relations.EphemeralRelation.binding ->
    S.connection ->
    t ->
    (Handle.t, Concepts.Condition.condition) result

  (** a multigroup handed over with no address, as a directory holding its
      schemas under \schema and its denials under \denial, to store once the
      write has begun. *)
  val admit :
    string ->
    Handle.t ->
    (S.transaction Prototype.Associative.admission, Concepts.Condition.condition) result

  (** an empty one, stored. *)
  val make : S.connection -> (Handle.t, Concepts.Condition.condition) result
end
