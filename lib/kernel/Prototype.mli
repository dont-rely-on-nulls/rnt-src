open Object_system

val mixture_of :
  'a -> (('a -> Handle.t) -> 'a -> Handle.protocol list) -> Handle.t

val mixture : Handle.protocol list -> Handle.t

module Directory : sig
  val of_properties : (string * Handle.t) list -> Handle.protocol

  val of_properties' :
    (string * (unit -> (Handle.t option, Concepts.Condition.condition) result)) list ->
    Handle.protocol

  module OfTree
      (S : Abstract.Storage.STORAGE)
      (K : Persistence.Merkle.KEY with type t = string)
      (V : Persistence.Merkle.VALUE) : sig
    module Tree : module type of Persistence.Merkle.Interface (S) (K) (V)

    val make :
      storage:S.connection ->
      constructor:(V.t -> (Handle.t, Concepts.Condition.condition) result) ->
      node:Tree.node ->
      Handle.protocol
  end
end

module Associative : sig
  val of_properties :
    ( string
    * (Handle.t option -> (Handle.t, Concepts.Condition.condition) result) )
    list ->
    Handle.protocol

  val update_only :
    (Handle.t -> (Handle.t, Concepts.Condition.condition) result) ->
    Handle.t option ->
    (Handle.t, Concepts.Condition.condition) result

  (** how a value is stored once a write has begun, giving its address. *)
  type 'tx admission = 'tx -> (Concepts.Hash.hash, Concepts.Condition.condition) result

  (** a value with an address is stored as that address; [admit] reads
      one with none, before the write begins, into an admission. *)
  val admission :
    (string -> Handle.t -> ('tx admission, Concepts.Condition.condition) result) ->
    string ->
    Handle.t ->
    ('tx admission, Concepts.Condition.condition) result

  module OfTree (S : Abstract.Storage.STORAGE) (K : Persistence.Merkle.KEY with type t = string) : sig
    module Tree : module type of Persistence.Merkle.Make (S) (K)

    (** a value bound under a key is stored as its [admission]. *)
    val make :
      admit:
        (string ->
        Handle.t ->
        (S.transaction admission, Concepts.Condition.condition) result ) ->
      storage:S.connection ->
      constructor:(Tree.node -> (Handle.t, Concepts.Condition.condition) result) ->
      node:Tree.node ->
      Handle.protocol
  end
end

module Addressable : sig
  module OfTree (S : Abstract.Storage.STORAGE) (K : Persistence.Merkle.KEY) : sig
    module Tree : module type of Persistence.Merkle.Make (S) (K)

    val make : node:Tree.node -> Handle.protocol
  end
end
