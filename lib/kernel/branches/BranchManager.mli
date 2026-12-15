open Object_system

(** The heads of the branches, persisted under [label]. Branches it hands
    out run their stored programs by the evaluators under [root]. *)
module Make (S : Abstract.Storage.STORAGE) : sig
  val make :
    ?root:Handle.t ->
    S.connection ->
    string ->
    (Handle.t, Concepts.Condition.condition) result
end
