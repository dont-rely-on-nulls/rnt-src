module Make (_ : Abstract.Storage.STORAGE) : sig
  val builder :
    string ->
    string
    * (Concepts.Configuration.dictionary -> (Component.entry, Concepts.Condition.condition) result)
end
