val make :
  supervisor:('a, Services.Service.t) Component.provision ->
  handler:Services.Listener.handler ->
  Component.entry

module Transport (_ : Abstract.Transport.TRANSPORT) : sig
  val builder :
    string ->
    string
    * (Concepts.Configuration.dictionary -> (Component.entry, Concepts.Condition.condition) result)
end
