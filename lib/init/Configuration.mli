val prepare :
  handler:Services.Listener.handler ->
  Concepts.Configuration.term ->
  (Component.entry BatFingerTree.t, Concepts.Condition.condition) result
