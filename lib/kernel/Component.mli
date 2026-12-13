type ('a, 'b) provision

val provides : string -> ('a, 'b) provision

type 'a extension

val extends : ('c, 'd) provision -> ('a -> ('d, Concepts.Condition.condition) result) -> 'a extension

type ('a, 'b) component

val component :
  provides:('a, 'b) provision ->
  extends: 'a extension BatFingerTree.t ->
  ?mount:('a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result) ->
  ?unmount:('a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result) ->
  ?start:('a -> ('a, Concepts.Condition.condition) result) ->
  ?release:('a -> unit) ->
  'a ->
  ('a, 'b) component

type entry

val entry : ('a, 'b) component -> entry

val instantiate : entry BatFingerTree.t -> (entry BatFingerTree.t, Concepts.Condition.condition) result
val release : entry BatFingerTree.t -> unit

val describe_extension : 'a extension -> string
val describe_entry : entry -> string
