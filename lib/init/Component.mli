type ('a, 'b) provision

val provides : string -> ('a, 'b) provision

type 'a extension

val extends :
  ('c, 'd) provision -> ('a -> ('d, Concepts.Condition.condition) result) -> 'a extension

type ('a, 'b) component

val component :
  provides:('a, 'b) provision ->
  extends:'a extension BatFingerTree.t ->
  ?mount:('a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result) ->
  ?start:('a -> (unit -> unit, Concepts.Condition.condition) result) ->
  ?release:('a -> unit) ->
  'a ->
  ('a, 'b) component

type entry

val entry : ('a, 'b) component -> entry

type system

(** Takes ownership of the entries. Mounts all extensions before activation.
    Each successful start returns a stop action. A failing start must undo
    its own partial work. Earlier starts and mounts are unwound here. *)
val instantiate : entry BatFingerTree.t -> (system, Concepts.Condition.condition) result

(** Borrow the value of a provision until system teardown. *)
val find : ('a, 'b) provision -> system -> 'a option

(** Stop activated components in reverse order before releasing mounted resources.
    Call once for each successful instantiation. *)
val release : system -> unit

val describe_extension : 'a extension -> string
val describe_entry : entry -> string
