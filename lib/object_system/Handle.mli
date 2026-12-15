type t

(** A protocol view borrowing the exact handle used to obtain it. *)
type 'a interface

type protocol = ..

class type obj = object
  method reference : bool
  method release : unit
  method is_managed : bool
  method hash : Concepts.Hash.hash
  method to_string : string
  method protocols : protocol list
end

val make : #obj -> t
val into : t -> (protocol -> 'a option) -> 'a interface option

(** Return the borrowed handle without acquiring another reference. *)
val from : 'a interface -> t

val invoke : 'a interface -> ('a -> 'b) -> 'b

(** Acquire an independently releasable reference if the object permits it. *)
val copy : t -> t option

(** Transfer ownership and invalidate the original handle and its interfaces. *)
val move : t -> t

val equal : t -> t -> bool
val release : t -> unit
val releasing : t -> (unit -> 'a) -> 'a
val hash : t -> Concepts.Hash.hash
val protocols : t -> protocol list
val to_string : t -> string
val require : (t -> 'a interface option) -> t -> ('a interface, Concepts.Condition.condition) result
val with_autorelease : (unit -> 'a) -> 'a
val autorelease : t -> t
val keep : t -> t

(** Capture a way to request a new reference without retaining one. *)
val borrow : t -> unit -> t option
