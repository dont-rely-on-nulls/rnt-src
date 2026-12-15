type handler = in_channel -> out_channel -> unit
type t

val run : t -> Abstract.ProcessManager.entry_point
val close : t -> unit

module Make (T : Abstract.Transport.TRANSPORT) : sig
  val open_endpoint : T.configuration -> handler -> (t, Concepts.Condition.condition) result
end
