(*
 * FIXME: we shouldn't require that the configuration be a UNIX socket
 * address, as a transport needn't be a UNIX socket at all!
 *)
module type ADDRESS = Concepts.Configuration.CONFIGURABLE with type configuration = Unix.sockaddr

module type TRANSPORT = sig
  include Concepts.Configuration.CONFIGURABLE

  type t
  type connection

  val create : configuration -> (t, Concepts.Condition.condition) result
  val listen : t -> (unit, Concepts.Condition.condition) result
  val close : t -> unit
  val accept : t -> until:Stop.t -> connection option
  val with_channels : connection -> (in_channel -> out_channel -> 'a) -> 'a
end
