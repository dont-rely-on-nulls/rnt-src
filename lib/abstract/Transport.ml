module type ADDRESS = Concepts.Configuration.CONFIGURABLE with type configuration = Unix.sockaddr

module type TRANSPORT = sig
  include Concepts.Configuration.CONFIGURABLE

  type t
  type connection

  val create : configuration -> (t, Concepts.Condition.condition) result
  val listen : t -> (unit, Concepts.Condition.condition) result
  val close : t -> unit
  val accept : t -> connection
  val input : connection -> in_channel
  val output : connection -> out_channel
end
