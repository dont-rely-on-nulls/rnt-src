module type ADDRESS = Concepts.Configuration.CONFIGURABLE with type configuration = Unix.sockaddr

module type TRANSPORT = sig
  include Concepts.Configuration.CONFIGURABLE

  type t
  type connection

  val create : configuration -> t
  val listen : t -> unit
  val accept : t -> connection
  val input : connection -> in_channel
  val output : connection -> out_channel
end
