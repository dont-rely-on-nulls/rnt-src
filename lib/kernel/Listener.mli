module Make (T : Abstract.Transport.TRANSPORT) : sig
  val listen : (in_channel -> out_channel -> unit) -> T.t -> until:Unix.file_descr -> unit
end
