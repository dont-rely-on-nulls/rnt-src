(** A borrowed stop signal valid for the duration of a process entry point. *)
type t = {
  requested: unit -> bool;
  await: unit -> unit;
  readable: Unix.file_descr -> bool;
}

module type SOURCE = sig
  type source

  val create : unit -> source
  val token : source -> t

  (** Signal once. Repeated requests are safe, including after release. *)
  val request : source -> unit

  (** Release once after all users of the borrowed token have finished. *)
  val release : source -> unit
end
