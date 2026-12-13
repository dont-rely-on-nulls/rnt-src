(** run a program in a new thread, as a process object *)
val spawn : (unit -> unit) -> Protocols.Handle.t
