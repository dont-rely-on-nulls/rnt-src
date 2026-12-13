(** run a program in a new thread, as a process object; [stop] becomes
    readable once the process is asked to stop, and the program is
    expected to finish then *)
val spawn : (stop:Unix.file_descr -> unit) -> Protocols.Handle.t
