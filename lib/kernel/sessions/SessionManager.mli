open Object_system

(** Bind a session explicitly at spawn time. The returned manager borrows
    the supplied interface. Each worker receives its own session reference. *)
val within :
  (module Abstract.ProcessManager.PROCESS_MANAGER) ->
  Protocols.Session.t Protocols.Handle.interface ->
  (module Abstract.ProcessManager.PROCESS_MANAGER)
