(** Thread-backed processes. The entry point receives a signal that
    becomes ready when asked to stop and must then finish. *)
module Make (_ : Abstract.Stop.SOURCE) : Abstract.ProcessManager.PROCESS_MANAGER
