type entry_point = stop:Abstract.Stop.t -> (unit, Concepts.Condition.condition) result
type process = Protocols.Process.t Protocols.Handle.interface

module type PROCESS_MANAGER = sig
  val spawn : entry_point -> (process, Concepts.Condition.condition) result
end

module Error = struct
  open Concepts.Condition

  let failed e backtrace =
    condition "process-failed" "The process's program raised an exception"
      ( "exception" |=| Concepts.Value.String (Printexc.to_string e)
      & "backtrace" |=| Concepts.Value.String (Printexc.raw_backtrace_to_string backtrace) )
end

class thread_process thread request_stop (exit : Protocols.Process.outcome option Atomic.t) =
  object (self)
    inherit Management.Lifecycle.counted
    inherit Management.Identity.of_id
    method to_string = "process"
    method protocols = [Protocols.Process.make self]
    method destroy = ()
    method stop = request_stop ()

    method state : Protocols.Process.state =
      match Atomic.get exit with None -> Running | Some outcome -> Exited outcome

    method wait =
      Thread.join thread;
      match Atomic.get exit with
      | Some outcome -> outcome
      | None ->
          invalid_arg
            (Printf.sprintf "Process.wait: thread %d ended without an outcome" (Thread.id thread))
  end

module Make (Stop : Abstract.Stop.SOURCE) = struct
  let launch program =
    let exit = Atomic.make None in
    let signal = Stop.create () in
    let run () =
      let outcome =
        match program ~stop:(Stop.token signal) with
        | Ok () -> Protocols.Process.Returned
        | Error e -> Protocols.Process.Failed e
        | exception e -> Protocols.Process.Failed (Error.failed e (Printexc.get_raw_backtrace ()))
      in
      Stop.release signal; Atomic.set exit (Some outcome)
    in
    let thread =
      match Thread.create run () with
      | thread -> thread
      | exception e -> Stop.release signal; raise e
    in
    Protocols.Handle.make (new thread_process thread (fun () -> Stop.request signal) exit)

  let spawn program =
    match launch program with
    | handle -> Protocols.Process.require handle
    | exception ((Unix.Unix_error _ | Sys_error _) as e) ->
        let open Concepts.Condition in
        Error
          (condition "process-start-failed" "Could not start a process"
             ("exception" |=| Concepts.Value.String (Printexc.to_string e)) )
end
