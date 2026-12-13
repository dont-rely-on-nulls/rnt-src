module Error = struct
  open Concepts.Condition

  let failed e backtrace =
    condition "process-failed" "The process's program raised an exception"
      ("exception" |=| Concepts.Value.String (Printexc.to_string e)
       & "backtrace" |=| Concepts.Value.String (Printexc.raw_backtrace_to_string backtrace))
end

class process thread (exit : Protocols.Process.outcome option Atomic.t) =
  object (self)
    inherit Lifecycle.counted
    inherit Identity.of_id
    method to_string = "process"
    method protocols = [Protocols.Process.make self]
    method destroy = ()

    method state : Protocols.Process.state =
      match Atomic.get exit with
      | None -> Running
      | Some outcome -> Exited outcome

    method wait =
      Thread.join thread;
      match Atomic.get exit with
      | Some outcome -> outcome
      | None -> invalid_arg (Printf.sprintf "Process.wait: thread %d ended without an outcome" (Thread.id thread))
  end

let spawn program =
  let exit = Atomic.make None in
  let run () =
    match program () with
    | () -> Atomic.set exit (Some Protocols.Process.Returned)
    | exception e ->
       let backtrace = Printexc.get_raw_backtrace () in
       Atomic.set exit (Some (Protocols.Process.Failed (Error.failed e backtrace)));
       Printexc.raise_with_backtrace e backtrace
  in
  Protocols.Handle.make (new process (Thread.create run ()) exit)
