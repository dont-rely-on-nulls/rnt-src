module Error = struct
  open Concepts.Condition

  let failed e backtrace =
    condition "process-failed" "The process's program raised an exception"
      ("exception" |=| Concepts.Value.String (Printexc.to_string e)
       & "backtrace" |=| Concepts.Value.String (Printexc.raw_backtrace_to_string backtrace))
end

type signal = { lock: Mutex.t; readable: Unix.file_descr; writable: Unix.file_descr; open_: bool Atomic.t }

let signal () =
  let readable, writable = Unix.pipe ~cloexec:true () in
  { lock = Mutex.create (); readable; writable; open_ = Atomic.make true }

let raise_signal { lock; writable; open_; _ } =
  Mutex.protect lock (fun () ->
      if Atomic.exchange open_ false then ignore (Unix.write_substring writable "s" 0 1))

let close_signal { lock; readable; writable; open_ } =
  Mutex.protect lock (fun () ->
      Atomic.set open_ false;
      Unix.close readable;
      Unix.close writable)

class process thread signal (exit : Protocols.Process.outcome option Atomic.t) =
  object (self)
    inherit Lifecycle.counted
    inherit Identity.of_id
    method to_string = "process"
    method protocols = [Protocols.Process.make self]
    method destroy = ()
    method stop = raise_signal signal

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
  let signal = signal () in
  let run () =
    match program ~stop:signal.readable with
    | () -> close_signal signal; Atomic.set exit (Some Protocols.Process.Returned)
    | exception e ->
       let backtrace = Printexc.get_raw_backtrace () in
       close_signal signal;
       Atomic.set exit (Some (Protocols.Process.Failed (Error.failed e backtrace)));
       Printexc.raise_with_backtrace e backtrace
  in
  Protocols.Handle.make (new process (Thread.create run ()) signal exit)
