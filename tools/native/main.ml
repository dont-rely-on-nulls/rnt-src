open Rnt
module Librnt = Subsystem.Native.Librnt

let ( let* ) = Result.bind

let report program = function
  | Librnt.Exited 0 -> ()
  | Librnt.Exited code -> Printf.eprintf "%s exited with %d\n" program code
  | Librnt.Signaled signal -> Printf.eprintf "%s was stopped by signal %d\n" program signal

let run name program arguments root session =
  let* link = Librnt.spawn ~root ~session name program arguments in
  Sys.set_signal Sys.sigint (Sys.Signal_handle (fun _ -> Librnt.unplug link));
  let ending, served = Librnt.serve link in
  report program ending; served

let () =
  if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  match Array.to_list Sys.argv with
  | _ :: name :: program :: arguments -> (
      let root = Kernel.Namespace.make () and session = Kernel.Session.ephemeral () in
      match
        Protocols.Handle.releasing root (fun () ->
            Protocols.Handle.releasing session (fun () -> run name program arguments root session) )
      with
      | Ok () -> ()
      | Error c ->
          prerr_endline (Concepts.Condition.to_string_hum c);
          exit 1 )
  | _ ->
      prerr_endline "usage: main.exe <name> <program> [arguments]";
      exit 2
