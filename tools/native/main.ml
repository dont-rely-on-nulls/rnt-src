(* Starts a subsystem built on librnt, hands it \[name] as its root, and
   serves it until it leaves. An interrupt unplugs it, so its stopping
   body runs before it does.

   dune exec ./tools/native/main.exe -- <name> <program> [arguments] *)

open Rnt
module Librnt = Subsystem.Native.Librnt

let ( let* ) = Result.bind

let run name program arguments root =
  let own = Kernel.Namespace.make () in
  let* _ = Kernel.Path.update root Kernel.Path.this name None (Some own) in
  let* subsystem = Kernel.Path.lookup root Kernel.Path.(name @/ this) in
  Protocols.Handle.releasing subsystem (fun () ->
      let* session = Librnt.spawn ~root program arguments in
      Sys.set_signal Sys.sigint (Sys.Signal_handle (fun _ -> Librnt.unplug session));
      let* status = Librnt.serve session subsystem in
      match status with
      | Unix.WEXITED 0 -> Ok ()
      | Unix.WEXITED code -> Ok (Printf.eprintf "%s exited with %d\n" program code)
      | Unix.WSIGNALED signal | Unix.WSTOPPED signal ->
          Ok (Printf.eprintf "%s was stopped by signal %d\n" program signal) )

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  match Array.to_list Sys.argv with
  | _ :: name :: program :: arguments -> (
      let root = Kernel.Namespace.make () in
      match Protocols.Handle.releasing root (fun () -> run name program arguments root) with
      | Ok () -> ()
      | Error c -> prerr_endline (Concepts.Condition.to_string_hum c); exit 1 )
  | _ -> prerr_endline "usage: main.exe <name> <program> [arguments]"; exit 2
