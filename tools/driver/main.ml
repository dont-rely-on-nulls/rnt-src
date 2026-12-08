(* Boots a BEAM node on a directory of .beam images (Karuta's runtime
   plus compiled modules), lets their rnt_init/0 register programs, and
   reads each of them back through the kernel.

   dune exec ./tools/driver/main.exe -- <image directory> *)

open Rnt
module Beam = Subsystem.Karuta.Beam

let ( let* ) = Result.bind
let program = Kernel.Path.("karuta" @/ "program" @/ this)

let mount_fol root =
  let evaluators = Kernel.Namespace.make () and system = Kernel.Namespace.make () in
  let* _ =
    Kernel.Path.update evaluators Kernel.Path.this "fol" None (Some (Evaluators.FOL.make ()))
  in
  let* _ = Kernel.Path.update system Kernel.Path.this "evaluator" None (Some evaluators) in
  let* _ = Kernel.Path.update root Kernel.Path.this "system" None (Some system) in
  Ok ()

let print title relation =
  Protocols.Handle.releasing relation (fun () ->
      let* _, tuples = Protocols.Relation.read relation in
      Printf.printf "%s\n" title;
      List.iter
        (fun {Concepts.Tuple.type_; attributes} ->
          Printf.printf "  %s {%s}\n" type_
            ( BatMap.String.bindings attributes
            |> List.map (fun (k, v) -> k ^ " = " ^ Concepts.Value.to_string v)
            |> String.concat ", " ) )
        tuples;
      Ok () )

let invoke root name =
  let* found = Kernel.Path.lookup root Kernel.Path.("karuta" @/ "program" @/ name @/ this) in
  let* relation =
    Protocols.Handle.releasing found (fun () ->
        let* executable = Protocols.Executable.require found in
        Protocols.Executable.invoke executable [] ~within:root )
  in
  print ("\\karuta\\program\\" ^ name ^ ":") relation

let run directory root =
  let* () = mount_fol root in
  (* Boots erl on the images; the handshake runs every rnt_init/0. *)
  let* () = Beam.register root [directory] in
  let* listing = Kernel.Path.lookup root program in
  let* names =
    Protocols.Handle.releasing listing (fun () ->
        Result.bind
          (Protocols.Handle.require Protocols.Directory.from listing)
          Protocols.Directory.list )
  in
  let names = BatFingerTree.to_list names in
  Printf.printf "\\karuta\\program holds: %s\n" (String.concat ", " names);
  Utilities.List.foldm_left (fun () -> invoke root) () names

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let root = Kernel.Namespace.make () in
  let outcome = Protocols.Handle.releasing root (fun () -> run Sys.argv.(1) root) in
  match outcome with
  | Ok () -> ()
  | Error c ->
      prerr_endline (Concepts.Condition.to_string_hum c);
      exit 1
