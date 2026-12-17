open Object_system
open Protocols

let entry_point executable inputs ~within ~consume ~stop =
  let open Utilities.Result in
  let* result = Executable.invoke executable inputs ~within in
  Protocols.Handle.releasing result (fun () -> consume ~stop result)

let spawn manager executable inputs ~within ~consume =
  ProcessManager.spawn_with manager (Protocols.Handle.from executable :: within :: inputs)
    (fun handles ~stop ->
      match handles with
      | program :: within :: inputs ->
          let open Utilities.Result in
          let* executable = Executable.require program in
          entry_point executable inputs ~within ~consume ~stop
      | _ -> assert false )
