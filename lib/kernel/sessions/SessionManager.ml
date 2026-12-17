open Object_system
open Execution

let within (module Manager : Object_system.Process.PROCESS_MANAGER) session =
  let module Scoped = struct
    let spawn entry =
      ProcessManager.spawn_with
        (module Manager)
        [Protocols.Handle.from session]
        (fun handles ~stop ->
          match handles with
          | [session] -> Session.within session (fun () -> entry ~stop)
          | _ -> assert false )
  end in
  (module Scoped : Object_system.Process.PROCESS_MANAGER)
