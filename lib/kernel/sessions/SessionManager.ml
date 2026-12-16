open Execution
open Object_system

let within (module Manager : Abstract.ProcessManager.PROCESS_MANAGER) session =
  let module Scoped = struct
    let spawn entry =
      ProcessManager.spawn_with
        (module Manager)
        [Protocols.Handle.from session]
        (fun handles ~stop ->
          match handles with
          | [session] -> Object_system.Sessions.Session.within session (fun () -> entry ~stop)
          | _ -> assert false )
  end in
  (module Scoped : Abstract.ProcessManager.PROCESS_MANAGER)
