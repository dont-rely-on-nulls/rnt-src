open Object_system
open Execution

let within (module Manager : Abstract.ProcessManager.PROCESS_MANAGER) session =
  let module Scoped = struct
    let spawn entry =
      ProcessManager.spawn_with
        (module Manager)
        [Handle.from session]
        (fun handles ~stop ->
          match handles with
          | [session] -> Session.within session (fun () -> entry ~stop)
          | _ -> assert false )
  end in
  (module Scoped : Abstract.ProcessManager.PROCESS_MANAGER)
