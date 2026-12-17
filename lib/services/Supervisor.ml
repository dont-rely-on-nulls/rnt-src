open Kernel.Object_system
open Kernel.Execution

module Make (Manager : Kernel.Object_system.Process.PROCESS_MANAGER) = struct
  let start ~root services =
    let open Utilities.Result in
    let cleanup = ref [] in
    let workers = ref BatFingerTree.empty in
    let on_release f = cleanup := f :: !cleanup in
    let own handle =
      on_release (fun () -> Protocols.Handle.release handle);
      handle
    in
    let shutdown () =
      BatFingerTree.iter Protocols.Process.stop !workers;
      BatFingerTree.iter (fun p -> ignore (Protocols.Process.wait p)) !workers;
      List.iter (fun release -> release ()) !cleanup
    in
    let register directory service =
      let members = own (Namespace.make ()) in
      let* withdraw = ObjectManager.publish directory service.Service.name members in
      on_release withdraw;
      Ok (members, service.workers)
    in
    let launch directory members () entry =
      let* p = Manager.spawn entry in
      workers := BatFingerTree.snoc !workers p;
      on_release (fun () -> Protocols.Handle.release (Protocols.Handle.from p));
      let* withdraw = ProcessManager.register directory p in
      on_release withdraw;
      let* unlink = ProcessManager.register members p in
      on_release unlink; Ok ()
    in
    let activate () =
      let* directory = ObjectManager.services root |> Result.map own in
      let* processes = ObjectManager.processes root |> Result.map own in
      let* registrations =
        Utilities.FingerTree.foldm_left
          (fun acc service ->
            let* registration = register directory service in
            Ok (BatFingerTree.snoc acc registration) )
          BatFingerTree.empty services
      in
      Utilities.FingerTree.foldm_left
        (fun () (members, entries) ->
          Utilities.FingerTree.foldm_left (launch processes members) () entries )
        () registrations
    in
    match activate () with
    | Ok () -> Ok shutdown
    | Error e -> shutdown (); Error e
    | exception e -> shutdown (); raise e
end
