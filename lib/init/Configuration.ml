module Error = struct
  open Concepts.Condition

  let unknown_module name =
    condition "unknown-module"
      "The configuration specifies a module that is not known to the system"
      ("name" |=| Concepts.Value.String name)
end

module Process = Kernel.Object_system.Process.Make (Backend.Stop.FileDescriptor)
module Supervisor = Supervision.Make (Process)
module TCP = Listeners.Transport (Backend.Transport.TCP)
module UnixDomain = Listeners.Transport (Backend.Transport.UnixDomain)
module LMDB = Store.Make (Backend.Storage.LMDB)

let builders =
  BatMap.of_seq
    (List.to_seq
       [ TCP.builder "transport/tcp";
         UnixDomain.builder "transport/unix";
         LMDB.builder "storage/lmdb" ] )

let component_of_form form =
  let open Utilities.Result in
  let open Concepts.Configuration in
  let* name = tag_of form in
  let* build =
    BatMap.find_opt name builders |> Option.to_result ~none:(Error.unknown_module name)
  in
  as_dictionary name form |>> build

let make_prelude handler =
  let open Utilities.Result in
  let* root = Kernel.Object_system.ObjectManager.create () in
  let listener = Listeners.make ~supervisor:Supervisor.provision ~handler in
  let supervisor = Supervisor.make ~root in
  Ok
    (BatFingerTree.of_list
       [listener; Component.entry (Registry.make root); Component.entry supervisor] )

let prepare ~handler t =
  let open Utilities.Result in
  let* forms = Concepts.Configuration.as_forms "system" t in
  let* configured =
    BatFingerTree.of_list forms
    |> BatFingerTree.map component_of_form
    |> Utilities.FingerTree.sequence
  in
  let* prelude = make_prelude handler in
  Ok (BatFingerTree.append configured prelude)
