open Object_system

module Error = struct
  open Concepts.Condition

  let not_a_drive name =
    condition "not-a-drive" "A drive is named by one uppercase letter"
      ("name" |=| Concepts.Value.String name)
end

let letter name = String.length name = 1 && name.[0] >= 'A' && name.[0] <= 'Z'

module Make (S : Abstract.Storage.STORAGE) = struct
  module BM = Object_system.Branches.BranchManager.Make (S)
  module B = Object_system.Branches.Branch.Make (S)

  let mount root name conn =
    let open Utilities.Result in
    let* () = if letter name then Ok () else Error (Error.not_a_drive name) in
    let* branch = BM.make ~root conn "rnt-head" in
    let* master = Path.find branch Path.("master" @/ this) in
    let* () =
      match master with
      | Some head -> Ok (Protocols.Handle.release head)
      | None ->
          let* empty = B.make conn in
          Protocols.Handle.releasing empty (fun () -> ObjectManager.bind branch ("master", empty))
    in
    let* system = Path.lookup root Path.("system" @/ this) in
    Protocols.Handle.releasing system (fun () ->
        let* drive = ObjectManager.namespace ["branch", branch] in
        match ObjectManager.bind system (name, drive) with
        | Ok () -> Ok ()
        | Error e -> Protocols.Handle.release drive; Error e )
end
