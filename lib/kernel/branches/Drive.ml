open Object_system

module Error = struct
  open Concepts.Condition

  let not_a_drive name =
    condition "not-a-drive" "A drive is named by one uppercase letter"
      ("name" |=| Concepts.Value.String name)
end

let letter name = String.length name = 1 && name.[0] >= 'A' && name.[0] <= 'Z'

module Make (S : Abstract.Storage.STORAGE) = struct
  module BM = BranchManager.Make (S)
  module B = Branch.Make (S)

  let mount root name conn =
    let open Utilities.Result in
    let* () = if letter name then Ok () else Error (Error.not_a_drive name) in
    let* branch = BM.make ~root conn "rnt-head" in
    let* master = Naming.Path.find branch Naming.Path.("master" @/ this) in
    let* () =
      match master with
      | Some head -> Ok (Handle.release head)
      | None ->
          let* empty = B.make conn in
          Handle.releasing empty (fun () -> Naming.ObjectManager.bind branch ("master", empty))
    in
    let* system = Naming.Path.lookup root Naming.Path.("system" @/ this) in
    Handle.releasing system (fun () ->
        let* drive = Naming.ObjectManager.namespace ["branch", branch] in
        match Naming.ObjectManager.bind system (name, drive) with
        | Ok () -> Ok ()
        | Error e -> Handle.release drive; Error e )
end
