open Rnt.Kernel.Object_system
open Rnt

module Make (S : Abstract.Storage.STORAGE) (C : Helpers.Storage.CONFIGURATOR) = struct
  open Alcotest
  module H = Helpers.Storage.Make (S) (C)
  module Drive = Kernel.Branches.Drive.Make (S)
  module B = Kernel.Object_system.Branches.Branch.Make (S)
  module M = Kernel.Object_system.Branches.Multigroup.Make (S)
  module E = Kernel.Object_system.Relations.EphemeralRelation.Make (S)

  let book =
    Kernel.Object_system.Path.(
      "multigroup" @/ "library" @/ "schema" @/ "default" @/ "relation" @/ "book" @/ this )

  let shelf =
    Kernel.Object_system.Path.(
      "multigroup" @/ "library" @/ "schema" @/ "default" @/ "relation" @/ "shelf" @/ this )

  let stacks = Kernel.Object_system.Path.("system" @/ "A" @/ "branch" @/ "stacks" @/ this)

  let titled title =
    { Concepts.Tuple.type_= "book";
      attributes=
        BatMap.String.of_list
          ["title", Concepts.Value.String title; "author", Concepts.Value.String "Date"] }

  let run conn =
    let open Utilities.Result in
    begin
      let* root =
        Kernel.Object_system.ObjectManager.create ~evaluators:["fol", Evaluators.FOL.make ()] ()
      in
      let* () = Drive.mount root "A" conn in
      let* relation = H.relation conn ["title"; "author"] [titled "SQL and Relational Theory"] in
      let* stored =
        E.persist conn ~name:"shelf"
          Evaluators.FOL.(program (Project (Base book, BatFingerTree.singleton "title")))
          (BatMap.String.singleton "title" {Protocols.Schematics.domain= "string"; provenance= []})
      in
      let* multigroup = M.make conn in
      let relations = Kernel.Object_system.Path.("schema" @/ "default" @/ "relation" @/ this) in
      let* multigroup =
        Kernel.Object_system.Path.assoc_all multigroup
          [relations, "book", Some relation; relations, "shelf", Some stored]
      in
      let* branch = B.make conn in
      let* branch' =
        Kernel.Object_system.Path.(assoc branch ("multigroup" @/ this) "library" (Some multigroup))
      in
      Kernel.Object_system.Path.(
        update root ("system" @/ "A" @/ "branch" @/ this) "stacks" None (Some branch') )
    end
    |> Helpers.condition_as_failure
    |> ignore;
    let attributes, shelved =
      begin
        let* root =
          Kernel.Object_system.ObjectManager.create ~evaluators:["fol", Evaluators.FOL.make ()] ()
        in
        let* () = Drive.mount root "A" conn in
        let* branch = Kernel.Object_system.Path.lookup root stacks in
        let* _ = Kernel.Object_system.Path.lookup branch book in
        let* plan = Evaluators.FOL.(instantiate branch (Base shelf)) in
        let* description = Evaluators.FOL.describe plan in
        let* stored = Kernel.Object_system.Path.lookup branch shelf in
        let* shelved = Helpers.titles stored in
        Ok (BatMap.String.keys description |> BatList.of_enum, shelved)
      end
      |> Helpers.condition_as_failure
    in
    check (list string) "the stored program reads the book it was defined over" ["title"] attributes;
    check (list Helpers.value) "read through the branch, the stored program runs"
      [Concepts.Value.String "SQL and Relational Theory"]
      shelved

  let isolated_mount conn =
    let module Component = Init.Component in
    let root = Helpers.condition_as_failure (Kernel.Object_system.ObjectManager.create ()) in
    let other = Helpers.condition_as_failure (Kernel.Object_system.ObjectManager.create ()) in
    Protocols.Handle.releasing other (fun () ->
        let borrow = Protocols.Handle.borrow root in
        let path = Kernel.Object_system.Path.("system" @/ "A" @/ this) in
        let register directory =
          let open Utilities.Result in
          let* () = Drive.mount directory "A" conn in
          let* drive = Kernel.Object_system.Path.lookup directory path in
          Protocols.Handle.release drive; Drive.mount directory "A" conn
        in
        let source =
          Component.component ~provides:(Component.provides "drives")
            ~extends:
              (BatFingerTree.singleton
                 (Component.extends Init.Registry.provision (fun () -> Ok register)) )
            ()
        in
        let entries =
          BatFingerTree.of_list [Component.entry source; Component.entry (Init.Registry.make root)]
        in
        Helpers.refuses "duplicate mount" "name-taken" (Component.instantiate entries);
        check bool "rolled back registry" true (Option.is_none (borrow ()));
        let found = Helpers.condition_as_failure (Kernel.Object_system.Path.find other path) in
        Option.iter Protocols.Handle.release found;
        check bool "independent registry" true (Option.is_none found) )

  let suite =
    ( "registration",
      [ test_case "register-and-lookup" `Quick (H.with_connection run "registration-test");
        test_case "isolated-mount" `Quick (H.with_connection isolated_mount "isolated-mount") ] )
end

module LMDB = Make (Rnt.Backend.Storage.LMDB) (Helpers.Storage.LMDB_Configurator)

let configured_system () =
  let module N = Kernel.Object_system in
  let module C = Init.Component in
  Helpers.with_temporary_directory "configured-drive" (fun path ->
      let boot name =
        let term =
          Concepts.Configuration.term_of_sexp
            (Sexplib.Sexp.of_string
               (Printf.sprintf "(system (storage/lmdb (drive %s) (path %S)))" name path) )
        in
        Result.bind (Init.Configuration.prepare ~handler:(fun _ _ -> ()) term) C.instantiate
      in
      Helpers.refuses "invalid drive" "not-a-drive" (boot "invalid");
      let inspect () =
        let system = Helpers.condition_as_failure (boot "A") in
        let root = C.find Init.Registry.provision system |> Option.get in
        let borrow = Protocols.Handle.borrow root in
        Fun.protect
          ~finally:(fun () -> C.release system)
          (fun () ->
            let lookup path = Helpers.condition_as_failure (N.Path.lookup root path) in
            let head = lookup N.Path.("system" @/ "A" @/ "branch" @/ "master" @/ this) in
            Protocols.Handle.releasing head (fun () ->
                Alcotest.(check bool)
                  "master head" true
                  (Option.is_some (Protocols.Addressable.from head)) );
            let service = lookup N.Path.("system" @/ "service" @/ "listener" @/ this) in
            Protocols.Handle.releasing service (fun () ->
                let dir = Protocols.Directory.from service |> Option.get in
                let workers = Protocols.Directory.list dir |> Helpers.condition_as_failure in
                Alcotest.(check int) "no endpoints" 0 (BatFingerTree.size workers) ) );
        Alcotest.(check bool) "registry released" true (Option.is_none (borrow ()))
      in
      inspect (); inspect () )

let suites () =
  [LMDB.suite; "init", [Alcotest.test_case "configured system" `Quick configured_system]]
