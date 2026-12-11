open Rnt

module Make (S : Abstract.Storage.STORAGE) (C : Helpers.Storage.CONFIGURATOR) = struct
  open Alcotest
  module H = Helpers.Storage.Make (S) (C)
  module I = Rnt.Kernel.Initialization.Make (S)
  module B = Rnt.Kernel.Branch.Make (S)
  module M = Rnt.Kernel.Multigroup.Make (S)
  module Session = Rnt.Kernel.Session.Make (S)

  let address handle =
    let open Utilities.Result in
    let* addressable = Protocols.Handle.require Protocols.Addressable.from handle in
    Ok (Protocols.Addressable.address addressable)

  let finds root path = Rnt.Kernel.Path.lookup root path |> Result.is_ok

  let pin_and_follow conn =
    let before, after, unchanged, pinned, refused =
      begin
        let open Utilities.Result in
        let open Rnt.Kernel.Path in
        let* root = Rnt.Kernel.Initialization.system () in
        let* () = I.drive root "A" conn in
        let* branch = B.make conn in
        let* _ = update root ("system" @/ "A" @/ "branch" @/ this) "client" None (Some branch) in
        let* tip = address branch in
        let session = Session.make conn {Protocols.Session.snapshot= tip} in
        let* _ =
          update root ("system" @/ "session" @/ this) "client" None (Protocols.Handle.copy session)
        in
        let library =
          "system" @/ "session" @/ "client" @/ "branch" @/ "multigroup" @/ "library" @/ this
        in
        let before = finds root library in
        let* multigroup = M.make conn in
        let* branch' = assoc branch ("multigroup" @/ this) "library" (Some multigroup) in
        let* _ = update root ("system" @/ "A" @/ "branch" @/ this) "client" (Some branch) (Some branch') in
        let unchanged = finds root library in
        let* tip' = address branch' in
        let* interface = Protocols.Handle.require Protocols.Session.from session in
        Protocols.Session.pin interface {Protocols.Session.snapshot= tip'};
        let after = finds root library in
        let* pinned =
          lookup root ("system" @/ "session" @/ "client" @/ "branch" @/ this) |>> address
        in
        let refused =
          assoc session ("branch" @/ "multigroup" @/ this) "other" (Some multigroup)
          |> Result.is_error
        in
        Ok (before, after, unchanged, Concepts.Hash.hash_equals pinned tip', refused)
      end
      |> Helpers.condition_as_failure
    in
    check bool "the pinned state lacks the multigroup" false before;
    check bool "advancing the branch leaves the session pinned" false unchanged;
    check bool "re-pinning exposes the multigroup" true after;
    check bool "the session reconstructs the pinned branch" true pinned;
    check bool "the session refuses derivation through it" true refused

  let suite =
    ( "kernel/session",
      [test_case "pin-and-follow" `Quick (H.with_connection pin_and_follow "session-test")] )
end

module LMDB = Make (Rnt.Backend.Storage.LMDB) (Helpers.Storage.LMDB_Configurator)

module Ephemeral = struct
  open Alcotest

  let tracked () =
    let destroyed = ref false in
    let handle =
      Protocols.Handle.make
        object
          inherit Rnt.Kernel.Lifecycle.counted
          inherit Rnt.Kernel.Identity.of_id
          method to_string = "tracked"
          method protocols : Protocols.Handle.protocol list = []
          method destroy = destroyed := true
        end
    in
    handle, destroyed

  let session () =
    let session = Rnt.Kernel.Session.ephemeral () in
    match Protocols.Session.from session with
    | Some interface -> session, interface
    | None -> fail "an ephemeral session speaks the session protocol"

  let pins () =
    let session, interface = session () in
    let unpinned = Protocols.Session.state interface in
    let snapshot = Concepts.Hash.hash_of_int 1 in
    Protocols.Session.pin interface {Protocols.Session.snapshot};
    let pinned = Protocols.Session.state interface in
    Protocols.Handle.release session;
    check bool "nothing is pinned at first" true (Option.is_none unpinned);
    check bool "the pinned snapshot is the state" true
      (Option.fold ~none:false
         ~some:(fun {Protocols.Session.snapshot= s} -> Concepts.Hash.hash_equals s snapshot)
         pinned )

  let places () =
    let session, interface = session () in
    let first, first_destroyed = tracked () and second, second_destroyed = tracked () in
    Protocols.Session.place interface "space" (Some first);
    Protocols.Session.place interface "space" (Some second);
    let replaced = !first_destroyed and kept = not !second_destroyed in
    Protocols.Handle.release session;
    check bool "placing over a space releases it" true replaced;
    check bool "the placed space is kept" true kept;
    check bool "releasing the session releases its spaces" true !second_destroyed

  let borrows () =
    let space, _ = tracked () in
    let borrow = Protocols.Handle.borrow space in
    let alive = borrow () in
    Option.iter Protocols.Handle.release alive;
    Protocols.Handle.release space;
    check bool "a live object lends a handle" true (Option.is_some alive);
    check bool "a released object lends nothing" true (Option.is_none (borrow ()))

  let within () =
    let session, _ = session () in
    let outside = Rnt.Kernel.Session.current () in
    let inside = Rnt.Kernel.Session.within session Rnt.Kernel.Session.current in
    let same = Option.fold ~none:false ~some:(fun h -> Protocols.Handle.equal h session) inside in
    Protocols.Handle.release session;
    check bool "no session outside" true (Option.is_none outside);
    check bool "the session inside" true same

  let suite =
    ( "kernel/ephemeral-session",
      [ test_case "pins" `Quick pins;
        test_case "places-and-releases-spaces" `Quick places;
        test_case "borrows-only-while-alive" `Quick borrows;
        test_case "within-names-the-session" `Quick within ] )
end

let suites () = [LMDB.suite; Ephemeral.suite]
