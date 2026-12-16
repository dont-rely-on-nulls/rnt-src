open Rnt.Kernel.Object_system
open Rnt
open Alcotest
open Protocols
module C = Rnt.Init.Component
module Native = Rnt.Kernel.Object_system.Execution.Process.Make (Backend.UnixStop)

let exercise fail_at count =
  let events = ref [] in
  let log event = events := event :: !events in
  let module Manager = struct
    let next = ref 0

    let spawn _ =
      incr next;
      let id = string_of_int !next in
      log ("spawn " ^ id);
      if Some !next = fail_at then
        Error Concepts.Condition.(condition "refused" "Spawn refused" empty)
      else
        Protocols.Handle.make
          object (self)
            inherit Management.Lifecycle.counted
            inherit Management.Identity.of_id
            method to_string = id
            method protocols = [Process.make self]
            method state = Process.Running
            method stop = log ("stop " ^ id)

            method wait =
              log ("wait " ^ id);
              Process.Returned

            method destroy = log ("release " ^ id)
          end
        |> Process.require
  end in
  let module S = Rnt.Init.Supervision.Make (Manager) in
  let root = Rnt.Kernel.Object_system.ObjectManager.create () |> Result.get_ok in
  let workers = List.init count (fun _ ~stop:_ -> Ok ()) |> BatFingerTree.of_list in
  let source =
    C.component ~provides:(C.provides "source")
      ~extends:
        (BatFingerTree.singleton
           (C.extends S.provision (fun () -> Ok Services.Service.{name= "test"; workers})) )
      ~release:(fun () -> log "source released")
      ()
  in
  let system = C.instantiate (BatFingerTree.of_list [C.entry (S.make ~root); C.entry source]) in
  ( match system with
  | Error e ->
      check (option string) "failure" (Some "refused") (Some (Concepts.Condition.name e));
      check bool "expected failure" true (Option.is_some fail_at)
  | Ok entries ->
      C.release entries;
      check bool "expected success" true (Option.is_none fail_at) );
  Protocols.Handle.release root; List.rev !events

let shutdown () =
  check (list string) "empty" ["source released"] (exercise None 0);
  check (list string) "signal everyone before waiting"
    [ "spawn 1";
      "spawn 2";
      "stop 1";
      "stop 2";
      "wait 1";
      "wait 2";
      "release 2";
      "release 1";
      "source released" ]
    (exercise None 2)

let rollback () =
  check (list string) "partial startup"
    ["spawn 1"; "spawn 2"; "stop 1"; "wait 1"; "release 1"; "source released"]
    (exercise (Some 2) 3)

let native () =
  let observed = Atomic.make false in
  let service ~stop =
    stop.Abstract.Stop.await ();
    Atomic.set observed (stop.Abstract.Stop.requested ());
    Ok ()
  in
  let p = Native.spawn service |> Result.get_ok in
  Protocols.Handle.releasing (Protocols.Handle.from p) (fun () ->
      Process.stop p;
      check bool "returned" true (Process.wait p = Process.Returned);
      check bool "observed stop" true (Atomic.get observed);
      check bool "exited" true (Process.state p = Process.Exited Process.Returned) )

let invocation () =
  let module K = Rnt.Kernel in
  let module E = K.Execution in
  let result = K.Object_system.Namespace.make () in
  let borrow = Protocols.Handle.borrow result in
  let program =
    K.Object_system.Prototype.mixture
      [ Executable.make
          object
            method invoke _ ~within:_ = Ok result
          end ]
  in
  Protocols.Handle.releasing program (fun () ->
      let executable = Executable.require program |> Result.get_ok in
      let consume ~stop:_ h =
        if Protocols.Handle.equal result h then
          Error Concepts.Condition.(condition "refused" "Consumer refused" empty)
        else Ok ()
      in
      let p =
        E.Invocation.spawn (module Native) executable [] ~within:program ~consume |> Result.get_ok
      in
      Protocols.Handle.releasing (Protocols.Handle.from p) (fun () ->
          match Process.wait p with
          | Process.Failed e -> check string "condition" "refused" (Concepts.Condition.name e)
          | Process.Returned -> fail "consumer error lost" ) );
  check bool "result released" true (Option.is_none (borrow ()))

let reentrant_registration () =
  let module N = Rnt.Kernel.Object_system in
  let directory = N.Namespace.make () in
  let registry = Protocols.Handle.require Registry.from directory |> Result.get_ok in
  let update key reference value =
    Registry.update registry key reference (Some value) |> Result.get_ok
  in
  let armed = ref false in
  let original =
    Protocols.Handle.make
      object
        inherit Management.Lifecycle.counted
        inherit Management.Identity.of_id as identity

        method! hash =
          if !armed then begin
            armed := false;
            check bool "nested registration" true (update "other" None (N.Namespace.make ()))
          end;
          identity#hash

        method protocols = []
        method to_string = "registered"
        method destroy = ()
      end
  in
  let reference = Option.get (Protocols.Handle.copy original) in
  Protocols.Handle.releasing reference (fun () ->
      Protocols.Handle.releasing directory (fun () ->
          check bool "insert" true (update "target" None original);
          armed := true;
          check bool "replace" true (update "target" (Some reference) (N.Namespace.make ()));
          List.iter
            (fun name ->
              let child = N.Path.lookup directory N.Path.(name @/ this) |> Result.get_ok in
              Protocols.Handle.release child )
            ["target"; "other"] ) )

let launch_exception () =
  let module Manager = struct
    let spawn _ = raise Exit
  end in
  let handle = Rnt.Kernel.Object_system.Namespace.make () in
  let borrow = Protocols.Handle.borrow handle in
  Protocols.Handle.releasing handle (fun () ->
      check_raises "failed launch" Exit (fun () ->
          ignore
            (Rnt.Kernel.Execution.ProcessManager.spawn_with
               (module Manager)
               [handle]
               (fun _ ~stop:_ -> Ok ()) ) ) );
  check bool "worker copy released" true (Option.is_none (borrow ()))

let service_identity () =
  let module K = Rnt.Kernel in
  let module N = K.Object_system in
  let module S = Services.Supervisor.Make (Native) in
  let root = Helpers.condition_as_failure (N.ObjectManager.create ()) in
  let service =
    Services.Service.
      { name= "reader";
        workers= BatFingerTree.singleton (fun ~stop -> stop.Abstract.Stop.await (); Ok ()) }
  in
  let services = BatFingerTree.singleton service in
  let lookup path = Helpers.condition_as_failure (N.Path.lookup root path) in
  Protocols.Handle.with_autorelease (fun () ->
      let stop = Helpers.condition_as_failure (S.start ~root services) in
      let directory =
        Protocols.Handle.autorelease (lookup N.Path.("system" @/ "service" @/ "reader" @/ this))
      in
      let names =
        Directory.list (Directory.from directory |> Option.get)
        |> Result.get_ok
        |> BatFingerTree.to_list
      in
      check int "worker count" 1 (List.length names);
      let id = List.hd names in
      let path = N.Path.("system" @/ "process" @/ id @/ this) in
      let worker = Protocols.Handle.autorelease (lookup path) in
      let alias =
        Protocols.Handle.autorelease (N.Path.lookup directory N.Path.(id @/ this) |> Result.get_ok)
      in
      check bool "same worker" true (Protocols.Handle.equal worker alias);
      let process = Process.require worker |> Result.get_ok in
      check string "object identity" id (K.Execution.ProcessManager.name process);
      Helpers.refuses "duplicate service" "name-taken" (S.start ~root services);
      check bool "original still running" true (Process.state process = Process.Running);
      let replacement = N.Namespace.make () in
      let reference = Protocols.Handle.autorelease (Protocols.Handle.copy replacement |> Option.get) in
      check bool "replace registration" true
        ( N.Path.update root
            N.Path.("system" @/ "service" @/ this)
            "reader" (Some directory) (Some replacement)
        |> Result.get_ok );
      stop ();
      check bool "withdrawn" true (Option.is_none (N.Path.find root path |> Result.get_ok));
      let current =
        Protocols.Handle.autorelease (lookup N.Path.("system" @/ "service" @/ "reader" @/ this))
      in
      check bool "replacement survives" true (Protocols.Handle.equal reference current);
      check bool "worker exited" true (Process.state process = Process.Exited Process.Returned) );
  Protocols.Handle.release root

let session_scope () =
  let module K = Rnt.Kernel in
  let module Sessions = K.Sessions in
  let session = K.Object_system.Sessions.Session.ephemeral () in
  let borrow = Protocols.Handle.borrow session in
  let identity = Protocols.Handle.hash session in
  let module Scoped =
    (val Sessions.SessionManager.within (module Native) (Session.from session |> Option.get))
  in
  let observed = Atomic.make false in
  let program ~stop =
    stop.Abstract.Stop.await ();
    let current = K.Object_system.Sessions.Session.current () |> Option.get in
    Atomic.set observed (Concepts.Hash.hash_equals identity (Protocols.Handle.hash current));
    Ok ()
  in
  let p = Scoped.spawn program |> Result.get_ok in
  Protocols.Handle.release session;
  Protocols.Handle.releasing (Protocols.Handle.from p) (fun () ->
      Process.stop p;
      check bool "worker returned" true (Process.wait p = Process.Returned);
      check bool "session visible in worker" true (Atomic.get observed) );
  check bool "session released" true (Option.is_none (borrow ()));
  check bool "caller unchanged" true (Option.is_none (K.Object_system.Sessions.Session.current ()))

let activation_exception () =
  let released = ref false in
  let source =
    C.component ~provides:(C.provides "failure") ~extends:BatFingerTree.empty
      ~start:(fun () -> raise Exit)
      ~release:(fun () -> released := true)
      ()
  in
  check_raises "start failed" Exit (fun () ->
      ignore (C.instantiate (BatFingerTree.singleton (C.entry source))) );
  check bool "release after exception" true !released

let suites () =
  [ ( "kernel/supervisor",
      [ test_case "activation exception" `Quick activation_exception;
        test_case "service identity" `Quick service_identity;
        test_case "session scope" `Quick session_scope;
        test_case "launch exception" `Quick launch_exception;
        test_case "reentrant registration" `Quick reentrant_registration;
        test_case "shutdown" `Quick shutdown;
        test_case "rollback" `Quick rollback;
        test_case "native process" `Quick native;
        test_case "invocation" `Quick invocation ] ) ]
