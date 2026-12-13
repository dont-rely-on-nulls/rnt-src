module Error = struct
  open Concepts.Condition

  let unknown_module name = condition "unknown-module" "The configuration specifies a module that is not known to the system"
                              ("name" |=| Concepts.Value.String name)
end

(* TODO: none of this should be here *)

module type COMPONENT_BUILDER = sig
  type t
  type extension

  val provision : (t, extension) Component.provision
  val make : Concepts.Configuration.dictionary -> ((t, extension) Component.component, Concepts.Condition.condition) result
end

module Supervisor : sig
  include COMPONENT_BUILDER

  val daemon : (stop:Unix.file_descr -> unit) BatFingerTree.t -> extension
end = struct
  open Component

  type status = Stopped | Started of Protocols.Handle.t

  type daemon = { entry_point: stop:Unix.file_descr -> unit;
                  status: status }

  type extension = Daemon: (stop:Unix.file_descr -> unit) BatFingerTree.t -> extension
  type t = daemon BatFingerTree.t

  let daemon d = Daemon d

  let provision = provides "supervisor"

  let daemon_for f = { entry_point = f; status = Stopped }

  let run d =
    (* TODO: move this to a process manager, which should be the same thing as the one mounted at \system\daemon *)
    (* This should just be an interface to that, rather than having any logic by itself *)
    match d.status with
    | Started _ -> d
    | Stopped -> { d with status = Started (Process.spawn d.entry_point) }

  let start ds = Ok (BatFingerTree.map run ds)

  let stop d =
    match d.status with
    | Stopped -> d
    | Started h ->
       Protocols.Handle.releasing h (fun () ->
           Protocols.Process.require h
           |> Result.iter (fun p -> Protocols.Process.stop p; ignore (Protocols.Process.wait p)));
       { d with status = Stopped }

  let release = BatFingerTree.iter (fun d -> ignore (stop d))

  let rec supervisor ds =
    component
      ~provides:provision
      (* TODO: extend the root with the daemons, at \system\daemon\<> *)
      ~extends:BatFingerTree.empty
      ~mount
      ~start
      ~release
      ds
  and mount ds (Daemon ds') =
    Ok (supervisor (BatFingerTree.append ds (BatFingerTree.map daemon_for ds')))

  let make _ =
    Ok (supervisor BatFingerTree.empty)
end

module Listener : sig
  include COMPONENT_BUILDER
  val transport : ((module Abstract.Transport.TRANSPORT with type configuration = 'a) * 'a) -> extension
end = struct
  open Component

  type endpoint = Endpoint: ((module Abstract.Transport.TRANSPORT with type t = 'e) * 'e) -> endpoint

  type extension = Transport: ((module Abstract.Transport.TRANSPORT with type configuration = 't) * 't) -> extension
  type t = endpoint BatFingerTree.t
  let provision = provides "listener"

  let transport m = Transport m

  let open_endpoint (Transport ((module T), c)) =
    let open Utilities.Result in
    let* e = T.create c in
    match T.listen e with
    | Ok () -> Ok (Endpoint ((module T), e))
    | Error err -> T.close e; Error err

  let close (Endpoint ((module T), e)) = T.close e

  let listener_for (Endpoint ((module T), e)) ~stop =
    let module L = Listener.Make (T) in
    print_endline "Listening!";
    L.listen (fun _i o ->
        Printf.fprintf o "EHLO\n";
        Out_channel.flush o)
      e ~until:stop

  let rec listener ls =
    component
      ~provides:provision
      (* TODO: extend the root with the listeners, at \system\listener\<> *)
      ~extends:(BatFingerTree.of_list [ extends Supervisor.provision (fun es ->
                                            Ok (Supervisor.daemon (BatFingerTree.map listener_for es))) ])
      ~mount
      ~release:(BatFingerTree.iter close)
      ls
  and mount es t =
    open_endpoint t |> Result.map (fun e -> listener (BatFingerTree.snoc es e))

  let make _ = Ok (listener BatFingerTree.empty)
end

module Transport (M : Abstract.Transport.TRANSPORT) (N : sig val name : string end) : COMPONENT_BUILDER = struct
  open Component

  type t = M.configuration
  type extension = |
  let provision = provides N.name

  let make dict =
    let open Utilities.Result in
    let* config = M.parse dict in
    component
      ~provides:provision
      ~extends:(BatFingerTree.of_list [ extends Listener.provision (fun c ->
                                            Ok (Listener.transport ((module M), c))) ])
      config
    |> Result.ok
end

module TCP = Transport (Backend.Transport.TCP) (struct let name = "transport/tcp" end)
module UnixDomain = Transport (Backend.Transport.UnixDomain) (struct let name = "transport/unix" end)

module Root : sig
  include COMPONENT_BUILDER

  val drive : string -> ((module Abstract.Storage.STORAGE with type configuration = 'a) * 'a) -> extension
end = struct
  open Component

  type extension = Drive: string * ((module Abstract.Storage.STORAGE with type configuration = 's) * 's) -> extension
  type t = { root: Protocols.Handle.t; disconnects: (unit -> unit) list }
  let provision = provides "root"

  let drive name m = Drive (name, m)

  let attach root (Drive (name, ((module S), config))) =
    let module I = Initialization.Make (S) in
    let open Utilities.Result in
    let* conn = S.connect config in
    match I.drive root name conn with
    | Ok () -> Ok (fun () -> S.disconnect conn) (* is this detaching the thing from the root? *)
    | Error e -> S.disconnect conn; Error e

  let release { root; disconnects } =
    Protocols.Handle.release root;
    List.iter (fun disconnect -> disconnect ()) disconnects

  let rec mount ({ root; disconnects } as t) d =
    let open Utilities.Result in
    let* disconnect = attach root d in
    Ok (component ~provides:provision ~extends:BatFingerTree.empty ~mount ~release { t with disconnects = disconnect :: disconnects })

  let make _ =
    let open Utilities.Result in
    let* root = Initialization.system () in
    Ok (component ~provides:provision ~extends:BatFingerTree.empty ~mount ~release { root; disconnects = [] })
end

module Store (S : Abstract.Storage.STORAGE) (N : sig val name : string end) : COMPONENT_BUILDER = struct
  open Component

  type t = S.configuration
  type extension = |

  let provision = provides N.name

  let make dict =
    let open Utilities.Result in
    let open Concepts.Configuration in
    let* name = value_for "drive" dict |>> required |>> as_string in
    let* config = S.parse dict in
    component
      ~provides:provision
      ~extends:(BatFingerTree.of_list [ extends Root.provision (fun c ->
                                            Ok (Root.drive name ((module S), c))) ])
      config
    |> Result.ok
end

module LMDB = Store (Backend.Storage.LMDB) (struct let name = "storage/lmdb" end)

let registry : (string, (Concepts.Configuration.dictionary -> (Component.entry, Concepts.Condition.condition) result)) BatMap.t = (* TODO: something more extensible than this *)
  let entry_for f dict = f dict |> Result.map Component.entry in
  BatMap.empty
  |> BatMap.add "transport/tcp" (entry_for TCP.make)
  |> BatMap.add "transport/unix" (entry_for UnixDomain.make)
  |> BatMap.add "storage/lmdb" (entry_for LMDB.make)

let component_of_form form =
  let open Utilities.Result in
  let open Concepts.Configuration in
  let* name = tag_of form in
  let* build = BatMap.find_opt name registry |> Option.to_result ~none:(Error.unknown_module name) in
  as_dictionary name form |>> build

let make_prelude () =
  let open Utilities.Result in
  let open Concepts.Configuration in
  let* root = Root.make empty in
  let* listener = Listener.make empty in
  let* supervisor = Supervisor.make empty in
  Ok (BatFingerTree.of_list
        [ Component.entry listener;
          Component.entry root;
          Component.entry supervisor ])

let prepare t =
  let open Utilities.Result in
  let* forms = Concepts.Configuration.as_forms "system" t in
  let* configured =
    BatFingerTree.of_list forms
    |> BatFingerTree.map component_of_form
    |> Utilities.FingerTree.sequence
  in
  let* prelude = make_prelude () in
  Ok (BatFingerTree.append configured prelude)
