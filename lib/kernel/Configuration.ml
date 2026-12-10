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

module Listener : sig
  include COMPONENT_BUILDER
  val transport : ((module Abstract.Transport.TRANSPORT with type configuration = 'a) * 'a) -> extension
end = struct
  open Component

  type extension = Transport: ((module Abstract.Transport.TRANSPORT with type configuration = 't) * 't) -> extension
  type t = extension BatFingerTree.t
  let provision = provides "listener"

  let transport m = Transport m

  let rec listener transports =
    component ~provides:provision ~extends:BatFingerTree.empty
      ~mount:(fun ts t -> Ok (listener (BatFingerTree.snoc ts t)))
      transports

  let make _ = Ok (listener BatFingerTree.empty)
end

module Transport (M : Abstract.Transport.TRANSPORT) (N : sig val name : string end) : COMPONENT_BUILDER = struct
  open Component

  type t = M.configuration
  type extension = unit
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

let registry : (string, (Concepts.Configuration.dictionary -> (Component.entry, Concepts.Condition.condition) result)) BatMap.t = (* TODO: something more extensible than this *)
  let entry_for f dict = f dict |> Result.map Component.entry in
  BatMap.empty
  |> BatMap.add "listener" (entry_for Listener.make)
  |> BatMap.add "transport/tcp" (entry_for TCP.make)
  |> BatMap.add "transport/unix" (entry_for UnixDomain.make)

let component_of_form form =
  let open Utilities.Result in
  let open Concepts.Configuration in
  let* name = tag_of form in
  let* build = BatMap.find_opt name registry |> Option.to_result ~none:(Error.unknown_module name) in
  as_dictionary name form |>> build

let prepare t =
  let open Utilities.Result in
  let* forms = Concepts.Configuration.as_forms "system" t in
  BatFingerTree.of_list forms
  |> BatFingerTree.map component_of_form
  |> Utilities.FingerTree.sequence
