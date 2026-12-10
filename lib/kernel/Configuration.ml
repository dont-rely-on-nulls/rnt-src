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

  type t = unit
  type extension = Transport: ((module Abstract.Transport.TRANSPORT with type configuration = 't) * 't) -> extension
  let provision = provides "listener"

  let transport m = Transport m

  let make = failwith "TODO"
end

module TCP : COMPONENT_BUILDER = struct
  open Component

  module M : (Abstract.Transport.TRANSPORT with type configuration = Backend.Transport.TCP.configuration) = Backend.Transport.TCP

  type t = Backend.Transport.TCP.configuration
  type extension = unit
  let provision = provides "transport/tcp"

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

let registry : (string, (Concepts.Configuration.dictionary -> (Component.entry, Concepts.Condition.condition) result)) BatMap.t = (* TODO: something more extensible than this *)
  let entry_for f dict = f dict |> Result.map Component.entry in
  BatMap.empty
  |> BatMap.add "listener" (entry_for Listener.make)
  |> BatMap.add "transport/tcp" (entry_for TCP.make)

let component_of_term name term =
  Result.bind
    (BatMap.find_opt name registry |> Option.to_result ~none:(Error.unknown_module name))
    (fun f -> f term)

let inline_dictionary _k _dict = failwith "TODO"

let prepare t =
  let open Utilities.Result in
  let open Concepts.Configuration in
  let* props = as_dictionary "system" t in
  keys props
  |> BatFingerTree.map (fun k -> component_of_term k (inline_dictionary k props))
  |> Utilities.FingerTree.sequence
