open Rnt
open Kernel.Component

(* \system
 *)

type root_extension = string * Protocols.Handle.t

let root : (Protocols.Handle.t, root_extension) provision = provides "root"

let make_root () =
  let rec from h =
    component
      ~provides:root
      ~extends:BatSet.empty
      ~mount h
  and mount self (name, handle) =
    let open Protocols in
    let open Utilities.Result in
    let* reg = Handle.require Registry.from self in
    let* () = Registry.update reg name None (Some handle) |> Result.map ignore in
    Ok (from self)
  in
  from (Kernel.Namespace.make ())

let system : (Protocols.Handle.t, unit) provision = provides "system"

let make_system () =
  component
    ~provides:system
    ~extends:(BatSet.of_list [ extends root (fun h -> (Ok ("system", h))) ])
    (Kernel.Namespace.make ())

let components =
  BatFingerTree.of_list
    [ entry (make_root ());
      entry (make_system ()) ]

(* open Protocols *)

(* let root = service "root" *)

(* type subsystem = { name : string; root : Handle.t } *)

(* let subsystem_manager : (Handle.t, subsystem) service = service "subsystem-manager" *)

(* type health = Healthy | Unhealthy *)

(* type health_check = unit -> health *)

(* let health_manager : (unit, health_check) service = service "health-manager" *)

(* let sakura : (unit, unit) component = *)
(*   { provides = service "sakura"; *)
(*     value = (); *)
(*     mount = (fun _ _ -> failwith "not extensible"); *)
(*     unmount = (fun _ _ -> failwith "not extensible"); *)
(*     extends = BatSet.of_list [Extension { target = subsystem_manager; *)
(*                                           apply = (fun h -> *)
(*                                             let root = failwith "nop" in *)
(*                                             Ok { name = "sakura"; *)
(*                                                  root = root })}; *)
(*                               Extension { target = health_manager; *)
(*                                           apply = (fun _ -> Ok (fun () -> Healthy))}] } *)



(* type ('a, 'b) service = Root *)
(* let root : (unit, unit) service = Root *)

let () =
  instantiate components |> ignore;
  print_endline "hello."
