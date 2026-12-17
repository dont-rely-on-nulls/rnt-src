module Make (Manager : Kernel.Object_system.Process.PROCESS_MANAGER) = struct
  module Supervisor = Services.Supervisor.Make (Manager)

  type t = Services.Service.t BatFingerTree.t

  let provision : (t, Services.Service.t) Component.provision = Component.provides "supervisor"

  let rec build root services =
    Component.component ~provides:provision ~extends:BatFingerTree.empty
      ~start:(Supervisor.start ~root)
      ~mount:(fun current service -> Ok (build root (BatFingerTree.snoc current service)))
      services

  let make ~root = build root BatFingerTree.empty
end
