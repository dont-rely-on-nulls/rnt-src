open Kernel.Object_system

module Make (_ : Kernel.Object_system.Process.PROCESS_MANAGER) : sig
  type t

  val provision : (t, Services.Service.t) Component.provision
  val make : root:Protocols.Handle.t -> (t, Services.Service.t) Component.component
end
