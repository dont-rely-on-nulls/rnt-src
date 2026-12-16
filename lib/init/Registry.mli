open Kernel.Object_system

(** A registration borrows the directory for the lifetime of the component. *)
type registration = Protocols.Handle.t -> (unit, Concepts.Condition.condition) result

val provision : (Protocols.Handle.t, registration) Component.provision

(** Takes ownership of the supplied directory. *)
val make : Protocols.Handle.t -> (Protocols.Handle.t, registration) Component.component
