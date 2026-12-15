open Object_system

(** A registration borrows the directory for the lifetime of the component. *)
type registration = Handle.t -> (unit, Concepts.Condition.condition) result

val provision : (Handle.t, registration) Component.provision

(** Takes ownership of the supplied directory. *)
val make : Handle.t -> (Handle.t, registration) Component.component
