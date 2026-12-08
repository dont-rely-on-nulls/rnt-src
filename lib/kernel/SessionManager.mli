type root_extension = string * Protocols.Handle.t

val root : (Protocols.Handle.t, root_extension) Component.provision
val system : (Protocols.Handle.t, unit) Component.provision
val components : unit -> Component.entry BatFingerTree.t
