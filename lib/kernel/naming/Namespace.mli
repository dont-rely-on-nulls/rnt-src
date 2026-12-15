open Object_system

class namespace : object
  inherit Handle.obj
  inherit Protocols.Directory.implementation
  inherit Protocols.Registry.implementation
  method destroy : unit
end

val make : unit -> Handle.t
