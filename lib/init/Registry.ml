open Object_system

type registration = Handle.t -> (unit, Concepts.Condition.condition) result

let provision : (Handle.t, registration) Component.provision = Component.provides "registry"

let rec make namespace =
  Component.component ~provides:provision ~extends:BatFingerTree.empty
    ~mount:(fun directory register -> Result.map (fun () -> make directory) (register directory))
    ~release:Handle.release namespace
