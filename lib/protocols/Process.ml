open Object_system

type outcome = Returned | Failed of Concepts.Condition.condition
type state = Running | Exited of outcome

class type implementation = object
  method state : state
  method wait : outcome
  method stop : unit
end

type Handle.protocol += Process of implementation
type t = implementation

let make impl = Process (impl :> implementation)
let from handle = Handle.into handle (function Process impl -> Some impl | _ -> None)
let require = Handle.require from
let state i = Handle.invoke i (fun o -> o#state)
let wait i = Handle.invoke i (fun o -> o#wait)
let stop i = Handle.invoke i (fun o -> o#stop)
