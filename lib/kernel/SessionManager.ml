open Component

type root_extension = string * Protocols.Handle.t

let root : (Protocols.Handle.t, root_extension) provision = provides "root"

let make_root () =
  let rec from h =
    component
      ~provides:root
      ~extends:BatFingerTree.empty
      ~mount h
  and mount self (name, handle) =
    let open Protocols in
    let open Utilities.Result in
    let* reg = Handle.require Registry.from self in
    let* () = Registry.update reg name None (Some handle) |> Result.map ignore in
    Ok (from self)
  in
  from (Namespace.make ())

let system : (Protocols.Handle.t, unit) provision = provides "system"

let make_system () =
  component
    ~provides:system
    ~extends:(BatFingerTree.singleton (extends root (fun h -> (Ok ("system", h)))))
    (Namespace.make ())

let components () =
  BatFingerTree.of_list
    [ entry (make_root ());
      entry (make_system ()) ]
