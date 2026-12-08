open Component

let not_shareable () = Concepts.Condition.(condition "not-shareable" "A handle refused another reference" empty)

type root_extension = string * Protocols.Handle.t

let root : (Protocols.Handle.t, root_extension) provision = provides "root"

let make_root () =
  let rec from h =
    component
      ~provides:root
      ~extends:BatFingerTree.empty
      ~mount
      ~release:Protocols.Handle.release
      h
  and mount self extension =
    Initialization.bind self extension |> Result.map (fun () -> from self)
  in
  from (Namespace.make ())

let system : (Protocols.Handle.t, unit) provision = provides "system"

let make_system () =
  component
    ~provides:system
    ~extends:(BatFingerTree.singleton (extends root (fun h ->
         match Protocols.Handle.copy h with
         | Some h -> Ok ("system", h)
         | None -> Error (not_shareable ()))))
    ~release:Protocols.Handle.release
    (Namespace.make ())

let components () =
  BatFingerTree.of_list
    [ entry (make_root ());
      entry (make_system ()) ]
