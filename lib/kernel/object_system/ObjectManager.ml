module Error = struct
  open Concepts.Condition

  let taken name =
    condition "name-taken" "A namespace already binds the name"
      ("name" |=| Concepts.Value.String name)
end

let bind namespace (name, handle) =
  let open Utilities.Result in
  let* registry = Protocols.Handle.require Protocols.Registry.from namespace in
  let* bound = Protocols.Registry.update registry name None (Some handle) in
  if bound then Ok () else Error (Error.taken name)

let namespace entries =
  let into = Namespace.make () in
  match Utilities.List.foldm_left (fun () -> bind into) () entries with
  | Ok () -> Ok into
  | Error e -> Protocols.Handle.release into; Error e

(* A subsystem's root holds what is its own and not data: its
   evaluators, and whatever else it registers beside them. *)
let mount root name =
  let open Utilities.Result in
  let* existing = Path.find root Path.(name @/ this) in
  match existing with
  | Some mounted -> Ok (Protocols.Handle.release mounted)
  | None -> (
      let* mounted = namespace ["evaluator", Namespace.make ()] in
      match bind root (name, mounted) with
      | Ok () -> Ok ()
      | Error e -> Protocols.Handle.release mounted; Error e )

let create ?(evaluators = []) () =
  let open Utilities.Result in
  let* evaluator = namespace evaluators in
  let* system =
    namespace
      [ "evaluator", evaluator;
        (* FIXME: these should not be namespaces at all, but rather instances of whoever maintains them! *)
        "session", Namespace.make ();
        "application", Namespace.make ();
        "service", Namespace.make ();
        "process", Namespace.make () ]
  in
  namespace ["system", system]

let services root = Path.lookup root Path.("system" @/ "service" @/ this)
let processes root = Path.lookup root Path.("system" @/ "process" @/ this)

let publish directory name handle =
  let open Utilities.Result in
  let* registry = Protocols.Handle.require Protocols.Registry.from directory in
  match Protocols.Handle.copy handle with
  | None ->
      Error Concepts.Condition.(condition "not-shareable" "A handle refused another reference" empty)
  | Some copy -> (
    match Protocols.Registry.update registry name None (Some copy) with
    | Error e -> Protocols.Handle.release copy; Error e
    | Ok false ->
        Protocols.Handle.release copy;
        Error (Error.taken name)
    | Ok true -> Ok (fun () -> ignore (Protocols.Registry.update registry name (Some handle) None))
    )
