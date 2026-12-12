module Error = struct
  open Concepts.Condition

  let taken name =
    condition "name-taken" "A namespace already binds the name"
      ("name" |=| Concepts.Value.String name)

  let not_a_drive name =
    condition "not-a-drive" "A drive is named by one uppercase letter"
      ("name" |=| Concepts.Value.String name)
end

let bind namespace (name, handle) =
  let open Utilities.Result in
  let* registry = Protocols.Handle.require Protocols.Registry.from namespace in
  let* bound = Protocols.Registry.update registry name None (Some handle) in
  if bound then Ok () else Error (Error.taken name)

let namespace entries =
  let into = Namespace.make () in
  Utilities.List.foldm_left (fun () -> bind into) () entries |> Result.map (fun () -> into)

(* A subsystem's root holds what is its own and not data: its
   evaluators, and whatever else it registers beside them. *)
let mount root name =
  match Path.lookup root Path.(name @/ this) with
  | Ok mounted -> Ok (Protocols.Handle.release mounted)
  | Error _ ->
      let open Utilities.Result in
      let* mounted = namespace ["evaluator", Namespace.make ()] in
      bind root (name, mounted)

let system ?(evaluators = []) () =
  let open Utilities.Result in
  let root = Namespace.make () in
  let* evaluator = namespace evaluators in
  let* system =
    namespace
      ["evaluator", evaluator; "session", Namespace.make (); "application", Namespace.make ()]
  in
  let* () = bind root ("system", system) in
  Ok root

let letter name = String.length name = 1 && name.[0] >= 'A' && name.[0] <= 'Z'

module Make (S : Abstract.Storage.STORAGE) = struct
  module BM = BranchManager.Make (S)
  module B = Branch.Make (S)

  let drive root name conn =
    let open Utilities.Result in
    let* () = if letter name then Ok () else Error (Error.not_a_drive name) in
    let* branch = BM.make ~root conn "rnt-head" in
    let* () =
      if Path.lookup branch Path.("master" @/ this) |> Result.is_ok then Ok ()
      else Result.bind (B.make conn) (fun empty -> bind branch ("master", empty))
    in
    let* drive = namespace ["branch", branch] in
    let* bound = Path.update root Path.("system" @/ this) name None (Some drive) in
    if bound then Ok () else Error (Error.taken name)
end
