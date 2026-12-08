module Error = struct
  open Concepts.Condition

  let cyclical_extensions names = condition "cyclical-extensions" "The component tree contains cyclical extensions"
                                    ("components" |=| Concepts.Value.String (String.concat ", " names))

  let duplicate_provision name = condition "duplicate-provision" "Attempt to instantiate two components providing the same provision"
                                   ("provides" |=| Concepts.Value.String name)

  let missing_provision name = condition "missing-provision" "Attempt to extend a provision no component provides"
                                 ("extends" |=| Concepts.Value.String name)

  let not_extensible name = condition "not-extensible" "Attempt to extend a non-extensible component"
                              ("provides" |=| Concepts.Value.String name)
end

type ('a, 'b) provision = { name: string; id: ('a * 'b) Type.Id.t }

let provides name = { name; id = Type.Id.make () }

(* 'a is a description of a component, 'b is an extension *)
type ('a, 'b) component =
  { provides: ('a, 'b) provision;
    extends: 'a extension BatFingerTree.t;
    value: 'a;
    release: 'a -> unit;
    mount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result;
    unmount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result
                         (* this will be used once we have mechanisms to mutate the component tree *)
                         [@warning "-69"]}
and 'a extension =
  Extension: { target: ('c, 'd) provision;
               apply: 'a -> ('d, Concepts.Condition.condition) result } -> 'a extension

let extends target apply = Extension ({ target; apply })

let component ~provides ~extends ?mount ?unmount ?(release = ignore) value =
  let non_extensible _ _ = Error (Error.not_extensible provides.name) in
  { provides;
    extends;
    mount = Option.value ~default:non_extensible mount;
    unmount = Option.value ~default:non_extensible unmount;
    release;
    value }

type entry = Entry: ('a, 'b) component -> entry

let entry c = Entry c

module Graph = Utilities.Toposort (struct
  type node = entry
  type key = int

  let compare = Int.compare
  let key (Entry { provides = { id; _ }; _ }) = Type.Id.uid id

  let dependencies (Entry { extends; _ }) =
    BatFingerTree.to_list extends
    |> List.map (fun (Extension { target = { id; _ }; _ }) -> Type.Id.uid id)
end)

type ext = Ext: ('a * 'b) Type.Id.t * 'b BatFingerTree.t -> ext

let extensions_for : type a b. (a * b) Type.Id.t -> (int, ext) BatMap.t -> b BatFingerTree.t =
  fun id pending ->
  match BatMap.find_opt (Type.Id.uid id) pending with
  | None -> BatFingerTree.empty
  | Some (Ext (id', exts)) ->
     let Type.Equal = Type.Id.provably_equal id id' |> Option.get in
     exts

let with_extensions_from : ('a, 'b) component -> (int, ext) BatMap.t -> ((int, ext) BatMap.t, Concepts.Condition.condition) result =
  fun { extends; value; _ } pending ->
  let open Utilities.Result in
  BatFingerTree.fold_left
    (fun pending (Extension { target = { id; _ }; apply }) ->
      let* pending = pending in
      let* e = apply value in
      pending
      |> Utilities.Map.update (Type.Id.uid id)
        (fun ext ->
          let (Ext (id', es)) = Option.value ~default:(Ext (id, BatFingerTree.empty)) ext in
          let Type.Equal = Type.Id.provably_equal id id' |> Option.get in
          Some (Ext (id', BatFingerTree.snoc es e)))
      |> Result.ok)
    (Ok pending) extends

let mount_entry : (int, ext) BatMap.t -> entry -> ((int, ext) BatMap.t * entry, Concepts.Condition.condition) result =
  fun pending (Entry ({ provides = { id; _ }; _ } as c)) ->
  let open Utilities.Result in
  let* c' =
    BatFingerTree.fold_left
      (fun acc ext ->
        let* { mount; value;  _} = acc in
        mount value ext)
      (Ok c)
      (extensions_for id pending)
  in
  let* pending' = with_extensions_from c' pending in
  Ok (pending', Entry c')

let check_targets es =
  let provided = BatFingerTree.fold_left (fun s (Entry { provides = { id; _ }; _ }) -> BatSet.add (Type.Id.uid id) s) BatSet.empty es in
  Utilities.FingerTree.foldm_left
    (fun () (Entry { extends; _ }) ->
      Utilities.FingerTree.foldm_left
        (fun () (Extension { target = { id; name }; _ }) ->
          if BatSet.mem (Type.Id.uid id) provided then Ok () else Error (Error.missing_provision name))
        () extends)
    () es

let mount_all es =
  let open Utilities.Result in
  let* () = check_targets es in
  let* es' =
    Graph.sort es
    |> Result.map_error (function
         | Graph.Cycle es -> Error.cyclical_extensions (BatFingerTree.to_list es |> List.map (fun (Entry { provides = { name; _ }; _ }) -> name))
         | Graph.Duplicate (Entry { provides = { name; _ }; _ }) -> Error.duplicate_provision name)
  in
  let* _, es'' = BatFingerTree.fold_left
    (fun acc entry ->
      let* pending, entries = acc in
      let* pending', entry = mount_entry pending entry in
      Ok (pending', BatFingerTree.snoc entries entry))
    (Ok (BatMap.empty, BatFingerTree.empty)) es'
  in
  Ok es''

let instantiate : entry BatFingerTree.t -> (entry BatFingerTree.t, Concepts.Condition.condition) result =
  fun es ->
  let result = mount_all es in
  if Result.is_error result then BatFingerTree.iter (fun (Entry { release; value; _ }) -> release value) es;
  result
