module Error = struct
  open Concepts.Condition

  let cyclical_extensions _ = condition "cyclical-extensions" "The component tree contains cyclical extensions"
                                empty

  let not_extensible name = condition "not-extensible" "Attempt to extend a non-extensible component"
                              ("provides" |=| Concepts.Value.String name)
end

type ('a, 'b) provision = { name: string; id: ('a * 'b) Type.Id.t }

let provides name = { name; id = Type.Id.make () }

(* 'a is a description of a component, 'b is an extension *)
type ('a, 'b) component =
  { provides: ('a, 'b) provision;
    extends: 'a extension BatSet.t;
    value: 'a;
    mount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result;
    unmount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result
                         (* this will be used once we have mechanisms to mutate the component tree *)
                         [@warning "-69"]}
and 'a extension =
  Extension: { target: ('c, 'd) provision;
               apply: 'a -> ('d, Concepts.Condition.condition) result } -> 'a extension

let extends target apply = Extension ({ target; apply })

let component ~provides ~extends ?mount ?unmount value =
  let non_extensible _ _ = Error (Error.not_extensible provides.name) in
  { provides;
    extends;
    mount = Option.value ~default:non_extensible mount;
    unmount = Option.value ~default:non_extensible unmount;
    value }

type entry = Entry: ('a, 'b) component -> entry

let entry c = Entry c

let entry_id (Entry { provides = { id; _ }; _ }) = Type.Id.uid id

let entry_dependencies (Entry { extends; _ }) =
  BatSet.enum extends
  |> BatEnum.map (fun (Extension { target = { id; _ }; _ }) -> Type.Id.uid id)

let toposort : entry BatFingerTree.t -> (entry BatFingerTree.t, int BatFingerTree.t) result = fun es ->
  let components =
    BatFingerTree.enum es
    |> BatEnum.map (fun entry -> (entry_id entry), entry)
    |> BatMap.of_enum
  in
  let edges =
    BatMap.enum components
    |> BatEnum.map (fun (id, e) -> entry_dependencies e |> BatEnum.map (fun e -> id, e))
    |> BatEnum.flatten
    |> BatFingerTree.of_enum
  in
  let in_edges =
    edges
    |> Utilities.FingerTree.group (fun (_, t1) (_, t2) -> t1 - t2)
    |> BatFingerTree.map (fun es ->
           let _, t = BatFingerTree.head_exn es in
           t, BatFingerTree.map (fun (x, y) -> y, x) es)
    |> BatFingerTree.enum
    |> BatMap.of_enum
  in
  let degree_of v = BatMap.find_opt v in_edges |> Option.fold ~none:0 ~some:BatFingerTree.size in
  let degrees = BatMap.mapi (fun v _ -> degree_of v) components in
  let queue =
    BatMap.enum degrees
    |> BatEnum.filter_map (fun (v, d) -> if d = 0 then Some v else None)
    |> BatFingerTree.of_enum
  in
  let decrement (queue, degrees) w =
    let n = BatMap.find w degrees - 1 in
    (if n = 0 then BatFingerTree.snoc queue w else queue), BatMap.add w n degrees
  in
  let step (queue, degrees) =
    BatFingerTree.front queue
    |> Option.map (fun (rest, v) ->
           let state =
             BatMap.find v components
             |> entry_dependencies
             |> BatEnum.filter (fun w -> BatMap.mem w components)
             |> BatEnum.fold decrement (rest, degrees)
           in
           v, state)
  in
  let sorted = BatEnum.unfold (queue, degrees) step |> BatFingerTree.of_enum in
  if BatFingerTree.size sorted = BatMap.cardinal components then
    sorted
    |> BatFingerTree.map (fun id -> BatMap.find id components)
    |> Result.ok
  else
    let nodes = sorted |> BatFingerTree.enum |> BatSet.of_enum in
    BatMap.keys components
    |> BatEnum.filter (fun id -> not (BatSet.mem id nodes))
    |> BatFingerTree.of_enum
    |> Result.error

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
  BatSet.fold
    (fun (Extension { target = { id; _ }; apply }) pending ->
      let* pending = pending in
      let* e = apply value in
      pending
      |> Utilities.Map.update (Type.Id.uid id)
        (fun ext ->
          let (Ext (id', es)) = Option.value ~default:(Ext (id, BatFingerTree.empty)) ext in
          let Type.Equal = Type.Id.provably_equal id id' |> Option.get in
          Some (Ext (id', BatFingerTree.snoc es e)))
      |> Result.ok)
    extends (Ok pending)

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

let instantiate : entry BatFingerTree.t -> (entry BatFingerTree.t, Concepts.Condition.condition) result =
  fun es ->
  let open Utilities.Result in
  let* es' = toposort es |> Result.map_error Error.cyclical_extensions in
  let* _, es'' = BatFingerTree.fold_left (* TODO: check if the extension set is empty *)
    (fun acc entry ->
      let* pending, entries = acc in
      let* pending', entry = mount_entry pending entry in
      Ok (pending', BatFingerTree.snoc entries entry))
    (Ok (BatMap.empty, BatFingerTree.empty)) es'
  in
  Ok es''
