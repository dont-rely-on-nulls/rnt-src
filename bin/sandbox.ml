[@@@warning "-26-27-32-34-37-69"]
open Rnt

module Error = struct
  open Concepts.Condition

  let cyclical_extensions _ = condition "cyclical-extensions" "The component tree contains cyclical extensions"
                                empty
end



type ('a, 'b) provision = { name: string; id: ('a * 'b) Type.Id.t }

let provision name = { name; id = Type.Id.make () }

(* 'a is a description of a component, 'b is an extension *)
type ('a, 'b) component =
  { provides: ('a, 'b) provision;
    value: 'a;
    mount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result;
    unmount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result;
    extends: 'a extension BatSet.t }
and 'a extension =
  Extension: { target: ('c, 'd) provision;
               apply: 'a -> ('d, Concepts.Condition.condition) result } -> 'a extension



type entry = Entry: ('a, 'b) component -> entry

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
  let* { extends; _ } as c' =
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

(* to instantiate the component tree:
   - sort the list of components such that the dependents come before their dependencies, with the leaves coming first
   - fold over this list, applying extensions, then merging the resulting extensions into the current set of extensions
   - at the end, if the set of extensions contains anything other than the root, there are unmet dependencies on the tree
 *)



let root = provision "root"

let make_root () =
  { provides = root;
    value = ();
    mount = (fun _ _ -> failwith "not extensible");
    unmount = (fun _ _ -> failwith "not extensible");
    extends = BatSet.empty }

(* open Protocols *)

(* let root = service "root" *)

(* type subsystem = { name : string; root : Handle.t } *)

(* let subsystem_manager : (Handle.t, subsystem) service = service "subsystem-manager" *)

(* type health = Healthy | Unhealthy *)

(* type health_check = unit -> health *)

(* let health_manager : (unit, health_check) service = service "health-manager" *)

(* let sakura : (unit, unit) component = *)
(*   { provides = service "sakura"; *)
(*     value = (); *)
(*     mount = (fun _ _ -> failwith "not extensible"); *)
(*     unmount = (fun _ _ -> failwith "not extensible"); *)
(*     extends = BatSet.of_list [Extension { target = subsystem_manager; *)
(*                                           apply = (fun h -> *)
(*                                             let root = failwith "nop" in *)
(*                                             Ok { name = "sakura"; *)
(*                                                  root = root })}; *)
(*                               Extension { target = health_manager; *)
(*                                           apply = (fun _ -> Ok (fun () -> Healthy))}] } *)



(* type ('a, 'b) service = Root *)
(* let root : (unit, unit) service = Root *)

let () =
  let system = BatFingerTree.of_list [Entry (make_root ())] in
  instantiate system |> ignore;
  print_endline "hello."
