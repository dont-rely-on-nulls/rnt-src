module Error = struct
  open Concepts.Condition

  let cyclical_extensions names = condition "cyclical-extensions" "The component tree contains cyclical extensions"
                                    ("components" |=| Concepts.Value.String (String.concat ", " names))

  let duplicate_provision name = condition "duplicate-provision" "Attempt to instantiate two components providing the same provision"
                                   ("provides" |=| Concepts.Value.String name)

  let missing_provisions names = condition "missing-provision" "Attempt to extend a provision no component provides"
                                   ("extends" |=| Concepts.Value.String (Utilities.FingerTree.join names ", "))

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
    start: 'a -> (unit -> unit, Concepts.Condition.condition) result;
    release: 'a -> unit;
    mount: 'a -> 'b -> (('a, 'b) component, Concepts.Condition.condition) result}
and 'a extension =
  Extension: { target: ('c, 'd) provision;
               apply: 'a -> ('d, Concepts.Condition.condition) result } -> 'a extension

let extends target apply = Extension ({ target; apply })

let component ~provides ~extends ?mount ?(start = fun _ -> Ok ignore) ?(release = ignore) value =
  let non_extensible _ _ = Error (Error.not_extensible provides.name) in
  { provides;
    extends;
    mount = Option.value ~default:non_extensible mount;
    start;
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

type ext = Ext: ('a, 'b) provision * 'b BatFingerTree.t -> ext

let split_extensions : type a b. (a * b) Type.Id.t -> (int, ext) BatMap.t -> b BatFingerTree.t * ((int, ext) BatMap.t) =
  fun id pending ->
  let uid = Type.Id.uid id in
  match BatMap.find_opt uid pending with
  | None -> BatFingerTree.empty, pending
  | Some (Ext (p, exts)) ->
     let Type.Equal = Type.Id.provably_equal id p.id |> Option.get in
     exts, (BatMap.remove uid pending)

let with_extensions_from : ('a, 'b) component -> (int, ext) BatMap.t -> ((int, ext) BatMap.t, Concepts.Condition.condition) result =
  fun { extends; value; _ } pending ->
  let open Utilities.Result in
  BatFingerTree.fold_left
    (fun pending (Extension { target = ({ id; _ } as target); apply }) ->
      let* pending = pending in
      let* e = apply value in
      pending
      |> Utilities.Map.update (Type.Id.uid id)
        (fun ext ->
          let (Ext (p, es)) = Option.value ~default:(Ext (target, BatFingerTree.empty)) ext in
          let Type.Equal = Type.Id.provably_equal id p.id |> Option.get in
          Some (Ext (p, BatFingerTree.snoc es e)))
      |> Result.ok)
    (Ok pending) extends

let mount_entry : (int, ext) BatMap.t -> entry -> ((int, ext) BatMap.t * entry, Concepts.Condition.condition * entry) result =
  fun pending (Entry ({ provides = { id; _ }; _ } as c)) ->
  let open Utilities.Result in
  let exts, pending' = split_extensions id pending in
  let* c' =
    BatFingerTree.fold_left
      (fun acc ext ->
        let* ({ mount; value;  _} as c) = acc in
        mount value ext |> Result.map_error (fun e -> e, Entry c))
      (Ok c)
      exts
  in
  let* pending'' = with_extensions_from c' pending' |> Result.map_error (fun e -> e, Entry c') in
  Ok (pending'', Entry c')

let describe_extension (Extension e) =
  Printf.sprintf "(extension :target (%s . %d))" e.target.name (Type.Id.uid e.target.id)

let describe_entry (Entry c) =
  Printf.sprintf "(component\n  :provides (%s . %d)\n  :extends (%s))"
    c.provides.name (Type.Id.uid c.provides.id)
    (c.extends |> BatFingerTree.map describe_extension |> (Fun.flip Utilities.FingerTree.join " "))

let rec mount_sorted pending mounted unmounted =
  match BatFingerTree.front unmounted with
  | None when BatMap.is_empty pending -> Ok mounted
  | None -> Error (Error.missing_provisions (BatMap.values pending |> BatEnum.map (fun (Ext (p, _)) -> p.name) |> BatFingerTree.of_enum), mounted)
  | Some (rest, entry) ->
     match mount_entry pending entry with
     | Ok (pending', entry') -> mount_sorted pending' (BatFingerTree.snoc mounted entry') rest
     | Error (e, partial) -> Error (e, BatFingerTree.append (BatFingerTree.snoc mounted partial) rest)

let mount_all es =
  match Graph.sort es with
  | Error (Graph.Cycle es') -> Error (Error.cyclical_extensions (BatFingerTree.to_list es' |> List.map (fun (Entry { provides = { name; _ }; _ }) -> name)), es)
  | Error (Graph.Duplicate (Entry { provides = { name; _ }; _ })) -> Error (Error.duplicate_provision name, es)
  | Ok sorted -> mount_sorted BatMap.empty BatFingerTree.empty sorted

type system = {stops: (unit -> unit) list; mounted: entry BatFingerTree.t}

let find : type a b. (a, b) provision -> system -> a option =
 fun target system ->
  let rec search entries : a option =
    match BatFingerTree.front entries with
    | None -> None
    | Some (rest, Entry c) -> (
      match Type.Id.provably_equal target.id c.provides.id with
      | Some Type.Equal -> Some c.value
      | None -> search rest )
  in
  search system.mounted

let release {stops; mounted} =
  List.iter (fun stop -> stop ()) stops;
  BatFingerTree.iter_right (fun (Entry c) -> c.release c.value) mounted

let instantiate es =
  match mount_all es with
  | Error (e, mounted) ->
      release {stops= []; mounted};
      Error e
  | Ok mounted ->
      Utilities.FingerTree.foldm_left
        (fun system (Entry c) ->
          match c.start c.value with
          | Ok stop -> Ok {system with stops= stop :: system.stops}
          | Error e -> release system; Error e
          | exception e -> release system; raise e )
        {stops= []; mounted} mounted
