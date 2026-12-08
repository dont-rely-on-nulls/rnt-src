open Rnt
open Ctypes

let ( let* ) = Result.bind

module Error = struct
  open Concepts.Condition

  let missing () =
    condition "librnt-missing" "librnt could not be loaded, so set RNT_LIBRNT to its path" empty

  let spawn program =
    condition "librnt-spawn" "The subsystem could not be started"
      ("program" |=| Concepts.Value.String program)

  let unnamable name =
    condition "librnt-unnamable" "A subsystem or language is named by one path segment without ':'"
      ("name" |=| Concepts.Value.String name)

  let closed () = condition "librnt-closed" "The subsystem is gone" empty

  let version () =
    condition "librnt-version" "The subsystem speaks another version of the wire" empty

  let out_of_turn () =
    condition "librnt-out-of-turn" "The subsystem said something out of turn" empty

  let misnamed name expected =
    condition "librnt-misnamed" "The subsystem greeted under another name"
      ("name" |=| Concepts.Value.String name & "expected" |=| Concepts.Value.String expected)

  let taken language =
    condition "evaluator-taken" "The subsystem offers a language its root already binds"
      ("language" |=| Concepts.Value.String language)

  let not_a_program () =
    condition "not-a-native-program" "The evaluator was given a program of another kind" empty

  let not_found () = condition "not-found" "The session or handle is not held" empty
  let unsupported () = condition "unsupported" "The receiver does not support that method" empty
  let invalid () = condition "invalid" "The arguments do not fit the method" empty
  let unfit () = condition "unfit-literal" "The tuples of a literal do not share its heading" empty

  let refusal name message fields =
    condition name message (List.fold_left (fun ps (k, v) -> ps & k |=| v) empty fields)
end

type ending = Exited of int | Signaled of int

type link =
  { channel: C.link structure ptr;
    name: string;
    key: string;
    root: Protocols.Handle.t;
    base: Protocols.Handle.t;
    lock: Mutex.t;
    spaces: (int, space) Hashtbl.t;
    sessions: int Atomic.t;
    asked: int Atomic.t;
    mutable offered: (string * Protocols.Handle.t) list;
    unplugging: bool Atomic.t;
    mutable live: bool }

and space =
  { link: link;
    number: int;
    serves: Concepts.Hash.hash;
    owner: unit -> Protocols.Handle.t option;
    handles: (int, Protocols.Handle.t) Hashtbl.t;
    next: int Atomic.t }

type message =
  { kind: C.Kind.t;
    id: Unsigned.UInt64.t;
    space: space option;
    handle: int option;
    protocol: int;
    method_: int;
    items: Wire.t list option }

let locked link f = Mutex.protect link.lock f
let list f xs = Wire.List (List.map f xs)
let strings = list (fun s -> Wire.String s)

let post link ?id ?session ?handle ?operation kind items =
  let m = make C.message in
  let set field = Option.iter (setf m field) in
  let start, count, kept = Wire.write items in
  setf m C.message_kind kind;
  set C.message_id id;
  set C.message_session (Option.map Unsigned.UInt64.of_int session);
  set C.message_handle (Option.map Unsigned.UInt64.of_int handle);
  set C.message_protocol (Option.map fst operation);
  set C.message_method (Option.map snd operation);
  setf m C.message_items start;
  setf m C.message_count count;
  let status =
    locked link (fun () ->
        if link.live then C.send link.channel (addr m) else C.Status.Disconnected )
  in
  ignore (Sys.opaque_identity (m, kept));
  status

let outcome = function
  | C.Status.Ok -> Ok ()
  | C.Status.Invalid -> Error (Error.invalid ())
  | _ -> Error (Error.closed ())

let send link ?id ?session ?handle kind items = outcome (post link ?id ?session ?handle kind items)

let refuse link id c =
  send link ~id C.Kind.Error
    [ Wire.String (Concepts.Condition.name c);
      Wire.String (Concepts.Condition.message c);
      list (fun f -> Wire.Field f) (Concepts.Condition.properties c) ]

let space_at link number = locked link (fun () -> Hashtbl.find_opt link.spaces number)

let rec receive link =
  if Atomic.compare_and_set link.unplugging true false then ignore (post link C.Kind.Stop []);
  let m = make C.message in
  match
    locked link (fun () ->
        if not link.live then Some C.Status.Disconnected
        else if C.ready link.channel 100 then Some (C.receive link.channel (addr m))
        else None )
  with
  | None -> receive link
  | Some C.Status.Ok ->
      let message =
        { kind= getf m C.message_kind;
          id= getf m C.message_id;
          space= Option.bind (Wire.number (getf m C.message_session)) (space_at link);
          handle= Wire.number (getf m C.message_handle);
          protocol= getf m C.message_protocol;
          method_= getf m C.message_method;
          items= Wire.of_message m }
      in
      C.free (addr m);
      Ok message
  | Some C.Status.Unsupported -> Error (Error.version ())
  | Some _ -> Error (Error.closed ())

let export space handle =
  let number = Atomic.fetch_and_add space.next 1 in
  locked space.link (fun () -> Hashtbl.replace space.handles number handle);
  number

let held space number =
  locked space.link (fun () -> Hashtbl.find_opt space.handles number)
  |> Option.to_result ~none:(Error.not_found ())

let owned space number =
  let* handle = held space number in
  Option.to_result ~none:(Error.not_found ()) (Protocols.Handle.copy handle)

let forget space number =
  locked space.link (fun () ->
      let handle = Hashtbl.find_opt space.handles number in
      Hashtbl.remove space.handles number;
      handle )
  |> Option.iter Protocols.Handle.release

let close space =
  let link = space.link in
  let handles, live =
    locked link (fun () ->
        Hashtbl.remove link.spaces space.number;
        let handles = Hashtbl.to_seq_values space.handles |> List.of_seq in
        Hashtbl.reset space.handles; handles, link.live )
  in
  if live then ignore (post link ~session:space.number C.Kind.Close_session []);
  List.iter Protocols.Handle.release handles

let attach link session =
  let serves = Protocols.Handle.hash session in
  let found =
    locked link (fun () ->
        Hashtbl.to_seq_values link.spaces
        |> Seq.find (fun space -> Concepts.Hash.hash_equals space.serves serves) )
  in
  match found with
  | Some space -> Ok space
  | None ->
      let* interface = Protocols.Handle.require Protocols.Session.from session in
      let space =
        { link;
          number= Atomic.fetch_and_add link.sessions 1;
          serves;
          owner= Protocols.Handle.borrow session;
          handles= Hashtbl.create 16;
          next= Atomic.make 1 }
      in
      locked link (fun () -> Hashtbl.replace link.spaces space.number space);
      Protocols.Session.place interface link.key
        (Some
           (Protocols.Handle.make
              object
                inherit Kernel.Lifecycle.counted
                inherit Kernel.Identity.of_id
                method to_string = "librnt-space"
                method protocols : Protocols.Handle.protocol list = []
                method destroy = close space
              end ) );
      Ok space

let described domain = {Protocols.Schematics.domain; provenance= []}

let heading_of {Concepts.Tuple.attributes; _} =
  BatMap.String.map
    (fun v ->
      described (match v with Concepts.Value.String _ -> "string" | Integer _ -> "integer") )
    attributes

let literal heading tuples =
  if List.for_all (fun t -> BatMap.String.equal ( = ) (heading_of t) heading) tuples then
    Ok (Kernel.EphemeralRelation.literal heading tuples)
  else Error (Error.unfit ())

let materialize = function
  | Wire.Relation (attributes, tuples) ->
      let heading =
        List.fold_left
          (fun h (name, d) -> BatMap.String.add name (described d) h)
          BatMap.String.empty attributes
      in
      if BatMap.String.cardinal heading <> List.length attributes then Error (Error.invalid ())
      else literal heading tuples
  | Wire.Multigroup tuples ->
      literal (match tuples with t :: _ -> heading_of t | [] -> BatMap.String.empty) tuples
  | _ -> Error (Error.invalid ())

let handle f = function Wire.Handle n -> f n | _ -> Error (Error.invalid ())
let optional f = function Wire.Nothing -> Ok None | item -> Result.map Option.some (f item)

let scalar = function
  | Wire.String s -> Ok (Concepts.Value.String s)
  | Wire.Integer n -> Ok (Concepts.Value.Integer n)
  | _ -> Error (Error.invalid ())

type Protocols.Handle.protocol += Parsed of Protocols.Evaluator.kind

let kind_of handle =
  Protocols.Handle.into handle (function Parsed kind -> Some kind | _ -> None)
  |> Option.map (fun i -> Protocols.Handle.invoke i Fun.id)
  |> Option.to_result ~none:(Error.invalid ())

let pairs map =
  list (fun (k, v) -> Wire.List [Wire.String k; Wire.String v]) (BatMap.String.bindings map)

let attributes relation =
  let origin {Protocols.Schematics.source; attribute} =
    Wire.List [strings source; Wire.String attribute]
  in
  list
    (fun (name, {Protocols.Schematics.domain; provenance}) ->
      Wire.List [Wire.Attribute (name, domain); list origin provenance] )
    (BatMap.String.bindings relation)

let description = function
  | Protocols.Schematics.Relation relation -> Wire.List [Wire.String "relation"; attributes relation]
  | Protocols.Schematics.Tuple {relation; attributes= named} ->
      Wire.List [Wire.String "tuple"; attributes relation; pairs named]
  | Protocols.Schematics.Multigroup named -> Wire.List [Wire.String "multigroup"; pairs named]

let mode {Concepts.Mode.bound; yields} =
  Wire.List
    [ strings (BatSet.String.elements bound);
      ( match yields with
      | Concepts.Cardinality.Bounded n when n > 0 -> Wire.Integer n
      | Concepts.Cardinality.Bounded _ | Concepts.Cardinality.Empty -> Wire.String "empty"
      | Concepts.Cardinality.Finite -> Wire.String "finite"
      | Concepts.Cardinality.Countable -> Wire.String "countable" ) ]

let hash h = Wire.String (Concepts.Hash.to_hum_string h)

let call space receiver operation args =
  let open Protocols in
  let on from f = Result.bind (Option.to_result ~none:(Error.unsupported ()) (from receiver)) f in
  let ( >>| ) r f = Result.map f r in
  let export h = [Wire.Handle (export space h)] in
  let held = held space in
  let inputs items = Utilities.List.sequence (List.map (handle held) items) in
  let binding = optional (function Wire.Handle n -> owned space n | item -> materialize item) in
  match operation, args with
  | C.Directory_list, [] ->
      on Directory.from (fun d ->
          Directory.list d >>| fun names -> [strings (BatFingerTree.to_list names)] )
  | C.Directory_find, [Wire.String name] ->
      on Directory.from (fun d ->
          Directory.find d name >>| Option.fold ~none:[Wire.Nothing] ~some:export )
  | C.Registry_update, [Wire.String name; expected; value] ->
      on Registry.from (fun r ->
          let* expected = optional (handle held) expected in
          let* value = binding value in
          let updated = Registry.update r name expected value in
          if not (Result.value updated ~default:false) then Option.iter Handle.release value;
          updated >>| fun bound -> [Wire.Bool bound] )
  | C.Associative_update, [Wire.String name; value] ->
      on Associative.from (fun a ->
          let* value = binding value in
          let successor = Associative.update a name value in
          Option.iter Handle.release value;
          successor >>| fun s -> export (Handle.from s) )
  | C.Relation_contains, [Wire.Tuple t] ->
      on Relation.from (fun r -> Relation.contains r t >>| fun found -> [Wire.Bool found])
  | C.Relation_modes, [] ->
      on Relation.from (fun r -> Relation.modes r >>| fun ms -> [list mode ms])
  | C.Enumerable_enumerate, [] -> on Enumerable.from (fun e -> Enumerable.enumerate e >>| export)
  | C.Cursor_fetch, [Wire.Integer limit] ->
      on Cursor.from (fun c ->
          Cursor.fetch c limit
          >>| fun {tuples; exhausted} ->
          [Wire.Bool exhausted; list (fun t -> Wire.Tuple t) (BatFingerTree.to_list tuples)] )
  | C.Schematics_describe, [] ->
      on Schematics.from (fun s -> Schematics.describe s >>| fun d -> [description d])
  | C.Executable_invoke, [Wire.List items; Wire.Handle within] ->
      on Executable.from (fun e ->
          let* inputs = inputs items in
          let* within = held within in
          Executable.invoke e inputs ~within >>| export )
  | C.Evaluator_parse, [Wire.String source] ->
      on Evaluator.from (fun e ->
          Evaluator.parse e source >>| fun kind -> export (Kernel.Prototype.mixture [Parsed kind]) )
  | C.Evaluator_eval, [Wire.Handle kind; Wire.List items; Wire.Handle within] ->
      on Evaluator.from (fun e ->
          let* kind = Result.bind (held kind) kind_of in
          let* inputs = inputs items in
          let* within = held within in
          Evaluator.eval e kind inputs ~within >>| export )
  | C.Indexed_indexes, [] -> on Indexed.from (fun i -> Ok [strings (Indexed.indexes i)])
  | C.Indexed_lookup, [Wire.String name; key] ->
      let* key = scalar key in
      on Indexed.from (fun i -> Indexed.lookup i name key >>| export)
  | C.Addressable_address, [] -> on Addressable.from (fun a -> Ok [hash (Addressable.address a)])
  | C.Admission_check, [] ->
      on Admission.from (fun a ->
          Admission.check a
          >>| fun violations ->
          [list (fun (name, t) -> Wire.List [Wire.String name; Wire.Tuple t]) violations] )
  | C.Session_state, [] ->
      on Session.from (fun s ->
          Ok
            [ Option.fold ~none:Wire.Nothing
                ~some:(fun {Session.snapshot} -> hash snapshot)
                (Session.state s) ] )
  | C.Session_pin, [Wire.String snapshot] ->
      on Session.from (fun s ->
          let* snapshot =
            Option.to_result ~none:(Error.invalid ()) (Concepts.Hash.of_hum_string snapshot)
          in
          Ok
            ( Session.pin s {Session.snapshot};
              [] ) )
  | C.Session_place, [Wire.String key; value] ->
      on Session.from (fun s ->
          let* value = optional (handle (owned space)) value in
          Ok (Session.place s key value; []) )
  | _ -> Error (Error.invalid ())

let answer link (m : message) =
  let required failure = Option.to_result ~none:(failure ()) in
  let served =
    let* operation = required Error.unsupported (C.operation m.protocol m.method_) in
    let* args = required Error.invalid m.items in
    let* space = required Error.not_found m.space in
    let* receiver = Result.bind (required Error.not_found m.handle) (held space) in
    let* session = required Error.not_found (space.owner ()) in
    Protocols.Handle.releasing session (fun () ->
        Kernel.Session.within session (fun () -> call space receiver operation args) )
  in
  match served with
  | Error c -> refuse link m.id c
  | Ok results -> (
    match post link ~id:m.id ~operation:(m.protocol, m.method_) C.Kind.Reply results with
    | C.Status.Invalid -> refuse link m.id (Error.invalid ())
    | status -> outcome status )

let drop (m : message) =
  match m.space, m.handle with Some space, Some number -> forget space number | _ -> ()

let rec await link expected =
  let* (m : message) = receive link in
  match m.kind with
  | C.Kind.Request ->
      let* () = answer link m in
      await link expected
  | C.Kind.Drop -> drop m; await link expected
  | _ -> expected m

let ask link ?session kind items =
  let id = Unsigned.UInt64.of_int (Atomic.fetch_and_add link.asked 1) in
  let* () = send link ~id ?session kind items in
  let* (m : message) =
    await link (fun (m : message) ->
        match m.kind with
        | (C.Kind.Reply | C.Kind.Error) when Unsigned.UInt64.equal m.id id -> Ok m
        | C.Kind.Bye -> Error (Error.closed ())
        | _ -> Error (Error.out_of_turn ()) )
  in
  match m.kind, m.items with
  | C.Kind.Reply, Some items -> Ok items
  | C.Kind.Error, Some [Wire.String name; Wire.String message; Wire.List fields] ->
      Error
        (Error.refusal name message
           (List.filter_map (function Wire.Field f -> Some f | _ -> None) fields) )
  | _ -> Error (Error.out_of_turn ())

let evaluate link language source inputs within =
  let* space = attach link (Option.value (Kernel.Session.current ()) ~default:link.base) in
  let lent =
    List.map (fun h -> Option.map (export space) (Protocols.Handle.copy h)) (within :: inputs)
  in
  let evaluated =
    match List.filter_map Fun.id lent with
    | within :: inputs when not (List.mem None lent) -> (
        let* answer =
          ask link ~session:space.number C.Kind.Evaluate
            [ Wire.String language;
              Wire.String source;
              Wire.Handle within;
              list (fun n -> Wire.Handle n) inputs ]
        in
        match answer with
        | [Wire.Handle number] -> owned space number
        | [item] -> materialize item
        | _ -> Error (Error.out_of_turn ()) )
    | _ -> Error (Error.not_found ())
  in
  List.iter (Option.iter (forget space)) lent;
  evaluated

type Protocols.Evaluator.kind += Source of string

let evaluator link language =
  object (self)
    inherit Kernel.Lifecycle.null
    inherit Kernel.Identity.of_id
    method to_string = link.name ^ ":" ^ language
    method parse source = Ok (Source source)

    method eval kind inputs ~within =
      match kind with
      | Source source -> evaluate link language source inputs within
      | _ -> Error (Error.not_a_program ())

    method protocols : Protocols.Handle.protocol list = [Protocols.Evaluator.make self]
  end

let nameable name = name <> "" && not (String.contains name ':' || String.contains name '\\')
let evaluators link = Kernel.Path.(link.name @/ "evaluator" @/ this)

let offer link = function
  | Wire.String language when nameable language -> (
      let evaluator = evaluator link language in
      let bound = Protocols.Handle.make evaluator in
      match Kernel.Path.update link.root (evaluators link) language None (Some bound) with
      | Ok true -> Ok (link.offered <- (language, Protocols.Handle.make evaluator) :: link.offered)
      | Ok false ->
          Protocols.Handle.release bound;
          Error (Error.taken language)
      | Error c -> Protocols.Handle.release bound; Error c )
  | Wire.String language -> Error (Error.unnamable language)
  | _ -> Error (Error.out_of_turn ())

let withdraw link (language, evaluator) =
  ignore (Kernel.Path.update link.root (evaluators link) language (Some evaluator) None);
  Protocols.Handle.release evaluator

let welcome link =
  let* offered = ask link C.Kind.Offers [] in
  let* () = Kernel.Initialization.mount link.root link.name in
  let* () =
    match offered with
    | [Wire.List languages] -> Utilities.List.foldm_left (fun () -> offer link) () languages
    | _ -> Error (Error.out_of_turn ())
  in
  let* space = attach link link.base in
  let* root = Kernel.Path.lookup link.root Kernel.Path.(link.name @/ this) in
  Ok (space, export space root)

let greet link =
  let* (hello : message) = receive link in
  match hello with
  | {kind= C.Kind.Hello; items= Some [Wire.String name]; id; _} -> (
    match if name = link.name then welcome link else Error (Error.misnamed name link.name) with
    | Ok (space, root) -> send link ~id ~session:space.number ~handle:root C.Kind.Welcome []
    | Error c ->
        ignore (refuse link id c);
        Error c )
  | _ -> Error (Error.out_of_turn ())

let finish link clean =
  let spaces =
    locked link (fun () ->
        link.live <- false;
        Hashtbl.to_seq_values link.spaces |> List.of_seq )
  in
  let detach space =
    space.owner ()
    |> Option.iter (fun session ->
        Protocols.Handle.releasing session (fun () ->
            Protocols.Session.from session
            |> Option.iter (fun i -> Protocols.Session.place i link.key None) ) )
  in
  List.iter detach spaces;
  List.iter (withdraw link) link.offered;
  if not clean then C.kill link.channel;
  let code = allocate int 0 and signaled = allocate bool false in
  ignore (C.exited link.channel true code signaled);
  C.close link.channel;
  if !@signaled then Signaled !@code else Exited !@code

let serve link =
  let served =
    try
      let* () = greet link in
      await link (fun (m : message) ->
          match m.kind with C.Kind.Bye -> Ok () | _ -> Error (Error.out_of_turn ()) )
    with e ->
      ignore (finish link false);
      raise e
  in
  finish link (Result.is_ok served), served

let unplug link = Atomic.set link.unplugging true
let links = Atomic.make 0

let spawn ~root ~session name program arguments =
  if not (nameable name) then Error (Error.unnamable name)
  else
    let strings = List.map CArray.of_string (program :: arguments) in
    let argv = CArray.of_list (ptr char) (List.map CArray.start strings @ [from_voidp char null]) in
    let spawned =
      try Ok (C.spawn program (CArray.start argv)) with Dl.DL_error _ -> Error (Error.missing ())
    in
    ignore (Sys.opaque_identity (strings, argv));
    match spawned with
    | Error c -> Error c
    | Ok None -> Error (Error.spawn program)
    | Ok (Some channel) ->
        Ok
          { channel;
            name;
            key= "librnt-" ^ Int.to_string (Atomic.fetch_and_add links 1);
            root;
            base= session;
            lock= Mutex.create ();
            spaces= Hashtbl.create 4;
            sessions= Atomic.make 1;
            asked= Atomic.make 1;
            offered= [];
            unplugging= Atomic.make false;
            live= true }
