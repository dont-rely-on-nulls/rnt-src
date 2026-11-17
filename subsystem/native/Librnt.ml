open Rnt

module Error = struct
  open Concepts.Condition

  let closed () = condition "librnt-closed" "The subsystem is gone" empty
  let spawn program = condition "librnt-spawn" "The subsystem could not be started" ("program" |=| Concepts.Value.String program)
  let malformed () = condition "malformed-librnt-frame" "The subsystem sent a frame librnt never writes" empty
  let out_of_turn () = condition "librnt-out-of-turn" "The subsystem said something out of turn" empty

  let version number =
    condition "librnt-version" "The subsystem speaks another version of the wire"
      ("version" |=| Concepts.Value.Integer number)

  let unknown_handle number =
    condition "unknown-handle" "The subsystem named a handle it does not hold"
      ("handle" |=| Concepts.Value.Integer number)

  let not_found name =
    condition "not-found" "The name names nothing under the handle" ("name" |=| Concepts.Value.String name)

  let unsupported () = condition "unsupported" "The handle does not support that protocol" empty
  let refused name = condition "refused" "The name is not bound to what was expected" ("name" |=| Concepts.Value.String name)
  let mixed () = condition "mixed-multigroup" "The tuples of a multigroup do not share one heading" empty
  let unfit () = condition "unfit-relation" "The tuples of a relation do not fit its heading" empty

  let taken language =
    condition "evaluator-taken" "The subsystem offers a language its root already binds"
      ("language" |=| Concepts.Value.String language)

  let not_a_program () = condition "not-a-native-program" "The evaluator was given a program of another kind" empty
end

let wire_version = 2

(* librnt's frames, as wire.h describes them: a length, a kind, then
   fields, where an item is a tag byte and its payload. *)
module Write = struct
  let frame kind fill =
    let body = Buffer.create 64 in
    Buffer.add_char body kind;
    fill body;
    let header = Bytes.create 4 in
    Bytes.set_int32_be header 0 (Int32.of_int (Buffer.length body));
    Bytes.to_string header ^ Buffer.contents body

  let u64 buffer number = Buffer.add_int64_be buffer (Int64.of_int number)
  let count buffer number = Buffer.add_int32_be buffer (Int32.of_int number)
  let string buffer s = Buffer.add_char buffer 's'; count buffer (String.length s); Buffer.add_string buffer s
  let handle buffer number = Buffer.add_char buffer 'h'; u64 buffer number
  let bool buffer truth = Buffer.add_char buffer 'b'; Buffer.add_uint8 buffer (Bool.to_int truth)
  let list buffer length = Buffer.add_char buffer 'l'; count buffer length

  let value buffer = function
    | Concepts.Value.String s -> string buffer s
    | Concepts.Value.Integer n -> Buffer.add_char buffer 'i'; u64 buffer n

  let field buffer (name, v) = Buffer.add_char buffer 'f'; string buffer name; value buffer v

  let attribute buffer (name, {Protocols.Schematics.domain; _}) =
    Buffer.add_char buffer 'a'; string buffer name; string buffer domain

  let tuple buffer {Concepts.Tuple.type_; attributes} =
    Buffer.add_char buffer 't';
    string buffer type_;
    list buffer (BatMap.String.cardinal attributes);
    BatMap.String.iter (fun name v -> field buffer (name, v)) attributes
end

module Read = struct
  exception Malformed

  type t = {data: string; mutable at: int}

  let of_string data = {data; at= 0}

  let take r length =
    if length < 0 || r.at + length > String.length r.data then raise Malformed;
    let at = r.at in
    r.at <- at + length;
    at

  let u8 r = Char.code r.data.[take r 1]
  let u16 r = String.get_uint16_be r.data (take r 2)
  let u64 r = Int64.to_int (String.get_int64_be r.data (take r 8))
  let count r = Int32.to_int (String.get_int32_be r.data (take r 4)) land 0xffff_ffff
  let peek r = if r.at < String.length r.data then Some r.data.[r.at] else None
  let tag r c = if r.data.[take r 1] <> c then raise Malformed
  let finished r = if r.at <> String.length r.data then raise Malformed

  let string r =
    tag r 's';
    let length = count r in
    String.sub r.data (take r length) length

  let integer r = tag r 'i'; u64 r
  let handle r = tag r 'h'; u64 r
  let value r = match peek r with Some 'i' -> Concepts.Value.Integer (integer r) | _ -> Concepts.Value.String (string r)

  let list r item =
    tag r 'l';
    let rec loop read = function 0 -> List.rev read | n -> loop (item r :: read) (n - 1) in
    loop [] (count r)

  let tuple r =
    tag r 't';
    let type_ = string r in
    let fields = list r (fun r -> tag r 'f'; let name = string r in name, value r) in
    let attributes = BatMap.String.of_list fields in
    if BatMap.String.cardinal attributes <> List.length fields then raise Malformed;
    {Concepts.Tuple.type_; attributes}

  let attribute r =
    tag r 'a';
    let name = string r in
    name, {Protocols.Schematics.domain= string r; provenance= []}

  let optional r f = match peek r with Some 'n' -> ignore (take r 1); None | _ -> Some (f r)

  let entry r =
    optional r (fun r ->
        match peek r with
        | Some 'h' -> `Handle (handle r)
        | Some 'r' ->
            ignore (take r 1);
            let heading = BatMap.String.of_list (list r attribute) in
            `Relation (heading, list r tuple)
        | Some 'm' -> ignore (take r 1); `Multigroup (list r tuple)
        | _ -> raise Malformed )

  let refusal r =
    let name = string r in
    let message = string r in
    ignore (list r (fun r -> tag r 'f'; ignore (string r); value r));
    finished r;
    Concepts.Condition.(condition name message empty)
end

type entry =
  [ `Handle of int
  | `Relation of Protocols.Schematics.relation_description * Concepts.Tuple.t list
  | `Multigroup of Concepts.Tuple.t list ]

type request =
  | List
  | Find of string
  | Bind of string * int option * entry option
  | Successor of string * entry option
  | Cursor
  | Contains of Concepts.Tuple.t
  | Heading
  | Fetch of int
  | Evaluate of string * string * int list
  | Unknown

let request r protocol operation =
  let parsed =
    match protocol, operation with
    | 1, 1 -> List
    | 1, 2 -> Find (Read.string r)
    | 2, 1 ->
        let name = Read.string r in
        let expected = Read.optional r Read.handle in
        Bind (name, expected, Read.entry r)
    | 3, 1 ->
        let name = Read.string r in
        Successor (name, Read.entry r)
    | 4, 1 -> Cursor
    | 4, 2 -> Contains (Read.tuple r)
    | 4, 3 -> Heading
    | 5, 1 -> Fetch (Read.integer r)
    | 6, 1 ->
        let evaluator = Read.string r in
        let source = Read.string r in
        Evaluate (evaluator, source, Read.list r Read.handle)
    | _ -> Unknown
  in
  (match parsed with Unknown -> () | _ -> Read.finished r);
  parsed

(* [root] is the kernel's, borrowed, where the programs the subsystem
   runs find their evaluators. *)
type t =
  { channel: Unix.file_descr;
    pid: int;
    root: Protocols.Handle.t;
    handles: (int, Protocols.Handle.t) Hashtbl.t;
    mutable next: int;
    mutable asked: int;
    unplug: bool Atomic.t;
    mutable unplugged: bool;
    mutable gone: bool }

(* There is no init system yet, so the kernel starts the subsystem
   itself, as it does Karuta's node, naming its end of the channel on
   RNT_CHANNEL. *)
let spawn ~root program arguments =
  let kernel, subsystem = Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.clear_close_on_exec subsystem;
  let environment =
    Array.append [|"RNT_CHANNEL=" ^ Int.to_string (Obj.magic subsystem : int)|] (Unix.environment ())
  in
  match
    Unix.create_process_env program
      (Array.of_list (program :: arguments))
      environment Unix.stdin Unix.stdout Unix.stderr
  with
  | pid ->
      Unix.close subsystem;
      Ok
        { channel= kernel;
          pid;
          root;
          handles= Hashtbl.create 16;
          next= 1;
          asked= 0;
          unplug= Atomic.make false;
          unplugged= false;
          gone= false }
  | exception Unix.Unix_error _ ->
      Unix.close kernel; Unix.close subsystem; Error (Error.spawn program)

let unplug session = Atomic.set session.unplug true

let rec send session message at =
  if at < String.length message then
    match Unix.write_substring session.channel message at (String.length message - at) with
    | written -> send session message (at + written)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> send session message at

let send session message =
  match send session message 0 with
  | () -> Ok ()
  | exception Unix.Unix_error _ -> Error (Error.closed ())

(* Unplugging is asked between reads, so a stop never lands inside
   another frame. *)
let stop session =
  if Atomic.get session.unplug && not session.unplugged then begin
    session.unplugged <- true;
    ignore (send session (Write.frame 'S' ignore))
  end

let rec fill session bytes at length =
  if length > 0 then begin
    stop session;
    match Unix.read session.channel bytes at length with
    | 0 -> raise End_of_file
    | read -> fill session bytes (at + read) (length - read)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> fill session bytes at length
  end

let receive session =
  let header = Bytes.create 4 in
  match fill session header 0 4 with
  | exception (End_of_file | Unix.Unix_error _) -> None
  | () -> (
      let length = Int32.to_int (Bytes.get_int32_be header 0) land 0xffff_ffff in
      if length > 64 * 1024 * 1024 then None
      else
        let body = Bytes.create length in
        match fill session body 0 length with
        | exception (End_of_file | Unix.Unix_error _) -> None
        | () -> Some (Read.of_string (Bytes.to_string body)) )

let hold session handle =
  let number = session.next in
  session.next <- number + 1;
  Hashtbl.replace session.handles number handle;
  number

let held session number =
  Hashtbl.find_opt session.handles number |> Option.to_result ~none:(Error.unknown_handle number)

let forget session number =
  Hashtbl.find_opt session.handles number |> Option.iter Protocols.Handle.release;
  Hashtbl.remove session.handles number

let supported from handle = Option.to_result ~none:(Error.unsupported ()) (from handle)
let domain = function Concepts.Value.String _ -> "string" | Concepts.Value.Integer _ -> "integer"

let heading_of {Concepts.Tuple.attributes; _} =
  BatMap.String.map (fun v -> {Protocols.Schematics.domain= domain v; provenance= []}) attributes

(* A relation is the literal relation of its heading and tuples, which
   must fit it, and a multigroup that of its tuples, which must share
   one heading. *)
let object_of session = function
  | `Handle number ->
      Result.bind (held session number) (fun handle ->
          Option.to_result ~none:(Error.unsupported ()) (Protocols.Handle.copy handle) )
  | `Relation (heading, tuples) ->
      let fits tuple = BatMap.String.equal ( = ) (heading_of tuple) heading in
      if List.for_all fits tuples then Ok (Kernel.EphemeralRelation.literal heading tuples)
      else Error (Error.unfit ())
  | `Multigroup [] -> Ok (Kernel.EphemeralRelation.literal BatMap.String.empty [])
  | `Multigroup (first :: _ as tuples) ->
      let heading = heading_of first in
      let same tuple = BatMap.String.equal ( = ) (heading_of tuple) heading in
      if List.for_all same tuples then Ok (Kernel.EphemeralRelation.literal heading tuples)
      else Error (Error.mixed ())

let answer session handle =
  let open Utilities.Result in
  let nothing _ = () in
  function
  | List ->
      let* directory = supported Protocols.Directory.from handle in
      let* names = Protocols.Directory.list directory in
      let names = BatFingerTree.to_list names in
      Ok (fun buffer -> Write.list buffer (List.length names); List.iter (Write.string buffer) names)
  | Find name -> (
      let* directory = supported Protocols.Directory.from handle in
      let* found = Protocols.Directory.find directory name in
      match found with
      | None -> Error (Error.not_found name)
      | Some child ->
          let number = hold session child in
          Ok (fun buffer -> Write.handle buffer number) )
  | Bind (name, expected, entry) ->
      let* registry = supported Protocols.Registry.from handle in
      let* expected = Option.map (held session) expected |> Utilities.Option.sequence in
      let* value = Option.map (object_of session) entry |> Utilities.Option.sequence in
      let* bound = Protocols.Registry.update registry name expected value in
      if bound then Ok nothing
      else (Option.iter Protocols.Handle.release value; Error (Error.refused name))
  | Successor (name, entry) ->
      let* associative = supported Protocols.Associative.from handle in
      let* value = Option.map (object_of session) entry |> Utilities.Option.sequence in
      let* successor = Protocols.Associative.update associative name value in
      let number = hold session (Protocols.Handle.from successor) in
      Ok (fun buffer -> Write.handle buffer number)
  | Cursor ->
      let* _ = supported Protocols.Enumerable.from handle in
      let* cursor = Protocols.Enumerable.cursor handle in
      let number = hold session cursor in
      Ok (fun buffer -> Write.handle buffer number)
  | Contains tuple ->
      let* relation = supported Protocols.Relation.from handle in
      let* found = Protocols.Relation.contains relation tuple in
      Ok (fun buffer -> Write.bool buffer found)
  | Heading ->
      let* _ = supported Protocols.Relation.from handle in
      let* heading = Protocols.Relation.heading handle in
      let attributes = BatMap.String.bindings heading in
      Ok
        (fun buffer ->
          Write.list buffer (List.length attributes);
          List.iter (Write.attribute buffer) attributes )
  | Fetch limit ->
      let* cursor = supported Protocols.Cursor.from handle in
      let* {tuples; exhausted} = Protocols.Cursor.fetch cursor (max 0 limit) in
      let tuples = BatFingerTree.to_list tuples in
      Ok
        (fun buffer ->
          Write.bool buffer exhausted;
          Write.list buffer (List.length tuples);
          List.iter (Write.tuple buffer) tuples )
  | Evaluate (evaluator, source, inputs) ->
      let* inputs = List.map (held session) inputs |> Utilities.List.sequence in
      let* program = Kernel.Program.load session.root ~evaluator ~source in
      Protocols.Handle.releasing program (fun () ->
          let* executable = Protocols.Executable.require program in
          let* relation = Protocols.Executable.invoke executable inputs ~within:handle in
          let number = hold session relation in
          Ok (fun buffer -> Write.handle buffer number) )
  | Unknown -> Error (Error.unsupported ())

let reply id = function
  | Ok results -> Write.frame 'R' (fun buffer -> Write.u64 buffer id; results buffer)
  | Error c ->
      let first = List.hd (String.split_on_char '\n' (Concepts.Condition.to_string_hum c)) in
      let name, message =
        match BatString.split first ~by:": " with
        | split -> split
        | exception Not_found -> first, ""
      in
      Write.frame 'E' (fun buffer ->
          Write.u64 buffer id; Write.string buffer name; Write.string buffer message; Write.list buffer 0 )

(* Both ends serve the other's requests while they wait for an answer
   of their own, so a program the subsystem evaluates can call back
   into the kernel, as deep as the calls nest. *)
let step session r =
  match Char.chr (Read.u8 r) with
  | 'Q' ->
      let id = Read.u64 r in
      let number = Read.u64 r in
      let protocol = Read.u8 r in
      let operation = Read.u8 r in
      let parsed = request r protocol operation in
      let results = Result.bind (held session number) (fun handle -> answer session handle parsed) in
      Result.map (fun () -> `Served) (send session (reply id results))
  | 'D' ->
      let number = Read.u64 r in
      Read.finished r;
      forget session number;
      Ok `Served
  | 'B' -> Read.finished r; Ok `Left
  | ('R' | 'E') as kind -> Ok (`Answered (kind, Read.u64 r, r))
  | _ -> Error (Error.out_of_turn ())

let rec await session id =
  let open Utilities.Result in
  match receive session with
  | None -> Error (Error.closed ())
  | Some r -> (
      let* stepped = step session r in
      match stepped with
      | `Served -> await session id
      | `Answered (kind, answered, r) when answered = id -> Ok (kind, r)
      | `Answered _ | `Left -> Error (Error.out_of_turn ()) )

(* What the kernel asks the subsystem: what it offers, and to evaluate a
   program in a language it offers. *)
let offers = 1
let evaluation = 2

let ask session operation fill =
  let open Utilities.Result in
  if session.gone then Error (Error.closed ())
  else begin
    session.asked <- session.asked + 1;
    let id = session.asked in
    let* () =
      send session
        (Write.frame 'Q' (fun buffer -> Write.u64 buffer id; Buffer.add_uint8 buffer operation; fill buffer))
    in
    await session id
  end

(* The subsystem is lent the program's inputs and the directory its
   paths are read under, as copies forgotten once it answers. *)
let evaluate session language source inputs within =
  let open Utilities.Result in
  let lend handle = Protocols.Handle.copy handle |> Option.map (hold session) in
  let lent = List.filter_map lend (within :: inputs) in
  let outcome =
    match lent with
    | within :: lent_inputs when List.length lent_inputs = List.length inputs -> (
        try
          let* kind, r =
            ask session evaluation (fun buffer ->
                Write.string buffer language;
                Write.string buffer source;
                Write.handle buffer within;
                Write.list buffer (List.length lent_inputs);
                List.iter (Write.handle buffer) lent_inputs )
          in
          match kind with
          | 'R' -> (
              match Read.entry r with
              | Some entry -> Read.finished r; object_of session entry
              | None -> Error (Error.malformed ()) )
          | _ -> Error (Read.refusal r)
        with Read.Malformed | Invalid_argument _ -> Error (Error.malformed ()) )
    | _ -> Error (Error.unsupported ())
  in
  List.iter (forget session) lent;
  outcome

type Kernel.Program.kind += Native of string

class evaluator session language =
  object (self)
    inherit Kernel.Lifecycle.null
    inherit Kernel.Identity.of_id
    method to_string = language
    method parse source = Ok (Native source)

    method eval kind inputs ~within =
      match kind with
      | Native source -> evaluate session language source inputs within
      | _ -> Error (Error.not_a_program ())

    method protocols : Protocols.Handle.protocol list = [Protocols.Evaluator.make self]
  end

let bind_new into path name value =
  match Kernel.Path.update into path name None (Some value) with
  | Ok true -> Ok true
  | Ok false -> Protocols.Handle.release value; Ok false
  | Error c -> Protocols.Handle.release value; Error c

(* Each language offered is bound as \<subsystem>\evaluator\<language>,
   so programs name it as <subsystem>:<language>. *)
let offer session subsystem language =
  let open Utilities.Result in
  let* _ = bind_new subsystem Kernel.Path.this "evaluator" (Kernel.Namespace.make ()) in
  let evaluator = Protocols.Handle.make (new evaluator session language) in
  let* bound = bind_new subsystem Kernel.Path.("evaluator" @/ this) language evaluator in
  if bound then Ok (Logger.(log Info ("offered " ^ language))) else Error (Error.taken language)

let probe session =
  let open Utilities.Result in
  let* kind, r = ask session offers ignore in
  match kind with
  | 'R' ->
      let languages = Read.list r Read.string in
      Read.finished r; Ok languages
  | _ -> Error (Read.refusal r)

let hello session subsystem r =
  let open Utilities.Result in
  if Char.chr (Read.u8 r) <> 'H' then Error (Error.out_of_turn ())
  else
    let id = Read.u64 r in
    let version = Read.u16 r in
    let name = Read.string r in
    Read.finished r;
    if version <> wire_version then Error (Error.version version)
    else begin
      Logger.(log Info ("plugging " ^ name));
      let* languages = probe session in
      let* () = Utilities.List.foldm_left (fun () -> offer session subsystem) () languages in
      let* root = Option.to_result ~none:(Error.unsupported ()) (Protocols.Handle.copy subsystem) in
      let number = hold session root in
      send session (reply id (Ok (fun buffer -> Write.handle buffer number)))
    end

let rec serving session =
  match receive session with
  | None -> Error (Error.closed ())
  | Some r -> (
      match step session r with
      | Ok `Served -> serving session
      | Ok `Left -> Ok ()
      | Ok (`Answered _) -> Error (Error.out_of_turn ())
      | Error c -> Error c )

(* Serves the subsystem from its hello to its bye, then forgets every
   handle it still holds and waits for the process. *)
let serve session subsystem =
  let outcome =
    match receive session with
    | None -> Error (Error.closed ())
    | Some r -> (
        try Result.bind (hello session subsystem r) (fun () -> serving session)
        with Read.Malformed | Invalid_argument _ -> Error (Error.malformed ()) )
  in
  session.gone <- true;
  Hashtbl.iter (fun _ handle -> Protocols.Handle.release handle) session.handles;
  Hashtbl.reset session.handles;
  Unix.close session.channel;
  let rec wait () =
    match Unix.waitpid [] session.pid with
    | _, status -> status
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
  in
  let status = wait () in
  Result.map (fun () -> status) outcome
