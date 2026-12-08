open Rnt
open Ctypes

type t =
  | Nothing
  | Bool of bool
  | Integer of int
  | String of string
  | Handle of int
  | Attribute of (string * string)
  | Field of (string * Concepts.Value.value)
  | Tuple of Concepts.Tuple.t
  | Relation of (string * string) list * Concepts.Tuple.t list
  | Multigroup of Concepts.Tuple.t list
  | List of t list

exception Malformed

let number id =
  let n = Unsigned.UInt64.to_int64 id in
  if Int64.compare n 0L >= 0 && Int64.compare n (Int64.of_int max_int) <= 0 then
    Some (Int64.to_int n)
  else None

let integer n =
  let i = Int64.to_int n in
  if Int64.equal (Int64.of_int i) n then i else raise Malformed

let text p = if is_null p then raise Malformed else coerce (ptr char) string p

let elements s items count =
  let p = getf s items and count = Unsigned.Size_t.to_int (getf s count) in
  if count = 0 then []
  else if is_null p then raise Malformed
  else List.init count (fun i -> !@(p +@ i))

let value v =
  let as_ = getf v C.value_of in
  match getf v C.value_type with
  | C.Text -> Concepts.Value.String (text (getf as_ C.value_string))
  | C.Number -> Concepts.Value.Integer (integer (getf as_ C.value_integer))

let field f = text (getf f C.field_name), value (getf f C.field_value)
let attribute a = text (getf a C.attribute_name), text (getf a C.attribute_domain)

let tuple t =
  let add attributes f =
    let name, v = field f in
    if BatMap.String.mem name attributes then raise Malformed
    else BatMap.String.add name v attributes
  in
  { Concepts.Tuple.type_= text (getf t C.tuple_type);
    attributes= List.fold_left add BatMap.String.empty (elements t C.tuple_fields C.tuple_degree) }

let rec read i =
  let as_ = getf i C.item_of in
  match getf i C.item_type with
  | 'n' -> Nothing
  | 'b' -> Bool (getf as_ C.as_truth)
  | 'i' -> Integer (integer (getf as_ C.as_integer))
  | 's' -> String (text (getf as_ C.as_string))
  | 'h' -> (
    match number (getf as_ C.as_handle_id) with Some n -> Handle n | None -> raise Malformed )
  | 'a' -> Attribute (attribute (getf as_ C.as_attribute))
  | 'f' -> Field (field (getf as_ C.as_field))
  | 't' -> Tuple (tuple (getf as_ C.as_tuple))
  | 'r' ->
      let r = getf as_ C.as_relation in
      Relation
        ( List.map attribute (elements r C.relation_heading C.relation_degree),
          List.map tuple (elements r C.relation_tuples C.relation_cardinality) )
  | 'm' ->
      let m = getf as_ C.as_multigroup in
      Multigroup (List.map tuple (elements m C.multigroup_tuples C.multigroup_cardinality))
  | 'l' ->
      let l = getf as_ C.as_list in
      List (List.map read (elements l C.items_of C.items_count))
  | _ -> raise Malformed

let of_message m =
  try Some (List.map read (elements m C.message_items C.message_count)) with Malformed -> None

type kept = Kept : 'a -> kept

let write items =
  let kept = ref [] in
  let text s =
    let chars = CArray.of_string s in
    kept := Kept chars :: !kept;
    CArray.start chars
  in
  let array typ f xs =
    let elements = CArray.of_list typ (List.map f xs) in
    kept := Kept elements :: !kept;
    CArray.start elements, Unsigned.Size_t.of_int (List.length xs)
  in
  let sequence s items count typ f xs =
    let start, length = array typ f xs in
    setf s items start; setf s count length
  in
  let build typ fill =
    let s = make typ in
    fill s; s
  in
  let value v =
    build C.value (fun s ->
        let as_ = make C.value_as in
        ( match v with
        | Concepts.Value.String x ->
            setf s C.value_type C.Text;
            setf as_ C.value_string (text x)
        | Concepts.Value.Integer n ->
            setf s C.value_type C.Number;
            setf as_ C.value_integer (Int64.of_int n) );
        setf s C.value_of as_ )
  in
  let field (name, v) =
    build C.field_ (fun s ->
        setf s C.field_name (text name);
        setf s C.field_value (value v) )
  in
  let attribute (name, domain) =
    build C.attribute (fun s ->
        setf s C.attribute_name (text name);
        setf s C.attribute_domain (text domain) )
  in
  let tuple {Concepts.Tuple.type_; attributes} =
    build C.tuple (fun s ->
        setf s C.tuple_type (text type_);
        sequence s C.tuple_fields C.tuple_degree C.field_ field (BatMap.String.bindings attributes) )
  in
  let rec item x =
    build C.item (fun s ->
        let as_ = make C.item_as in
        let set field v = setf as_ field v in
        setf s C.item_type
          ( match x with
          | Nothing -> 'n'
          | Bool b -> set C.as_truth b; 'b'
          | Integer n ->
              set C.as_integer (Int64.of_int n);
              'i'
          | String x ->
              set C.as_string (text x);
              's'
          | Handle n ->
              set C.as_handle_id (Unsigned.UInt64.of_int n);
              'h'
          | Attribute a ->
              set C.as_attribute (attribute a);
              'a'
          | Field f ->
              set C.as_field (field f);
              'f'
          | Tuple t ->
              set C.as_tuple (tuple t);
              't'
          | Relation _ | Multigroup _ -> invalid_arg "the kernel sends no literals"
          | List xs ->
              set C.as_list
                (build C.items (fun l -> sequence l C.items_of C.items_count C.item item xs));
              'l' );
        setf s C.item_of as_ )
  in
  let start, count = array C.item item items in
  start, count, kept
