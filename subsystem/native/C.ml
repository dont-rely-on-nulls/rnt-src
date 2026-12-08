open Ctypes

let enum values =
  let read n =
    if n >= 1 && n <= Array.length values then values.(n - 1) else invalid_arg "librnt enumerator"
  in
  view ~read ~write:(fun v -> 1 + Option.get (Array.find_index (( = ) v) values)) int

module Status = struct
  type t = Ok | Not_found | Unsupported | Refused | Disconnected | Invalid | No_memory
end

module Kind = struct
  type t =
    | Hello
    | Request
    | Drop
    | Bye
    | Reply
    | Error
    | Welcome
    | Offers
    | Evaluate
    | Stop
    | Close_session
end

type scalar = Text | Number

let status = enum Status.[|Ok; Not_found; Unsupported; Refused; Disconnected; Invalid; No_memory|]

let kind =
  enum
    Kind.[|Hello; Request; Drop; Bye; Reply; Error; Welcome; Offers; Evaluate; Stop; Close_session|]

let scalar = enum [|Text; Number|]

let tag =
  view ~read:(fun n -> if n >= 0 && n < 256 then Char.chr n else '\000') ~write:Char.code int

type operation =
  | Directory_list
  | Directory_find
  | Registry_update
  | Associative_update
  | Relation_contains
  | Relation_modes
  | Enumerable_enumerate
  | Cursor_fetch
  | Schematics_describe
  | Executable_invoke
  | Evaluator_parse
  | Evaluator_eval
  | Indexed_indexes
  | Indexed_lookup
  | Addressable_address
  | Admission_check
  | Session_state
  | Session_pin
  | Session_place

let operation protocol method_ =
  match protocol, method_ with
  | 1, 1 -> Some Directory_list
  | 1, 2 -> Some Directory_find
  | 2, 3 -> Some Registry_update
  | 3, 3 -> Some Associative_update
  | 4, 4 -> Some Relation_contains
  | 4, 11 -> Some Relation_modes
  | 5, 5 -> Some Cursor_fetch
  | 6, 6 -> Some Enumerable_enumerate
  | 7, 7 -> Some Schematics_describe
  | 8, 8 -> Some Executable_invoke
  | 9, 9 -> Some Evaluator_parse
  | 9, 10 -> Some Evaluator_eval
  | 10, 12 -> Some Indexed_indexes
  | 10, 13 -> Some Indexed_lookup
  | 11, 14 -> Some Addressable_address
  | 12, 15 -> Some Admission_check
  | 13, 16 -> Some Session_state
  | 13, 17 -> Some Session_pin
  | 13, 18 -> Some Session_place
  | _ -> None

type value_as
type value

let value_as : value_as union typ = union "value_as"
let value_string = field value_as "string" (ptr char)
let value_integer = field value_as "integer" int64_t
let () = seal value_as
let value : value structure typ = structure "rnt_value"
let value_type = field value "type" scalar
let value_of = field value "as" value_as
let () = seal value

type attribute

let attribute : attribute structure typ = structure "rnt_attribute"
let attribute_name = field attribute "name" (ptr char)
let attribute_domain = field attribute "domain" (ptr char)
let () = seal attribute

type field

let field_ : field structure typ = structure "rnt_field"
let field_name = field field_ "name" (ptr char)
let field_value = field field_ "value" value
let () = seal field_

type tuple

let tuple : tuple structure typ = structure "rnt_tuple"
let tuple_type = field tuple "type" (ptr char)
let tuple_fields = field tuple "fields" (ptr field_)
let tuple_degree = field tuple "degree" size_t
let () = seal tuple

type relation

let relation : relation structure typ = structure "rnt_relation"
let relation_heading = field relation "heading" (ptr attribute)
let relation_degree = field relation "degree" size_t
let relation_tuples = field relation "tuples" (ptr tuple)
let relation_cardinality = field relation "cardinality" size_t
let () = seal relation

type multigroup

let multigroup : multigroup structure typ = structure "rnt_multigroup"
let multigroup_tuples = field multigroup "tuples" (ptr tuple)
let multigroup_cardinality = field multigroup "cardinality" size_t
let () = seal multigroup

type item
type items
type item_as

let item : item structure typ = structure "rnt_item"
let items : items structure typ = structure "rnt_items"
let items_of = field items "items" (ptr item)
let items_count = field items "count" size_t
let () = seal items
let item_as : item_as union typ = union "item_as"
let as_truth = field item_as "truth" bool
let as_integer = field item_as "integer" int64_t
let as_string = field item_as "string" (ptr char)
let as_handle_id = field item_as "handle_id" uint64_t
let as_attribute = field item_as "attribute" attribute
let as_field = field item_as "field" field_
let as_tuple = field item_as "tuple" tuple
let as_relation = field item_as "relation" relation
let as_multigroup = field item_as "multigroup" multigroup
let as_list = field item_as "list" items
let () = seal item_as
let item_type = field item "type" tag
let item_of = field item "as" item_as
let () = seal item

type message

let message : message structure typ = structure "rnt_message"
let message_kind = field message "kind" kind
let message_id = field message "id" uint64_t
let message_session = field message "session" uint64_t
let message_handle = field message "handle" uint64_t
let message_protocol = field message "protocol" int
let message_method = field message "method" int
let _ = field message "known" bool
let message_items = field message "items" (ptr item)
let message_count = field message "count" size_t
let _ = field message "memory" (ptr void)
let () = seal message

type link

let link : link structure typ = structure "rnt_channel"

let library =
  let candidates =
    match Sys.getenv_opt "RNT_LIBRNT" with
    | Some path -> [path]
    | None -> ["librnt.so"; "librnt.dylib"; "rnt.dll"]
  in
  List.find_map
    (fun filename ->
      try Some (Dl.dlopen ~filename ~flags:[Dl.RTLD_NOW]) with Dl.DL_error _ -> None )
    candidates

let bind ?release_runtime_lock name typ =
  Foreign.foreign ?from:library ?release_runtime_lock ~stub:true name typ

let spawn = bind "rnt_kernel_spawn" (string @-> ptr (ptr char) @-> returning (ptr_opt link))
let exited = bind "rnt_kernel_exited" (ptr link @-> bool @-> ptr int @-> ptr bool @-> returning bool)
let kill = bind "rnt_kernel_kill" (ptr link @-> returning void)
let close = bind "rnt_kernel_close" (ptr link @-> returning void)
let ready = bind ~release_runtime_lock:true "rnt_kernel_ready" (ptr link @-> int @-> returning bool)
let receive = bind "rnt_kernel_receive" (ptr link @-> ptr message @-> returning status)
let free = bind "rnt_kernel_message_free" (ptr message @-> returning void)
let send = bind "rnt_kernel_send" (ptr link @-> ptr message @-> returning status)
