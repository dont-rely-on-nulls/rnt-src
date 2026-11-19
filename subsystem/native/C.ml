open Ctypes
open Foreign

module Status = struct
  let ok = 1
  let not_found = 2
  let unsupported = 3
  let refused = 4
  let disconnected = 5
  let invalid = 6
  let no_memory = 7
end

let rnt_result_of_int code = if code = Status.ok then Ok () else Error code
let int_of_rnt_result = function Ok () -> Status.ok | Error code -> code
let rnt_status = view ~read:rnt_result_of_int ~write:int_of_rnt_result int

type rnt_handle
type rnt_answer

let rnt_handle : rnt_handle structure typ = structure "rnt_handle"
let rnt_answer : rnt_answer structure typ = structure "rnt_answer"

type rnt_handle_ptr = rnt_handle structure ptr
type rnt_answer_ptr = rnt_answer structure ptr

let null_handle = from_voidp rnt_handle null

(* Storing a pointer in a C struct does not root its OCaml allocation.
   Keep backing arrays, strings, and callbacks live through the
   call. *)
module Value_type = struct
  let string = 1
  let integer = 2
end

type rnt_value_as
type rnt_value

let rnt_value_as : rnt_value_as union typ = union "rnt_value_as"
let value_string = field rnt_value_as "string" (ptr char)
let value_integer = field rnt_value_as "integer" int64_t
let () = seal rnt_value_as

let rnt_value : rnt_value structure typ = structure "rnt_value"
let value_type = field rnt_value "type" int
let value_as = field rnt_value "as" rnt_value_as
let () = seal rnt_value

type rnt_attribute

let rnt_attribute : rnt_attribute structure typ = structure "rnt_attribute"
let attribute_name = field rnt_attribute "name" (ptr char)
let attribute_domain = field rnt_attribute "domain" (ptr char)
let () = seal rnt_attribute

type rnt_field

let rnt_field : rnt_field structure typ = structure "rnt_field"
let field_name = field rnt_field "name" (ptr char)
let field_value = field rnt_field "value" rnt_value
let () = seal rnt_field

type rnt_tuple

let rnt_tuple : rnt_tuple structure typ = structure "rnt_tuple"
let tuple_type = field rnt_tuple "type" (ptr char)
let tuple_fields = field rnt_tuple "fields" (ptr rnt_field)
let tuple_degree = field rnt_tuple "degree" size_t
let () = seal rnt_tuple

type rnt_relation

let rnt_relation : rnt_relation structure typ = structure "rnt_relation"
let relation_heading = field rnt_relation "heading" (ptr rnt_attribute)
let relation_degree = field rnt_relation "degree" size_t
let relation_tuples = field rnt_relation "tuples" (ptr rnt_tuple)
let relation_cardinality = field rnt_relation "cardinality" size_t
let () = seal rnt_relation

type rnt_multigroup

let rnt_multigroup : rnt_multigroup structure typ = structure "rnt_multigroup"
let multigroup_tuples = field rnt_multigroup "tuples" (ptr rnt_tuple)
let multigroup_cardinality = field rnt_multigroup "cardinality" size_t
let () = seal rnt_multigroup

module Object_type = struct
  let relation = 1
  let multigroup = 2
end

type rnt_object_as
type rnt_object

let rnt_object_as : rnt_object_as union typ = union "rnt_object_as"
let object_relation = field rnt_object_as "relation" (ptr rnt_relation)
let object_multigroup = field rnt_object_as "multigroup" (ptr rnt_multigroup)
let () = seal rnt_object_as

let rnt_object : rnt_object structure typ = structure "rnt_object"
let object_type = field rnt_object "type" int
let object_as = field rnt_object "as" rnt_object_as
let () = seal rnt_object

module Entry_type = struct
  let handle = 1
  let object_ = 2
end

type rnt_entry_as
type rnt_entry

let rnt_entry_as : rnt_entry_as union typ = union "rnt_entry_as"
let entry_handle = field rnt_entry_as "handle" (ptr rnt_handle)
let entry_object = field rnt_entry_as "object" (ptr rnt_object)
let () = seal rnt_entry_as

let rnt_entry : rnt_entry structure typ = structure "rnt_entry"
let entry_type = field rnt_entry "type" int
let entry_as = field rnt_entry "as" rnt_entry_as
let () = seal rnt_entry

module Protocol = struct
  let directory = 1
  let registry = 2
  let associative = 3
  let relation = 4
  let cursor = 5
  let program = 6
end

module Operation = struct
  let directory_list = 1
  let directory_find = 2
  let registry_update = 1
  let associative_update = 1
  let relation_cursor = 1
  let relation_contains = 2
  let relation_heading = 3
  let cursor_fetch = 1
  let program_evaluate = 1
end

(* Callbacks run on the calling thread and must return
   normally. Pointers lent by librnt are valid for the duration of the
   callback. *)
let rnt_stop_body = Foreign.funptr_opt (ptr void @-> returning void)
let rnt_name_body = Foreign.funptr (string @-> ptr void @-> returning rnt_status)

type rnt_directory_list

let rnt_directory_list : rnt_directory_list structure typ = structure "rnt_directory_list"
let directory_list_body = field rnt_directory_list "body" rnt_name_body
let directory_list_data = field rnt_directory_list "data" (ptr void)
let () = seal rnt_directory_list

type rnt_registry_update

let rnt_registry_update : rnt_registry_update structure typ = structure "rnt_registry_update"
let registry_update_name = field rnt_registry_update "name" (ptr char)
let registry_update_expected = field rnt_registry_update "expected" (ptr rnt_handle)
let registry_update_entry = field rnt_registry_update "entry" (ptr rnt_entry)
let () = seal rnt_registry_update

type rnt_associative_update

let rnt_associative_update : rnt_associative_update structure typ =
  structure "rnt_associative_update"

let associative_update_name = field rnt_associative_update "name" (ptr char)
let associative_update_entry = field rnt_associative_update "entry" (ptr rnt_entry)
let () = seal rnt_associative_update

let rnt_attribute_body =
  Foreign.funptr (ptr rnt_attribute @-> ptr void @-> returning rnt_status)

type rnt_relation_heading

let rnt_relation_heading : rnt_relation_heading structure typ = structure "rnt_relation_heading"
let relation_heading_body = field rnt_relation_heading "body" rnt_attribute_body
let relation_heading_data = field rnt_relation_heading "data" (ptr void)
let () = seal rnt_relation_heading

let rnt_tuple_body = Foreign.funptr (ptr rnt_tuple @-> ptr void @-> returning rnt_status)

type rnt_cursor_fetch

let rnt_cursor_fetch : rnt_cursor_fetch structure typ = structure "rnt_cursor_fetch"
let cursor_fetch_limit = field rnt_cursor_fetch "limit" size_t
let cursor_fetch_body = field rnt_cursor_fetch "body" rnt_tuple_body
let cursor_fetch_data = field rnt_cursor_fetch "data" (ptr void)
let () = seal rnt_cursor_fetch

type rnt_program

let rnt_program : rnt_program structure typ = structure "rnt_program"
let program_evaluator = field rnt_program "evaluator" (ptr char)
let program_source = field rnt_program "source" (ptr char)
let program_inputs = field rnt_program "inputs" (ptr (ptr rnt_handle))
let program_arity = field rnt_program "arity" size_t
let () = seal rnt_program

let rnt_evaluate_body =
  Foreign.funptr
    (ptr rnt_program @-> ptr rnt_handle @-> ptr rnt_answer @-> ptr void @-> returning rnt_status)

let with_output_pointer output_type default body =
  let output = allocate output_type default in
  match body output with Ok () -> Ok !@output | Error code -> Error code

(* librnt keeps these registrations in process-wide state. *)
let rnt_start =
  let call =
    foreign "rnt_start"
      (string @-> rnt_stop_body @-> ptr void @-> ptr (ptr rnt_handle) @-> returning rnt_status)
  in
  let retained = ref None in
  fun name stopping data root ->
    let result = call name stopping data root in
    if Result.is_ok result then retained := Some (stopping, data);
    ignore (Sys.opaque_identity !retained);
    result

let rnt_start' name stopping data =
  with_output_pointer (ptr rnt_handle) null_handle (rnt_start name stopping data)

let rnt_serve = foreign "rnt_serve" (void @-> returning rnt_status)
let rnt_poll = foreign "rnt_poll" (void @-> returning rnt_status)
let rnt_stop = foreign "rnt_stop" (void @-> returning void)
let rnt_release = foreign "rnt_release" (ptr rnt_handle @-> returning void)

(* The C cleanup symbol is conditional on the compiler used for
   librnt. *)
let rnt_release_scoped handle = rnt_release !@handle

let rnt_execute_protocol =
  foreign "rnt_execute_protocol"
    (ptr rnt_handle @-> int @-> int @-> ptr void @-> ptr void @-> returning rnt_status)

let execute_with_output output_type default handle protocol operation request =
  with_output_pointer output_type default (fun reply ->
      rnt_execute_protocol handle protocol operation request (to_voidp reply) )

let rnt_directory_list' handle (request : rnt_directory_list structure ptr) =
  rnt_execute_protocol handle Protocol.directory Operation.directory_list (to_voidp request) null

let rnt_directory_find' handle name =
  let name = CArray.of_string name in
  execute_with_output (ptr rnt_handle) null_handle handle Protocol.directory Operation.directory_find
    (to_voidp (CArray.start name))

let rnt_registry_update' handle (request : rnt_registry_update structure ptr) =
  rnt_execute_protocol handle Protocol.registry Operation.registry_update (to_voidp request) null

let rnt_associative_update' handle (request : rnt_associative_update structure ptr) =
  execute_with_output (ptr rnt_handle) null_handle handle Protocol.associative
    Operation.associative_update (to_voidp request)

let rnt_relation_cursor' handle =
  execute_with_output (ptr rnt_handle) null_handle handle Protocol.relation Operation.relation_cursor
    null

let rnt_relation_contains' handle (tuple : rnt_tuple structure ptr) =
  execute_with_output bool false handle Protocol.relation Operation.relation_contains (to_voidp tuple)

let rnt_relation_heading' handle (request : rnt_relation_heading structure ptr) =
  rnt_execute_protocol handle Protocol.relation Operation.relation_heading (to_voidp request) null

let rnt_cursor_fetch' handle (request : rnt_cursor_fetch structure ptr) =
  execute_with_output bool false handle Protocol.cursor Operation.cursor_fetch (to_voidp request)

let rnt_program_evaluate' handle (program : rnt_program structure ptr) =
  execute_with_output (ptr rnt_handle) null_handle handle Protocol.program Operation.program_evaluate
    (to_voidp program)

let rnt_offer =
  let call = foreign "rnt_offer" (string @-> rnt_evaluate_body @-> ptr void @-> returning rnt_status) in
  let retained = ref [] in
  fun language body data ->
    let result = call language body data in
    if Result.is_ok result then retained := (body, data) :: !retained;
    result

let rnt_answer_with =
  foreign "rnt_answer_with" (ptr rnt_answer @-> ptr rnt_entry @-> returning rnt_status)
