(** an abstract representation of a system configuration expression *)
type term

val term_of_sexp : Sexplib.Sexp.t -> term
val tag_of : term -> (string, Condition.condition) result

(** an abstract type associating strings to configuration values *)
type dictionary

(* TODO: ergonomics *)
val value_for : string -> dictionary -> (term option, Condition.condition) result
val required : term option -> (term, Condition.condition) result

val either :
  (term -> ('a, Condition.condition) result) ->
  'a ->
  term option ->
  ('a, Condition.condition) result

val as_forms : string -> term -> (term list, Condition.condition) result
val as_dictionary : string -> term -> (dictionary, Condition.condition) result
val as_int : term -> (int, Condition.condition) result
val as_string : term -> (string, Condition.condition) result
val nil : term
val empty : dictionary

module type CONFIGURABLE = sig
  type configuration

  val parse : dictionary -> (configuration, Condition.condition) result
end
