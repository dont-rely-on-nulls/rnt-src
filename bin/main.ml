open Rnt

let load path =
  match Sexplib.Sexp.load_sexp path with
  | sexp -> Ok (Concepts.Configuration.term_of_sexp sexp)
  | exception Sys_error message -> Error message
  | exception Sexplib.Sexp.Parse_error { err_msg; _ } -> Error err_msg
  | exception Failure message -> Error message

let start term =
  Result.bind (Kernel.Configuration.prepare term) Kernel.Component.instantiate
  |> Result.map_error Concepts.Condition.to_string_hum

let () =
  match Sys.argv with
  | [| _; path |] -> (
      match Result.bind (load path) start with
      | Ok _ -> ()
      | Error message -> prerr_endline message; exit 1 )
  | _ -> prerr_endline "usage: rnt <configuration>"; exit 2
