open Rnt

let load path =
  match Sexplib.Sexp.load_sexp path with
  | sexp -> Ok (Concepts.Configuration.term_of_sexp sexp)
  | exception Sys_error message -> Error message
  | exception Sexplib.Sexp.Parse_error {err_msg; _} -> Error err_msg
  | exception Failure message -> Error message

let shutdown = [Sys.sigint; Sys.sigterm]
let handler _input output = output_string output "EHLO\n"; flush output

let start term =
  begin
    let open Utilities.Result in
    let* system = Init.Configuration.prepare ~handler term in
    let* system = Init.Component.instantiate system in
    (* TODO: once we have clocks, also wait on a signal from \system\shutdown or something similar *)
    Fun.protect
      ~finally:(fun () -> Init.Component.release system)
      (fun () -> ignore (Thread.wait_signal shutdown));
    Ok ()
  end
  |> Result.map_error Concepts.Condition.to_string_hum

let () = ignore (Thread.sigmask Unix.SIG_BLOCK shutdown)

let () =
  match Sys.argv with
  | [|_; path|] -> (
    match Result.bind (load path) start with
    | Ok _ -> ()
    | Error message -> prerr_endline message; exit 1 )
  | _ ->
      prerr_endline "usage: rnt <configuration>";
      exit 2
