module Error = struct
  open Concepts.Condition

  let describe = function
    | Unix.ADDR_UNIX path -> path
    | Unix.ADDR_INET (address, port) -> Printf.sprintf "%s:%d" (Unix.string_of_inet_addr address) port

  let unavailable sockaddr error =
    condition "endpoint-unavailable" "Could not open the endpoint"
      ("endpoint" |=| Concepts.Value.String (describe sockaddr)
       & "error" |=| Concepts.Value.String (Unix.error_message error))
end

module Make (A : Abstract.Transport.ADDRESS) = struct
  type configuration = Unix.sockaddr
  type t = Unix.file_descr
  type connection = Unix.file_descr

  let parse = A.parse

  let create sockaddr =
    match Unix.socket (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0 with
    | exception Unix.Unix_error (error, _, _) -> Error (Error.unavailable sockaddr error)
    | socket ->
       match
         Unix.setsockopt socket Unix.SO_REUSEADDR true;
         Unix.bind socket sockaddr
       with
       | () -> Ok socket
       | exception Unix.Unix_error (error, _, _) -> Unix.close socket; Error (Error.unavailable sockaddr error)

  let listen fd =
    match Unix.listen fd 5 with
    | () -> Ok ()
    | exception Unix.Unix_error (error, _, _) -> Error (Error.unavailable (Unix.getsockname fd) error)

  let close = Unix.close

  let rec accept fd ~until =
    match Unix.select [fd; until] [] [] (-1.) with
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> accept fd ~until
    | readable, _, _ when List.mem until readable -> None
    | _ ->
       let conn, _ = Unix.accept fd in
       Some conn

  let input = Unix.in_channel_of_descr
  let output = Unix.out_channel_of_descr
end
