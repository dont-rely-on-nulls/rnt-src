module Error = struct
  open Concepts.Condition

  let describe = function
    | Unix.ADDR_UNIX path -> path
    | Unix.ADDR_INET (address, port) ->
        Printf.sprintf "%s:%d" (Unix.string_of_inet_addr address) port

  let unavailable sockaddr error =
    condition "endpoint-unavailable" "Could not open the endpoint"
      ( "endpoint" |=| Concepts.Value.String (describe sockaddr)
      & "error" |=| Concepts.Value.String (Unix.error_message error) )
end

module Make (A : Abstract.Transport.ADDRESS) = struct
  type configuration = Unix.sockaddr
  type t = Unix.file_descr
  type connection = Unix.file_descr

  let parse = A.parse

  let create sockaddr =
    match Unix.socket ~cloexec:true (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0 with
    | exception Unix.Unix_error (error, _, _) -> Error (Error.unavailable sockaddr error)
    | socket -> (
      match
        Unix.set_nonblock socket;
        Unix.setsockopt socket Unix.SO_REUSEADDR true;
        Unix.bind socket sockaddr
      with
      | () -> Ok socket
      | exception Unix.Unix_error (error, _, _) ->
          Unix.close socket;
          Error (Error.unavailable sockaddr error) )

  let listen fd =
    match Unix.listen fd 5 with
    | () -> Ok ()
    | exception Unix.Unix_error (error, _, _) ->
        Error (Error.unavailable (Unix.getsockname fd) error)

  let close = Unix.close

  let rec accept fd ~until =
    if until.Abstract.Stop.readable fd then
      match Unix.accept ~cloexec:true fd with
      | conn, _ -> (
        match Unix.clear_nonblock conn with
        | () -> Some conn
        | exception e -> Unix.close conn; raise e )
      | exception Unix.Unix_error ((Unix.EINTR | Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) ->
          accept fd ~until
    else None

  let channel open_channel fd =
    match open_channel fd with channel -> channel | exception e -> Unix.close fd; raise e

  let with_channels conn handler =
    let input = channel Unix.in_channel_of_descr conn in
    Fun.protect
      ~finally:(fun () -> close_in_noerr input)
      (fun () ->
        let output = channel Unix.out_channel_of_descr (Unix.dup ~cloexec:true conn) in
        Fun.protect ~finally:(fun () -> close_out_noerr output) (fun () -> handler input output) )
end
