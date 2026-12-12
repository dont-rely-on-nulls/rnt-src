module Make (A : Abstract.Transport.ADDRESS) = struct
  type configuration = Unix.sockaddr
  type t = Unix.file_descr
  type connection = Unix.file_descr

  let parse = A.parse

  let create sockaddr =
    let socket = Unix.socket (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0 in
    Unix.setsockopt socket Unix.SO_REUSEADDR true;
    Unix.bind socket sockaddr;
    socket

  let listen fd =
    Unix.listen fd 5

  let accept fd =
    let conn, _ = Unix.accept fd in
    conn

  let input = Unix.in_channel_of_descr
  let output = Unix.out_channel_of_descr
end
