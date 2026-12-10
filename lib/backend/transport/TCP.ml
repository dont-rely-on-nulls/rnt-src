type configuration = { address_family: Unix.socket_domain; sockaddr: Unix.sockaddr }
type t = Unix.file_descr
type connection = Unix.file_descr

let parse d =
  let open Concepts.Configuration in
  let open Utilities.Result in
  let* port = value_for "port" d |>> required |>> as_int in
  let* address = value_for "address" d |>> either as_string "0.0.0.0" in
  Ok { address_family = Unix.PF_INET; (* FIXME: IPv6, UNIX domain sockets, et cetera *)
       sockaddr = Unix.ADDR_INET (Unix.inet_addr_of_string address, port) }

let create {address_family; sockaddr} =
  let socket = Unix.socket address_family Unix.SOCK_STREAM 0 in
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
