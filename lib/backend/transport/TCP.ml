include Socket.Make (struct
  type configuration = Unix.sockaddr

  let parse d =
    let open Concepts.Configuration in
    let open Utilities.Result in
    let* port = value_for "port" d |>> required |>> as_int in
    let* address = value_for "address" d |>> either as_string "0.0.0.0" in
    Ok (Unix.ADDR_INET (Unix.inet_addr_of_string address, port))
end)
