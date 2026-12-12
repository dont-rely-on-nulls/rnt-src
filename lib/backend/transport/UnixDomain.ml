include Socket.Make (struct
  type configuration = Unix.sockaddr

  let parse d =
    let open Concepts.Configuration in
    let open Utilities.Result in
    let* path = value_for "path" d |>> required |>> as_string in
    Ok (Unix.ADDR_UNIX path)
end)
