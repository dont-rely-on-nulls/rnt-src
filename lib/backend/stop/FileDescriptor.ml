type source = {token: Unix.file_descr; writer: Unix.file_descr option Atomic.t}

let create () =
  let token, writer = Unix.pipe ~cloexec:true () in
  {token; writer= Atomic.make (Some writer)}

let request source = Option.iter Unix.close (Atomic.exchange source.writer None)
let release source = request source; Unix.close source.token

let rec wait fds timeout =
  match Unix.select fds [] [] timeout with
  | ready, _, _ -> ready
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait fds timeout

let token {token= stop; _} =
  Abstract.Stop.
    { requested= (fun () -> wait [stop] 0. <> []);
      await= (fun () -> ignore (wait [stop] (-1.)));
      readable= (fun fd -> not (List.mem stop (wait [stop; fd] (-1.)))) }
