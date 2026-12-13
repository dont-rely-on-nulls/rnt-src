module Make (T : Abstract.Transport.TRANSPORT) = struct
  let serve handler connection =
    let o = T.output connection in
    Fun.protect ~finally:(fun () -> close_out_noerr o) (fun () -> handler (T.input connection) o)

  let listen handler t ~until =
    let rec loop () =
      match T.accept t ~until with
      | None -> ()
      | Some connection ->
         serve handler connection;
         loop ()
    in
    loop ()
end
