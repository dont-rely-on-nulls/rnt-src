module Make (T : Abstract.Transport.TRANSPORT) = struct
  let serve handler connection =
    let o = T.output connection in
    Fun.protect ~finally:(fun () -> close_out_noerr o) (fun () -> handler (T.input connection) o)

  let listen handler t =
    T.listen t;
    let rec loop () =
      serve handler (T.accept t);
      loop ()
    in
    loop ()
end
