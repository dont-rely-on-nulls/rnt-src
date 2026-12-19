type handler = in_channel -> out_channel -> unit
type t = {run: Kernel.Object_system.Process.entry_point; close: unit -> unit}

let run t = t.run
let close t = t.close ()

module Make (T : Abstract.Transport.TRANSPORT) = struct
  let open_endpoint config handler =
    let open Utilities.Result in
    let* endpoint = T.create config in
    let close () = T.close endpoint in
    match T.listen endpoint with
    | Error e -> close (); Error e
    | Ok () ->
        let rec run ~stop =
          match T.accept endpoint ~until:stop with
          | None -> Ok ()
          | Some connection ->
             (* FIXME: this will block until this connection releases, no? *)
              T.with_channels connection handler;
              run ~stop
        in
        Ok {run; close}
end
