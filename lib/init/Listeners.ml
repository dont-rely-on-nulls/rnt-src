module Listener = Services.Listener

type opener = Listener.handler -> (Listener.t, Concepts.Condition.condition) result

let provision : (Listener.t BatFingerTree.t, opener) Component.provision =
  Component.provides "listener"

let make ~supervisor ~handler =
  let open Component in
  let service endpoints =
    Ok Services.Service.{name= "listener"; workers= BatFingerTree.map Listener.run endpoints}
  in
  let rec build endpoints =
    component ~provides:provision
      ~extends:(BatFingerTree.singleton (extends supervisor service))
      ~mount:(fun current open_endpoint ->
        Result.map (fun e -> build (BatFingerTree.snoc current e)) (open_endpoint handler) )
      ~release:(BatFingerTree.iter Listener.close)
      endpoints
  in
  entry (build BatFingerTree.empty)

module Transport (T : Abstract.Transport.TRANSPORT) = struct
  module Server = Listener.Make (T)

  let builder tag =
    let open Component in
    let provides = provides tag in
    let make dict =
      let open Utilities.Result in
      let* config = T.parse dict in
      let extension = extends provision (fun c -> Ok (Server.open_endpoint c)) in
      Ok (entry (component ~provides ~extends:(BatFingerTree.singleton extension) config))
    in
    tag, make
end
