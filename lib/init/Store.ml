module Make (S : Abstract.Storage.STORAGE) = struct
  module Drive = Kernel.Branches.Drive.Make (S)

  let disconnect connection =
    if Lazy.is_val connection then Result.iter S.disconnect (Lazy.force connection)

  let register name connection root =
    let open Utilities.Result in
    let* conn = Lazy.force connection in
    Drive.mount root name conn

  let builder tag =
    let open Component in
    let provides = provides tag in
    let make dict =
      let open Utilities.Result in
      let open Concepts.Configuration in
      let* name = value_for "drive" dict |>> required |>> as_string in
      let* config = S.parse dict in
      let extension = extends Registry.provision (fun conn -> Ok (register name conn)) in
      Ok
        (entry
           (component ~provides
              ~extends:(BatFingerTree.singleton extension)
              ~release:disconnect
              (lazy (S.connect config)) ) )
    in
    tag, make
end
