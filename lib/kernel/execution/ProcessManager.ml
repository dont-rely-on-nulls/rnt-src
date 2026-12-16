open Object_system
open Abstract.ProcessManager

let spawn_with (module Manager : PROCESS_MANAGER) handles run =
  let release = List.iter Protocols.Handle.release in
  let rec acquire copies = function
    | [] -> (
        let owned = List.rev copies in
        let pending = Atomic.make owned in
        let take () = Atomic.exchange pending [] in
        let program ~stop =
          let copies = take () in
          Fun.protect ~finally:(fun () -> release copies) (fun () -> run copies ~stop)
        in
        match Manager.spawn program with
        | Ok _ as result -> result
        | Error _ as error ->
            release (take ());
            error
        | exception e ->
            release (take ());
            raise e )
    | h :: rest -> (
      match Protocols.Handle.copy h with
      | Some copy -> acquire (copy :: copies) rest
      | exception e -> release copies; raise e
      | None ->
          release copies;
          Error
            Concepts.Condition.(condition "not-shareable" "A handle refused another reference" empty)
      )
  in
  acquire [] handles

let name process = Protocols.Handle.hash (Protocols.Handle.from process) |> Concepts.Hash.to_hum_string

let register directory process =
  ObjectManager.publish directory (name process) (Protocols.Handle.from process)
