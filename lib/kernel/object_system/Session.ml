type _ Effect.t += Current : Protocols.Handle.t option Effect.t

let current () = try Effect.perform Current with Effect.Unhandled _ -> None
let within session f = try f () with effect Current, k -> Effect.Deep.continue k (Some session)

class spaces =
  object
    val spaces : Protocols.Handle.t BatMap.String.t Atomic.t = Atomic.make BatMap.String.empty

    method place key space =
      let space = Option.map Protocols.Handle.move space in
      let rec swap () =
        let before = Atomic.get spaces in
        let after =
          match space with
          | Some s -> BatMap.String.add key s before
          | None -> BatMap.String.remove key before
        in
        if Atomic.compare_and_set spaces before after then BatMap.String.find_opt key before
        else swap ()
      in
      Option.iter Protocols.Handle.release (swap ())

    method private vacate =
      Atomic.exchange spaces BatMap.String.empty
      |> BatMap.String.iter (fun _ -> Protocols.Handle.release)
  end

class ephemeral =
  object (self)
    inherit Management.Lifecycle.counted
    inherit Management.Identity.of_id
    inherit spaces
    val state : Protocols.Session.state option Atomic.t = Atomic.make None
    method to_string = "session"
    method state = Atomic.get state
    method pin state' = Atomic.set state (Some state')

    method list : (string BatFingerTree.t, Concepts.Condition.condition) result =
      Ok BatFingerTree.empty

    method find (_ : string) : (Protocols.Handle.t option, Concepts.Condition.condition) result =
      Ok None

    method protocols = Protocols.[Directory.make self; Session.make self]
    method destroy = self#vacate
  end

let ephemeral () = Protocols.Handle.make (new ephemeral)

module Make (S : Abstract.Storage.STORAGE) = struct
  module SI = Persistence.Storage.Make (S)
  module B = Branch.Make (S)

  class session storage state =
    object (self)
      inherit Management.Lifecycle.counted
      inherit Management.Identity.of_id
      inherit spaces
      method to_string = "session"
      val storage : S.connection = storage
      val state : Protocols.Session.state Atomic.t = Atomic.make state
      method state = Some (Atomic.get state)
      method pin state' = Atomic.set state state'
      method protocols = Protocols.[Directory.make self; Session.make self]
      method list = Ok (BatFingerTree.singleton "branch")
      method destroy = self#vacate

      method find =
        function
        | "branch" ->
            SI.with_read storage (fun tx ->
                B.load tx storage (Atomic.get state).Protocols.Session.snapshot )
            |> Result.map Option.some
        | _ -> Ok None
    end

  let make storage state = new session storage state |> Protocols.Handle.make
end
