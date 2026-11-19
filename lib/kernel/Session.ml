type _ Effect.t += Current : Protocols.Handle.t option Effect.t

let current () = try Effect.perform Current with Effect.Unhandled _ -> None
let within session f = try f () with effect Current, k -> Effect.Deep.continue k (Some session)

class ephemeral =
  object (self)
    inherit Lifecycle.counted
    inherit Identity.of_id
    val spaces : Protocols.Handle.t BatMap.String.t Atomic.t = Atomic.make BatMap.String.empty
    val state: Protocols.Session.state option Atomic.t = Atomic.make None
    method to_string = "session"
    method state = Atomic.get state
    method pin state' = Atomic.set state (Some state')
    method list : (string BatFingerTree.t , Concepts.Condition.condition) result = Ok BatFingerTree.empty
    method find (_: string) : (Protocols.Handle.t option, Concepts.Condition.condition) result = Ok None
    method protocols = Protocols.[Directory.make self; Session.make self]

    method place key space =
      let before = Atomic.get spaces in
      Atomic.set spaces
        (match space with Some s -> BatMap.add key s before | None -> BatMap.remove key before);
      Option.iter Protocols.Handle.release (BatMap.find_opt key before)

    method destroy =
      Atomic.exchange spaces BatMap.empty |> BatMap.values |> BatEnum.iter Protocols.Handle.release
  end

module Make (S : Abstract.Storage.STORAGE) = struct
  module SI = Storage.Make (S)
  module B = Branch.Make (S)

  class session storage state =
    object (self)
      inherit Lifecycle.counted
      inherit Identity.of_id
      method to_string = "session"
      val storage : S.connection = storage
      val state : Protocols.Session.state Atomic.t = Atomic.make state
      method state = Atomic.get state
      method pin state' = Atomic.set state state'
      method protocols = Protocols.[Directory.make self; Session.make self]
      method list = Ok (BatFingerTree.singleton "branch")
      method destroy = ()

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
