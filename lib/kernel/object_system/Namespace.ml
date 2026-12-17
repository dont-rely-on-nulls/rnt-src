type binding =
  { owner: Protocols.Handle.t;
    identity: Concepts.Hash.hash;
    borrow: unit -> Protocols.Handle.t option }

let release binding = Protocols.Handle.release binding.owner

class namespace =
  object (self)
    inherit Management.Lifecycle.counted
    inherit Management.Identity.of_id
    method to_string = "namespace"
    val lock = Mutex.create ()
    val mutable entries : (string, binding) BatMap.t = BatMap.empty
    method protocols = Protocols.[Directory.make self; Registry.make self]
    method destroy = BatMap.iter (fun _ -> release) entries

    method update key reference value =
      let expected = Option.map Protocols.Handle.hash reference in
      let replacement = Option.map (fun h -> Protocols.Handle.hash h, h) value in
      let changed, previous =
        Mutex.protect lock (fun () ->
            let previous = BatMap.find_opt key entries in
            let current = Option.map (fun b -> b.identity) previous in
            if Option.equal Concepts.Hash.hash_equals current expected then begin
              entries <-
                ( match replacement with
                | None -> BatMap.remove key entries
                | Some (identity, h) ->
                    let owner = Protocols.Handle.move h in
                    BatMap.add key {owner; identity; borrow= Protocols.Handle.borrow owner} entries
                );
              true, previous
            end
            else false, None )
      in
      Option.iter release previous; Ok changed

    method private snapshot = Mutex.protect lock (fun () -> entries)
    method list = self#snapshot |> BatMap.keys |> BatFingerTree.of_enum |> Result.ok

    method find key =
      let snapshot = self#snapshot in
      match BatMap.find_opt key snapshot with
      | None -> Ok None
      | Some entry -> (
        match entry.borrow () with
        | None when snapshot != self#snapshot -> self#find key
        | handle -> Ok handle )
  end

let make () = Protocols.Handle.make (new namespace)
