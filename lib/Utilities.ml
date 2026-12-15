module Ordering = struct
  type t = Equal | Smaller | Greater

  let of_int x = if x < 0 then Smaller else if x > 0 then Greater else Equal
end

module Option = struct
  let ( let* ) = Option.bind
  let ( |>> ) = Option.bind
  let sequence = function None -> Ok None | Some x -> Result.map Option.some x
end

module Result = struct
  let ( let* ) = Result.bind
  let ( |>> ) = Result.bind
end

module type SEQUENCE = sig
  type 'a t

  val empty : 'a t
  val cons : 'a -> 'a t -> 'a t
  val fold_right : ('a -> 'b -> 'b) -> 'a t -> 'b -> 'b
  val fold_left : ('b -> 'a -> 'b) -> 'b -> 'a t -> 'b
end

module Generic (S : SEQUENCE) = struct
  let sequence ms =
    let open Result in
    S.fold_right
      (fun m acc ->
        let* acc = acc in
        let* m = m in
        Ok (S.cons m acc) )
      ms (Ok S.empty)

  let foldm_left f init ms =
    let open Result in
    S.fold_left
      (fun acc m ->
        let* acc = acc in
        f acc m )
      (Ok init) ms
end

module List = struct
  module ListSequence : SEQUENCE with type 'a t = 'a list = struct
    type 'a t = 'a list

    let empty = []
    let cons x xs = x :: xs
    let fold_right = List.fold_right
    let fold_left = List.fold_left
  end

  include Generic (ListSequence)

  let concat_mapm f xs = List.map f xs |> sequence |> Stdlib.Result.map List.concat
  let hd_opt = function x :: _ -> Some x | [] -> None
end

module FingerTree = struct
  module FingerTreeSequence : SEQUENCE with type 'a t = 'a BatFingerTree.t = struct
    type 'a t = 'a BatFingerTree.t

    let empty = BatFingerTree.empty
    let cons x xs = BatFingerTree.cons xs x
    let fold_right f xs acc = BatFingerTree.fold_right (Fun.flip f) acc xs
    let fold_left = BatFingerTree.fold_left
  end

  include Generic (FingerTreeSequence)

  let map2 f xs ys =
    let rec frob xs ys acc =
      match BatFingerTree.front xs with
      | None -> acc
      | Some (xs', x) -> (
        match BatFingerTree.front ys with
        | None -> acc
        | Some (ys', y) -> f x y |> BatFingerTree.snoc acc |> frob xs' ys' )
    in
    frob xs ys BatFingerTree.empty

  let zip xs ys = map2 (fun x y -> x, y) xs ys

  let join ss sep =
    BatFingerTree.print ~first:"" ~last:"" ~sep BatIO.nwrite |> Fun.flip BatIO.to_string ss

  let filter_map f =
    BatFingerTree.fold_left
      (fun acc elem ->
        match f elem with None -> acc | Some result -> BatFingerTree.snoc acc result )
      BatFingerTree.empty

  let concat xss = BatFingerTree.fold_left BatFingerTree.append BatFingerTree.empty xss
  let concat_mapm f xs = BatFingerTree.map f xs |> sequence |> Stdlib.Result.map concat
end

module Atomic = struct
  let rec swap atom f =
    let v = Atomic.get atom in
    let v' = f v in
    if Atomic.compare_and_set atom v v' then atom else swap atom f

  let rec mswap atom f =
    let open Result in
    let v = Atomic.get atom in
    let* v' = f v in
    if Atomic.compare_and_set atom v v' then Ok atom else mswap atom f
end

module Map = struct
  let update k f m =
    match f (BatMap.find_opt k m) with Some v -> BatMap.add k v m | None -> BatMap.remove k m
end

module type GRAPH = sig
  type node
  type key

  val compare : key -> key -> int
  val key : node -> key
  val dependencies : node -> key list
end

module Toposort (G : GRAPH) = struct
  module Map = BatMap.Make (struct
    type t = G.key

    let compare = G.compare
  end)

  type error = Cycle of G.node BatFingerTree.t | Duplicate of G.node

  let sort nodes =
    let open Result in
    let* graph =
      FingerTree.foldm_left
        (fun graph n ->
          if Map.mem (G.key n) graph then Error (Duplicate n) else Ok (Map.add (G.key n) n graph) )
        Map.empty nodes
    in
    let dependencies n = Stdlib.List.filter (fun k -> Map.mem k graph) (G.dependencies n) in
    let degrees =
      Map.fold
        (fun _ n degrees ->
          Stdlib.List.fold_left (fun d k -> Map.modify k succ d) degrees (dependencies n) )
        graph
        (Map.map (fun _ -> 0) graph)
    in
    let pending d = Map.fold (fun k n ks -> if d n then BatFingerTree.snoc ks k else ks) in
    let release (ready, degrees) k =
      let n = Map.find k degrees - 1 in
      (if n = 0 then BatFingerTree.snoc ready k else ready), Map.add k n degrees
    in
    let rec visit ready degrees sorted =
      match BatFingerTree.front ready with
      | Some (rest, k) ->
          let n = Map.find k graph in
          let ready, degrees = Stdlib.List.fold_left release (rest, degrees) (dependencies n) in
          visit ready degrees (BatFingerTree.snoc sorted n)
      | None when BatFingerTree.size sorted = Map.cardinal graph -> Ok sorted
      | None ->
          Error
            (Cycle
               ( pending (fun n -> n > 0) degrees BatFingerTree.empty
               |> BatFingerTree.map (fun k -> Map.find k graph) ) )
    in
    visit (pending (fun n -> n = 0) degrees BatFingerTree.empty) degrees BatFingerTree.empty

  let describe ~key graph =
    FingerTree.join
      (BatFingerTree.map
         (fun node ->
           Printf.sprintf "(%s . (%s))"
             (key (G.key node))
             (String.concat " " (Stdlib.List.map key (G.dependencies node))) )
         graph )
      "\n "
    |> Printf.sprintf "(%s)"
end

module Fun = struct
  let ( |.| ) = Fun.compose
end
