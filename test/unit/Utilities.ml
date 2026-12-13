open Alcotest
open Rnt

module Toposort = struct
  module Graph = struct
    type node = int * int list
    type key = int

    let compare = Stdlib.compare
    let key (k, _) = k
    let dependencies (_, ds) = ds

    let describe = Int.to_string
  end

  module Toposort = Utilities.Toposort (Graph)

  let sorting () =
    let graph = BatFingerTree.of_list
                  [ 73, [];
                    75, [74];
                    78, [77];
                    74, [73];
                    77, [] ]
    in
    let sorted = [ 75; 78; 74; 77; 73 ] in
    let result = Toposort.sort graph |> Result.get_ok in
    check (list int) "That the toposort returns the nodes in dependency order" sorted (BatFingerTree.to_list result |> List.map (fun (x, _) -> x))

  let suite =
    ( "utilities/sort",
      [ test_case "sorting" `Quick sorting ])
end

let suites () = [Toposort.suite]
