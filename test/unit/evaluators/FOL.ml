open Rnt

module Make (S : Abstract.Storage.STORAGE) (C : Helpers.Storage.CONFIGURATOR) = struct
  open Alcotest
  module H = Helpers.Storage.Make (S) (C)

  let alaric =
    { Concepts.Tuple.type_= "employee";
      attributes= BatMap.String.empty |> BatMap.String.add "name" (Concepts.Value.String "Alaric")
    }

  let employee name age =
    { Concepts.Tuple.type_= "employee";
      attributes=
        BatMap.String.of_list ["name", Concepts.Value.String name; "age", Concepts.Value.Integer age]
    }

  let named name =
    { Concepts.Tuple.type_= "employee";
      attributes= BatMap.String.singleton "name" (Concepts.Value.String name) }

  let employees = Rnt.Evaluators.FOL.Base Kernel.Path.("employee" @/ this)
  let names = Rnt.Evaluators.FOL.Project (employees, BatFingerTree.singleton "name")

  let heading =
    BatMap.String.singleton "name" {Protocols.Schematics.domain= "string"; provenance= []}

  let directory entries = Kernel.Prototype.(mixture [Directory.of_properties entries])

  let eval within term =
    let open Utilities.Result in
    let* evaluator = Protocols.Evaluator.require (Rnt.Evaluators.FOL.make ()) in
    Protocols.Evaluator.eval evaluator (Rnt.Evaluators.FOL.Fol term) [] ~within

  let drain result =
    let open Utilities.Result in
    let* tuples = Protocols.Enumerable.scan result (fun scan -> Protocols.Cursor.drain scan ()) in
    Protocols.Handle.release result;
    Ok (BatFingerTree.to_list tuples)

  let bindings tuples =
    List.map (fun tuple -> BatMap.String.bindings tuple.Concepts.Tuple.attributes) tuples
    |> List.sort compare

  let scan_a_base_relation conn =
    let scanned =
      begin
        let open Utilities.Result in
        let* employee = H.relation conn ["name"] [alaric] in
        let* result = eval (directory ["employee", employee]) employees in
        drain result
      end
      |> Helpers.condition_as_failure
    in
    check int "one tuple scanned" 1 (List.length scanned);
    check bool "the tuple that was asserted" true
      (List.for_all
         (fun tuple ->
           Concepts.Hash.hash_equals (Concepts.Tuple.hash tuple) (Concepts.Tuple.hash alaric) )
         scanned )

  let project_away_an_attribute conn =
    let projected =
      begin
        let open Utilities.Result in
        let* relation =
          H.relation conn ["name"; "age"]
            [employee "Alaric" 42; employee "Alaric" 30; employee "Brunhild" 42]
        in
        let* result = eval (directory ["employee", relation]) names in
        drain result
      end
      |> Helpers.condition_as_failure
    in
    check
      (list (list (pair string Helpers.value)))
      "each name once, and nothing else"
      [["name", Concepts.Value.String "Alaric"]; ["name", Concepts.Value.String "Brunhild"]]
      (bindings projected)

  let instantiate_a_program conn =
    let projected =
      begin
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] [employee "Alaric" 42] in
        let* plan = Rnt.Evaluators.FOL.instantiate (directory ["employee", relation]) names in
        let* result = Rnt.Evaluators.FOL.execute plan in
        drain result
      end
      |> Helpers.condition_as_failure
    in
    check
      (list (list (pair string Helpers.value)))
      "the program ran over the relation its path resolved to"
      [["name", Concepts.Value.String "Alaric"]]
      (bindings projected)

  module E = Kernel.EphemeralRelation.Make (S)

  let store conn term = E.persist conn ~name:"stored" (Rnt.Evaluators.FOL.program term) heading

  let namespace entries =
    let open Utilities.Result in
    let root = Kernel.Namespace.make () in
    let* registry = Protocols.Handle.require Protocols.Registry.from root in
    let* _ =
      List.fold_left
        (fun registered (name, handle) ->
          let* _ = registered in
          Protocols.Registry.update registry name None (Some handle) )
        (Ok true) entries
    in
    Ok root

  let expand_a_stored_program conn =
    let projected =
      begin
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] [employee "Alaric" 42] in
        let* stored = store conn names in
        let* root = namespace ["employee", relation; "stored", stored] in
        let* plan = Rnt.Evaluators.FOL.(instantiate root (Base Kernel.Path.("stored" @/ this))) in
        let* result = Rnt.Evaluators.FOL.execute plan in
        drain result
      end
      |> Helpers.condition_as_failure
    in
    check
      (list (list (pair string Helpers.value)))
      "the stored program ran in place of its name"
      [["name", Concepts.Value.String "Alaric"]]
      (bindings projected)

  let run_a_program_within_a_state conn =
    let projected =
      begin
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] [employee "Alaric" 42] in
        let* evaluators = namespace ["fol", Rnt.Evaluators.FOL.make ()] in
        let* system = namespace ["evaluator", evaluators] in
        let* root = namespace ["system", system] in
        let* within = namespace ["employee", relation] in
        Kernel.EphemeralRelation.of_program ~within heading (Rnt.Evaluators.FOL.program ~root names)
        |> drain
      end
      |> Helpers.condition_as_failure
    in
    check
      (list (list (pair string Helpers.value)))
      "the program found its evaluator under the root and read the state it was given"
      [["name", Concepts.Value.String "Alaric"]]
      (bindings projected)

  let refuse_a_program_that_reads_itself conn =
    let expanded =
      begin
        let open Utilities.Result in
        let stored_path = Kernel.Path.("stored" @/ this) in
        let* stored = store conn (Rnt.Evaluators.FOL.Base stored_path) in
        let* root = namespace ["stored", stored] in
        Rnt.Evaluators.FOL.(instantiate root (Base stored_path))
      end
    in
    check bool "the expansion stopped at the cycle" true
      ( match expanded with
      | Error condition ->
          BatString.starts_with (Concepts.Condition.to_string_hum condition) "cyclic-program"
      | Ok _ -> false )

  let shape modes =
    List.map
      (fun {Concepts.Mode.bound; yields} ->
        BatSet.String.elements bound, Concepts.Cardinality.to_string yields )
      modes

  let a_projection_keeps_the_modes_it_can_bind conn =
    let ask term f =
      begin
        let open Utilities.Result in
        let* relation =
          H.relation conn ["name"; "age"] [employee "Alaric" 42; employee "Brunhild" 30]
        in
        let* result = eval (directory ["employee", relation]) term in
        Protocols.Handle.releasing result (fun () ->
            Result.bind (Protocols.Relation.require result) f )
      end
      |> Helpers.condition_as_failure
    in
    let modes term = shape (ask term Protocols.Relation.modes) in
    let holds term tuple = ask term (fun r -> Protocols.Relation.contains r tuple) in
    check
      (list (pair (list string) string))
      "a base relation keeps the lookup by hash and one lookup per index"
      [[], "finite"; ["age"; "name"], "bounded(1)"; ["age"], "finite"; ["name"], "finite"]
      (modes employees);
    check
      (list (pair (list string) string))
      "its projection keeps only what a projected tuple can bind"
      [[], "finite"; ["name"], "finite"]
      (modes names);
    check bool "the base decides by its own test" true (holds employees (employee "Alaric" 42));
    check bool "the projection decides by reading" true (holds names (named "Alaric"));
    check bool "and refuses a stranger" false (holds names (named "Gunther"))

  let aged age = BatMap.String.singleton "age" (Concepts.Value.Integer age)
  let called name = BatMap.String.singleton "name" (Concepts.Value.String name)
  let staff = [employee "Alaric" 42; employee "Brunhild" 30; employee "Gunther" 42]

  module F = Rnt.Evaluators.FOL

  let indexed ?(scanned = ref false) ?(looked = ref []) modes =
    let cursor tuples = Kernel.Generator.cursor_of (fun ~yield -> List.iter yield tuples; Ok ()) in
    let schema domain = {Protocols.Schematics.domain; provenance= []} in
    Kernel.Prototype.mixture
      Protocols.
        [ Relation.make
            object
              method contains _ = Ok false
              method modes = Ok modes
            end;
          Enumerable.make
            object
              method enumerate =
                scanned := true;
                Ok (cursor staff)
            end;
          Indexed.make
            object
              method indexes = ["age"]

              method lookup attribute value =
                looked := attribute :: !looked;
                Ok
                  (cursor
                     (List.filter
                        (fun tuple ->
                          BatMap.String.find_opt attribute tuple.Concepts.Tuple.attributes
                          |> Option.fold ~none:false ~some:(Concepts.Value.equal value) )
                        staff ) )
            end;
          Schematics.make
            object
              method describe () =
                Ok
                  (Schematics.Relation
                     (BatMap.String.of_list ["name", schema "string"; "age", schema "integer"]) )
            end ]

  let restrict_through_an_index () =
    let scanned = ref false and looked = ref [] in
    let relation =
      indexed ~scanned ~looked
        Concepts.[Mode.mode [] Cardinality.Finite; Mode.mode ["age"] Cardinality.Finite]
    in
    let found =
      F.(
        execute
          (Where
             ( Base relation,
               BatMap.String.of_list
                 ["age", Concepts.Value.Integer 42; "name", Concepts.Value.String "Alaric"] ) ) )
      |> Utilities.Result.(fun result -> result |>> drain)
      |> Helpers.condition_as_failure
    in
    check
      (list (list (pair string Helpers.value)))
      "the one tuple agreeing with every bound attribute"
      [["age", Concepts.Value.Integer 42; "name", Concepts.Value.String "Alaric"]]
      (bindings found);
    check bool "the relation was never scanned" false !scanned;
    check (list string) "its index was looked up once" ["age"] !looked

  let a_restriction_ends_only_through_its_index () =
    let ends modes binding =
      F.execute (F.Where (F.Base (indexed modes), binding))
      |> Utilities.Result.(
           fun result ->
             result
             |>> fun relation ->
             Protocols.Handle.releasing relation (fun () ->
                 Result.bind (Protocols.Relation.require relation) Protocols.Relation.modes
                 |> Result.map (fun modes -> Concepts.Mode.exhaustible modes BatSet.String.empty) ) )
      |> Helpers.condition_as_failure
    in
    let endless = Concepts.Mode.mode [] Concepts.Cardinality.Countable in
    let by attribute = Concepts.Mode.mode [attribute] Concepts.Cardinality.Finite in
    check bool "a binding the index reads ends" true (ends [endless; by "age"] (aged 42));
    check bool "a binding no index reads does not" false
      (ends [endless; by "age"] (called "Alaric"));
    check bool "nor does one that would end only through an attribute without an index" false
      (ends
         [endless; by "name"]
         (BatMap.String.add "name" (Concepts.Value.String "Alaric") (aged 42)) )

  let restrict_a_stored_relation conn =
    let run term f =
      begin
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] staff in
        let* result = eval (directory ["employee", relation]) term in
        f result
      end
      |> Helpers.condition_as_failure
    in
    let asking term f =
      run term (fun result ->
          Protocols.Handle.releasing result (fun () ->
              Result.bind (Protocols.Relation.require result) f ) )
    in
    check
      (list (list (pair string Helpers.value)))
      "every tuple holding the bound value"
      [ ["age", Concepts.Value.Integer 42; "name", Concepts.Value.String "Alaric"];
        ["age", Concepts.Value.Integer 42; "name", Concepts.Value.String "Gunther"] ]
      (bindings (run (F.Where (employees, aged 42)) drain));
    check
      (list (list (pair string Helpers.value)))
      "a restriction reaches through a projection"
      [["name", Concepts.Value.String "Alaric"]]
      (bindings (run (F.Where (names, called "Alaric")) drain));
    check
      (list (list (pair string Helpers.value)))
      "restrictions that disagree hold nothing" []
      (bindings (run (F.Where (F.Where (employees, aged 42), aged 30)) drain));
    check bool "a tuple agreeing with the binding is held" true
      (asking
         (F.Where (employees, aged 42))
         (fun r -> Protocols.Relation.contains r (employee "Gunther" 42)) );
    check bool "a tuple disagreeing with it is not" false
      (asking
         (F.Where (employees, aged 42))
         (fun r -> Protocols.Relation.contains r (employee "Brunhild" 30)) )

  let restrict_inside_a_stored_program conn =
    let inner = F.Project (F.Where (employees, aged 42), BatFingerTree.singleton "name") in
    let pushed, found =
      begin
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] staff in
        let* stored = store conn inner in
        let* root = namespace ["employee", relation; "stored", stored] in
        let* plan =
          F.instantiate root (F.Where (F.Base Kernel.Path.("stored" @/ this), called "Gunther"))
        in
        let pushed =
          match plan with
          | F.Project (F.Where (F.Base _, binding), _) -> BatMap.String.cardinal binding = 2
          | _ -> false
        in
        let* result = F.execute plan in
        let* found = drain result in
        Ok (pushed, found)
      end
      |> Helpers.condition_as_failure
    in
    check string "a restriction survives its encoding" (F.encode inner)
      (F.encode (Helpers.condition_as_failure (F.decode (F.encode inner))));
    check bool "the restriction moved below the stored projection and joined its own" true pushed;
    check
      (list (list (pair string Helpers.value)))
      "and both restrictions held"
      [["name", Concepts.Value.String "Gunther"]]
      (bindings found)

  let refuse_a_restriction_on_a_missing_attribute conn =
    let refused term =
      match
        let open Utilities.Result in
        let* relation = H.relation conn ["name"; "age"] staff in
        eval (directory ["employee", relation]) term
      with
      | Error condition ->
          BatString.starts_with (Concepts.Condition.to_string_hum condition) "unknown-attribute"
      | Ok result -> Protocols.Handle.release result; false
    in
    check bool "an attribute the relation lacks" true
      (refused (F.Where (employees, BatMap.String.singleton "salary" (Concepts.Value.Integer 1))));
    check bool "an attribute projected away" true (refused (F.Where (names, aged 42)))

  let counter ?(produced = ref 0) ?(closed = ref false) () =
    let description =
      BatMap.String.singleton "value" {Protocols.Schematics.domain= "integer"; provenance= []}
    in
    let rec count ~yield n =
      incr produced;
      yield
        { Concepts.Tuple.type_= "counter";
          attributes= BatMap.String.singleton "value" (Concepts.Value.Integer n) };
      count ~yield (n + 1)
    in
    Kernel.EphemeralRelation.instantiate description
      ~modes:(fun () -> Ok [Concepts.(Mode.mode [] Cardinality.Countable)])
      (Kernel.EphemeralRelation.temporary description)
      (fun () -> Ok (Kernel.Generator.cursor_of ~finally:(fun () -> closed := true) (count 0)))

  let values source =
    Rnt.Evaluators.FOL.(execute (Project (Base source, BatFingerTree.singleton "value")))

  let pull_one_tuple_at_a_time () =
    let produced = ref 0 and closed = ref false in
    let first =
      begin
        let open Utilities.Result in
        let* result = values (counter ~produced ~closed ()) in
        let* first = Protocols.Enumerable.scan result Protocols.Cursor.next in
        Protocols.Handle.release result; Ok first
      end
      |> Helpers.condition_as_failure
    in
    check bool "a tuple came through" true (Option.is_some first);
    check int "the source produced only that tuple" 1 !produced;
    check bool "and was closed with its consumer" true !closed

  let an_endless_projection_cannot_decide () =
    let asked =
      begin
        let open Utilities.Result in
        let* result = values (counter ()) in
        let* relation = Protocols.Relation.require result in
        Protocols.Relation.contains relation
          { Concepts.Tuple.type_= "counter";
            attributes= BatMap.String.singleton "value" (Concepts.Value.Integer 7) }
      end
    in
    check bool "it fails as undecidable instead of reading without end" true
      ( match asked with
      | Error condition ->
          BatString.starts_with
            (Concepts.Condition.to_string_hum condition)
            "undecidable-membership"
      | Ok _ -> false )

  let a_result_owns_the_relations_of_its_plan () =
    let released = ref false in
    let tracker =
      Protocols.Handle.make
        object
          method reference = true
          method release = released := true
          method is_managed = false
          method hash = Concepts.Hash.hash_of_int 0
          method to_string = "tracker"
          method protocols : Protocols.Handle.protocol list = []
        end
    in
    let relation =
      Kernel.EphemeralRelation.instantiate ~inputs:[tracker] heading
        ~modes:(fun () -> Ok [])
        (Kernel.EphemeralRelation.temporary heading)
        (fun () -> Ok (Kernel.Generator.cursor_of (fun ~yield:_ -> Ok ())))
    in
    let result = Rnt.Evaluators.FOL.(execute (Base relation)) |> Helpers.condition_as_failure in
    check bool "the relation in the plan lives as long as the result" false !released;
    Protocols.Handle.release result;
    check bool "and is released with it" true !released

  let suite =
    ( "evaluators/fol",
      [ test_case "scan-a-base-relation" `Quick (H.with_connection scan_a_base_relation "fol-test");
        test_case "project-away-an-attribute" `Quick
          (H.with_connection project_away_an_attribute "fol-test");
        test_case "instantiate-a-program" `Quick
          (H.with_connection instantiate_a_program "fol-test");
        test_case "expand-a-stored-program" `Quick
          (H.with_connection expand_a_stored_program "fol-test");
        test_case "run-a-program-within-a-state" `Quick
          (H.with_connection run_a_program_within_a_state "fol-test");
        test_case "refuse-a-program-that-reads-itself" `Quick
          (H.with_connection refuse_a_program_that_reads_itself "fol-test");
        test_case "a-projection-keeps-the-modes-it-can-bind" `Quick
          (H.with_connection a_projection_keeps_the_modes_it_can_bind "fol-test");
        test_case "restrict-through-an-index" `Quick restrict_through_an_index;
        test_case "a-restriction-ends-only-through-its-index" `Quick
          a_restriction_ends_only_through_its_index;
        test_case "restrict-a-stored-relation" `Quick
          (H.with_connection restrict_a_stored_relation "fol-test");
        test_case "restrict-inside-a-stored-program" `Quick
          (H.with_connection restrict_inside_a_stored_program "fol-test");
        test_case "refuse-a-restriction-on-a-missing-attribute" `Quick
          (H.with_connection refuse_a_restriction_on_a_missing_attribute "fol-test");
        test_case "pull-one-tuple-at-a-time" `Quick pull_one_tuple_at_a_time;
        test_case "an-endless-projection-cannot-decide" `Quick an_endless_projection_cannot_decide;
        test_case "a-result-owns-the-relations-of-its-plan" `Quick
          a_result_owns_the_relations_of_its_plan ] )
end

module LMDB = Make (Rnt.Backend.Storage.LMDB) (Helpers.Storage.LMDB_Configurator)

let suites () = [LMDB.suite]
