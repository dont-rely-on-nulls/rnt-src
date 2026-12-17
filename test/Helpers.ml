open Rnt

let rec recursively_remove path =
  if Sys.is_directory path then begin
    Sys.readdir path |> Array.iter (fun name -> recursively_remove (Filename.concat path name));
    Unix.rmdir path
  end
  else Sys.remove path

let with_temporary_directory prefix ?(suffix = "") f =
  let path = Filename.temp_dir ~temp_dir:(Filename.get_temp_dir_name ()) prefix suffix in
  Fun.protect (fun () -> f path) ~finally:(fun () -> recursively_remove path)

let condition_as_failure = function
  | Ok r -> r
  | Error c -> Alcotest.fail (Concepts.Condition.to_string_hum c)

let refuses message name result =
  Alcotest.(check bool)
    message true
    ( match result with
    | Error c -> BatString.starts_with (Concepts.Condition.to_string_hum c) name
    | Ok _ -> false )

let employee name age =
  { Concepts.Tuple.type_= "employee";
    attributes=
      BatMap.String.of_list ["name", Concepts.Value.String name; "age", Concepts.Value.Integer age]
  }

let pp_value ppf v = Format.pp_print_string ppf (Concepts.Value.to_string v)
let value = Alcotest.testable pp_value Concepts.Value.equal

(* the titles a relation of books holds, in order *)
let titles relation =
  let open Utilities.Result in
  let* _, tuples = Kernel.Object_system.Protocols.Relation.read relation in
  Ok
    ( tuples
    |> List.map (fun tuple -> BatMap.String.find "title" tuple.Concepts.Tuple.attributes)
    |> List.sort compare )

module Storage = struct
  module type CONFIGURATOR = sig
    val configure : string -> Rnt.Concepts.Configuration.term
  end

  module LMDB_Configurator : CONFIGURATOR = struct
    let configure base =
      let open Sexplib.Sexp in
      List [Atom "lmdb"; List [Atom "path"; Atom base]; List [Atom "mode"; Atom "420"]]
      |> Rnt.Concepts.Configuration.term_of_sexp
  end

  module Make (S : Abstract.Storage.STORAGE) (C : CONFIGURATOR) = struct
    module SI = Kernel.Persistence.Storage.Make (S)
    module SR = Kernel.Object_system.SubstantialRelation.Make (S)

    let connect term =
      let open Utilities.Result in
      let open Concepts.Configuration in
      let* tag = tag_of term in
      as_dictionary tag term |>> S.parse |>> S.connect

    let store_schema tx attributes =
      Concepts.Encoding.Bencode.(Dict (List.map (fun a -> a, String "string") attributes) |> to_blob)
      |> SI.store_blob tx

    let relation conn attributes tuples =
      let open Utilities.Result in
      let description =
        BatMap.String.of_list
          (List.map
             (fun a ->
               a, {Kernel.Object_system.Protocols.Schematics.domain= "string"; provenance= []} )
             attributes )
      in
      let* value = SI.with_transaction conn (fun tx -> SR.store tx description tuples) in
      SR.load conn value

    let with_connection f dir () =
      with_temporary_directory dir begin fun dir ->
          begin
            let open Utilities.Result in
            let* conn = connect (C.configure dir) in
            Ok (Fun.protect ~finally:(fun () -> S.disconnect conn) (fun () -> f conn))
          end
          |> condition_as_failure
        end
  end
end

let root ?(evaluators = ["fol", Evaluators.FOL.make ()]) () =
  let module LMDB = Backend.Storage.LMDB in
  let module H = Storage.Make (LMDB) (Storage.LMDB_Configurator) in
  let module Drive = Kernel.Branches.Drive.Make (LMDB) in
  let open Utilities.Result in
  let directory = Filename.temp_dir "rnt-scratch" "" in
  let* connection = H.connect (Storage.LMDB_Configurator.configure directory) in
  at_exit (fun () ->
      LMDB.disconnect connection;
      try recursively_remove directory with Sys_error _ -> () );
  let* root = Kernel.Object_system.ObjectManager.create ~evaluators () in
  let* () = Drive.mount root "A" connection in
  Ok root
