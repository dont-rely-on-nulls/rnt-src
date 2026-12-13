let all_suites =
  Unit.Backend.Storage.suites ()
  @ Unit.Concepts.Cardinality.suites ()
  @ Unit.Utilities.suites ()
  @ Unit.Kernel.EphemeralRelation.suites ()
  @ Unit.Kernel.Merkle.suites ()
  @ Unit.Kernel.SubstantialRelation.suites ()
  @ Unit.Kernel.Session.suites ()
  @ Unit.Kernel.Branch.suites ()
  @ Unit.Evaluators.FOL.suites ()
  @ Unit.Karuta.Translator.suites ()
  @ Integration.Registration.suites ()
  @ Integration.Karuta.suites ()

let () = Alcotest.run "RNT" all_suites
