use safelisp::{compile_program_from_source, sig, Interpreter, Library, SLValue, Signature, Trait};

#[test]
fn inspect_named_functions_and_select_an_entry_without_recompiling() {
  let source = r#"struct Damage
  amount: Int
fn main []
  [return]
fn tooltip [] -> String
  "Damage"
fn take-hit [dice: Damage] -> Int
  dice.amount
fn double [x: A] -> A where [[A Add]]
  [+ x x]
fn gather [make: [Fn [...Int] -> [List Int]]] -> [List Int]
  [make 1 2]
"#;
  let program = compile_program_from_source(source, &Library::default()).unwrap();
  let signature = |module, name| program.function_signature((module, name)).unwrap();
  assert_eq!(
    signature("main", "main"),
    &sig(&[], vec![], None, Signature::Void)
  );
  assert_eq!(
    signature("main", "tooltip"),
    &sig(&[], vec![], None, Signature::String)
  );
  assert_eq!(
    signature("main", "take-hit").params,
    [Signature::named("main", "Damage")]
  );
  assert_eq!(
    signature("main", "double"),
    &sig(
      &[("A", &[Trait::Add])],
      vec![Signature::var("A")],
      None,
      Signature::var("A")
    )
  );
  assert_eq!(
    signature("main", "gather").params,
    [Signature::VariadicFn {
      params: vec![],
      rest: Box::new(Signature::Int),
      ret: Box::new(Signature::list(Signature::Int))
    }]
  );
  assert!(signature("std", "list").rest.is_some());
  assert!(program.function_signature(("std", "tooltip")).is_none());
  assert!(program.function_signature(("main", "missing")).is_none());
  let package = program.into_executable(("main", "tooltip")).unwrap();
  assert_eq!(
    Interpreter::new(package)
      .call_main()
      .unwrap()
      .run_until_done()
      .unwrap(),
    SLValue::String("Damage".into())
  );
}

#[test]
fn missing_entry_and_invalid_source_are_distinct() {
  let lib = Library::default();
  let program = compile_program_from_source("fn other [] -> Int\n  7", &lib).unwrap();
  assert!(program.function_signature(("main", "main")).is_none());
  assert!(program.into_executable(("main", "main")).is_err());
  assert!(compile_program_from_source("fn broken [] -> String\n  7", &lib).is_err());
}
