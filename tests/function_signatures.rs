use safelisp::{sig, Interpreter, Library, Package, SLValue, Signature, Trait};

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
  let mut package = Package::compile(source, &Library::default()).unwrap();
  let signature = |module, name| package.function_signature((module, name)).unwrap();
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
  assert!(package.function_signature(("std", "tooltip")).is_none());
  assert!(package.function_signature(("main", "missing")).is_none());
  package.set_entry_point(("main", "main")).unwrap();
  package.set_entry_point(("main", "tooltip")).unwrap();
  assert!(package.set_entry_point(("main", "missing")).is_err());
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
  let mut package = Package::compile("fn other [] -> Int\n  7", &lib).unwrap();
  assert!(package.function_signature(("main", "main")).is_none());
  assert!(package.set_entry_point(("main", "main")).is_err());
  assert!(Package::compile("fn broken [] -> String\n  7", &lib).is_err());
}
