use safelisp::{CustomTypeSpec, Interpreter, Library, Package, SLValue};

#[test]
fn option_payloads_can_be_generic_and_nested_without_a_host_library() {
  let library = Library::new();
  let source = r#"
fn fallback [maybe: [Option T] default: T] -> T
  match maybe
    [Some value] => value
    [None] => default

fn preserve-annotation [x: T] -> [Option T]
  [new Option::Some value:[block [let y: T x] y]]

fn main [] -> [Tuple Int String Int]
  let nested [new Option::Some value:[new Option::None]]
  let inner [fallback nested [new Option::Some value:7]]
  [Tuple [fallback [new std::Option::Some value:42] 0]
         [fallback [preserve-annotation "works"] "bad"]
         [fallback inner 9]]
"#;
  let mut package = Package::compile(source, &library).unwrap();
  package.set_entry_point(("main", "main")).unwrap();
  assert_eq!(
    Interpreter::with_library(package, library)
      .call_main()
      .unwrap()
      .run_until_done()
      .unwrap(),
    SLValue::Tuple(vec![
      SLValue::Int(42),
      SLValue::String("works".into()),
      SLValue::Int(9),
    ]),
  );
}

#[test]
fn rejects_ill_typed_options() {
  for (source, needle) in [
    (
      "fn main [] -> [Option Int]\n  [new Option::Some value:\"no\"]",
      "Int",
    ),
    (
      "fn main [] -> std::Option\n  [new std::Option::Some value:42]",
      "requires arguments",
    ),
    (
      "fn main [o: [Option Int]] -> Int\n  match o\n    [None] => 2",
      "non-exhaustive",
    ),
    (
      "fn main []\n  let mystery [new Option::None]\n  [return]",
      "type annotation needed",
    ),
  ] {
    let err = Package::compile(source, &Library::new()).unwrap_err();
    assert!(err.contains(needle), "{err}");
  }

  let library = Library::new().with_type(CustomTypeSpec::struct_("host", "Option", vec![]));
  let err = Package::compile("fn main [] -> Int\n  0", &library).unwrap_err();
  assert!(err.contains("reserved type constructor name"), "{err}");
}
