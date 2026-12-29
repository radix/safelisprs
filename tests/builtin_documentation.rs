use safelisp::{
  compile_executable_from_source, sig, Builtin, BuiltinDocumentationError, Library, Signature,
  Trait,
};

#[test]
fn callable_types_display_in_parseable_safelisp_syntax() {
  let signature = Signature::VariadicFn {
    params: vec![Signature::Int],
    rest: Box::new(Signature::option(Signature::String)),
    ret: Box::new(Signature::tuple(vec![
      Signature::Bool,
      Signature::list(Signature::Int),
    ])),
  };
  assert_eq!(
    signature.to_string(),
    "[Fn [Int ...[Option String]] -> [Tuple Bool [List Int]]]"
  );
  let source = format!("fn inspect [callback: {signature}] -> Int\n  1\nfn main [] -> Int\n  2");
  compile_executable_from_source(&source, ("main", "main"), &Library::default()).unwrap();
  assert_eq!(
    Signature::function(vec![], Signature::Void).to_string(),
    "[Fn [] -> Void]"
  );
  let signature = sig(
    &[("A", &[Trait::Add, Trait::Eq])],
    vec![Signature::var("A")],
    None,
    Signature::var("A"),
  );
  assert_eq!(signature.to_string(), "[Fn [A] -> A] where [[A Add Eq]]");
}

#[test]
fn default_library_documents_every_registered_builtin() {
  let library = Library::default();
  for builtin in library.builtins() {
    let spec = builtin.spec();
    let doc = spec
      .documentation
      .as_ref()
      .unwrap_or_else(|| panic!("missing docs for {}::{}", spec.module, spec.name));
    assert!(!doc.description.is_empty());
    assert_eq!(doc.parameter_names.len(), spec.signature.params.len());
    assert_eq!(
      doc.rest_parameter_name.is_some(),
      spec.signature.rest.is_some()
    );
  }
}

#[test]
fn raw_documentation_errors_are_reported_without_panicking() {
  let fixed = Builtin::unary(
    "host",
    "identity",
    sig(&[], vec![Signature::Int], None, Signature::Int),
    |arg| Ok(arg),
  );
  assert_eq!(
    fixed
      .clone()
      .with_documentation(&[], None, "Identity.")
      .err(),
    Some(BuiltinDocumentationError::ParameterCount {
      expected: 1,
      actual: 0
    }),
  );
  assert_eq!(
    fixed
      .with_documentation(&["value"], Some("rest"), "Identity.")
      .err(),
    Some(BuiltinDocumentationError::UnexpectedRestParameter),
  );

  let variadic = Builtin::variadic(
    "host",
    "count",
    sig(&[], vec![], Some(Signature::Int), Signature::Int),
    |args| Ok(safelisp::Value::Int(args.len() as i64)),
  );
  assert_eq!(
    variadic
      .with_documentation(&[], None, "Count values.")
      .err(),
    Some(BuiltinDocumentationError::MissingRestParameter),
  );
}
