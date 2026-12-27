use safelisp::{compile_executable_from_source, sig, Library, Signature, Trait};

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
