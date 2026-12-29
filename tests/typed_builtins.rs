use std::{cell::Cell, rc::Rc};

use safelisp::{
  compile_executable_from_source, Capture, HostCtx, HostError, Interpreter, Library, SLValue,
  SafelispType, SafelispValue, Signature,
};

#[derive(SafelispValue)]
#[safelisp(module = "host")]
struct Point {
  x: u8,
}

fn add_points(
  ctx: &mut HostCtx<'_, '_>,
  points: Vec<Point>,
  total: Capture<Cell<i64>>,
  offset: i64,
) -> Result<i64, HostError> {
  ctx.consume_instructions(points.len() as u64)?;
  if points.is_empty() {
    return Err("need at least one point".into());
  }
  total.set(total.get() + points.iter().map(|p| i64::from(p.x)).sum::<i64>() + offset);
  Ok(total.get())
}

fn origin() -> Result<Point, HostError> {
  Ok(Point { x: 0 })
}

fn library() -> Library {
  Library::default()
    .with_type(Point::type_spec())
    .with_builtin(("host", "origin", origin))
    .with_builtin(("host", "add-points", add_points))
}

fn run(source: &str) -> Result<SLValue, String> {
  let library = library();
  let pkg = compile_executable_from_source(source, ("main", "main"), &library)?;
  let mut vm = Interpreter::with_library(pkg, library);
  vm.set_capture(Cell::new(2_i64));
  vm.call_main()?.run_until_done()
}

#[test]
fn inferred_signature_and_capture_match_the_runtime_call() {
  let lib = library();
  let spec = lib.builtins().last().unwrap().spec();
  assert_eq!(
    (spec.module, spec.name.as_ref(), spec.num_params),
    ("host", "add-points", Some(2))
  );
  assert_eq!(
    spec.signature.params,
    [Signature::list(Point::sl_signature()), Signature::Int]
  );
  assert_eq!(spec.signature.ret, Signature::Int);
  assert_eq!(run("fn main [] -> Int\n  let one [host::add-points [list [host::origin]] 1]\n  [host::add-points [list [new host::Point x:3]] one]").unwrap(), SLValue::Int(9));
}

#[test]
fn type_check_and_host_errors_reach_the_caller() {
  assert!(compile_executable_from_source(
    "[fn main [] ->Int [host::add-points 1 1]]",
    ("main", "main"),
    &library()
  )
  .is_err());
  assert!(run("[fn main [] ->Int [host::add-points [list] 0]]")
    .unwrap_err()
    .contains("need at least one point"));
  assert!(
    run("[fn main [] ->Int [host::add-points [list [new host::Point x:256]] 0]]")
      .unwrap_err()
      .contains("does not fit in u8")
  );
}

#[derive(SafelispValue)]
#[safelisp(module = "host")]
enum Row {
  Item { data: Box<Record> },
}

#[derive(SafelispValue)]
#[safelisp(module = "host")]
struct Record {
  labels: Vec<Option<String>>,
}

fn echo(row: Row, calls: Capture<Cell<u32>>) -> Result<Row, HostError> {
  calls.set(calls.get() + 1);
  Ok(row)
}

#[test]
fn nested_argument_and_return_conversions_charge_the_same_execution() {
  use safelisp::{sig, Builtin};
  let calls = Rc::new(Cell::new(0_u32));
  let types = Library::default()
    .with_type(Row::type_spec())
    .with_type(Record::type_spec());
  let source = r#"fn main [] -> host::Row
  [host::echo [new host::Row::Item data:[new host::Record
    labels:[std::list [new Option::Some value:"hi"] [new Option::None]]]]]"#;
  let interpreter = |library| {
    let pkg = compile_executable_from_source(source, ("main", "main"), &library).unwrap();
    Interpreter::with_library(pkg, library)
  };
  let raw = Builtin::contextual_value(
    "host",
    "echo",
    Some(1),
    sig(&[], vec![Row::sl_signature()], None, Row::sl_signature()),
    |_, args| Ok(args[0]),
  );
  let mut raw = interpreter(types.clone().with_builtin(raw))
    .call_main()
    .unwrap();
  let mut typed = interpreter(types.with_builtin(("host", "echo", echo)));
  typed.set_shared_capture(calls.clone());
  let expected = raw.run_until_done().unwrap();
  // One unit each for the enum, struct, list, two slots, two options,
  // and one string, plus two copied bytes. The return converts them again.
  let conversion = 10;
  let at_call = raw.executed() - 1; // final Return follows echo
  let mut input = typed.call_main().unwrap();
  let allowance = at_call + conversion - 1;
  assert_eq!(input.run(allowance).unwrap(), safelisp::Status::Paused);
  assert!(input.executed() <= allowance);
  assert_eq!(calls.get(), 0);
  assert_eq!(
    input.run(2 * conversion + 2).unwrap(),
    safelisp::Status::Done(expected.clone())
  );
  assert_eq!(calls.get(), 1);

  calls.set(0);
  let mut output = typed.call_main().unwrap();
  assert_eq!(
    output.run(at_call + 2 * conversion - 1).unwrap_err(),
    "instruction limit exceeded"
  );
  assert_eq!(calls.get(), 1);

  let mut exact = typed.call_main().unwrap();
  let total = raw.executed() + 2 * conversion;
  assert_eq!(exact.run(total).unwrap(), safelisp::Status::Done(expected));
  assert_eq!(exact.executed(), total);
}

#[test]
fn inferred_closure_accepts_and_returns_a_derived_type() {
  let library = Library::new()
    .with_type(Point::type_spec())
    .with_builtin(("host", "origin", origin))
    .with_builtin(("host", "translate", |point: Point, delta: u8| {
      let x = point.x.checked_add(delta).ok_or("coordinate overflow")?;
      Ok(Point { x })
    }))
    .with_builtin(("host", "x", |point: Point| Ok(point.x)));
  let mut package = safelisp::Package::compile(
    "fn main [] -> Int\n  [host::x [host::translate [host::origin] 12]]",
    &library,
  )
  .unwrap();
  package.set_entry_point(("main", "main")).unwrap();
  let mut call = Interpreter::with_library(package, library)
    .call_main()
    .unwrap();
  assert_eq!(call.run_until_done().unwrap(), SLValue::Int(12));
}

#[test]
fn option_arguments_and_results_convert_without_type_registration() {
  let library = Library::new().with_builtin(("host", "next", |x: Option<i64>| {
    Ok(x.map(|value| value + 1))
  }));
  let source = r#"fn main [] -> [Tuple Int Int]
  let present [host::next [new Option::Some value:41]]
  let absent [host::next [new Option::None]]
  let value [match present [Some value] => value [None] => 0]
  let fallback [match absent [Some value] => value [None] => 7]
  [Tuple value fallback]"#;
  let package = compile_executable_from_source(source, ("main", "main"), &library).unwrap();
  let actual = Interpreter::with_library(package, library)
    .call_main()
    .unwrap()
    .run_until_done()
    .unwrap();
  assert_eq!(
    actual,
    SLValue::Tuple(vec![SLValue::Int(42), SLValue::Int(7)])
  );
}

type Counter = Capture<Cell<i64>>;
type Context<'gc, 'call> = HostCtx<'gc, 'call>;

/// Add the given integer to the captured counter.
#[safelisp::builtin("host", "add-documented", restartable)]
fn add_documented(ctx: &Context<'_, '_>, amount: i64, counter: Counter) -> Result<i64, HostError> {
  ctx.consume_instructions(1)?;
  counter.set(counter.get() + amount);
  Ok(counter.get())
}

#[test]
fn documented_handler_uses_actual_capture_and_context_types() {
  let library = Library::default().with_builtin(add_documented_builtin());
  let spec = library.builtins().last().unwrap().spec();
  let docs = spec.documentation.as_ref().unwrap();
  assert_eq!(docs.parameter_names, ["amount"]);
  assert_eq!(docs.rest_parameter_name, None);
  assert_eq!(
    docs.description,
    "Add the given integer to the captured counter."
  );
  assert_eq!(spec.signature.params, [Signature::Int]);
  assert_eq!(spec.signature.ret, Signature::Int);
  let pkg = compile_executable_from_source(
    "fn main [] -> Int\n  [host::add-documented 4]",
    ("main", "main"),
    &library,
  )
  .unwrap();
  let mut vm = Interpreter::with_library(pkg, library);
  vm.set_capture(Cell::new(3_i64));
  assert_eq!(
    vm.call_main().unwrap().run_until_done().unwrap(),
    SLValue::Int(7)
  );
}

#[test]
fn raw_documentation_can_name_rest_parameters() {
  let builtin = safelisp::Builtin::variadic(
    "host",
    "count",
    safelisp::sig(&[], vec![], Some(Signature::Int), Signature::Int),
    |args| Ok(safelisp::Value::Int(args.len() as i64)),
  )
  .with_documentation(&[], Some("values"), "Count values.")
  .unwrap();
  let doc = builtin.spec().documentation.as_ref().unwrap();
  assert!(doc.parameter_names.is_empty());
  assert_eq!(doc.rest_parameter_name, Some("values"));
}

/// A short summary.
///
/// A second paragraph with an example:
///
/// ```text
/// fn example [] -> Int
///   1
/// ```
///
///     Indented text.
#[doc = concat!("A generated ", "doc line.")]
#[safelisp::builtin("host", "documented-formatting")]
fn documented_formatting() -> Result<i64, HostError> {
  Ok(1)
}

#[test]
fn builtin_documentation_preserves_paragraphs_and_indentation() {
  let builtin = documented_formatting_builtin();
  let doc = builtin.spec().documentation.as_ref().unwrap();
  assert_eq!(
    doc.description,
    "A short summary.\n\nA second paragraph with an example:\n\n```text\nfn example [] -> Int\n  1\n```\n\n    Indented text.\nA generated doc line."
  );
}
