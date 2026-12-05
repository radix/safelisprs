use std::{cell::Cell, rc::Rc};

use safelisp::{
  builtin, compile_executable_from_source, HostCtx, HostError, Interpreter, Library, SLValue,
  SafelispType, SafelispValue, Signature,
};

#[derive(SafelispValue)]
#[safelisp(module = "host")]
struct Point {
  x: u8,
}

#[builtin(module = "host", name = "add-points")]
fn add_points(
  #[context] ctx: &mut HostCtx<'_, '_>,
  points: Vec<Point>,
  #[capture] total: &Rc<Cell<i64>>,
  offset: i64,
) -> Result<i64, HostError> {
  ctx.consume_instructions(points.len() as u64)?;
  if points.is_empty() {
    return Err("need at least one point".into());
  }
  total.set(total.get() + points.iter().map(|p| i64::from(p.x)).sum::<i64>() + offset);
  Ok(total.get())
}

#[builtin(module = "host")]
fn origin() -> Result<Point, HostError> {
  Ok(Point { x: 0 })
}

fn library() -> Library {
  Library::default()
    .with_type(Point::type_spec())
    .with_builtin(origin())
    .with_builtin(add_points(Rc::new(Cell::new(2))))
}

fn run(source: &str) -> Result<SLValue, String> {
  let library = library();
  let pkg = compile_executable_from_source(source, ("main", "main"), &library)?;
  Interpreter::with_library(pkg, library)
    .call_main()?
    .run_until_done()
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
  labels: Vec<String>,
}

#[builtin(module = "host")]
fn echo(row: Row, #[capture] calls: &Rc<Cell<u32>>) -> Result<Row, HostError> {
  calls.set(calls.get() + 1);
  Ok(row)
}

#[test]
fn nested_argument_and_return_conversions_charge_the_same_execution() {
  use safelisp::{sig, Builtin};
  let calls = Rc::new(Cell::new(0));
  let types = Library::default()
    .with_type(Row::type_spec())
    .with_type(Record::type_spec());
  let source = r#"fn main [] -> host::Row
  [host::echo [new host::Row::Item data:[new host::Record labels:[std::list "hi" "abc"]]]]"#;
  let execution = |builtin| {
    let lib = types.clone().with_builtin(builtin);
    let pkg = compile_executable_from_source(source, ("main", "main"), &lib).unwrap();
    Interpreter::with_library(pkg, lib).call_main().unwrap()
  };
  let mut raw = execution(Builtin::contextual_value(
    "host",
    "echo",
    Some(1),
    sig(&[], vec![Row::sl_signature()], None, Row::sl_signature()),
    |_, args| Ok(args[0]),
  ));
  let expected = raw.run_until_done().unwrap();
  // One unit each for the enum, struct, list, two slots and two strings,
  // plus five copied bytes. The return converts the same shape again.
  let conversion = 12;
  let at_call = raw.executed() - 1; // final Return follows echo
  let mut input = execution(echo(calls.clone()));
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
  let mut output = execution(echo(calls.clone()));
  assert_eq!(
    output.run(at_call + 2 * conversion - 1).unwrap_err(),
    "instruction limit exceeded"
  );
  assert_eq!(calls.get(), 1);

  let mut exact = execution(echo(calls.clone()));
  let total = raw.executed() + 2 * conversion;
  assert_eq!(exact.run(total).unwrap(), safelisp::Status::Done(expected));
  assert_eq!(exact.executed(), total);
}

#[test]
fn typed_handlers_opt_in_to_retry_before_effects() {
  use safelisp::Status;

  #[builtin(module = "host", restartable)]
  fn checked(
    #[context] ctx: &HostCtx<'_, '_>,
    #[capture] calls: &Rc<Cell<u32>>,
  ) -> Result<i64, HostError> {
    ctx.consume_instructions(4)?;
    calls.set(calls.get() + 1);
    Ok(7)
  }

  #[builtin(module = "host")]
  fn ordinary(
    #[context] ctx: &HostCtx<'_, '_>,
    #[capture] calls: &Rc<Cell<u32>>,
  ) -> Result<i64, HostError> {
    calls.set(calls.get() + 1);
    ctx.consume_instructions(4)?;
    Ok(7)
  }

  let calls = Rc::new(Cell::new(0));
  let exec = |name, builtin| {
    let lib = Library::default().with_builtin(builtin);
    let source = format!("[fn main [] ->Int [host::{name}]]");
    let pkg = compile_executable_from_source(&source, ("main", "main"), &lib).unwrap();
    Interpreter::with_library(pkg, lib).call_main().unwrap()
  };
  let mut retry = exec("checked", checked(calls.clone()));
  assert_eq!(retry.run(3).unwrap(), Status::Paused);
  assert_eq!(calls.get(), 0);
  assert_eq!(retry.run(7).unwrap(), Status::Done(SLValue::Int(7)));
  assert_eq!(calls.get(), 1);

  calls.set(0);
  let mut once = exec("ordinary", ordinary(calls.clone()));
  assert_eq!(once.run(3).unwrap_err(), "instruction limit exceeded");
  assert_eq!(calls.get(), 1);
}

#[test]
fn compile_before_binding_typed_host_state() {
  let declarations = safelisp::LibrarySpec::default()
    .with_type(Point::type_spec())
    .with_builtin(add_points_spec());
  let source = "fn main [] -> Int\n  [host::add-points [list [new host::Point x:3]] 1]";
  let main = ("main", "main");
  assert!(compile_executable_from_source(
    "fn main [] -> Int\n  [host::add-points 3 1]",
    main,
    &declarations
  )
  .is_err());
  let package = compile_executable_from_source(source, main, &declarations).unwrap();

  for initial in [2, 10] {
    let total = Rc::new(Cell::new(initial));
    let builtin = add_points(total.clone());
    assert_eq!(builtin.spec(), &add_points_spec());
    let library = Library::default()
      .with_type(Point::type_spec())
      .with_builtin(builtin);
    let value = Interpreter::with_library(package.clone(), library)
      .call_main()
      .unwrap()
      .run_until_done()
      .unwrap();
    assert_eq!(value, SLValue::Int(initial + 4));
    assert_eq!(total.get(), initial + 4);
  }
}
