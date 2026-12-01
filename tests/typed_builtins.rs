use std::{cell::Cell, rc::Rc};

use safelisp::{
  builtin, compile_executable_from_source, HostCtx, Interpreter, Library, SLValue, SafelispType,
  SafelispValue, Signature,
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
) -> Result<i64, String> {
  ctx.consume_instructions(points.len() as u64)?;
  if points.is_empty() {
    return Err("need at least one point".into());
  }
  total.set(total.get() + points.iter().map(|p| i64::from(p.x)).sum::<i64>() + offset);
  Ok(total.get())
}

#[builtin(module = "host")]
fn origin() -> Result<Point, String> {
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
    (spec.module, spec.name, spec.num_params),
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
