use std::{cell::Cell, rc::Rc};

use safelisp::{
  sig, Capture, HostCtx, HostError, Interpreter, Library, Package, Restartable, SLValue, Signature,
  Status,
};

struct Actor {
  hp: Cell<i64>,
}

struct Multiplier(i64);

fn damage(
  actor: Capture<Actor>,
  amount: i64,
  multiplier: Capture<Multiplier>,
) -> Result<(), HostError> {
  if amount < 0 {
    return Err("negative damage".into());
  }
  actor.hp.set(actor.hp.get() - amount * multiplier.0);
  Ok(())
}

fn health(actor: Capture<Actor>) -> Result<i64, HostError> {
  Ok(actor.hp.get())
}

fn interpreter(lib: Library, source: &str) -> Interpreter {
  let mut package = Package::compile(source, &lib).unwrap();
  package.set_entry_point(("main", "main")).unwrap();
  Interpreter::with_library(package, lib)
}

#[test]
fn function_items_infer_only_visible_arguments_and_look_up_state_on_invocation() {
  let lib = Library::default()
    .with_builtin(("host", "damage", damage))
    .with_builtin(("host", "health", health));
  let mut package = Package::compile(
    "fn main [] -> Int\n  [host::damage 2]\n  [host::health]",
    &lib,
  )
  .unwrap();
  assert_eq!(
    package.function_signature(("host", "damage")),
    Some(&sig(&[], vec![Signature::Int], None, Signature::Void))
  );
  assert!(Package::compile("fn main [] -> Void\n  [host::damage true]", &lib).is_err());
  package.set_entry_point(("main", "main")).unwrap();
  let mut vm = Interpreter::with_library(package, lib);
  let actor = Rc::new(Actor { hp: Cell::new(20) });
  vm.set_shared_capture(actor.clone());
  let error = vm.call_main().unwrap().run_until_done().unwrap_err();
  assert!(
    error.contains("missing interpreter capture") && error.contains("Multiplier"),
    "{error}"
  );
  assert_eq!(actor.hp.get(), 20);

  vm.set_capture(Multiplier(2));
  let mut earlier = vm.call_main().unwrap();
  assert_eq!(earlier.run(1).unwrap(), Status::Paused);
  vm.set_capture(Multiplier(4));
  vm.set_capture(Actor { hp: Cell::new(100) });
  assert_eq!(earlier.run_until_done().unwrap(), SLValue::Int(16));
  assert_eq!(
    vm.call_main().unwrap().run_until_done().unwrap(),
    SLValue::Int(92)
  );
  assert_eq!(actor.hp.get(), 16);
}

#[test]
fn dynamic_names_capture_field_metadata_and_read_this_executions_values() {
  struct Fields(Vec<i64>);
  let mut lib = Library::new();
  for (index, key) in ["power", "weight"].into_iter().enumerate() {
    lib = lib.with_builtin((
      "main",
      format!("item-{key}"),
      move |fields: Capture<Fields>| {
        fields
          .0
          .get(index)
          .copied()
          .ok_or_else(|| HostError::from("item field unavailable"))
      },
    ));
  }
  let mut package = Package::compile(
    "fn main [] -> Int\n  [item-power]\nfn tooltip [] -> Int\n  [item-weight]",
    &lib,
  )
  .unwrap();
  let field_sig = sig(&[], vec![], None, Signature::Int);
  for name in ["main", "tooltip", "item-power", "item-weight"] {
    assert_eq!(package.function_signature(("main", name)), Some(&field_sig));
  }
  assert!(package
    .function_signature(("main", "item-missing"))
    .is_none());
  package.set_entry_point(("main", "main")).unwrap();
  let mut apply = Interpreter::with_library(package.clone(), lib.clone());
  apply.set_capture(Fields(vec![2, 4]));
  assert_eq!(
    apply.call_main().unwrap().run_until_done().unwrap(),
    SLValue::Int(2)
  );

  package.set_entry_point(("main", "tooltip")).unwrap();
  let mut vm = Interpreter::with_library(package, lib);
  vm.set_capture(Fields(vec![2, 4]));
  assert_eq!(
    vm.call_main().unwrap().run_until_done().unwrap(),
    SLValue::Int(4)
  );
  vm.set_capture(Fields(vec![2, 12]));
  assert_eq!(
    vm.call_main().unwrap().run_until_done().unwrap(),
    SLValue::Int(12)
  );
}

#[test]
fn charge_before_effects_can_retry_and_terminal_errors_preserve_the_message() {
  fn roll(ctx: &HostCtx<'_, '_>, calls: Capture<Cell<u32>>) -> Result<i64, HostError> {
    ctx.consume_instructions(4)?;
    calls.set(calls.get() + 1);
    Ok(7)
  }
  fn ordinary(ctx: &mut HostCtx<'_, '_>, calls: Capture<Cell<u32>>) -> Result<i64, HostError> {
    calls.set(calls.get() + 1);
    ctx.consume_instructions(4)?;
    Ok(7)
  }
  let lib = Library::new()
    .with_builtin(("host", "roll", Restartable(roll)))
    .with_builtin(("host", "effect", ordinary));
  let calls = Rc::new(Cell::new(0u32));
  let mut vm = interpreter(lib.clone(), "fn main [] -> Int\n  [host::roll]");
  vm.set_shared_capture(calls.clone());
  let mut exec = vm.call_main().unwrap();
  assert_eq!(exec.run(3).unwrap(), Status::Paused);
  assert_eq!(calls.get(), 0);
  assert_eq!(exec.run(7).unwrap(), Status::Done(SLValue::Int(7)));
  assert_eq!(calls.get(), 1);

  let mut vm = interpreter(lib, "fn main [] -> Int\n  [host::effect]");
  vm.set_shared_capture(calls.clone());
  assert_eq!(
    vm.call_main().unwrap().run(3).unwrap_err(),
    "instruction limit exceeded"
  );
  assert_eq!(calls.get(), 2);
}

#[test]
fn decoding_retries_before_the_handler_and_encoding_exhaustion_is_terminal() {
  fn echo(calls: Capture<Cell<u32>>, text: String) -> Result<String, HostError> {
    calls.set(calls.get() + 1);
    Ok(text)
  }
  let lib = Library::new().with_builtin(("host", "echo", Restartable(echo)));
  let text = "x".repeat(64);
  let mut vm = interpreter(
    lib,
    &format!("fn main [] -> String\n  [host::echo \"{text}\"]"),
  );
  let calls = Rc::new(Cell::new(0u32));
  vm.set_shared_capture(calls.clone());

  // Copying the 64-byte string costs 65 units in each direction.
  let mut exec = vm.call_main().unwrap();
  assert_eq!(exec.run(10).unwrap(), Status::Paused);
  assert_eq!(calls.get(), 0);
  assert_eq!(exec.run(140).unwrap(), Status::Done(SLValue::String(text)));
  assert_eq!(calls.get(), 1);

  assert_eq!(
    vm.call_main().unwrap().run(80).unwrap_err(),
    "instruction limit exceeded"
  );
  assert_eq!(calls.get(), 2);
}

#[test]
fn calling_a_returned_function_uses_the_interpreters_current_binding() {
  let lib = Library::new().with_builtin(("host", "health", health));
  let mut vm = interpreter(
    lib,
    "fn lookup [] -> Int\n  [host::health]\nfn main [] -> [Fn [] -> Int]\n  lookup",
  );
  let callable = vm.call_main().unwrap().run_until_done().unwrap();
  vm.set_capture(Actor { hp: Cell::new(25) });
  let mut read = vm.call_value(callable, vec![]).unwrap();
  assert_eq!(read.run_until_done().unwrap(), SLValue::Int(25));
}
