use safelisp::builtins::{rand, std};
use safelisp::{
  compile_executable_from_source, sig, Builtin, HostCtx, HostError, Interpreter, SLValue,
  Signature, Value,
};

fn seeded_rng<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let seed = ctx.args("host::rng", args).int(0)?;
  rand::alloc_rng(ctx, seed).map_err(Into::into)
}

#[test]
fn builtin_libraries_and_rng_allocator_are_public() {
  let library = std::library()
    .merge(rand::library())
    .with_builtin(Builtin::contextual_value(
      "host",
      "rng",
      Some(1),
      sig(
        &[],
        vec![Signature::Int],
        None,
        Signature::named("rand", "Rng"),
      ),
      seeded_rng,
    ));
  let package = compile_executable_from_source(
    "[fn main [] ->Int [rand::roll! [host::rng 42] 20]]",
    ("main", "main"),
    &library,
  )
  .unwrap_or_else(|error| panic!("compile failed: {error}"));
  let mut execution = Interpreter::with_library(package, library)
    .call_main()
    .unwrap_or_else(|error| panic!("call_main failed: {error}"));

  let result = execution.run_until_done().unwrap();
  assert!(matches!(result, SLValue::Int(1..=20)), "{result:?}");
}

#[test]
fn owned_builtin_names_resolve_and_dispatch() {
  fn field(module: &'static str, field: &str, value: i64) -> Builtin {
    Builtin::contextual_value(
      module,
      format!("item-{field}"),
      Some(0),
      sig(&[], vec![], None, Signature::Int),
      move |_, _| Ok(Value::Int(value)),
    )
  }
  let library = safelisp::Library::default()
    .with_builtin(field("main", "force", 2))
    .with_builtin(field("host", "bonus", 3))
    .with_promoted_prelude("host");
  let main = ("main", "main");
  let package = compile_executable_from_source(
    "fn main [] -> Int\n  [+ [item-force] [+ [item-bonus] [host::item-bonus]]]",
    main,
    &library,
  )
  .unwrap();
  assert!(
    compile_executable_from_source("fn main [] -> String\n  [item-force]", main, &library).is_err()
  );
  assert!(compile_executable_from_source(
    "fn item-force [] -> Int\n  0\nfn main [] -> Int\n  [item-force]",
    main,
    &library
  )
  .is_err());
  assert_eq!(
    Interpreter::with_library(package, library)
      .call_main()
      .unwrap()
      .run_until_done()
      .unwrap(),
    SLValue::Int(8)
  );
}

#[test]
fn raw_handler_can_borrow_shared_host_state_until_the_execution_is_dropped() {
  use ::std::{cell::RefCell, rc::Rc};
  let host = Rc::new(RefCell::new(3_i64));
  let library = safelisp::Library::new().with_builtin(Builtin::contextual_value(
    "host",
    "advance",
    Some(0),
    sig(&[], vec![], None, Signature::Int),
    |ctx, _| {
      let host = ctx.capture::<RefCell<i64>>()?;
      let mut value = host.borrow_mut();
      *value += 1;
      Ok(Value::Int(*value))
    },
  ));
  let mut package =
    safelisp::Package::compile("fn main [] -> Int\n  [host::advance]", &library).unwrap();
  package.set_entry_point(("main", "main")).unwrap();
  let mut vm = Interpreter::with_library(package, library);
  vm.set_shared_capture(host.clone());
  let mut execution = vm.call_main().unwrap();
  drop(vm);
  assert_eq!(execution.run_until_done().unwrap(), SLValue::Int(4));
  drop(execution);
  assert_eq!(Rc::try_unwrap(host).unwrap().into_inner(), 4);
}
