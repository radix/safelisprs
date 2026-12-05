//! Rust function items and closures as fixed-arity host functions.

use std::borrow::Cow;

use super::{sig, Builtin, HostError};
use crate::{Capture, HostCtx, SafelispValue, Signature, Value};

/// A registration accepted by [`Library::with_builtin`](super::Library::with_builtin).
/// Pass a [`Builtin`] or a `(module, name, function)` tuple. The argument marker is inferred.
pub trait IntoBuiltin<Args> {
  /// Build the function's script-visible signature and runtime handler.
  fn into_builtin(self) -> Builtin;
}

impl IntoBuiltin<()> for Builtin {
  fn into_builtin(self) -> Builtin {
    self
  }
}

/// Opt a typed handler into instruction-budget retries. It must charge before committing
/// any effects, under the same contract as [`Builtin::restartable_value`].
///
/// A paused call retries with its original arguments. This handler charges for a
/// scan before recording its completion in shared host state.
///
/// ```
/// use std::{cell::Cell, rc::Rc};
/// use safelisp::{Capture, HostCtx, HostError, Interpreter, Library, Package, Restartable, SLValue, Status};
///
/// fn digits(ctx: &HostCtx<'_, '_>, scans: Capture<Cell<u32>>, text: String) -> Result<i64, HostError> {
///   ctx.consume_instructions(text.len() as u64)?;
///   let count = text.bytes().filter(u8::is_ascii_digit).count();
///   scans.set(scans.get() + 1);
///   Ok(count as i64)
/// }
///
/// let lib = Library::new().with_builtin(("text", "digits", Restartable(digits)));
/// let mut package = Package::compile(r#"fn main [] -> Int
///   [text::digits "A1B2C3D4"]"#, &lib)?;
/// package.set_entry_point(("main", "main"))?;
/// let mut vm = Interpreter::with_library(package, lib);
/// let scans = Rc::new(Cell::new(0_u32));
/// vm.set_shared_capture(scans.clone());
/// let mut call = vm.call_main()?;
/// assert_eq!(call.run(16)?, Status::Paused);
/// assert_eq!(scans.get(), 0);
/// assert_eq!(call.run(64)?, Status::Done(SLValue::Int(4)));
/// assert_eq!(scans.get(), 1);
/// # Ok::<(), String>(())
/// ```
pub struct Restartable<F>(pub F);

trait Argument: Sized {
  fn signature() -> Option<Signature>;
  fn read<'gc>(
    ctx: &HostCtx<'gc, '_>,
    values: &mut std::slice::Iter<'_, Value<'gc>>,
  ) -> Result<Self, HostError>;
}

impl<T: SafelispValue> Argument for T {
  fn signature() -> Option<Signature> {
    Some(T::sl_signature())
  }

  fn read<'gc>(
    ctx: &HostCtx<'gc, '_>,
    values: &mut std::slice::Iter<'_, Value<'gc>>,
  ) -> Result<Self, HostError> {
    T::from_value(ctx, *values.next().ok_or("missing builtin argument")?)
  }
}

impl<T: 'static> Argument for Capture<T> {
  fn signature() -> Option<Signature> {
    None
  }

  fn read<'gc>(
    ctx: &HostCtx<'gc, '_>,
    _: &mut std::slice::Iter<'_, Value<'gc>>,
  ) -> Result<Self, HostError> {
    ctx.capture()
  }
}

trait Parameters: Sized {
  fn types() -> Vec<Signature>;
  fn decode<'gc>(ctx: &HostCtx<'gc, '_>, values: &[Value<'gc>]) -> Result<Self, HostError>;
}

trait Function<A, Mode, R>: 'static {
  const RESTARTABLE: bool = false;
  fn invoke(&self, ctx: &mut HostCtx<'_, '_>, args: A) -> Result<R, HostError>;
}

impl<F: Function<A, Mode, R>, A, Mode, R> Function<A, (Mode,), R> for Restartable<F> {
  const RESTARTABLE: bool = true;
  fn invoke(&self, ctx: &mut HostCtx<'_, '_>, args: A) -> Result<R, HostError> {
    self.0.invoke(ctx, args)
  }
}

// The tuple and context markers distinguish the Fn implementations for Rust's coherence rules.
// Keeping argument types directly in Fn's input lets rustc infer them from an ordinary function item.
macro_rules! arity {
  ($($T:ident $arg:ident),*) => {
    impl<$($T: Argument),*> Parameters for ($($T,)*) {
      fn types() -> Vec<Signature> {
        let params: [Option<Signature>; _] = [$($T::signature()),*];
        params.into_iter().flatten().collect()
      }

      fn decode<'gc>(_ctx: &HostCtx<'gc, '_>, values: &[Value<'gc>]) -> Result<Self, HostError> {
        let mut values = values.iter();
        let args = ($($T::read(_ctx, &mut values)?,)*);
        if values.next().is_some() {
          return Err("unexpected extra builtin arguments".into());
        }
        Ok(args)
      }
    }

    impl<Handler, R, $($T: Argument),*> Function<($($T,)*), (), R> for Handler
    where Handler: Fn($($T),*) -> Result<R, HostError> + 'static {
      fn invoke(&self, _: &mut HostCtx<'_, '_>, ($($arg,)*): ($($T,)*)) -> Result<R, HostError> {
        self($($arg),*)
      }
    }

    impl<Handler, R, $($T: Argument),*> Function<($($T,)*), &HostCtx<'_, '_>, R> for Handler
    where Handler: Fn(&HostCtx<'_, '_>, $($T),*) -> Result<R, HostError> + 'static {
      fn invoke(&self, ctx: &mut HostCtx<'_, '_>, ($($arg,)*): ($($T,)*)) -> Result<R, HostError> {
        self(ctx, $($arg),*)
      }
    }

    impl<Handler, R, $($T: Argument),*> Function<($($T,)*), &mut HostCtx<'_, '_>, R> for Handler
    where Handler: Fn(&mut HostCtx<'_, '_>, $($T),*) -> Result<R, HostError> + 'static {
      fn invoke(&self, ctx: &mut HostCtx<'_, '_>, ($($arg,)*): ($($T,)*)) -> Result<R, HostError> {
        self(ctx, $($arg),*)
      }
    }
  };
}

arity!();
arity!(A a);
arity!(A a, B b);
arity!(A a, B b, C c);
arity!(A a, B b, C c, D d);
arity!(A a, B b, C c, D d, E e);
arity!(A a, B b, C c, D d, E e, F f);

impl<Name, F, A, Mode, R> IntoBuiltin<(A, Mode, R)> for (&'static str, Name, F)
where
  Name: Into<Cow<'static, str>>,
  A: Parameters,
  R: SafelispValue,
  F: Function<A, Mode, R>,
{
  fn into_builtin(self) -> Builtin {
    let (module, name, function) = self;
    let params = A::types();
    Builtin::restartable_value(
      module,
      name,
      Some(params.len() as u16),
      sig(&[], params, None, R::sl_signature()),
      move |ctx, values| {
        let args = A::decode(ctx, values)?;
        let result = function.invoke(ctx, args).map_err(|error| {
          if F::RESTARTABLE {
            error
          } else {
            error.into_runtime()
          }
        })?;
        result.to_value(ctx).map_err(HostError::into_runtime)
      },
    )
  }
}
