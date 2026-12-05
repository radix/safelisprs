//! Rust function items and closures as fixed-arity host functions.

use std::borrow::{Borrow, Cow};

use super::{sig, Builtin, BuiltinSpec, HostError};
use crate::{Capture, HostCtx, SafelispValue, Signature, Value};

/// A registration accepted by [`super::HostLibrary::with_builtin`].
/// Pass an existing entry or a `(module, name, function)` tuple.
pub trait IntoLibraryEntry<Entry, Args> {
  /// Convert the registration into a library entry.
  fn into_entry(self) -> Entry;
}

impl<B: Borrow<BuiltinSpec>> IntoLibraryEntry<B, ()> for B {
  fn into_entry(self) -> B {
    self
  }
}

/// Opt a typed handler into instruction-budget retries. It must charge before committing
/// any effects, under the same contract as [`Builtin::restartable_value`].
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

impl<Name, F, A, Mode, R> IntoLibraryEntry<Builtin, (A, Mode, R)> for (&'static str, Name, F)
where
  Name: Into<Cow<'static, str>>,
  A: Parameters,
  R: SafelispValue,
  F: Function<A, Mode, R>,
{
  fn into_entry(self) -> Builtin {
    let (module, name, function) = self;
    let params = A::types();
    let spec = BuiltinSpec::new(
      module,
      name,
      Some(params.len() as u16),
      sig(&[], params, None, R::sl_signature()),
    );
    spec.with_restartable_handler(move |ctx, values| {
      let args = A::decode(ctx, values)?;
      let result = function.invoke(ctx, args).map_err(|error| {
        if F::RESTARTABLE {
          error
        } else {
          error.into_runtime()
        }
      })?;
      result.to_value(ctx).map_err(HostError::into_runtime)
    })
  }
}
