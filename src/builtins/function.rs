//! Rust function items and closures as fixed-arity host functions.

use std::borrow::Cow;

use super::{sig, Builtin, BuiltinDocumentation, HostError};
use crate::{Capture, HostCtx, SafelispValue, Signature, Value};

/// A registration accepted by [`Library::with_builtin`](super::Library::with_builtin).
/// Pass a [`Builtin`] or a `(module, name, function)` tuple.
pub trait IntoBuiltin<Args> {
  /// Build the function's script-visible signature and runtime handler.
  fn into_builtin(self) -> Builtin;
}

/// A typed host function registration with inferred script-visible documentation.
///
/// The argument names are an array whose length must match the Rust handler's
/// arity, including captures and context. Only script-visible names are retained.
/// Raw builtins use [`Builtin::with_documentation`] instead.
///
/// The compiler rejects an incorrect number of Rust parameter names:
///
/// ```compile_fail
/// use safelisp::{HostError, IntoDocumentedBuiltin};
/// fn double(n: i64) -> Result<i64, HostError> { Ok(n * 2) }
/// ("host", "double", double).into_documented_builtin([], "Double an integer.");
/// ```
///
/// The typed registration is not available on a raw builtin:
///
/// ```compile_fail
/// use safelisp::{Builtin, IntoDocumentedBuiltin, Signature, sig};
/// let builtin = Builtin::variadic("host", "count",
///   sig(&[], vec![], Some(Signature::Int), Signature::Int),
///   |args| Ok(safelisp::Value::Int(args.len() as i64)));
/// builtin.into_documented_builtin([], "Count values.");
/// ```
pub trait IntoDocumentedBuiltin<Args, Names> {
  /// Build the documented builtin without a runtime parameter-count check.
  fn into_documented_builtin(self, parameter_names: Names, description: &'static str) -> Builtin;
}

impl IntoBuiltin<()> for Builtin {
  fn into_builtin(self) -> Builtin {
    self
  }
}

/// `Restartable` is a wrapper around a builtin handler that allows it to be retried when it runs
/// out of instruction budget, if the interpreter is resumed after the pause.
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
  fn visible_names(names: impl Iterator<Item = &'static str>) -> Vec<&'static str>;
  fn decode<'gc>(ctx: &HostCtx<'gc, '_>, values: &[Value<'gc>]) -> Result<Self, HostError>;
}

trait Function<A, Mode, R>: 'static {
  const RESTARTABLE: bool = false;
  type ParameterNames;
  fn visible_names(names: Self::ParameterNames) -> Vec<&'static str>;
  fn invoke(&self, ctx: &mut HostCtx<'_, '_>, args: A) -> Result<R, HostError>;
}

impl<F: Function<A, Mode, R>, A, Mode, R> Function<A, (Mode,), R> for Restartable<F> {
  const RESTARTABLE: bool = true;
  type ParameterNames = F::ParameterNames;
  fn visible_names(names: Self::ParameterNames) -> Vec<&'static str> {
    F::visible_names(names)
  }
  fn invoke(&self, ctx: &mut HostCtx<'_, '_>, args: A) -> Result<R, HostError> {
    self.0.invoke(ctx, args)
  }
}

// The tuple and context markers distinguish the Fn implementations for Rust's coherence rules.
// Keeping argument types directly in Fn's input lets rustc infer them from an ordinary function item.
macro_rules! arity {
  (@count $($T:ident),*) => {{
    let params: &[&str] = &[$(stringify!($T)),*];
    params.len()
  }};
  ($($T:ident $arg:ident),*) => {
    impl<$($T: Argument),*> Parameters for ($($T,)*) {
      fn types() -> Vec<Signature> {
        let params: [Option<Signature>; _] = [$($T::signature()),*];
        params.into_iter().flatten().collect()
      }

      fn visible_names(names: impl Iterator<Item = &'static str>) -> Vec<&'static str> {
        let types: [Option<Signature>; _] = [$($T::signature()),*];
        names.zip(types).filter_map(|(name, ty)| ty.map(|_| name)).collect()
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
      type ParameterNames = [&'static str; arity!(@count $($T),*)];
      fn visible_names(names: Self::ParameterNames) -> Vec<&'static str> {
        <($($T,)*) as Parameters>::visible_names(names.into_iter())
      }
      fn invoke(&self, _: &mut HostCtx<'_, '_>, ($($arg,)*): ($($T,)*)) -> Result<R, HostError> {
        self($($arg),*)
      }
    }

    impl<Handler, R, $($T: Argument),*> Function<($($T,)*), &HostCtx<'_, '_>, R> for Handler
    where Handler: Fn(&HostCtx<'_, '_>, $($T),*) -> Result<R, HostError> + 'static {
      type ParameterNames = [&'static str; arity!(@count $($T),*) + 1];
      fn visible_names(names: Self::ParameterNames) -> Vec<&'static str> {
        <($($T,)*) as Parameters>::visible_names(names.into_iter().skip(1))
      }
      fn invoke(&self, ctx: &mut HostCtx<'_, '_>, ($($arg,)*): ($($T,)*)) -> Result<R, HostError> {
        self(ctx, $($arg),*)
      }
    }

    impl<Handler, R, $($T: Argument),*> Function<($($T,)*), &mut HostCtx<'_, '_>, R> for Handler
    where Handler: Fn(&mut HostCtx<'_, '_>, $($T),*) -> Result<R, HostError> + 'static {
      type ParameterNames = [&'static str; arity!(@count $($T),*) + 1];
      fn visible_names(names: Self::ParameterNames) -> Vec<&'static str> {
        <($($T,)*) as Parameters>::visible_names(names.into_iter().skip(1))
      }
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

impl<Name, F, A, Mode, R, Names> IntoDocumentedBuiltin<(A, Mode, R), Names>
  for (&'static str, Name, F)
where
  Name: Into<Cow<'static, str>>,
  A: Parameters,
  R: SafelispValue,
  F: Function<A, Mode, R, ParameterNames = Names>,
{
  fn into_documented_builtin(self, names: Names, description: &'static str) -> Builtin {
    let mut builtin = self.into_builtin();
    // The handler's inferred arity and argument types determine both the
    // signature and the visible names, so no raw metadata validation is needed.
    builtin.spec.documentation = Some(BuiltinDocumentation {
      parameter_names: F::visible_names(names),
      rest_parameter_name: None,
      description,
    });
    builtin
  }
}
