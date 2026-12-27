use std::{fmt, sync::OnceLock};

use crate::builtins::{CustomTypeSpec, HostError, Trait};
use crate::interpreter::{HostCtx, MemoryReservation, SLVal, Value};

pub(crate) const SOURCE_MODULE: &str = "main";
pub(crate) const OPTION_MODULE: &str = "std";
pub(crate) const OPTION_NAME: &str = "Option";
pub(crate) const OPTION_PAYLOAD: &str = "T";

/// Type definitions the language provides even without a host library.
pub(crate) fn intrinsic_type_definitions() -> &'static [CustomTypeSpec] {
  static DEFINITIONS: OnceLock<[CustomTypeSpec; 1]> = OnceLock::new();
  DEFINITIONS.get_or_init(|| {
    [CustomTypeSpec::enum_(
      OPTION_MODULE,
      OPTION_NAME,
      vec![
        ("None", vec![]),
        ("Some", vec![("value", Signature::var(OPTION_PAYLOAD))]),
      ],
    )]
  })
}

/// A type name qualified by the module that declares it.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct QualifiedTypeName {
  module: String,
  name: String,
}

impl QualifiedTypeName {
  /// Construct a qualified type name.
  pub fn new(module: impl Into<String>, name: impl Into<String>) -> Self {
    Self {
      module: module.into(),
      name: name.into(),
    }
  }

  /// Return the module that declares this type.
  pub fn module(&self) -> &str {
    &self.module
  }

  /// Return the unqualified type name.
  pub fn name(&self) -> &str {
    &self.name
  }

  pub(crate) fn source(name: impl Into<String>) -> Self {
    Self::new(SOURCE_MODULE, name)
  }

  fn display(&self) -> String {
    if self.module == SOURCE_MODULE {
      self.name.clone()
    } else {
      format!("{}::{}", self.module, self.name)
    }
  }
}

impl fmt::Display for QualifiedTypeName {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{}", self.display())
  }
}

/// The declared types and generic bounds of a Safelisp function.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FunctionSignature {
  /// Generic type variables and their required trait bounds.
  pub type_vars: Vec<(String, Vec<Trait>)>,
  /// Fixed positional parameter types.
  pub params: Vec<Signature>,
  /// Variadic rest parameter type, if the function accepts extra arguments.
  pub rest: Option<Signature>,
  /// Return type of the function.
  pub ret: Signature,
}

/// A Safelisp type expression used in function signatures.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum Signature {
  /// The integer type.
  Int,
  /// The floating-point type.
  Float,
  /// The string type.
  String,
  /// The boolean type.
  Bool,
  /// The void type.
  Void,
  /// A mutable cell containing a value of the given type.
  Cell(Box<Signature>),
  /// A list containing values of the given type.
  List(Box<Signature>),
  /// An anonymous tuple of two or more values, in positional order.
  Tuple(Vec<Signature>),
  /// A callable type with fixed parameters and a return type.
  Fn {
    /// Parameter types accepted by the callable.
    params: Vec<Signature>,
    /// Return type produced by the callable.
    ret: Box<Signature>,
  },
  /// A callable with fixed parameters followed by any number of rest arguments.
  VariadicFn {
    /// Fixed parameter types.
    params: Vec<Signature>,
    /// Type of each extra argument.
    rest: Box<Signature>,
    /// Return type.
    ret: Box<Signature>,
  },
  /// A user-defined or library-defined named type.
  Named(QualifiedTypeName),
  /// A generic type variable by name.
  Var(String),
  /// An optional value of the given type.
  Option(Box<Signature>),
}

impl fmt::Display for Signature {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Int => f.write_str("Int"),
      Self::Float => f.write_str("Float"),
      Self::String => f.write_str("String"),
      Self::Bool => f.write_str("Bool"),
      Self::Void => f.write_str("Void"),
      Self::Cell(item) => write!(f, "[Cell {item}]"),
      Self::List(item) => write!(f, "[List {item}]"),
      Self::Option(item) => write!(f, "[Option {item}]"),
      Self::Tuple(items) => {
        f.write_str("[Tuple")?;
        for item in items {
          write!(f, " {item}")?;
        }
        f.write_str("]")
      }
      Self::Fn { params, ret } => display_callable(f, params, None, ret),
      Self::VariadicFn { params, rest, ret } => display_callable(f, params, Some(rest), ret),
      Self::Named(name) => write!(f, "{name}"),
      Self::Var(name) => f.write_str(name),
    }
  }
}

/// Formats a function signature as a Safelisp callable type followed by any
/// generic trait bounds. Bounds are the same notation used in function headers.
impl fmt::Display for FunctionSignature {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    display_callable(f, &self.params, self.rest.as_ref(), &self.ret)?;
    let mut bounds = self
      .type_vars
      .iter()
      .filter(|(_, traits)| !traits.is_empty())
      .peekable();
    if bounds.peek().is_some() {
      f.write_str(" where [")?;
      for (i, (name, traits)) in bounds.enumerate() {
        if i != 0 {
          f.write_str(" ")?;
        }
        write!(f, "[{name}")?;
        for trait_ in traits {
          write!(f, " {trait_:?}")?;
        }
        f.write_str("]")?;
      }
      f.write_str("]")?;
    }
    Ok(())
  }
}

fn display_callable(
  f: &mut fmt::Formatter<'_>,
  params: &[Signature],
  rest: Option<&Signature>,
  ret: &Signature,
) -> fmt::Result {
  f.write_str("[Fn [")?;
  for (i, ty) in params.iter().enumerate() {
    if i != 0 {
      f.write_str(" ")?;
    }
    write!(f, "{ty}")?;
  }
  if let Some(rest) = rest {
    if !params.is_empty() {
      f.write_str(" ")?;
    }
    write!(f, "...{rest}")?;
  }
  write!(f, "] -> {ret}]")
}

impl Signature {
  /// Construct a type variable with the given name.
  pub fn var(name: impl Into<String>) -> Self {
    Self::Var(name.into())
  }

  /// Construct a cell type containing `item`.
  pub fn cell(item: Signature) -> Self {
    Self::Cell(Box::new(item))
  }

  /// Construct a list type containing `item`.
  pub fn list(item: Signature) -> Self {
    Self::List(Box::new(item))
  }

  /// Construct an optional value type.
  pub fn option(item: Signature) -> Self {
    Self::Option(Box::new(item))
  }

  /// Construct a tuple type from its element types.
  pub fn tuple(elements: Vec<Signature>) -> Self {
    Self::Tuple(elements)
  }

  /// Construct a function type from parameter and return types.
  pub fn function(params: Vec<Signature>, ret: Signature) -> Self {
    Self::Fn {
      params,
      ret: Box::new(ret),
    }
  }

  /// Construct a named type reference.
  pub fn named(module: impl Into<String>, name: impl Into<String>) -> Self {
    Self::Named(QualifiedTypeName::new(module, name))
  }
}

/// A Rust type that can be converted to and from in-arena Safelisp values.
///
/// Every field type of a `#[derive(SafelispValue)]` struct or enum must
/// implement this trait. The crate provides impls for the integer and float
/// primitives, `bool`, [`String`], `()`, [`Box<T>`], and [`Vec<T>`]; derive
/// impls cover user-defined structs and enums. These implementations charge
/// the active instruction budget for each converted value, list slot and
/// copied string byte. Decoded Rust buffers count toward the memory limit for
/// the duration of the host call. Custom implementations must meter their own
/// guest-sized work and allocations. Typed builtins can retry argument decoding
/// on [`HostError::OutOfInstructions`]. Custom decoders must leave shared
/// state untouched until they succeed.
///
/// The optional derive requires a `#[safelisp(field = "name")]` attribute on each
/// positional field to give it a name in Safelisp.
pub trait SafelispValue: Sized {
  /// The Safelisp type expression describing this Rust type.
  fn sl_signature() -> Signature;
  /// Convert `self` into an in-arena Safelisp value.
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError>;

  /// Default depth allowed when converting data structures with
  /// [`Self::from_value`]. A type may override this if it routinely appears
  /// deeper or shallower than the default.
  const DEFAULT_FROM_VALUE_DEPTH: usize = 128;

  /// Convert a Safelisp value back into this Rust type using
  /// [`Self::DEFAULT_FROM_VALUE_DEPTH`] as the depth limit. Equivalent to
  /// calling [`Self::from_value_with_depth`] with that limit.
  fn from_value<'gc>(ctx: &HostCtx<'gc, '_>, value: Value<'gc>) -> Result<Self, HostError> {
    Self::from_value_with_depth(ctx, value, Self::DEFAULT_FROM_VALUE_DEPTH)
  }

  /// Convert a Safelisp value back into this Rust type with an explicit depth
  /// limit.
  ///
  /// Each nested struct, enum, list, or option consumes one unit of `depth`;
  /// the conversion returns an error once `depth` reaches zero.
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    depth: usize,
  ) -> Result<Self, HostError>;
}

/// A named Safelisp type that can describe itself to the compiler.
///
/// The `#[derive(SafelispValue)]` macro implements this alongside
/// [`SafelispValue`] for structs and enums; pass [`SafelispType::type_spec`]
/// to [`Library::with_type`](crate::builtins::Library::with_type) to register
/// the type.
pub trait SafelispType: SafelispValue {
  /// The compile-time description of this type.
  fn type_spec() -> CustomTypeSpec;
}

// ---------------------------------------------------------------------------
// Primitive impls
// ---------------------------------------------------------------------------

macro_rules! impl_int {
  ($($ty:ty),* $(,)?) => {
    $(
      impl SafelispValue for $ty {
        fn sl_signature() -> Signature {
          Signature::Int
        }
        fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
          ctx.consume_instructions(1)?;
          Ok(Value::Int(i64::from(*self)))
        }
        fn from_value_with_depth<'gc>(
          ctx: &HostCtx<'gc, '_>,
          value: Value<'gc>,
          _depth: usize,
        ) -> Result<Self, HostError> {
          ctx.consume_instructions(1)?;
          let n = value.as_int()?;
          <$ty>::try_from(n).map_err(|_| {
            format!("Int {n} does not fit in {}", stringify!($ty)).into()
          })
        }
      }
    )*
  };
}

impl_int!(i8, i16, i32, i64, u8, u16, u32);

macro_rules! impl_float {
  ($($ty:ty),* $(,)?) => {
    $(
      impl SafelispValue for $ty {
        fn sl_signature() -> Signature {
          Signature::Float
        }
        fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
          ctx.consume_instructions(1)?;
          Ok(Value::Float(f64::from(*self)))
        }
        fn from_value_with_depth<'gc>(
          ctx: &HostCtx<'gc, '_>,
          value: Value<'gc>,
          _depth: usize,
        ) -> Result<Self, HostError> {
          ctx.consume_instructions(1)?;
          Ok(value.as_float()? as $ty)
        }
      }
    )*
  };
}

impl_float!(f32, f64);

impl SafelispValue for bool {
  fn sl_signature() -> Signature {
    Signature::Bool
  }
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    ctx.consume_instructions(1)?;
    Ok(Value::Bool(*self))
  }
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    _depth: usize,
  ) -> Result<Self, HostError> {
    ctx.consume_instructions(1)?;
    Ok(value.as_bool()?)
  }
}

impl SafelispValue for () {
  fn sl_signature() -> Signature {
    Signature::Void
  }
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    ctx.consume_instructions(1)?;
    Ok(Value::Void)
  }
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    _depth: usize,
  ) -> Result<Self, HostError> {
    ctx.consume_instructions(1)?;
    Ok(value.as_void()?)
  }
}

impl SafelispValue for String {
  fn sl_signature() -> Signature {
    Signature::String
  }
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    let (s, reservation) = copy_string(ctx, self)?;
    drop(reservation);
    Ok(ctx.alloc_heap(SLVal::String(s)))
  }
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    _depth: usize,
  ) -> Result<Self, HostError> {
    let (s, reservation) = copy_string(ctx, value.as_string()?)?;
    ctx.retain_decoded_memory(reservation);
    Ok(s)
  }
}

fn copy_string(
  ctx: &HostCtx<'_, '_>,
  source: &str,
) -> Result<(String, MemoryReservation), HostError> {
  ctx.consume_instructions(1)?;
  ctx.consume_instructions(source.len() as u64)?;
  let mut reservation = ctx.reserve_memory(source.len())?;
  let mut copy = String::new();
  copy
    .try_reserve_exact(source.len())
    .map_err(|e| e.to_string())?;
  ctx.reconcile_reservation(&mut reservation, copy.capacity())?;
  copy.push_str(source);
  Ok((copy, reservation))
}

impl<T: SafelispValue> SafelispValue for Box<T> {
  fn sl_signature() -> Signature {
    T::sl_signature()
  }
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    (**self).to_value(ctx)
  }
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    depth: usize,
  ) -> Result<Self, HostError> {
    // `Box<T>` is a transparent host-side indirection over the same Safelisp
    // value as `T`, so it forwards the depth limit unchanged.
    let reservation = ctx.reserve_memory(std::mem::size_of::<T>())?;
    ctx.retain_decoded_memory(reservation);
    Ok(Box::new(T::from_value_with_depth(ctx, value, depth)?))
  }
}

impl<T: SafelispValue> SafelispValue for Vec<T> {
  fn sl_signature() -> Signature {
    Signature::list(T::sl_signature())
  }
  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    ctx.encode_aggregate(|ctx| {
      let (mut items, _reservation) = list_buffer(ctx, self.len())?;
      for item in self {
        items.push(item.to_value(ctx)?);
      }
      let list = ctx.list_from_iter(items)?;
      Ok(ctx.alloc_heap(SLVal::List(list)))
    })
  }
  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    depth: usize,
  ) -> Result<Self, HostError> {
    let next = depth
      .checked_sub(1)
      .ok_or("list conversion depth limit exceeded")?;
    ctx.consume_instructions(1)?;
    let list = value.as_list()?;
    let (mut items, reservation) = list_buffer(ctx, list.len())?;
    ctx.retain_decoded_memory(reservation);
    for item in list.iter() {
      items.push(T::from_value_with_depth(ctx, item, next)?);
    }
    Ok(items)
  }
}

impl<T: SafelispValue> SafelispValue for Option<T> {
  fn sl_signature() -> Signature {
    Signature::option(T::sl_signature())
  }

  fn to_value<'gc>(&self, ctx: &mut HostCtx<'gc, '_>) -> Result<Value<'gc>, HostError> {
    ctx.encode_aggregate(|ctx| {
      let (variant, fields) = match self {
        Some(value) => ("Some", vec![value.to_value(ctx)?]),
        None => ("None", vec![]),
      };
      Ok(ctx.alloc_enum(OPTION_MODULE, OPTION_NAME, variant, fields)?)
    })
  }

  fn from_value_with_depth<'gc>(
    ctx: &HostCtx<'gc, '_>,
    value: Value<'gc>,
    depth: usize,
  ) -> Result<Self, HostError> {
    let next = depth
      .checked_sub(1)
      .ok_or("Option conversion depth limit exceeded")?;
    ctx.consume_instructions(1)?;
    let instance = ctx.enum_instance(&value, OPTION_MODULE, OPTION_NAME)?;
    // Variant indices follow the `Option` definition in `intrinsic_type_definitions`.
    match (instance.variant, instance.fields.as_slice()) {
      (0, []) => Ok(None),
      (1, [value]) => Ok(Some(T::from_value_with_depth(ctx, *value, next)?)),
      _ => Err("invalid Option value".into()),
    }
  }
}

// Pay for visiting the list slots before allocating their contiguous backing.
// Each element then charges for its own conversion as it is reached.
fn list_buffer<T>(
  ctx: &HostCtx<'_, '_>,
  len: usize,
) -> Result<(Vec<T>, MemoryReservation), HostError> {
  ctx.consume_instructions(len as u64)?;
  let bytes = |n: usize| {
    n.checked_mul(std::mem::size_of::<T>())
      .ok_or("list conversion size overflow")
  };
  let mut reservation = ctx.reserve_memory(bytes(len)?)?;
  let mut items = Vec::new();
  items.try_reserve_exact(len).map_err(|e| e.to_string())?;
  ctx.reconcile_reservation(&mut reservation, bytes(items.capacity())?)?;
  Ok((items, reservation))
}
