//! Builtin definitions and composable host libraries.

use ::std::{borrow::Cow, sync::Arc};

use crate::interpreter::{HostCtx, HostPoll, SLVal, Value};
use crate::types::{intrinsic_type_definitions, FunctionSignature, Signature};

mod function;
pub use function::{IntoBuiltin, IntoDocumentedBuiltin, Restartable};

/// Deterministic random-number builtins and value construction.
pub mod rand;
/// The standard builtin library.
pub mod std;

/// A type-class-style bound that a generic builtin type variable can require.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Trait {
  /// Values support addition through the `+` builtin.
  Add,
  /// Values support subtraction through the `-` builtin.
  Sub,
  /// Values support multiplication through the `*` builtin.
  Mul,
  /// Values support division through the `/` builtin.
  Div,
  /// Values support equality comparison.
  Eq,
  /// Values support ordering comparison through the `<`, `>`, `<=`, and `>=` builtins.
  Ord,
  /// Values support concatenation.
  Concat,
  /// Values support indexed slicing.
  Slice,
}

/// Optional human-readable metadata for a builtin's script-visible signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuiltinDocumentation {
  /// Names of fixed script-visible parameters, in signature order.
  pub parameter_names: Vec<&'static str>,
  /// Name of the rest parameter, if the signature is variadic.
  pub rest_parameter_name: Option<&'static str>,
  /// Documentation for callers of the builtin.
  pub description: &'static str,
}

/// The documentation supplied for a raw builtin does not match its signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BuiltinDocumentationError {
  /// The number of names does not match the number of fixed parameters.
  ParameterCount {
    /// Number of fixed parameters declared by the signature.
    expected: usize,
    /// Number of parameter names supplied.
    actual: usize,
  },
  /// The signature declares a rest parameter but no name was supplied.
  MissingRestParameter,
  /// A rest parameter name was supplied for a fixed-arity signature.
  UnexpectedRestParameter,
}

impl ::std::fmt::Display for BuiltinDocumentationError {
  fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
    match self {
      Self::ParameterCount { expected, actual } => {
        write!(
          f,
          "expected {expected} builtin parameter names, got {actual}"
        )
      }
      Self::MissingRestParameter => f.write_str("missing builtin rest parameter name"),
      Self::UnexpectedRestParameter => f.write_str("unexpected builtin rest parameter name"),
    }
  }
}

impl ::std::error::Error for BuiltinDocumentationError {}

/// A compile-time description of a builtin: which module/name it lives in and
/// how many arguments it takes. `num_params` is `None` for variadic builtins.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuiltinSpec {
  /// Module name containing the builtin.
  pub module: &'static str,
  /// Function name exported by the builtin.
  pub name: Cow<'static, str>,
  /// Fixed argument count, or `None` for a variadic builtin.
  pub num_params: Option<u16>,
  /// Compile-time type signature for the builtin.
  pub signature: FunctionSignature,
  /// Optional documentation, not used for compilation or execution.
  pub documentation: Option<BuiltinDocumentation>,
}

/// A field declared by a library-owned type constructor.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CustomFieldSpec {
  /// Field name.
  pub name: &'static str,
  /// Field type.
  pub ty: Signature,
}

/// A variant declared by a library-owned enum type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CustomVariantSpec {
  /// Variant name.
  pub name: &'static str,
  /// Variant fields, in declaration order.
  pub fields: Vec<CustomFieldSpec>,
}

/// The declaration kind of a custom Safelisp type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CustomTypeKind {
  /// A struct type.
  Struct {
    /// Struct fields, in declaration order.
    fields: Vec<CustomFieldSpec>,
  },
  /// An enum type.
  Enum {
    /// Enum variants, in declaration order.
    variants: Vec<CustomVariantSpec>,
  },
}

/// A custom Safelisp type supplied by a host library.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CustomTypeSpec {
  /// Module name containing the type.
  pub module: &'static str,
  /// Type name.
  pub name: &'static str,
  /// Whether the type is a struct or enum and its constructors.
  pub kind: CustomTypeKind,
  /// Description of the type for library consumers.
  pub documentation: Option<&'static str>,
}

impl CustomTypeSpec {
  /// Construct a library-owned struct type.
  pub fn struct_(
    module: &'static str,
    name: &'static str,
    fields: Vec<(&'static str, Signature)>,
  ) -> Self {
    Self {
      module,
      name,
      documentation: None,
      kind: CustomTypeKind::Struct {
        fields: custom_fields(fields),
      },
    }
  }

  /// Construct a library-owned enum type.
  pub fn enum_(
    module: &'static str,
    name: &'static str,
    variants: Vec<(&'static str, Vec<(&'static str, Signature)>)>,
  ) -> Self {
    Self {
      module,
      name,
      documentation: None,
      kind: CustomTypeKind::Enum {
        variants: variants
          .into_iter()
          .map(|(name, fields)| CustomVariantSpec {
            name,
            fields: custom_fields(fields),
          })
          .collect(),
      },
    }
  }
  /// Attach a description to a type declaration for reference documentation.
  pub fn with_documentation(mut self, description: &'static str) -> Self {
    self.documentation = (!description.trim().is_empty()).then_some(description);
    self
  }
}

fn custom_fields(fields: Vec<(&'static str, Signature)>) -> Vec<CustomFieldSpec> {
  fields
    .into_iter()
    .map(|(name, ty)| CustomFieldSpec { name, ty })
    .collect()
}

/// Construct a [`FunctionSignature`] from borrowed type-variable metadata.
pub fn sig(
  type_vars: &[(&str, &[Trait])],
  params: Vec<Signature>,
  rest: Option<Signature>,
  ret: Signature,
) -> FunctionSignature {
  FunctionSignature {
    type_vars: type_vars
      .iter()
      .map(|(name, bounds)| ((*name).to_string(), bounds.to_vec()))
      .collect(),
    params,
    rest,
    ret,
  }
}

/// An error returned by a host function or typed argument decoder.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HostError {
  /// A terminal runtime error with a message for the caller.
  Runtime(String),
  /// A charge exceeded the current run's instruction allowance. A restartable
  /// operation can propagate this before committing any effects to request a retry.
  OutOfInstructions,
}

impl HostError {
  /// Make this error terminal when retrying could repeat a side effect.
  pub fn into_runtime(self) -> Self {
    Self::Runtime(self.into())
  }
}

impl ::std::fmt::Display for HostError {
  fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
    match self {
      Self::Runtime(message) => f.write_str(message),
      Self::OutOfInstructions => f.write_str("instruction limit exceeded"),
    }
  }
}

impl ::std::error::Error for HostError {}

impl From<String> for HostError {
  fn from(message: String) -> Self {
    Self::Runtime(message)
  }
}

impl From<&str> for HostError {
  fn from(message: &str) -> Self {
    Self::Runtime(message.into())
  }
}

/// Converting to a string makes an error terminal, including exhaustion in
/// a handler that has already committed effects.
impl From<HostError> for String {
  fn from(error: HostError) -> Self {
    match error {
      HostError::Runtime(message) => message,
      HostError::OutOfInstructions => error.to_string(),
    }
  }
}

/// A builtin's runtime handler. Takes a [`HostCtx`] (which bundles the
/// `&mut ExecRoot`, the GC `Mutation` context, and the `Package`/`Library`
/// registries) and the evaluated arguments.
///
/// The `for<'gc, 'call>` higher-ranked bound lets one `'static` handler serve
/// any execution's arena. `'gc` is the arena brand (invariant, used in `Gc`
/// and `ExecRoot`); `'call` is the short mutable borrow of the root while
/// invoking one builtin (distinct from `'gc` so the borrow checker can
/// reborrow `&'gc mut ExecRoot<'gc>` as `&'call mut ExecRoot<'gc>` without
/// affecting the inner arena brand).
type HostFn = Arc<
  dyn for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<Value<'gc>, HostError>,
>;

type HostStartFn =
  Arc<dyn for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<(), HostError>>;

type HostResumeFn = Arc<
  dyn for<'gc, 'call> Fn(
    &mut HostCtx<'gc, 'call>,
    Option<Value<'gc>>,
  ) -> Result<HostPoll<'gc>, HostError>,
>;

#[derive(Clone)]
enum BuiltinImpl {
  Sync(HostFn),
  Resumable {
    start: HostStartFn,
    resume: HostResumeFn,
  },
}

/// A builtin: metadata ([`BuiltinSpec`]) plus its host handler.
#[derive(Clone)]
pub struct Builtin {
  spec: BuiltinSpec,
  func: BuiltinImpl,
}

impl Builtin {
  /// Return this builtin's compile-time metadata.
  pub fn spec(&self) -> &BuiltinSpec {
    &self.spec
  }

  /// Attach explicit metadata to a builtin, including raw contextual handlers.
  ///
  /// Returns an error if the names do not match the declared signature.
  pub fn with_documentation(
    mut self,
    parameter_names: &[&'static str],
    rest_parameter_name: Option<&'static str>,
    description: &'static str,
  ) -> Result<Self, BuiltinDocumentationError> {
    self.set_documentation(parameter_names, rest_parameter_name, description)?;
    Ok(self)
  }

  fn set_documentation(
    &mut self,
    parameter_names: &[&'static str],
    rest_parameter_name: Option<&'static str>,
    description: &'static str,
  ) -> Result<(), BuiltinDocumentationError> {
    let expected = self.spec.signature.params.len();
    let actual = parameter_names.len();
    if expected != actual {
      return Err(BuiltinDocumentationError::ParameterCount { expected, actual });
    }
    match (
      self.spec.signature.rest.is_some(),
      rest_parameter_name.is_some(),
    ) {
      (true, false) => return Err(BuiltinDocumentationError::MissingRestParameter),
      (false, true) => return Err(BuiltinDocumentationError::UnexpectedRestParameter),
      _ => {}
    }
    self.spec.documentation = Some(BuiltinDocumentation {
      parameter_names: parameter_names.to_vec(),
      rest_parameter_name,
      description,
    });
    Ok(())
  }

  // Documentation is optional and does not affect execution, so the bundled
  // library remains usable even if a documentation declaration is accidentally
  // invalid. The default-library documentation test detects missing metadata.
  fn with_library_documentation(
    mut self,
    parameter_names: &[&'static str],
    rest_parameter_name: Option<&'static str>,
    description: &'static str,
  ) -> Self {
    let _ = self.set_documentation(parameter_names, rest_parameter_name, description);
    self
  }

  /// Invoke this builtin's handler and push the returned shared value handle.
  pub(crate) fn call<'gc, 'call>(
    &self,
    ctx: &mut HostCtx<'gc, 'call>,
    builtin_id: (u32, u32),
    args: &[Value<'gc>],
  ) -> Result<(), HostError> {
    match &self.func {
      BuiltinImpl::Sync(func) => {
        let result = func(ctx, args)?;
        ctx.push(result);
        Ok(())
      }
      BuiltinImpl::Resumable { start, .. } => {
        let stack_base = ctx.stack_len();
        start(ctx, args)?;
        ctx.push_host_frame_at(builtin_id, stack_base);
        Ok(())
      }
    }
  }

  pub(crate) fn resume<'gc, 'call>(
    &self,
    ctx: &mut HostCtx<'gc, 'call>,
    pending_result: Option<Value<'gc>>,
  ) -> Result<HostPoll<'gc>, HostError> {
    match &self.func {
      BuiltinImpl::Sync(_) => Err(
        format!(
          "{}::{} is not a resumable builtin",
          self.spec.module, self.spec.name
        )
        .into(),
      ),
      BuiltinImpl::Resumable { resume, .. } => resume(ctx, pending_result),
    }
  }

  /// Construct a builtin that receives the full execution context and raw
  /// argument slice. `num_params` is `None` for a variadic builtin.
  ///
  /// Contextual host functions are trusted runtime extensions: Safelisp
  /// cannot prevent them from allocating untracked memory, blocking, or
  /// otherwise affecting the process. Implementations must reserve
  /// guest-sized Rust-heap allocations through [`HostCtx::reserve_memory`].
  /// Handler errors are terminal. Use [`Self::restartable_value`] to allow retries.
  pub fn contextual(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    num_params: Option<u16>,
    signature: FunctionSignature,
    func: impl for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<SLVal<'gc>, HostError>
      + 'static,
  ) -> Self {
    Self::contextual_value(module, name, num_params, signature, move |ctx, args| {
      let value = func(ctx, args)?;
      Ok(ctx.alloc_heap(value))
    })
  }

  /// Construct a contextual builtin that returns an existing or explicitly
  /// allocated in-arena value handle. Use this when an operation should
  /// preserve object identity, such as list indexing.
  pub fn contextual_value(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    num_params: Option<u16>,
    signature: FunctionSignature,
    func: impl for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<Value<'gc>, HostError>
      + 'static,
  ) -> Self {
    Self::restartable_value(module, name, num_params, signature, move |ctx, args| {
      func(ctx, args).map_err(HostError::into_runtime)
    })
  }

  /// Construct a host call that can retry with its original argument handles.
  /// Return [`HostError::OutOfInstructions`] only before modifying the VM
  /// stack, calling guest code, mutating shared values, or performing external
  /// effects. Earlier successful charges remain counted on every attempt.
  pub fn restartable_value(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    num_params: Option<u16>,
    signature: FunctionSignature,
    func: impl for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<Value<'gc>, HostError>
      + 'static,
  ) -> Self {
    Builtin {
      spec: BuiltinSpec {
        module,
        name: name.into(),
        num_params,
        signature,
        documentation: None,
      },
      func: BuiltinImpl::Sync(Arc::new(func)),
    }
  }

  /// Construct a builtin whose callback into Safelisp can pause and resume
  /// through the ordinary interpreter loop. The start function stores durable
  /// state on the VM stack; the resume function advances that state by one
  /// host scheduling step. Errors from either handler end the execution.
  /// Use [`Self::resumable_with_retries`] to allow a failed charge to pause.
  pub fn resumable(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    num_params: Option<u16>,
    signature: FunctionSignature,
    start: impl for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<(), HostError>
      + 'static,
    resume: impl for<'gc, 'call> Fn(
        &mut HostCtx<'gc, 'call>,
        Option<Value<'gc>>,
      ) -> Result<HostPoll<'gc>, HostError>
      + 'static,
  ) -> Self {
    Self::resumable_with_retries(
      module,
      name,
      num_params,
      signature,
      move |ctx, args| start(ctx, args).map_err(HostError::into_runtime),
      move |ctx, result| resume(ctx, result).map_err(HostError::into_runtime),
    )
  }

  /// Construct a resumable builtin whose start and individual polls can retry.
  /// Each closure follows the side-effect contract of [`Self::restartable_value`].
  /// A paused poll receives the same pending callback result on its next attempt.
  /// Once a poll schedules a guest call it must return `Ok(HostPoll::Pending)`.
  pub fn resumable_with_retries(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    num_params: Option<u16>,
    signature: FunctionSignature,
    start: impl for<'gc, 'call> Fn(&mut HostCtx<'gc, 'call>, &[Value<'gc>]) -> Result<(), HostError>
      + 'static,
    resume: impl for<'gc, 'call> Fn(
        &mut HostCtx<'gc, 'call>,
        Option<Value<'gc>>,
      ) -> Result<HostPoll<'gc>, HostError>
      + 'static,
  ) -> Self {
    Builtin {
      spec: BuiltinSpec {
        module,
        name: name.into(),
        num_params,
        signature,
        documentation: None,
      },
      func: BuiltinImpl::Resumable {
        start: Arc::new(start),
        resume: Arc::new(resume),
      },
    }
  }

  /// A unary (one-arg) builtin.
  pub fn unary(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    signature: FunctionSignature,
    func: impl for<'gc> Fn(Value<'gc>) -> Result<Value<'gc>, HostError> + 'static,
  ) -> Self {
    Builtin {
      spec: BuiltinSpec {
        module,
        name: name.into(),
        num_params: Some(1),
        signature,
        documentation: None,
      },
      func: BuiltinImpl::Sync(Arc::new(move |_ctx, args| {
        func(args[0]).map_err(HostError::into_runtime)
      })),
    }
  }

  /// A binary (two-arg) builtin. `func` receives `(left, right)`.
  pub fn binary(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    signature: FunctionSignature,
    func: impl for<'gc> Fn(Value<'gc>, Value<'gc>) -> Result<Value<'gc>, HostError> + 'static,
  ) -> Self {
    Builtin {
      spec: BuiltinSpec {
        module,
        name: name.into(),
        num_params: Some(2),
        signature,
        documentation: None,
      },
      func: BuiltinImpl::Sync(Arc::new(move |_ctx, args| {
        func(args[0], args[1]).map_err(HostError::into_runtime)
      })),
    }
  }

  /// A variadic builtin: it receives the whole argument slice and may be called
  /// with any number of args (including zero). `num_params` is `None`, so the
  /// interpreter uses the call-site arity (carried on `Instruction::Call` /
  /// `Instruction::CallDynamic`) to know how many args to pop.
  pub fn variadic(
    module: &'static str,
    name: impl Into<Cow<'static, str>>,
    signature: FunctionSignature,
    func: impl for<'gc> Fn(&[Value<'gc>]) -> Result<Value<'gc>, HostError> + 'static,
  ) -> Self {
    Builtin {
      spec: BuiltinSpec {
        module,
        name: name.into(),
        num_params: None,
        signature,
        documentation: None,
      },
      func: BuiltinImpl::Sync(Arc::new(move |_ctx, args| {
        func(args).map_err(HostError::into_runtime)
      })),
    }
  }
}

#[derive(Clone, Default)]
struct Builtins {
  entries: Vec<Builtin>,
}

impl Builtins {
  fn new() -> Self {
    Self::default()
  }

  fn with_builtin(mut self, builtin: Builtin) -> Self {
    self.entries.push(builtin);
    self
  }

  fn iter(&self) -> impl Iterator<Item = &Builtin> {
    self.entries.iter()
  }

  fn lookup(&self, module: &str, name: &str) -> Option<&Builtin> {
    self
      .entries
      .iter()
      .find(|b| b.spec.module == module && b.spec.name == name)
  }
}

/// A complete host library: custom Safelisp type declarations plus the builtin
/// functions whose signatures and runtime behavior may depend on them.
#[derive(Clone)]
pub struct Library {
  builtins: Builtins,
  types: Vec<CustomTypeSpec>,
  prelude: Vec<(&'static str, Cow<'static, str>)>,
}

impl Library {
  /// Create an empty library.
  pub fn new() -> Self {
    Self {
      builtins: Builtins::new(),
      types: Vec::new(),
      prelude: Vec::new(),
    }
  }

  /// Register a [`Builtin`] or a `(module, name, function)` tuple.
  /// Rust functions and closures infer their signatures from [`crate::SafelispValue`]
  /// parameters and results. If a parameter is of type [`crate::Capture`], the interpreter must
  /// supply values for it with [`crate::Interpreter::set_capture`].
  pub fn with_builtin<Args>(mut self, builtin: impl IntoBuiltin<Args>) -> Self {
    self.builtins = self.builtins.with_builtin(builtin.into_builtin());
    self
  }

  /// Register a custom type (builder style).
  pub fn with_type(mut self, type_: CustomTypeSpec) -> Self {
    self.types.push(type_);
    self
  }

  /// Add one builtin function to the default lexical prelude.
  pub fn with_prelude(mut self, module: &'static str, name: impl Into<Cow<'static, str>>) -> Self {
    let entry = (module, name.into());
    if !self.prelude.contains(&entry) {
      self.prelude.push(entry);
    }
    self
  }

  /// Add every builtin in `module` to the default lexical prelude.
  pub fn with_promoted_prelude(mut self, module: &str) -> Self {
    let promoted = self
      .builtins()
      .filter(|builtin| builtin.spec().module == module)
      .map(|builtin| (builtin.spec().module, builtin.spec().name.clone()))
      .collect::<Vec<_>>();
    for entry in promoted {
      if !self.prelude.contains(&entry) {
        self.prelude.push(entry);
      }
    }
    self
  }

  /// Merge another library into this one, preserving declaration order.
  pub fn merge(mut self, other: Library) -> Self {
    self.builtins.entries.extend(other.builtins.entries);
    self.types.extend(other.types);
    self.prelude.extend(other.prelude);
    self
  }

  /// Iterate over all registered builtins.
  pub fn builtins(&self) -> impl Iterator<Item = &Builtin> {
    self.builtins.iter()
  }

  /// Iterate over all registered custom types.
  pub fn types(&self) -> impl Iterator<Item = &CustomTypeSpec> {
    self.types.iter()
  }

  /// Iterate over host-defined and language-provided type definitions.
  pub(crate) fn type_definitions(&self) -> impl Iterator<Item = &CustomTypeSpec> {
    self.types().chain(intrinsic_type_definitions())
  }

  /// The functions imported into lexical scope by default for this library.
  pub fn prelude(&self) -> Vec<(&str, &str)> {
    self
      .prelude
      .iter()
      .map(|(module, name)| (*module, name.as_ref()))
      .collect()
  }

  /// Look up a builtin by `(module, name)`.
  pub(crate) fn lookup_builtin(&self, module: &str, name: &str) -> Option<&Builtin> {
    self.builtins.lookup(module, name)
  }
}

impl Default for Library {
  fn default() -> Self {
    std::library()
      .merge(rand::library())
      .with_promoted_prelude("std")
  }
}

#[cfg(test)]
mod builtins_tests;
