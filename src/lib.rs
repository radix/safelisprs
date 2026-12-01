//! Safelisp parser, compiler, and interpreter APIs.
//!
//! The crate exposes the pieces needed to compile Safelisp source into an
//! executable [`Package`], run it with [`Interpreter`], and extend the runtime
//! with host-provided [`Builtin`] functions.
#![deny(missing_docs)]
#![deny(unsafe_code)]

#[macro_use]
extern crate serde_derive;

#[cfg(test)]
#[macro_use]
extern crate pretty_assertions;

/// Builtin host libraries and the APIs for composing them.
pub mod builtins;
mod closure;
mod compiler;
mod interpreter;
mod parser;
mod resolver;
mod typecheck;
mod types;

pub use builtins::{
  sig, Builtin, BuiltinSignature, BuiltinSpec, CustomFieldSpec, CustomTypeKind, CustomTypeSpec,
  CustomVariantSpec, Library, Trait,
};
pub use compiler::{
  compile_executable_from_source, compile_executable_from_source_with_options, CompileOptions,
  Package,
};
pub use interpreter::{
  Accounted, Args, CellContents, EnumInstance, Execution, HostCtx, HostPoll, Interpreter,
  MemoryReservation, Partial, SLVal, SLValue, Status, StructInstance, Value,
};
pub use types::{QualifiedTypeName, SafelispType, SafelispValue, Signature};

// Re-export the derive macro under the same name as the trait, so a single
// `use safelisp::SafelispValue;` brings both into scope.
#[cfg(feature = "derive")]
pub use safelisp_derive::SafelispValue;

/// Define a fixed-arity builtin using Rust types that implement `SafelispValue`.
///
/// The annotated function returns `Result<T, String>`. Its name becomes a
/// factory for a `Builtin`; use `name = "..."` to override its script name.
/// A shared reference marked `#[capture]` is supplied to the factory as an
/// owned value, and borrowed by the handler each time the builtin is called.
///
/// ```
/// use safelisp::{builtin, Library};
///
/// #[builtin(module = "host", name = "add-offset")]
/// fn add_offset(#[capture] offset: &i64, n: i64) -> Result<i64, String> {
///   Ok(offset + n)
/// }
///
/// let library = Library::default().with_builtin(add_offset(2));
/// ```
#[cfg(feature = "derive")]
pub use safelisp_derive::builtin;
