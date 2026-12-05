use std::collections::HashMap;

use crate::builtins::{
  BuiltinSpec, CustomTypeKind, CustomTypeSpec, FunctionSignature, HostLibrary,
};
use crate::closure::transform_closures_in_module;
use crate::parser::{
  self, ASTKind, BindingId, Identifier, MatchPattern, ResolvedName, AST, DEFAULT_MAX_PARSE_DEPTH,
};
use crate::resolver::resolve_module_names;
use crate::typecheck::ConstructionInfo;
use crate::typecheck::{CheckedModule, MatchArmInfo, TypecheckInfo};

/// Tunable knobs for compiling Safelisp source.
#[derive(Clone, Debug)]
pub struct CompileOptions {
  /// Maximum nesting depth the parser will accept before returning a clean
  /// error instead of risking a native stack overflow.
  pub max_parse_depth: usize,
}

impl CompileOptions {
  /// Create options with all fields set to their defaults.
  pub const fn new() -> Self {
    Self {
      max_parse_depth: DEFAULT_MAX_PARSE_DEPTH,
    }
  }

  /// Set the maximum parse nesting depth.
  ///
  /// Larger values allow more deeply nested source at the cost of using more
  /// native stack during compilation. Environments running untrusted source
  /// should keep this at or below the default; environments with a larger
  /// available stack (or stricter source provenance) may raise it.
  pub fn max_parse_depth(mut self, max_parse_depth: usize) -> Self {
    self.max_parse_depth = max_parse_depth;
    self
  }
}

impl Default for CompileOptions {
  fn default() -> Self {
    Self::new()
  }
}

/// A compiled Safelisp package.
/// If a `main` is present, the interpreter can execute it directly.
#[derive(Default, Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Package {
  /// While the names here *can* be used for function lookup, they are only
  /// included for debugging purposes. In a complete "executable" package, all
  /// calls will be represented with index-based function offsets.
  pub(crate) modules: LinkedModules,
  pub(crate) main: Option<(u32, u32)>,
}

pub(crate) type LinkedCallable = Callable<(u32, u32), (u32, u32)>;
type CompiledCallable = Callable<(String, String), (String, String)>;

/// Packages contain Callables, which can either be LinkedFunctions or
/// Builtins. This is so the interpreter can know whether it should fall back to
/// the library when invoking a function. Builtin doesn't need a name because
/// it's already in the Package::functions data.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) enum Callable<CallType, StructType> {
  Function(Function<CallType, StructType>),
  Builtin,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct Function<CallType, StructType> {
  pub(crate) num_params: u16,
  pub(crate) num_locals: u16,
  pub(crate) instructions: Vec<Instruction<CallType, StructType>>,
}

/// Instructions are parameterized by the representation of function calls.
/// During compilation, functions are referenced by name, but they are later
/// "linked" and turned into direct offsets into the function table.
///
/// TODO: This Instruction type is BIG. I'm guessing that reducing its size down
/// to, say, 64 bits would lead to some wins?
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) enum Instruction<CallType, StructType> {
  /// loads local variable onto the stack
  LoadLocal(u16),
  /// assigns top of the stack to local variable.
  SetLocal(u16),
  PushInt(i64),
  PushFloat(f64),
  PushString(String),
  PushBool(bool),
  PushVoid,
  /// Pop all declared fields and allocate a heap-backed struct instance.
  NewStruct(StructType),
  /// Pop all variant fields and allocate a heap-backed enum instance.
  NewEnum(StructType, u16),
  /// Pop `n` values and allocate a heap-backed anonymous tuple instance.
  NewTuple(u16),
  /// Pop a struct or tuple value and push the field at this positional offset.
  GetField(u16),
  /// Pop an enum value and push whether it has this variant index.
  // GetEnumVariant would be more flexible but less performant...
  IsEnumVariant(u16),
  /// Pop an enum value and push the field at this variant-field offset.
  GetEnumField(u16),
  /// discards topmost stack item
  Pop,
  /// Call the function at `(module, function)` in the function table.
  /// The `u16` is the number of arguments pushed at the call site, used by the
  /// interpreter to pop the right number of args (and to arity-check). This is
  /// essential for variadic builtins, whose `BuiltinSpec::num_params` is
  /// `None`.
  Call(CallType, u16),
  /// Call a FunctionRef or a Closure at TOS. The `u16` is the number of
  /// arguments pushed at the call site (see [`Instruction::Call`]).
  CallDynamic(u16),
  /// Exit the current function, returning the TOS to the caller
  Return,
  /// Exit the current function from within an expression. Unlike the ordinary
  /// epilogue return, this discards any partially-evaluated enclosing operands.
  ReturnEarly,
  /// Push a reference to a function
  MakeFunctionRef(CallType),
  /// Partially apply some arguments to a function.
  /// argument: how many arguments to pop from the stack and bind to the function.
  /// TOS: a function reference
  PartialApply(u16),
  /// Jump to a relative offset.
  ///
  /// The offset is relative to the instruction *following* this one (the IP
  /// has already been advanced past the `Jump` when it executes), so `Jump(0)`
  /// is a no-op.
  Jump(u32),
  /// Pop the TOS; if it is false, add `offset` to the instruction pointer.
  /// See [`Instruction::Jump`] for the relative-offset semantics.
  JumpIfFalse(u32),
  /// Subtract an offset from the instruction pointer.
  JumpBack(u32),
  /// Advance one list iteration or jump forward when the list is exhausted.
  ListNext {
    list_local: u16,
    index_local: u16,
    item_local: u16,
    exit_offset: u32,
  },
}

pub(crate) type LinkedFunction = Function<(u32, u32), (u32, u32)>;
type CompiledFunction = Function<(String, String), (String, String)>;

type LinkedInstruction = Instruction<(u32, u32), (u32, u32)>;
type CompiledInstruction = Instruction<(String, String), (String, String)>;

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct TypeDef {
  name: String,
  kind: TypeDefKind,
  pub(crate) constructors: Vec<ConstructorDef>,
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) enum TypeDefKind {
  Struct,
  Enum,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct ConstructorDef {
  pub(crate) name: String,
  pub(crate) fields: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct Module<CallType, StructType> {
  pub(crate) name: String,
  pub(crate) functions: Vec<(String, Callable<CallType, StructType>)>,
  pub(crate) types: Vec<TypeDef>,
}

type CompiledModule = Module<(String, String), (String, String)>;
type CompiledModules = Vec<CompiledModule>;
pub(crate) type LinkedModule = Module<(u32, u32), (u32, u32)>;
type LinkedModules = Vec<LinkedModule>;

#[derive(Debug, Clone)]
struct ModuleIndexEntry {
  module: u32,
  functions: HashMap<String, u32>,
  types: HashMap<String, u32>,
}

type ModuleIndex = HashMap<String, ModuleIndexEntry>;

/// Typechecked, linked code whose named functions can be inspected before choosing an entry point.
#[derive(Debug, Clone)]
pub struct CompiledProgram {
  modules: LinkedModules,
  index: ModuleIndex,
  signatures: HashMap<String, HashMap<String, FunctionSignature>>,
}

impl CompiledProgram {
  /// Look up a top-level source function or registered builtin by module and name.
  pub fn function_signature(&self, path: (&str, &str)) -> Option<&FunctionSignature> {
    self.signatures.get(path.0)?.get(path.1)
  }

  /// Select the function invoked by [`crate::Interpreter::call_main`] and produce a serializable executable.
  pub fn into_executable(self, path: (&str, &str)) -> Result<Package, String> {
    let main = find_function(&self.index, path.0, path.1)
      .ok_or_else(|| format!("Main function {path:?} was not found!"))?;
    Ok(Package {
      modules: self.modules,
      main: Some(main),
    })
  }
}

impl Package {
  pub(crate) fn get_module(&self, mod_index: u32) -> Option<&LinkedModule> {
    self.modules.get(mod_index as usize)
  }

  pub(crate) fn get_function(&self, module: u32, function: u32) -> Option<&LinkedCallable> {
    self
      .modules
      .get(module as usize)
      .and_then(|m| m.functions.get(function as usize))
      .map(|(_, f)| f)
  }

  pub(crate) fn find_type(&self, module_name: &str, type_name: &str) -> Option<(u32, u32)> {
    self
      .modules
      .iter()
      .enumerate()
      .find(|(_, module)| module.name == module_name)
      .and_then(|(module_index, module)| {
        module
          .types
          .iter()
          .enumerate()
          .find(|(_, type_)| type_.name == type_name)
          .map(|(type_index, _)| (module_index as u32, type_index as u32))
      })
  }

  fn get_type(&self, module: u32, type_: u32) -> Option<&TypeDef> {
    self
      .modules
      .get(module as usize)
      .and_then(|m| m.types.get(type_ as usize))
  }

  pub(crate) fn get_struct(&self, module: u32, struct_: u32) -> Option<&ConstructorDef> {
    self
      .get_type(module, struct_)
      .filter(|type_| type_.kind == TypeDefKind::Struct)
      .and_then(|type_| type_.constructors.first())
  }

  pub(crate) fn get_enum(&self, module: u32, enum_: u32) -> Option<&TypeDef> {
    self
      .get_type(module, enum_)
      .filter(|type_| type_.kind == TypeDefKind::Enum)
  }
}

fn index_modules<'a>(modules: impl Iterator<Item = &'a CompiledModule>) -> ModuleIndex {
  let mut module_table = HashMap::new();
  for (mod_index, module) in modules.enumerate() {
    let mut entry = ModuleIndexEntry {
      module: mod_index as u32,
      functions: HashMap::new(),
      types: HashMap::new(),
    };
    for (func_index, (func_name, _)) in module.functions.iter().enumerate() {
      entry
        .functions
        .insert(func_name.to_string(), func_index as u32);
    }
    for (type_index, type_) in module.types.iter().enumerate() {
      entry
        .types
        .insert(type_.name.to_string(), type_index as u32);
    }
    module_table.insert(module.name.to_string(), entry);
  }
  module_table
}

fn link(module_table: &ModuleIndex, modules: CompiledModules) -> Result<LinkedModules, String> {
  //! In a set of modules, replace all String-based references to functions and modules with
  //! index-based references.
  let mut result = vec![];
  for module in modules {
    // consuming
    let new_functions = module
      .functions
      .into_iter()
      .map(|(func_name, callable)| {
        let new_callable = match callable {
          Callable::Function(function) => {
            Callable::Function(link_instructions(module_table, function)?)
          }
          Callable::Builtin => Callable::Builtin,
        };
        Ok((func_name, new_callable))
      })
      .collect::<Result<Vec<_>, String>>()?;
    result.push(LinkedModule {
      name: module.name,
      functions: new_functions,
      types: module.types,
    });
  }
  Ok(result)
}

fn link_instructions(
  module_table: &ModuleIndex,
  function: CompiledFunction,
) -> Result<LinkedFunction, String> {
  //! In a function, replace all string-based references to functions and modules with index-based
  //! references.
  let instructions = function
    .instructions
    .into_iter()
    .map(|i| link_instruction(module_table, i))
    .collect::<Result<Vec<_>, _>>()?;
  Ok(LinkedFunction {
    num_params: function.num_params,
    num_locals: function.num_locals,
    instructions,
  })
}

fn link_instruction(
  module_table: &ModuleIndex,
  instruction: CompiledInstruction,
) -> Result<LinkedInstruction, String> {
  Ok(match instruction {
    Instruction::Call((mod_name, func_name), arity) => {
      let (mod_idx, func_idx) = find_function(module_table, &mod_name, &func_name)
        .ok_or_else(|| format!("Call to undefined function {}::{}", mod_name, func_name))?;
      Instruction::Call((mod_idx, func_idx), arity)
    }
    Instruction::MakeFunctionRef((mod_name, func_name)) => {
      let (mod_idx, func_idx) = find_function(module_table, &mod_name, &func_name)
        .ok_or_else(|| format!("Call to undefined function {}::{}", mod_name, func_name))?;
      Instruction::MakeFunctionRef((mod_idx, func_idx))
    }
    Instruction::NewStruct((mod_name, struct_name)) => {
      let (mod_idx, struct_idx) =
        find_type(module_table, &mod_name, &struct_name).ok_or_else(|| {
          format!(
            "Construction of undefined struct {}.{}",
            mod_name, struct_name
          )
        })?;
      Instruction::NewStruct((mod_idx, struct_idx))
    }
    Instruction::NewEnum((mod_name, enum_name), variant) => {
      let (mod_idx, enum_idx) = find_type(module_table, &mod_name, &enum_name)
        .ok_or_else(|| format!("Construction of undefined enum {}.{}", mod_name, enum_name))?;
      Instruction::NewEnum((mod_idx, enum_idx), variant)
    }

    // Here's what I want to say:
    // x => Ok(x),
    // but Rust isn't smart enough to allow me. So I have to list out every variant of Instruction
    // :(
    Instruction::CallDynamic(arity) => Instruction::CallDynamic(arity),
    Instruction::LoadLocal(num) => Instruction::LoadLocal(num),
    Instruction::SetLocal(num) => Instruction::SetLocal(num),
    Instruction::PushInt(num) => Instruction::PushInt(num),
    Instruction::PushFloat(f) => Instruction::PushFloat(f),
    Instruction::PushString(string) => Instruction::PushString(string),
    Instruction::PushBool(b) => Instruction::PushBool(b),
    Instruction::PushVoid => Instruction::PushVoid,
    Instruction::GetField(field) => Instruction::GetField(field),
    Instruction::NewTuple(count) => Instruction::NewTuple(count),
    Instruction::IsEnumVariant(variant) => Instruction::IsEnumVariant(variant),
    Instruction::GetEnumField(field) => Instruction::GetEnumField(field),
    Instruction::Pop => Instruction::Pop,
    Instruction::Return => Instruction::Return,
    Instruction::ReturnEarly => Instruction::ReturnEarly,
    Instruction::PartialApply(size) => Instruction::PartialApply(size),
    Instruction::Jump(target) => Instruction::Jump(target),
    Instruction::JumpIfFalse(target) => Instruction::JumpIfFalse(target),
    Instruction::JumpBack(target) => Instruction::JumpBack(target),
    Instruction::ListNext {
      list_local,
      index_local,
      item_local,
      exit_offset,
    } => Instruction::ListNext {
      list_local,
      index_local,
      item_local,
      exit_offset,
    },
  })
}

fn find_function(
  index: &ModuleIndex,
  module_name: &str,
  function_name: &str,
) -> Option<(u32, u32)> {
  index.get(module_name).and_then(|entry| {
    entry
      .functions
      .get(function_name)
      .map(|func_index| (entry.module, *func_index))
  })
}

fn find_type(index: &ModuleIndex, module_name: &str, type_name: &str) -> Option<(u32, u32)> {
  index.get(module_name).and_then(|entry| {
    entry
      .types
      .get(type_name)
      .map(|type_index| (entry.module, *type_index))
  })
}

fn compile_resolved_module(
  module_name: &str,
  checked: &CheckedModule,
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
) -> Result<CompiledModule, String> {
  let asts = transform_closures_in_module(module_name, checked.asts())?;
  ModuleCompiler::new(module_name, &asts, checked.type_info(), library).compile(&asts)
}

struct ModuleCompiler<'types> {
  module_name: String,
  type_indices: HashMap<String, usize>,
  type_defs: Vec<TypeDef>,
  /// Library-defined types keyed by `(module, name)`, used to resolve
  /// construction of host-defined types from source.
  library_types: HashMap<(String, String), TypeDef>,
  type_info: &'types TypecheckInfo,
}

impl<'types> ModuleCompiler<'types> {
  fn new(
    module_name: &str,
    asts: &[AST],
    type_info: &'types TypecheckInfo,
    library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
  ) -> Self {
    let mut type_indices = HashMap::new();
    let mut type_defs = vec![];
    for ast in asts {
      match &ast.kind {
        ASTKind::DefineStruct(struct_) => {
          type_indices.insert(struct_.name.clone(), type_defs.len());
          type_defs.push(TypeDef {
            name: struct_.name.clone(),
            kind: TypeDefKind::Struct,
            constructors: vec![ConstructorDef {
              name: struct_.name.clone(),
              fields: struct_
                .fields
                .iter()
                .map(|(field, _)| field.clone())
                .collect(),
            }],
          });
        }
        ASTKind::DefineEnum(enum_) => {
          type_indices.insert(enum_.name.clone(), type_defs.len());
          type_defs.push(TypeDef {
            name: enum_.name.clone(),
            kind: TypeDefKind::Enum,
            constructors: enum_
              .variants
              .iter()
              .map(|variant| ConstructorDef {
                name: variant.name.clone(),
                fields: variant
                  .fields
                  .iter()
                  .map(|(field, _)| field.clone())
                  .collect(),
              })
              .collect(),
          });
        }
        _ => {}
      }
    }
    let mut library_types = HashMap::new();
    for type_ in library.types() {
      library_types.insert(
        (type_.module.to_string(), type_.name.to_string()),
        type_def_from_custom(type_),
      );
    }
    Self {
      module_name: module_name.to_string(),
      type_indices,
      type_defs,
      library_types,
      type_info,
    }
  }

  fn compile(self, asts: &[AST]) -> Result<CompiledModule, String> {
    let mut functions = vec![];
    for ast in asts {
      match &ast.kind {
        ASTKind::DefineStruct(_) => {}
        ASTKind::DefineEnum(_) => {}
        ASTKind::DefineFn(func) => functions.push(self.compile_function(func)?),
        x => return Err(format!("Unexpected form at top-level: {:?}", x)),
      };
    }
    Ok(CompiledModule {
      name: self.module_name,
      functions,
      types: self.type_defs,
    })
  }

  fn compile_function(&self, f: &parser::Function) -> Result<(String, CompiledCallable), String> {
    FunctionCompiler::new(self, f).compile(f)
  }

  /// Resolve a `(module, name)` pair to its type definition, searching the
  /// source module first and then library-defined types.
  fn type_def(&self, module: &str, name: &str) -> Result<&TypeDef, String> {
    if module == self.module_name {
      self
        .type_indices
        .get(name)
        .and_then(|index| self.type_defs.get(*index))
        .ok_or_else(|| format!("unknown type `{module}::{name}`"))
    } else {
      self
        .library_types
        .get(&(module.to_string(), name.to_string()))
        .ok_or_else(|| format!("unknown type `{module}::{name}`"))
    }
  }

  fn struct_def(&self, module: &str, name: &str) -> Result<&ConstructorDef, String> {
    self.type_def(module, name).and_then(|type_| {
      type_
        .constructors
        .first()
        .ok_or_else(|| format!("`{module}::{name}` is not a struct"))
    })
  }

  fn enum_variant(
    &self,
    module: &str,
    name: &str,
    variant: &str,
  ) -> Result<(u16, &ConstructorDef), String> {
    let enum_ = self.type_def(module, name)?;
    enum_
      .constructors
      .iter()
      .enumerate()
      .find(|(_, candidate)| candidate.name == variant)
      .map(|(index, variant)| {
        u16::try_from(index)
          .map(|index| (index, variant))
          .map_err(|_| format!("enum `{module}::{name}` has too many variants"))
      })
      .transpose()?
      .ok_or_else(|| format!("unknown variant `{variant}` for enum `{module}::{name}`"))
  }
}

struct FunctionCompiler<'module, 'types> {
  module: &'module ModuleCompiler<'types>,
  locals: HashMap<BindingId, u16>,
  instructions: Vec<CompiledInstruction>,
}

impl<'module, 'types> FunctionCompiler<'module, 'types> {
  fn new(module: &'module ModuleCompiler<'types>, f: &parser::Function) -> Self {
    let mut locals = HashMap::new();
    for (idx, (param, _)) in f.params.iter().enumerate() {
      locals.insert(param.binding, idx as u16);
    }
    Self {
      module,
      locals,
      instructions: vec![],
    }
  }

  fn compile(mut self, f: &parser::Function) -> Result<(String, CompiledCallable), String> {
    self.compile_body(&f.code, f.returns_void())?;
    self.emit(Instruction::Return);
    Ok((
      f.name.name.clone(),
      Callable::Function(Function {
        num_params: f.params.len() as u16,
        num_locals: self.locals.len() as u16,
        instructions: self.instructions,
      }),
    ))
  }

  fn compile_body(&mut self, body: &[AST], returns_void: bool) -> Result<(), String> {
    let last_index = body.len().saturating_sub(1);
    for (index, expression) in body.iter().enumerate() {
      self.compile_expr(expression)?;
      // Non-final body expressions are in statement position: their value is
      // discarded, so pop it off the stack to keep the stack clean. It would be
      // really nice to avoid pushing things to the stack entirely if we know they
      // are not going to be used, but that will probably take some more
      // thought/refactoring.
      if index != last_index || returns_void {
        self.emit(Instruction::Pop);
      }
    }
    if returns_void {
      self.emit(Instruction::PushVoid);
    }
    Ok(())
  }

  fn emit(&mut self, instruction: CompiledInstruction) -> usize {
    let position = self.instructions.len();
    self.instructions.push(instruction);
    position
  }

  fn patch_jump_to_here(&mut self, position: usize) -> Result<(), String> {
    let offset = self
      .instructions
      .len()
      .checked_sub(position + 1)
      .ok_or_else(|| format!("jump position {position} is past the instruction stream"))?
      as u32;
    match &mut self.instructions[position] {
      Instruction::Jump(target) | Instruction::JumpIfFalse(target) => {
        *target = offset;
        Ok(())
      }
      Instruction::ListNext { exit_offset, .. } => {
        *exit_offset = offset;
        Ok(())
      }
      instruction => Err(format!(
        "cannot patch non-jump instruction at {position}: {instruction:?}"
      )),
    }
  }

  fn ensure_local(&mut self, name: &ResolvedName) -> Result<u16, String> {
    if !self.locals.contains_key(&name.binding) {
      let index =
        u16::try_from(self.locals.len()).map_err(|_| "function has too many locals".to_string())?;
      self.locals.insert(name.binding, index);
    }
    Ok(*self.locals.get(&name.binding).expect("local was inserted"))
  }

  fn alloc_temp_local(&mut self) -> Result<u16, String> {
    let index =
      u16::try_from(self.locals.len()).map_err(|_| "function has too many locals".to_string())?;
    let synthetic = BindingId::synthetic(u32::from(index));
    self.locals.insert(synthetic, index);
    Ok(index)
  }

  fn emit_jump_back(&mut self, target: usize) -> Result<(), String> {
    let offset = self
      .instructions
      .len()
      .checked_add(1)
      .and_then(|next| next.checked_sub(target))
      .ok_or_else(|| format!("backward jump target {target} is invalid"))?;
    let offset = u32::try_from(offset).map_err(|_| "backward jump is too large".to_string())?;
    self.emit(Instruction::JumpBack(offset));
    Ok(())
  }

  fn compile_and(&mut self, operands: &[AST]) -> Result<(), String> {
    let Some((last, leading)) = operands.split_last() else {
      self.emit(Instruction::PushBool(true));
      return Ok(());
    };

    let mut false_jumps = Vec::with_capacity(leading.len());
    for operand in leading {
      self.compile_expr(operand)?;
      false_jumps.push(self.emit(Instruction::JumpIfFalse(0)));
    }
    self.compile_expr(last)?;
    if false_jumps.is_empty() {
      return Ok(());
    }
    let end_jump = self.emit(Instruction::Jump(0));
    for jump in false_jumps {
      self.patch_jump_to_here(jump)?;
    }
    self.emit(Instruction::PushBool(false));
    self.patch_jump_to_here(end_jump)?;
    Ok(())
  }

  fn compile_or(&mut self, operands: &[AST]) -> Result<(), String> {
    let Some((last, leading)) = operands.split_last() else {
      self.emit(Instruction::PushBool(false));
      return Ok(());
    };

    let mut end_jumps = Vec::with_capacity(leading.len());
    for operand in leading {
      self.compile_expr(operand)?;
      let next_jump = self.emit(Instruction::JumpIfFalse(0));
      self.emit(Instruction::PushBool(true));
      end_jumps.push(self.emit(Instruction::Jump(0)));
      self.patch_jump_to_here(next_jump)?;
    }
    self.compile_expr(last)?;
    for jump in end_jumps {
      self.patch_jump_to_here(jump)?;
    }
    Ok(())
  }

  /// Compile `ast` into instructions.
  fn compile_expr(&mut self, ast: &AST) -> Result<(), String> {
    match &ast.kind {
      ASTKind::Call(callable, args) => {
        // CallDynamic expects the callable above its arguments on the stack, so
        // dynamic calls intentionally evaluate arguments before the callable.
        for argument in args {
          self.compile_expr(argument)?;
        }
        self.compile_expr(callable)?;
        self.emit(Instruction::CallDynamic(args.len() as u16));
      }
      ASTKind::CallFixed(identifier, args) => {
        for argument in args {
          self.compile_expr(argument)?;
        }
        let (module_name, function_name) = match identifier {
          Identifier::Qualified(module, function) => (module.clone(), function.clone()),
          Identifier::Bare(function) => {
            return Err(format!("call to unknown function: {function}"))
          }
        };
        self.emit(Instruction::Call(
          (module_name, function_name),
          args.len() as u16,
        ));
      }
      ASTKind::FunctionRef(module, name) => {
        self.emit(Instruction::MakeFunctionRef((module.clone(), name.clone())));
      }
      ASTKind::Let(name, _, expression) => {
        let local_index = self.ensure_local(name)?;
        self.compile_expr(expression)?;
        self.emit(Instruction::SetLocal(local_index));
        self.emit(Instruction::LoadLocal(local_index));
      }
      ASTKind::PartialApply(callable, args) => {
        // PartialApply uses the same stack layout as CallDynamic.
        for argument in args {
          self.compile_expr(argument)?;
        }
        self.compile_expr(callable)?;
        self.emit(Instruction::PartialApply(args.len() as u16));
      }
      ASTKind::New { path: _, fields } => {
        let info = self
          .module
          .type_info
          .construction(ast.id())
          .ok_or_else(|| format!("construction has no typechecking information: {ast:?}"))?;
        let type_name = info.type_name();
        let (module, name) = (type_name.module().to_string(), type_name.name().to_string());
        match info {
          ConstructionInfo::Struct(_) => {
            let field_names = self.module.struct_def(&module, &name)?.fields.clone();
            for field_name in field_names {
              let expression = fields
                .iter()
                .find(|(field, _)| field == &field_name)
                .map(|(_, expression)| expression)
                .ok_or_else(|| {
                  format!("missing initializer for field `{field_name}` of `{name}`")
                })?;
              self.compile_expr(expression)?;
            }
            self.emit(Instruction::NewStruct((module, name)));
          }
          ConstructionInfo::Enum { variant, .. } => {
            let (variant_index, variant_def) = self.module.enum_variant(&module, &name, variant)?;
            let field_names = variant_def.fields.clone();
            for field_name in field_names {
              let expression = fields
                .iter()
                .find(|(field, _)| field == &field_name)
                .map(|(_, expression)| expression)
                .ok_or_else(|| {
                  format!(
                    "missing initializer for field `{field_name}` of `{module}::{name}::{variant}`"
                  )
                })?;
              self.compile_expr(expression)?;
            }
            self.emit(Instruction::NewEnum((module, name), variant_index));
          }
        }
      }
      ASTKind::NewTuple(elements) => {
        for element in elements {
          self.compile_expr(element)?;
        }
        self.emit(Instruction::NewTuple(elements.len() as u16));
      }
      ASTKind::FieldAccess(receiver, _) => {
        let field_index = self
          .module
          .type_info
          .field_access(ast.id())
          .map(|field| field.field_index())
          .ok_or_else(|| format!("field access has no typechecking information: {ast:?}"))?;
        self.compile_expr(receiver)?;
        self.emit(Instruction::GetField(field_index));
      }
      ASTKind::Match(scrutinee, arms) => {
        let match_info = self
          .module
          .type_info
          .match_info(ast.id())
          .ok_or_else(|| format!("match has no typechecking information: {ast:?}"))?
          .clone();
        let scrutinee_local = self.alloc_temp_local()?;
        self.compile_expr(scrutinee)?;
        self.emit(Instruction::SetLocal(scrutinee_local));

        let mut end_jumps = Vec::new();
        for (arm, arm_info) in arms.iter().zip(match_info.arms()) {
          match (&arm.pattern, arm_info) {
            (
              MatchPattern::Variant { variant: _, fields },
              MatchArmInfo::Variant {
                variant_index,
                field_indices,
              },
            ) => {
              self.emit(Instruction::LoadLocal(scrutinee_local));
              self.emit(Instruction::IsEnumVariant(*variant_index));
              let next_arm_jump = self.emit(Instruction::JumpIfFalse(0));
              for (field, field_index) in fields.iter().zip(field_indices) {
                let local_index = self.ensure_local(field)?;
                self.emit(Instruction::LoadLocal(scrutinee_local));
                self.emit(Instruction::GetEnumField(*field_index));
                self.emit(Instruction::SetLocal(local_index));
              }
              self.compile_expr(&arm.body)?;
              end_jumps.push(self.emit(Instruction::Jump(0)));
              self.patch_jump_to_here(next_arm_jump)?;
            }
            (MatchPattern::Default, MatchArmInfo::Default) => {
              self.compile_expr(&arm.body)?;
              end_jumps.push(self.emit(Instruction::Jump(0)));
            }
            _ => {
              return Err("match pattern and typechecking metadata disagree".to_string());
            }
          }
        }
        for jump in end_jumps {
          self.patch_jump_to_here(jump)?;
        }
      }
      ASTKind::If(condition, then_branch, else_branch) => {
        // Emit placeholder jumps, then patch their relative offsets once both
        // branch lengths are known.
        self.compile_expr(condition)?;
        let jump_else = self.emit(Instruction::JumpIfFalse(0));
        self.compile_expr(then_branch)?;
        let jump_end = self.emit(Instruction::Jump(0));
        self.patch_jump_to_here(jump_else)?;
        match else_branch {
          Some(else_branch) => self.compile_expr(else_branch)?,
          None => {
            self.emit(Instruction::PushVoid);
          }
        };
        self.patch_jump_to_here(jump_end)?;
      }
      ASTKind::Block(body) => {
        self.compile_body(body, false)?;
      }
      ASTKind::Return(value) => {
        if let Some(value) = value {
          self.compile_expr(value)?;
        } else {
          self.emit(Instruction::PushVoid);
        }
        self.emit(Instruction::ReturnEarly);
      }
      ASTKind::And(operands) => self.compile_and(operands)?,
      ASTKind::Or(operands) => self.compile_or(operands)?,
      ASTKind::For(name, iterable, body) => {
        let list_local = self.alloc_temp_local()?;
        let index_local = self.alloc_temp_local()?;
        let item_local = self.ensure_local(name)?;
        self.compile_expr(iterable)?;
        self.emit(Instruction::SetLocal(list_local));
        self.emit(Instruction::PushInt(0));
        self.emit(Instruction::SetLocal(index_local));
        let loop_start = self.instructions.len();
        let next = self.emit(Instruction::ListNext {
          list_local,
          index_local,
          item_local,
          exit_offset: 0,
        });
        for expression in body {
          self.compile_expr(expression)?;
          self.emit(Instruction::Pop);
        }
        self.emit_jump_back(loop_start)?;
        self.patch_jump_to_here(next)?;
        self.emit(Instruction::PushVoid);
      }
      ASTKind::Variable(name) => {
        let local_index = self
          .locals
          .get(&name.binding)
          .ok_or_else(|| format!("Function accesses unbound variable {name}"))?;
        self.emit(Instruction::LoadLocal(*local_index));
      }
      ASTKind::Int(value) => {
        self.emit(Instruction::PushInt(*value));
      }
      ASTKind::Float(value) => {
        self.emit(Instruction::PushFloat(*value));
      }
      ASTKind::String(value) => {
        self.emit(Instruction::PushString(value.clone()));
      }
      ASTKind::Bool(value) => {
        self.emit(Instruction::PushBool(*value));
      }
      ASTKind::DefineStruct(_) => {
        return Err("Unexpected struct definition in expression".to_string())
      }
      ASTKind::DefineEnum(_) => return Err("Unexpected enum definition in expression".to_string()),
      kind => return Err(format!("Unexpected form at top-level: {kind:?}")),
    }
    Ok(())
  }
}

/// Compile Safelisp source into an executable [`Package`] with the named main
/// function.
pub fn compile_executable_from_source(
  module_source: &str,
  main: (&str, &str),
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
) -> Result<Package, String> {
  compile_executable_from_source_with_options(
    module_source,
    main,
    library,
    &CompileOptions::default(),
  )
}

/// Compile Safelisp source into an executable [`Package`] with the named main
/// function and caller-supplied [`CompileOptions`].
///
/// This is the entry point to use when an environment needs a non-default
/// parse depth budget; see [`CompileOptions::max_parse_depth`].
pub fn compile_executable_from_source_with_options(
  module_source: &str,
  main: (&str, &str),
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
  options: &CompileOptions,
) -> Result<Package, String> {
  compile_program_from_source_with_options(module_source, library, options)?.into_executable(main)
}

/// Compile source for signature inspection and subsequent entry point selection.
///
/// ```
/// use safelisp::{compile_program_from_source, Library, Signature};
/// let program = compile_program_from_source("fn describe [] -> String\n  \"hello\"", &Library::default())?;
/// let hook = program.function_signature(("main", "describe")).unwrap();
/// assert!(hook.params.is_empty());
/// assert_eq!(hook.ret, Signature::String);
/// assert!(program.function_signature(("main", "missing")).is_none());
/// let executable = program.into_executable(("main", "describe"))?;
/// # Ok::<(), String>(())
/// ```
pub fn compile_program_from_source(
  module_source: &str,
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
) -> Result<CompiledProgram, String> {
  compile_program_from_source_with_options(module_source, library, &CompileOptions::default())
}

/// Typecheck and link the whole source using the supplied parsing limits.
/// The result is available even when the source declares no function named `main`.
pub fn compile_program_from_source_with_options(
  module_source: &str,
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
  options: &CompileOptions,
) -> Result<CompiledProgram, String> {
  let asts = parser::read_multiple_with_depth(module_source, options.max_parse_depth)?;
  let module_symbols = library
    .builtin_specs()
    .filter(|spec| spec.module == "main")
    .map(|spec| spec.name.as_ref())
    .collect::<Vec<_>>();
  let asts = resolve_module_names("main", &asts, &library.prelude(), &module_symbols)?;
  let checked =
    crate::typecheck::typecheck(asts, library).map_err(|error| error.render(module_source))?;
  let module = compile_resolved_module("main", &checked, library)?;
  let modules = inject_builtin_specs(vec![module], library)?;
  let modules = inject_library_types(modules, library)?;
  let index = index_modules(modules.iter());
  Ok(CompiledProgram {
    modules: link(&index, modules)?,
    index,
    signatures: checked.into_type_info().signatures,
  })
}

fn type_def_from_custom(type_: &CustomTypeSpec) -> TypeDef {
  match &type_.kind {
    CustomTypeKind::Struct { fields } => TypeDef {
      name: type_.name.to_string(),
      kind: TypeDefKind::Struct,
      constructors: vec![ConstructorDef {
        name: type_.name.to_string(),
        fields: fields.iter().map(|field| field.name.to_string()).collect(),
      }],
    },
    CustomTypeKind::Enum { variants } => TypeDef {
      name: type_.name.to_string(),
      kind: TypeDefKind::Enum,
      constructors: variants
        .iter()
        .map(|variant| ConstructorDef {
          name: variant.name.to_string(),
          fields: variant
            .fields
            .iter()
            .map(|field| field.name.to_string())
            .collect(),
        })
        .collect(),
    },
  }
}

fn inject_library_types(
  mut modules: CompiledModules,
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
) -> Result<CompiledModules, String> {
  for type_ in library.types() {
    let type_module = type_.module;
    let type_name = type_.name;
    let module = modules
      .iter_mut()
      .find(|module| module.name == type_module)
      .map(|module| &mut module.types);
    let module = match module {
      Some(types) => types,
      None => {
        modules.push(CompiledModule {
          name: type_module.to_string(),
          functions: vec![],
          types: vec![],
        });
        &mut modules.last_mut().unwrap().types
      }
    };
    if module.iter().any(|existing| existing.name == type_name) {
      return Err(format!(
        "Library type {}.{} collides with an existing type",
        type_module, type_name
      ));
    }
    module.push(type_def_from_custom(type_));
  }
  Ok(modules)
}

/// Inject a `Callable::Builtin` entry for each `BuiltinSpec` into the named
/// module's function table, creating the module if it doesn't already exist
/// (e.g. the `std` module, which has no source file). Must run before
/// [`index_modules`] so the slots are resolvable by `Call` instructions.
fn inject_builtin_specs(
  mut modules: CompiledModules,
  library: &HostLibrary<impl std::borrow::Borrow<BuiltinSpec>>,
) -> Result<CompiledModules, String> {
  for spec in library.builtin_specs() {
    let module = modules
      .iter_mut()
      .find(|module| module.name == spec.module)
      .map(|module| &mut module.functions);
    let module = match module {
      Some(funcs) => funcs,
      None => {
        modules.push(CompiledModule {
          name: spec.module.to_string(),
          functions: vec![],
          types: vec![],
        });
        &mut modules.last_mut().unwrap().functions
      }
    };
    if module.iter().any(|(name, _)| name == spec.name.as_ref()) {
      return Err(format!(
        "Builtin {}.{} collides with an existing function",
        spec.module, spec.name
      ));
    }
    module.push((spec.name.to_string(), Callable::Builtin));
  }
  Ok(modules)
}

#[cfg(test)]
mod compiler_tests;
