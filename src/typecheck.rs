use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt;
use std::rc::Rc;

use crate::builtins::{CustomTypeKind, CustomTypeSpec, Library, Trait};
use crate::parser::{
  source_position, ASTKind, AstId, BindingId, Enum as EnumAst, EnumVariant, Function, Identifier,
  MatchArm, MatchPattern, ResolvedName, Span, Struct as StructAst, TypeAst, TypeNameAst, AST,
};
use crate::types::{
  option_type_spec, FunctionSignature, QualifiedTypeName, Signature, OPTION_MODULE, OPTION_NAME,
  OPTION_PAYLOAD,
};

pub type TvRef = Rc<RefCell<TypeVar>>;

#[derive(Clone)]
pub enum Type {
  Int,
  Float,
  String,
  Bool,
  Void,
  /// An expression that never produces a value because it returns from the
  /// enclosing function. This is the bottom type and is compatible with every
  /// ordinary expression type.
  Diverges,
  Struct(QualifiedTypeName),
  Enum(QualifiedTypeName),
  Cell(Box<Type>),
  List(Box<Type>),
  Option(Box<Type>),
  /// An anonymous tuple of two or more values, in positional order.
  Tuple(Vec<Type>),
  Fn {
    params: Vec<Type>,
    rest: Option<Box<Type>>,
    ret: Box<Type>,
  },
  Var(TvRef),
}

impl Type {
  fn fixed_fn(params: Vec<Type>, ret: Type) -> Type {
    Type::Fn {
      params,
      rest: None,
      ret: Box::new(ret),
    }
  }

  fn fn_scheme_type(scheme: FnScheme) -> Type {
    Type::Fn {
      params: scheme.params,
      rest: scheme.rest.map(Box::new),
      ret: Box::new(scheme.ret),
    }
  }
}

#[derive(Clone)]
pub enum TypeVar {
  Unbound {
    id: usize,
    bounds: Vec<Trait>,
    origin: Option<String>,
  },
  Rigid {
    name: String,
    bounds: Vec<Trait>,
  },
  Link(Type),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeError {
  pub message: String,
  pub context: Vec<String>,
  pub span: Option<Span>,
}

impl TypeError {
  fn new(message: impl Into<String>) -> Self {
    Self {
      message: message.into(),
      context: Vec::new(),
      span: None,
    }
  }

  fn context(mut self, context: impl Into<String>) -> Self {
    self.context.push(context.into());
    self
  }

  fn at(mut self, span: Span) -> Self {
    if self.span.is_none() {
      self.span = Some(span);
    }
    self
  }

  pub fn render(&self, source: &str) -> String {
    match &self.span {
      Some(span) => {
        let (line, column) = source_position(source, span.start);
        format!("line {line}, column {column}: {self}")
      }
      None => self.to_string(),
    }
  }
}

impl fmt::Display for TypeError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "TypeError: {}", self.message)?;
    for context in &self.context {
      write!(f, "\n  {context}")?;
    }
    Ok(())
  }
}

impl fmt::Debug for Type {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{}", display_type(self))
  }
}

/// A polymorphic function type scheme.
///
/// This is the generalized type assigned to callables. `quantified` contains
/// the rigid type variables that are freshly instantiated each time the
/// function is referenced (e.g., the `forall A.` part, though this is not
/// actually exposed as a feature in Safelisp yet).
#[derive(Clone)]
struct FnScheme {
  params: Vec<Type>,
  rest: Option<Type>,
  ret: Type,
  quantified: Vec<TvRef>,
}

impl FnScheme {
  fn signature(&self) -> FunctionSignature {
    let type_vars = self
      .quantified
      .iter()
      .map(|var| match &*var.borrow() {
        TypeVar::Rigid { name, bounds } => (name.clone(), bounds.clone()),
        _ => unreachable!("declared type parameters are rigid"),
      })
      .collect();
    FunctionSignature {
      type_vars,
      params: self.params.iter().map(declared_type).collect(),
      rest: self.rest.as_ref().map(declared_type),
      ret: declared_type(&self.ret),
    }
  }
}

/// Convert a type from a top-level declaration to its public signature representation.
/// Generic parameters retain their declared names. Inference variables and divergence
/// arise while checking expressions and cannot occur in a declared parameter or return type.
fn declared_type(ty: &Type) -> Signature {
  match ty {
    Type::Int => Signature::Int,
    Type::Float => Signature::Float,
    Type::String => Signature::String,
    Type::Bool => Signature::Bool,
    Type::Void => Signature::Void,
    Type::Struct(name) | Type::Enum(name) => Signature::Named(name.clone()),
    Type::Cell(item) => Signature::cell(declared_type(item)),
    Type::List(item) => Signature::list(declared_type(item)),
    Type::Option(item) => Signature::option(declared_type(item)),
    Type::Tuple(items) => Signature::tuple(items.iter().map(declared_type).collect()),
    Type::Fn { params, rest, ret } => {
      let params = params.iter().map(declared_type).collect();
      let ret = declared_type(ret);
      match rest {
        Some(rest) => Signature::VariadicFn {
          params,
          rest: Box::new(declared_type(rest)),
          ret: Box::new(ret),
        },
        None => Signature::function(params, ret),
      }
    }
    Type::Var(var) => match &*var.borrow() {
      TypeVar::Rigid { name, .. } => Signature::var(name),
      _ => unreachable!("inference variables do not occur in a declared signature"),
    },
    Type::Diverges => unreachable!("divergence is an expression type"),
  }
}

#[derive(Clone)]
enum Binding {
  Mono(Type),
  PolyFn(FnScheme),
}

type Env = HashMap<BindingId, Binding>;
type TypeVars = HashMap<String, TvRef>;

#[derive(Clone)]
enum UserType {
  Struct(StructAst),
  Enum(EnumAst),
}

/// A resolved AST bundled with the semantic facts established by typechecking.
#[derive(Debug, Clone, PartialEq)]
pub struct CheckedModule {
  asts: Vec<AST>,
  type_info: TypecheckInfo,
}

/// The typechecker's resolution of a `new` construction form: which type (and,
/// for enums, which variant) the `::`-separated path names. The compiler uses
/// this to emit `NewStruct`/`NewEnum` for the right type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConstructionInfo {
  /// A struct construction, identified by its qualified type name.
  Struct(QualifiedTypeName),
  /// An enum variant construction.
  Enum {
    /// The enum's qualified type name.
    type_name: QualifiedTypeName,
    /// The variant name.
    variant: String,
  },
}

impl ConstructionInfo {
  /// The qualified type name being constructed.
  pub fn type_name(&self) -> &QualifiedTypeName {
    match self {
      Self::Struct(name)
      | Self::Enum {
        type_name: name, ..
      } => name,
    }
  }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TypecheckInfo {
  pub(crate) signatures: BTreeMap<String, BTreeMap<String, FunctionSignature>>,
  field_accesses: HashMap<AstId, FieldAccessInfo>,
  matches: HashMap<AstId, MatchInfo>,
  constructions: HashMap<AstId, ConstructionInfo>,
}

/// The kind of aggregate value whose field is being accessed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReceiverKind {
  /// A user-defined struct, identified by its qualified type name.
  Struct(QualifiedTypeName),
  /// An anonymous tuple.
  Tuple,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldAccessInfo {
  receiver: ReceiverKind,
  field_index: u16,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MatchInfo {
  arms: Vec<MatchArmInfo>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MatchArmInfo {
  Variant {
    variant_index: u16,
    field_indices: Vec<u16>,
  },
  Default,
}

impl CheckedModule {
  pub fn asts(&self) -> &[AST] {
    &self.asts
  }

  pub(crate) fn into_type_info(self) -> TypecheckInfo {
    self.type_info
  }

  pub fn type_info(&self) -> &TypecheckInfo {
    &self.type_info
  }
}

impl TypecheckInfo {
  pub fn field_access(&self, access: AstId) -> Option<&FieldAccessInfo> {
    self.field_accesses.get(&access)
  }

  pub fn match_info(&self, match_: AstId) -> Option<&MatchInfo> {
    self.matches.get(&match_)
  }

  /// The typechecker's resolution of a `new` construction, if `id` is a
  /// construction expression.
  pub fn construction(&self, id: AstId) -> Option<&ConstructionInfo> {
    self.constructions.get(&id)
  }
}

impl FieldAccessInfo {
  #[cfg(test)]
  fn receiver_type(&self) -> &str {
    match &self.receiver {
      ReceiverKind::Struct(name) => name.name(),
      ReceiverKind::Tuple => "Tuple",
    }
  }

  pub fn field_index(&self) -> u16 {
    self.field_index
  }
}

impl MatchInfo {
  pub fn arms(&self) -> &[MatchArmInfo] {
    &self.arms
  }
}

pub fn typecheck(asts: Vec<AST>, library: &Library) -> Result<CheckedModule, TypeError> {
  let type_info = Checker::new(library)?.check(&asts)?;
  Ok(CheckedModule { asts, type_info })
}

struct Checker {
  schemes: HashMap<(String, String), FnScheme>,
  types: HashMap<QualifiedTypeName, UserType>,
  field_accesses: HashMap<AstId, FieldAccessInfo>,
  matches: HashMap<AstId, MatchInfo>,
  constructions: HashMap<AstId, ConstructionInfo>,
  current_return: Option<Type>,
  next_var: usize,
  inference_vars: Vec<TvRef>,
}

impl Checker {
  fn new(library: &Library) -> Result<Self, TypeError> {
    let mut checker = Self::empty();
    checker.insert_type(&option_type_spec())?;
    for type_ in library.types() {
      checker.insert_custom_type(type_)?;
    }
    for builtin in library.builtins() {
      let scheme = checker.scheme_from_builtin(&builtin.spec().signature)?;
      checker.schemes.insert(
        (
          builtin.spec().module.to_string(),
          builtin.spec().name.to_string(),
        ),
        scheme,
      );
    }
    Ok(checker)
  }

  fn empty() -> Self {
    Self {
      schemes: HashMap::new(),
      types: HashMap::new(),
      field_accesses: HashMap::new(),
      matches: HashMap::new(),
      constructions: HashMap::new(),
      current_return: None,
      next_var: 0,
      inference_vars: Vec::new(),
    }
  }

  fn insert_custom_type(&mut self, type_: &CustomTypeSpec) -> Result<(), TypeError> {
    if is_reserved_type_constructor(type_.name) {
      return Err(TypeError::new(format!(
        "`{}` is a reserved type constructor name",
        type_.name
      )));
    }
    self.insert_type(type_)
  }

  fn insert_type(&mut self, type_: &CustomTypeSpec) -> Result<(), TypeError> {
    let name = QualifiedTypeName::new(type_.module, type_.name);
    if self.types.contains_key(&name) {
      return Err(TypeError::new(format!("duplicate type `{name}`")));
    }
    let user_type = match &type_.kind {
      CustomTypeKind::Struct { fields } => UserType::Struct(StructAst {
        name: type_.name.to_string(),
        fields: fields
          .iter()
          .map(|field| (field.name.to_string(), type_ast_from_signature(&field.ty)))
          .collect(),
      }),
      CustomTypeKind::Enum { variants } => UserType::Enum(EnumAst {
        name: type_.name.to_string(),
        variants: variants
          .iter()
          .map(|variant| EnumVariant {
            name: variant.name.to_string(),
            fields: variant
              .fields
              .iter()
              .map(|field| (field.name.to_string(), type_ast_from_signature(&field.ty)))
              .collect(),
          })
          .collect(),
      }),
    };
    self.types.insert(name, user_type);
    Ok(())
  }

  fn check(mut self, asts: &[AST]) -> Result<TypecheckInfo, TypeError> {
    for ast in asts {
      let (name, user_type) = match &ast.kind {
        ASTKind::DefineStruct(struct_) => (&struct_.name, UserType::Struct(struct_.clone())),
        ASTKind::DefineEnum(enum_) => (&enum_.name, UserType::Enum(enum_.clone())),
        _ => continue,
      };
      if is_reserved_type_constructor(name) {
        return Err(
          TypeError::new(format!("`{name}` is a reserved type constructor name"))
            .at(ast.span.clone()),
        );
      }
      let type_name = QualifiedTypeName::source(name.clone());
      if self.types.contains_key(&type_name) {
        return Err(TypeError::new(format!("duplicate type `{type_name}`")).at(ast.span.clone()));
      }
      self.types.insert(type_name, user_type);
    }

    for ast in asts {
      match &ast.kind {
        ASTKind::DefineStruct(struct_) => {
          self.validate_struct(struct_).map_err(|error| {
            error
              .context(format!("in struct `{}`", struct_.name))
              .at(ast.span.clone())
          })?;
        }
        ASTKind::DefineEnum(enum_) => {
          self.validate_enum(enum_).map_err(|error| {
            error
              .context(format!("in enum `{}`", enum_.name))
              .at(ast.span.clone())
          })?;
        }
        _ => {}
      }
    }

    for ast in asts {
      let ASTKind::DefineFn(function) = &ast.kind else {
        if matches!(ast.kind, ASTKind::DefineStruct(_) | ASTKind::DefineEnum(_)) {
          continue;
        }
        return Err(
          TypeError::new("only function, struct, and enum definitions are allowed at top level")
            .at(ast.span.clone()),
        );
      };
      let key = ("main".to_string(), function.name.name.clone());
      if self.schemes.contains_key(&key) {
        return Err(
          TypeError::new(format!("duplicate function `main::{}`", function.name))
            .at(ast.span.clone()),
        );
      }
      let (scheme, _) = self
        .declared_scheme(function, &HashMap::new())
        .map_err(|error| error.at(ast.span.clone()))?;
      self.schemes.insert(key, scheme);
    }

    for ast in asts {
      if let ASTKind::DefineFn(function) = &ast.kind {
        let scheme = self.schemes[&("main".to_string(), function.name.name.clone())].clone();
        let vars = rigid_vars_by_name(&scheme.quantified);
        self
          .check_function(function, &scheme, Env::new(), vars, true)
          .map_err(|error| {
            error
              .context(format!("in function `{}`", function.name))
              .at(ast.span.clone())
          })?;
      }
    }
    let mut signatures = BTreeMap::<_, BTreeMap<_, _>>::new();
    for ((module, name), scheme) in self.schemes {
      signatures
        .entry(module)
        .or_default()
        .insert(name, scheme.signature());
    }
    Ok(TypecheckInfo {
      signatures,
      field_accesses: self.field_accesses,
      matches: self.matches,
      constructions: self.constructions,
    })
  }

  fn validate_struct(&self, struct_: &StructAst) -> Result<(), TypeError> {
    let mut seen = HashSet::new();
    for (field, ty) in &struct_.fields {
      if !seen.insert(field) {
        return Err(TypeError::new(format!("duplicate field `{field}`")));
      }
      self.resolve_type(ty, &HashMap::new())?;
    }
    Ok(())
  }

  fn validate_enum(&self, enum_: &EnumAst) -> Result<(), TypeError> {
    let mut seen_variants = HashSet::new();
    for variant in &enum_.variants {
      if !seen_variants.insert(variant.name.as_str()) {
        return Err(TypeError::new(format!(
          "duplicate variant `{}`",
          variant.name
        )));
      }
      self.validate_enum_variant(enum_, variant)?;
    }
    Ok(())
  }

  fn validate_enum_variant(&self, enum_: &EnumAst, variant: &EnumVariant) -> Result<(), TypeError> {
    let mut seen_fields = HashSet::new();
    for (field, ty) in &variant.fields {
      if !seen_fields.insert(field) {
        return Err(TypeError::new(format!(
          "duplicate field `{field}` in variant `{}::{}`",
          enum_.name, variant.name
        )));
      }
      self.resolve_type(ty, &HashMap::new())?;
    }
    Ok(())
  }

  fn struct_def(&self, name: &QualifiedTypeName) -> Result<StructAst, TypeError> {
    match self.types.get(name) {
      Some(UserType::Struct(struct_)) => Ok(struct_.clone()),
      _ => Err(TypeError::new(format!("unknown struct `{name}`"))),
    }
  }

  fn enum_def(&self, name: &QualifiedTypeName) -> Result<EnumAst, TypeError> {
    match self.types.get(name) {
      Some(UserType::Enum(enum_)) => Ok(enum_.clone()),
      _ => Err(TypeError::new(format!("unknown enum `{name}`"))),
    }
  }

  fn check_function(
    &mut self,
    function: &Function,
    scheme: &FnScheme,
    mut env: Env,
    type_vars: TypeVars,
    top_level: bool,
  ) -> Result<(), TypeError> {
    let previous_return = self.current_return.replace(scheme.ret.clone());
    let result = (|| {
      let checkpoint = self.inference_vars.len();
      let mut seen = HashSet::new();
      for ((name, annotation), ty) in function.params.iter().zip(&scheme.params) {
        if annotation.is_none() && top_level {
          return Err(TypeError::new(format!(
            "parameter `{name}` requires a type annotation"
          )));
        }
        if !seen.insert(name.as_str()) {
          return Err(TypeError::new(format!("duplicate parameter `{name}`")));
        }
        env.insert(name.binding, Binding::Mono(ty.clone()));
      }

      let inferred = self.infer_sequence(&mut env, &type_vars, &function.code)?;
      if !matches!(prune(&scheme.ret), Type::Void) {
        self.unify(inferred, scheme.ret.clone()).map_err(|error| {
          let span = function
            .code
            .last()
            .map(|expression| expression.span.clone())
            .unwrap_or_default();
          error.at(span)
        })?;
      }
      self.reject_unresolved(checkpoint)
    })();
    self.current_return = previous_return;
    result
  }

  fn infer_sequence(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    expressions: &[AST],
  ) -> Result<Type, TypeError> {
    let mut result = Type::Void;
    let mut index = 0;
    while index < expressions.len() {
      if matches!(expressions[index].kind, ASTKind::DefineFn(_)) {
        let end = nested_function_group_end(expressions, index);
        result = self.infer_nested_function_group(env, type_vars, &expressions[index..end])?;
        index = end;
      } else {
        result = self.infer(env, type_vars, &expressions[index])?;
        index += 1;
      }
    }
    Ok(result)
  }

  fn infer_nested_function_group(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    definitions: &[AST],
  ) -> Result<Type, TypeError> {
    let mut declared = Vec::with_capacity(definitions.len());
    let mut group_env = env.clone();
    for definition in definitions {
      let ASTKind::DefineFn(function) = &definition.kind else {
        unreachable!("nested function groups contain only function definitions");
      };
      let (scheme, nested_type_vars) = self
        .declared_scheme(function, type_vars)
        .map_err(|error| error.at(definition.span.clone()))?;
      group_env.insert(function.name.binding, Binding::PolyFn(scheme.clone()));
      declared.push((function, definition, scheme, nested_type_vars));
    }

    let mut result = Type::Void;
    for (function, definition, scheme, nested_type_vars) in &declared {
      self
        .check_function(
          function,
          scheme,
          group_env.clone(),
          nested_type_vars.clone(),
          false,
        )
        .map_err(|error| {
          error
            .context(format!("in nested function `{}`", function.name))
            .at(definition.span.clone())
        })?;

      let checkpoint = self.inference_vars.len();
      let instantiated = self.instantiate(scheme, Some(format!("function `{}`", function.name)));
      self.inference_vars.truncate(checkpoint);
      result = Type::fn_scheme_type(instantiated);
    }

    for (function, _, scheme, _) in declared {
      env.insert(function.name.binding, Binding::PolyFn(scheme));
    }
    Ok(result)
  }

  fn infer(&mut self, env: &mut Env, type_vars: &TypeVars, ast: &AST) -> Result<Type, TypeError> {
    self
      .infer_unlocated(env, type_vars, ast)
      .map_err(|error| error.at(ast.span.clone()))
  }

  fn infer_unlocated(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    ast: &AST,
  ) -> Result<Type, TypeError> {
    match &ast.kind {
      ASTKind::Int(_) => Ok(Type::Int),
      ASTKind::Float(_) => Ok(Type::Float),
      ASTKind::String(_) => Ok(Type::String),
      ASTKind::Bool(_) => Ok(Type::Bool),
      ASTKind::Variable(name) => self.resolve_bare(env, name),
      ASTKind::FunctionRef(module, name) => self.resolve_scheme(module, name),
      ASTKind::Let(name, annotation, expression)
      | ASTKind::Shd(name, annotation, expression)
      | ASTKind::Assign(name, annotation, expression) => {
        let inferred = self.infer(env, type_vars, expression)?;
        if let Some(annotation) = annotation {
          let expected = self.resolve_type(annotation, type_vars)?;
          self
            .unify(inferred.clone(), expected)
            .map_err(|error| error.at(expression.span.clone()))?;
        }
        let binding = if let ASTKind::DefineFn(function) = &expression.kind {
          env
            .get(&function.name.binding)
            .cloned()
            .ok_or_else(|| TypeError::new("nested function was not bound after checking"))?
        } else {
          Binding::Mono(inferred.clone())
        };
        // `=` reuses an existing binding, so the new type must match the
        // existing one. `let` and `shd` introduce fresh bindings (new binding
        // ids that are never already in `env`), so this check only fires for
        // assignments. This also covers the loop case: a `=` inside a `for`
        // body sees the pre-loop type in `env` (the body env is cloned from
        // it), so an incompatible reassignment is rejected regardless of loop
        // depth.
        if let Some(existing) = env.get(&name.binding) {
          if !bindings_compatible(&binding, existing) {
            return Err(TypeError::new(
              "`=` cannot change the type of an existing binding; use `shd` to shadow with a new type",
            ));
          }
        }
        env.insert(name.binding, binding);
        Ok(inferred)
      }
      ASTKind::DefineFn(_) => {
        self.infer_nested_function_group(env, type_vars, std::slice::from_ref(ast))
      }
      ASTKind::Call(callee, args) => {
        let callee_type = self.infer(env, type_vars, callee)?;
        let arg_types = args
          .iter()
          .map(|arg| self.infer(env, type_vars, arg))
          .collect::<Result<Vec<_>, _>>()?;
        let ret = self.fresh(Some("dynamic call result".to_string()), Vec::new());
        self
          .unify(callee_type, Type::fixed_fn(arg_types, ret.clone()))
          .map_err(|error| error.at(callee.span.clone()))?;
        Ok(ret)
      }
      ASTKind::CallFixed(identifier, args) => {
        self.infer_fixed_call(env, type_vars, identifier, args)
      }
      ASTKind::New { path, fields } => self.infer_new(env, type_vars, ast.id(), path, fields),
      ASTKind::NewTuple(elements) => {
        if elements.len() < 2 {
          return Err(
            TypeError::new(format!(
              "tuple constructor requires at least two elements, got {}",
              elements.len()
            ))
            .at(ast.span.clone()),
          );
        }
        let mut types = Vec::with_capacity(elements.len());
        for element in elements {
          types.push(self.infer(env, type_vars, element)?);
        }
        Ok(Type::Tuple(types))
      }
      ASTKind::FieldAccess(receiver, field) => {
        let receiver = self.infer(env, type_vars, receiver)?;
        self.field_type(ast.id(), receiver, field)
      }
      ASTKind::Match(scrutinee, arms) => {
        self.infer_match(env, type_vars, ast.id(), scrutinee, arms)
      }
      ASTKind::If(condition, then_branch, else_branch) => {
        let condition_type = self.infer(env, type_vars, condition)?;
        self
          .unify(condition_type, Type::Bool)
          .map_err(|error| error.at(condition.span.clone()))?;
        let mut then_env = env.clone();
        let then_type = self.infer(&mut then_env, type_vars, then_branch)?;
        let result_type = match else_branch {
          Some(else_branch) => {
            let mut else_env = env.clone();
            let else_type = self.infer(&mut else_env, type_vars, else_branch)?;
            let result_type = match (prune(&then_type), prune(&else_type)) {
              (Type::Diverges, other) => other,
              (other, Type::Diverges) => other,
              _ => {
                self
                  .unify(then_type.clone(), else_type)
                  .map_err(|error| error.at(else_branch.span.clone()))?;
                then_type
              }
            };
            *env = intersect_compatible_bindings(then_env, &else_env);
            result_type
          }
          None => {
            // No `else` branch: the `if` produces no value, so the result
            // is `Void`. The missing branch leaves the environment
            // unchanged, so intersect the then-branch env with the original
            // outer env: this drops branch-local fresh bindings (`let` /
            // `shd`) while keeping `=` assignments of outer bindings that
            // remain type-compatible.
            *env = intersect_compatible_bindings(then_env, env);
            Type::Void
          }
        };
        Ok(result_type)
      }
      ASTKind::Block(body) => self.infer_sequence(env, type_vars, body),
      ASTKind::Return(value) => {
        let expected = self
          .current_return
          .clone()
          .ok_or_else(|| TypeError::new("`return` is only allowed inside a function"))?;
        let actual = match value {
          Some(value) => self.infer(env, type_vars, value)?,
          None => Type::Void,
        };
        self
          .unify(actual, expected.clone())
          .map_err(|error| error.context("return value must match the function return type"))?;
        Ok(Type::Diverges)
      }
      ASTKind::And(operands) | ASTKind::Or(operands) => {
        for operand in operands {
          let operand_type = self.infer(env, type_vars, operand)?;
          self
            .unify(operand_type, Type::Bool)
            .map_err(|error| error.at(operand.span.clone()))?;
        }
        Ok(Type::Bool)
      }
      ASTKind::For(name, iterable, body) => {
        let item_type = self.fresh(Some(format!("item `{name}`")), Vec::new());
        let iterable_type = self.infer(env, type_vars, iterable)?;
        self
          .unify(iterable_type, Type::List(Box::new(item_type.clone())))
          .map_err(|error| error.at(iterable.span.clone()))?;
        let mut body_env = env.clone();
        body_env.insert(name.binding, Binding::Mono(item_type));
        let body_result = self.infer_sequence(&mut body_env, type_vars, body);
        body_result?;
        // A loop runs zero or more times, so a binding that is reassigned
        // with `=` inside the body must keep a type compatible with its
        // pre-loop type to remain usable afterward; intersect the body env
        // back into the outer env so the loop variable and branch-local
        // fresh bindings (`let`/`shd`) are dropped after the loop while
        // same-type `=` assignments survive.
        let merged = intersect_compatible_bindings(body_env, env);
        *env = merged;
        Ok(Type::Void)
      }
      ASTKind::PartialApply(_, _) => Err(TypeError::new(
        "internal transformed AST reached the source typechecker",
      )),
      ASTKind::DefineStruct(_) => Err(TypeError::new(
        "struct definitions are only allowed at top level",
      )),
      ASTKind::DefineEnum(_) => Err(TypeError::new(
        "enum definitions are only allowed at top level",
      )),
    }
  }

  /// Typecheck a `new` construction form and record its resolution in
  /// [`TypecheckInfo::constructions`].
  ///
  /// The `path` has one to three `::`-separated segments:
  ///
  ///   `[T]`         -> source struct `main::T`
  ///   `[T, V]`       -> source enum `main::T` variant `V`, or (if that fails)
  ///                     a library struct `T::V`
  ///   `[M, T, V]`    -> library enum `M::T` variant `V`
  fn infer_new(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    ast_id: AstId,
    path: &[String],
    fields: &[(String, AST)],
  ) -> Result<Type, TypeError> {
    match path {
      [name, variant] if name == OPTION_NAME => {
        return self.infer_option(env, type_vars, ast_id, variant, fields);
      }
      [module, name, variant] if module == OPTION_MODULE && name == OPTION_NAME => {
        return self.infer_option(env, type_vars, ast_id, variant, fields);
      }
      _ => {}
    }
    match path.len() {
      1 => {
        let type_name = QualifiedTypeName::source(path[0].clone());
        let struct_ = self.struct_def(&type_name)?;
        self.check_construction_fields(
          env,
          type_vars,
          type_vars,
          type_name.to_string(),
          &struct_.fields,
          fields,
        )?;
        self
          .constructions
          .insert(ast_id, ConstructionInfo::Struct(type_name.clone()));
        Ok(Type::Struct(type_name))
      }
      2 => {
        // Ambiguous between a source enum variant `main::path[0]::path[1]`
        // and a library struct `path[0]::path[1]`. Resolve with source-enum
        // precedence: if `main::path[0]` is an enum, a matching variant wins;
        // otherwise fall back to a library struct. When the source enum exists
        // but lacks the variant, prefer the "unknown variant" error over the
        // "unknown struct" error (unless a library struct actually matches).
        let source_enum = QualifiedTypeName::source(path[0].clone());
        if let Ok(enum_) = self.enum_def(&source_enum) {
          if let Some(variant) = enum_.variants.iter().find(|v| v.name == path[1]) {
            let variant = variant.clone();
            self.check_construction_fields(
              env,
              type_vars,
              type_vars,
              format!("{source_enum}::{}", variant.name),
              &variant.fields,
              fields,
            )?;
            self.constructions.insert(
              ast_id,
              ConstructionInfo::Enum {
                type_name: source_enum.clone(),
                variant: variant.name.clone(),
              },
            );
            return Ok(Type::Enum(source_enum));
          }
        }
        let host_struct = QualifiedTypeName::new(path[0].clone(), path[1].clone());
        match self.struct_def(&host_struct) {
          Ok(struct_) => {
            self.check_construction_fields(
              env,
              type_vars,
              type_vars,
              host_struct.to_string(),
              &struct_.fields,
              fields,
            )?;
            self
              .constructions
              .insert(ast_id, ConstructionInfo::Struct(host_struct.clone()));
            Ok(Type::Struct(host_struct))
          }
          Err(_) if self.types.contains_key(&source_enum) => Err(TypeError::new(format!(
            "unknown variant `{}` for enum `{source_enum}`",
            path[1]
          ))),
          Err(other) => Err(other),
        }
      }
      3 => {
        let type_name = QualifiedTypeName::new(path[0].clone(), path[1].clone());
        let enum_ = self.enum_def(&type_name)?;
        let variant = enum_
          .variants
          .iter()
          .find(|candidate| candidate.name == path[2])
          .ok_or_else(|| {
            TypeError::new(format!(
              "unknown variant `{}` for enum `{type_name}`",
              path[2]
            ))
          })?
          .clone();
        self.check_construction_fields(
          env,
          type_vars,
          type_vars,
          format!("{type_name}::{}", variant.name),
          &variant.fields,
          fields,
        )?;
        self.constructions.insert(
          ast_id,
          ConstructionInfo::Enum {
            type_name: type_name.clone(),
            variant: variant.name.clone(),
          },
        );
        Ok(Type::Enum(type_name))
      }
      _ => Err(TypeError::new(format!(
        "type path `{}` has too many segments",
        path.join("::")
      ))),
    }
  }

  fn infer_option(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    ast_id: AstId,
    variant_name: &str,
    fields: &[(String, AST)],
  ) -> Result<Type, TypeError> {
    let type_name = QualifiedTypeName::new(OPTION_MODULE, OPTION_NAME);
    let definition = self.enum_def(&type_name)?;
    let variant = definition
      .variants
      .iter()
      .find(|variant| variant.name == variant_name)
      .ok_or_else(|| TypeError::new(format!("unknown Option variant `{variant_name}`")))?;
    let Type::Var(payload) = self.fresh(Some("Option payload".to_string()), vec![]) else {
      unreachable!()
    };
    let field_type_vars = HashMap::from([(OPTION_PAYLOAD.to_string(), payload.clone())]);
    self.check_construction_fields(
      env,
      type_vars,
      &field_type_vars,
      format!("Option::{variant_name}"),
      &variant.fields,
      fields,
    )?;
    self.constructions.insert(
      ast_id,
      ConstructionInfo::Enum {
        type_name,
        variant: variant.name.clone(),
      },
    );
    Ok(Type::Option(Box::new(Type::Var(payload))))
  }

  /// Validate the field initializers of a `new` construction against the
  /// declared fields. `label` is used in error messages, e.g. `Foo` for a
  /// struct or `Foo::Some` for an enum variant. Resolve type annotations in
  /// initializers in the caller's scope, not the scope of the declared fields.
  fn check_construction_fields(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    field_type_vars: &TypeVars,
    label: String,
    declared: &[(String, TypeAst)],
    provided: &[(String, AST)],
  ) -> Result<(), TypeError> {
    let mut seen = HashSet::new();
    for (field, expr) in provided {
      if !seen.insert(field.as_str()) {
        return Err(TypeError::new(format!(
          "duplicate initializer for field `{field}`"
        )));
      }
      let expected = declared
        .iter()
        .find(|(name, _)| name == field)
        .ok_or_else(|| TypeError::new(format!("unknown field `{field}` for `{label}`")))?;
      let actual = self.infer(env, type_vars, expr)?;
      let expected = self.resolve_type(&expected.1, field_type_vars)?;
      self.unify(actual, expected).map_err(|error| {
        error
          .at(expr.span.clone())
          .context(format!("while checking field `{field}` of `{label}`"))
      })?;
    }
    for (field, _) in declared {
      if !seen.contains(field.as_str()) {
        return Err(TypeError::new(format!(
          "missing initializer for field `{field}` of `{label}`"
        )));
      }
    }
    Ok(())
  }

  fn infer_match(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    match_id: AstId,
    scrutinee: &AST,
    arms: &[MatchArm],
  ) -> Result<Type, TypeError> {
    let scrutinee_type = self.infer(env, type_vars, scrutinee)?;
    let (enum_name, variant_type_vars) = match prune(&scrutinee_type) {
      Type::Enum(name) => (name, TypeVars::new()),
      Type::Option(item) => {
        let payload = Rc::new(RefCell::new(TypeVar::Link(*item)));
        (
          QualifiedTypeName::new(OPTION_MODULE, OPTION_NAME),
          HashMap::from([(OPTION_PAYLOAD.to_string(), payload)]),
        )
      }
      other => {
        return Err(TypeError::new(format!(
          "match expected an enum, got `{}`",
          display_type(&other)
        )))
      }
    };
    let enum_ = self.enum_def(&enum_name)?;

    let mut seen_variants = HashSet::new();
    let mut seen_default = false;
    let mut result: Option<Type> = None;
    let mut arm_infos = Vec::with_capacity(arms.len());
    // Collect each arm's environment so we can intersect them afterward: a
    // binding survives after the match only if every arm gives it a compatible
    // type. This mirrors `if` and makes `shd` inside an arm (including type
    // changes, when all arms agree) sound.
    let mut arm_envs: Vec<Env> = Vec::with_capacity(arms.len());

    for (arm_index, arm) in arms.iter().enumerate() {
      let mut arm_env = env.clone();
      match &arm.pattern {
        MatchPattern::Variant { variant, fields } => {
          if seen_default {
            return Err(
              TypeError::new("variant match arm after default arm is unreachable")
                .at(arm.body.span.clone()),
            );
          }
          let (variant_index, variant_def) = enum_
            .variants
            .iter()
            .enumerate()
            .find(|(_, candidate)| candidate.name == *variant)
            .ok_or_else(|| {
              TypeError::new(format!(
                "unknown variant `{variant}` for enum `{enum_name}`"
              ))
            })?;
          if !seen_variants.insert(variant.as_str()) {
            return Err(TypeError::new(format!(
              "duplicate match arm for variant `{enum_name}::{variant}`"
            )));
          }
          let mut seen_fields = HashSet::new();
          let mut field_indices = Vec::with_capacity(fields.len());
          for binding in fields {
            if !seen_fields.insert(binding.as_str()) {
              return Err(TypeError::new(format!(
                "duplicate match binding for field `{}` in `{enum_name}::{variant}`",
                binding.as_str()
              )));
            }
            let (field_index, (_, field_type)) = variant_def
              .fields
              .iter()
              .enumerate()
              .find(|(_, (field, _))| field == binding.as_str())
              .ok_or_else(|| {
                TypeError::new(format!(
                  "variant `{enum_name}::{variant}` has no field `{}`",
                  binding.as_str()
                ))
              })?;
            let field_index = u16::try_from(field_index).map_err(|_| {
              TypeError::new(format!(
                "variant `{enum_name}::{variant}` has too many fields"
              ))
            })?;
            let field_type = self.resolve_type(field_type, &variant_type_vars)?;
            arm_env.insert(binding.binding, Binding::Mono(field_type));
            field_indices.push(field_index);
          }
          let variant_index = u16::try_from(variant_index)
            .map_err(|_| TypeError::new(format!("enum `{enum_name}` has too many variants")))?;
          arm_infos.push(MatchArmInfo::Variant {
            variant_index,
            field_indices,
          });
        }
        MatchPattern::Default => {
          if seen_default {
            return Err(TypeError::new("duplicate default match arm"));
          }
          seen_default = true;
          if arm_index + 1 != arms.len() {
            return Err(TypeError::new("default match arm must be last"));
          }
          arm_infos.push(MatchArmInfo::Default);
        }
      }

      let arm_type = self.infer(&mut arm_env, type_vars, &arm.body)?;
      arm_envs.push(arm_env);
      result = match result {
        None => Some(arm_type),
        Some(previous) => match (prune(&previous), prune(&arm_type)) {
          (Type::Diverges, other) => Some(other),
          (other, Type::Diverges) => Some(other),
          _ => {
            self
              .unify(arm_type, previous.clone())
              .map_err(|error| error.at(arm.body.span.clone()))?;
            Some(previous)
          }
        },
      };
    }

    *env = arm_envs
      .into_iter()
      .reduce(|acc, next| intersect_compatible_bindings(acc, &next))
      .unwrap_or_default();

    if !seen_default && seen_variants.len() != enum_.variants.len() {
      return Err(TypeError::new(format!(
        "non-exhaustive match on enum `{enum_name}`"
      )));
    }

    self.matches.insert(match_id, MatchInfo { arms: arm_infos });

    result.ok_or_else(|| TypeError::new("match must have at least one arm"))
  }

  fn field_type(&mut self, access: AstId, receiver: Type, field: &str) -> Result<Type, TypeError> {
    match prune(&receiver) {
      Type::Struct(name) => {
        let struct_ = self.struct_def(&name)?;
        let (field_index, ty) = struct_
          .fields
          .iter()
          .enumerate()
          .find(|(_, (name, _))| name == field)
          .map(|(index, (_, ty))| (index, ty.clone()))
          .ok_or_else(|| TypeError::new(format!("struct `{name}` has no field `{field}`")))?;
        let field_index = u16::try_from(field_index)
          .map_err(|_| TypeError::new(format!("struct `{name}` has too many fields")))?;
        let field_type = self.resolve_type(&ty, &HashMap::new())?;
        self.field_accesses.insert(
          access,
          FieldAccessInfo {
            receiver: ReceiverKind::Struct(name),
            field_index,
          },
        );
        Ok(field_type)
      }
      Type::Tuple(elements) => {
        let index: usize = field.parse().map_err(|_| {
          TypeError::new(format!(
            "tuple field access requires a numeric index, got `{field}`"
          ))
        })?;
        let field_index =
          u16::try_from(index).map_err(|_| TypeError::new("tuple index too large"))?;
        let element_type = elements.get(index).cloned().ok_or_else(|| {
          TypeError::new(format!(
            "tuple index {index} out of range (tuple has {} elements)",
            elements.len()
          ))
        })?;
        self.field_accesses.insert(
          access,
          FieldAccessInfo {
            receiver: ReceiverKind::Tuple,
            field_index,
          },
        );
        Ok(element_type)
      }
      other => Err(TypeError::new(format!(
        "field access expected a struct or tuple, got `{}`",
        display_type(&other)
      ))),
    }
  }

  fn infer_fixed_call(
    &mut self,
    env: &mut Env,
    type_vars: &TypeVars,
    identifier: &Identifier,
    args: &[AST],
  ) -> Result<Type, TypeError> {
    let (module, name) = match identifier {
      Identifier::Qualified(module, name) => (module, name),
      Identifier::Bare(name) => {
        return Err(TypeError::new(format!("unknown function `{name}`")));
      }
    };
    let label = format!("{module}::{name}");
    let scheme = self.schemes.get(&(module.clone(), name.clone())).cloned();
    let Some(scheme) = scheme else {
      return Err(TypeError::new(format!("unknown function `{label}`")));
    };

    let instantiated = self.instantiate(&scheme, Some(format!("call to `{label}`")));
    let minimum = instantiated.params.len();
    if (instantiated.rest.is_none() && args.len() != minimum)
      || (instantiated.rest.is_some() && args.len() < minimum)
    {
      let expected = if instantiated.rest.is_some() {
        format!("at least {minimum}")
      } else {
        minimum.to_string()
      };
      return Err(TypeError::new(format!(
        "call to `{label}` expects {expected} arguments, got {}",
        args.len()
      )));
    }
    for (index, arg) in args.iter().enumerate() {
      let actual = self.infer(env, type_vars, arg).map_err(|error| {
        error.context(format!(
          "while checking argument {} of call to `{label}`",
          index + 1
        ))
      })?;
      let expected = instantiated
        .params
        .get(index)
        .cloned()
        .or_else(|| instantiated.rest.clone())
        .expect("arity was checked");
      self.unify(actual, expected).map_err(|error| {
        error.at(arg.span.clone()).context(format!(
          "while checking argument {} of call to `{label}`",
          index + 1
        ))
      })?;
    }
    Ok(instantiated.ret)
  }

  fn resolve_bare(&mut self, env: &Env, name: &ResolvedName) -> Result<Type, TypeError> {
    let binding = env
      .get(&name.binding)
      .cloned()
      .ok_or_else(|| TypeError::new(format!("Unknown name `{name}`")))?;
    self.instantiate_binding(binding, Some(format!("variable `{name}`")))
  }

  fn resolve_scheme(&mut self, module: &str, name: &str) -> Result<Type, TypeError> {
    let scheme = self
      .schemes
      .get(&(module.to_string(), name.to_string()))
      .cloned()
      .ok_or_else(|| TypeError::new(format!("unknown function `{module}::{name}`")))?;
    let instantiated = self.instantiate(&scheme, Some(format!("function `{module}::{name}`")));
    Ok(Type::fn_scheme_type(instantiated))
  }

  fn declared_scheme(
    &mut self,
    function: &Function,
    enclosing: &TypeVars,
  ) -> Result<(FnScheme, TypeVars), TypeError> {
    let mut names = HashSet::new();
    for (_, annotation) in &function.params {
      let annotation = annotation.as_ref().ok_or_else(|| {
        TypeError::new(format!(
          "parameter requires a type annotation in `{}`",
          function.name
        ))
      })?;
      self.collect_type_vars(annotation, &mut names)?;
    }
    if let Some(ret) = &function.return_type {
      self.collect_type_vars(ret, &mut names)?;
    }

    let own_names: HashSet<String> = names
      .iter()
      .filter(|name| !enclosing.contains_key(*name))
      .cloned()
      .collect();
    let mut declared_bounds: HashMap<String, Vec<Trait>> = HashMap::new();
    for bound in &function.bounds {
      if !own_names.contains(&bound.var) {
        let reason = if enclosing.contains_key(&bound.var) {
          "cannot add bounds to an enclosing type variable"
        } else {
          "bound variable does not appear in the function signature"
        };
        return Err(TypeError::new(format!("{}: `{}`", reason, bound.var)));
      }
      let traits = declared_bounds.entry(bound.var.clone()).or_default();
      for name in &bound.traits {
        let trait_ = parse_trait(name)?;
        if !traits.contains(&trait_) {
          traits.push(trait_);
        }
      }
    }

    let mut vars = enclosing.clone();
    let mut quantified = Vec::new();
    let mut own_sorted: Vec<_> = own_names.into_iter().collect();
    own_sorted.sort();
    for name in own_sorted {
      let var = Rc::new(RefCell::new(TypeVar::Rigid {
        name: name.clone(),
        bounds: declared_bounds.remove(&name).unwrap_or_default(),
      }));
      vars.insert(name, var.clone());
      quantified.push(var);
    }

    let params = function
      .params
      .iter()
      .map(|(_, annotation)| self.resolve_type(annotation.as_ref().unwrap(), &vars))
      .collect::<Result<Vec<_>, _>>()?;
    let ret = function
      .return_type
      .as_ref()
      .map(|annotation| self.resolve_type(annotation, &vars))
      .transpose()?
      .unwrap_or(Type::Void);
    Ok((
      FnScheme {
        params,
        rest: None,
        ret,
        quantified,
      },
      vars,
    ))
  }

  fn scheme_from_builtin(&mut self, signature: &FunctionSignature) -> Result<FnScheme, TypeError> {
    let mut vars = HashMap::new();
    let mut quantified = Vec::new();
    for (name, bounds) in &signature.type_vars {
      let var = Rc::new(RefCell::new(TypeVar::Rigid {
        name: name.clone(),
        bounds: bounds.clone(),
      }));
      vars.insert(name.clone(), var.clone());
      quantified.push(var);
    }
    Ok(FnScheme {
      params: signature
        .params
        .iter()
        .map(|ty| type_from_signature(ty, &vars, &self.types))
        .collect::<Result<Vec<_>, _>>()?,
      rest: signature
        .rest
        .as_ref()
        .map(|ty| type_from_signature(ty, &vars, &self.types))
        .transpose()?,
      ret: type_from_signature(&signature.ret, &vars, &self.types)?,
      quantified,
    })
  }

  fn instantiate(&mut self, scheme: &FnScheme, origin: Option<String>) -> FnScheme {
    let mut replacements = HashMap::new();
    for quantified in &scheme.quantified {
      let (name, bounds) = match &*quantified.borrow() {
        TypeVar::Rigid { name, bounds } => (name.clone(), bounds.clone()),
        _ => unreachable!("schemes quantify rigid variables"),
      };
      replacements.insert(
        Rc::as_ptr(quantified) as usize,
        self.fresh(origin.clone().or(Some(name)), bounds),
      );
    }
    FnScheme {
      params: scheme
        .params
        .iter()
        .map(|ty| replace_quantified(ty, &replacements))
        .collect(),
      rest: scheme
        .rest
        .as_ref()
        .map(|ty| replace_quantified(ty, &replacements)),
      ret: replace_quantified(&scheme.ret, &replacements),
      quantified: Vec::new(),
    }
  }

  fn instantiate_binding(
    &mut self,
    binding: Binding,
    origin: Option<String>,
  ) -> Result<Type, TypeError> {
    match binding {
      Binding::Mono(ty) => Ok(ty),
      Binding::PolyFn(scheme) => {
        let scheme = self.instantiate(&scheme, origin);
        Ok(Type::fn_scheme_type(scheme))
      }
    }
  }

  fn fresh(&mut self, origin: Option<String>, bounds: Vec<Trait>) -> Type {
    let var = Rc::new(RefCell::new(TypeVar::Unbound {
      id: self.next_var,
      bounds,
      origin,
    }));
    self.next_var += 1;
    self.inference_vars.push(var.clone());
    Type::Var(var)
  }

  fn unify(&mut self, left: Type, right: Type) -> Result<(), TypeError> {
    let left = prune(&left);
    let right = prune(&right);
    match (left, right) {
      (Type::Int, Type::Int)
      | (Type::Float, Type::Float)
      | (Type::String, Type::String)
      | (Type::Bool, Type::Bool)
      | (Type::Void, Type::Void) => Ok(()),
      (Type::Diverges, _) | (_, Type::Diverges) => Ok(()),
      (Type::Struct(a), Type::Struct(b)) if a == b => Ok(()),
      (Type::Enum(a), Type::Enum(b)) if a == b => Ok(()),
      (Type::Cell(a), Type::Cell(b))
      | (Type::List(a), Type::List(b))
      | (Type::Option(a), Type::Option(b)) => self.unify(*a, *b),
      (Type::Tuple(a), Type::Tuple(b)) => {
        if a.len() != b.len() {
          return Err(TypeError::new(format!(
            "expected a tuple of {} elements, got one of {} elements",
            a.len(),
            b.len()
          )));
        }
        for (a, b) in a.into_iter().zip(b) {
          self.unify(a, b)?;
        }
        Ok(())
      }
      (
        Type::Fn {
          params: a_params,
          rest: a_rest,
          ret: a_ret,
        },
        Type::Fn {
          params: b_params,
          rest: b_rest,
          ret: b_ret,
        },
      ) => {
        self.unify_fn_params(a_params, a_rest, b_params, b_rest)?;
        self.unify(*a_ret, *b_ret)
      }
      (Type::Var(a), Type::Var(b)) if Rc::ptr_eq(&a, &b) => Ok(()),
      (Type::Var(var), ty) => self.bind_var(var, ty),
      (ty, Type::Var(var)) => self.bind_var(var, ty),
      (actual, expected) => Err(TypeError::new(format!(
        "expected `{}`, got `{}`",
        display_type(&expected),
        display_type(&actual)
      ))),
    }
  }

  fn unify_fn_params(
    &mut self,
    a_params: Vec<Type>,
    a_rest: Option<Box<Type>>,
    b_params: Vec<Type>,
    b_rest: Option<Box<Type>>,
  ) -> Result<(), TypeError> {
    match (a_rest, b_rest) {
      (None, None) => {
        if a_params.len() != b_params.len() {
          return Err(TypeError::new(format!(
            "function arity mismatch: expected {}, got {}",
            a_params.len(),
            b_params.len()
          )));
        }
        for (a, b) in a_params.into_iter().zip(b_params) {
          self.unify(a, b)?;
        }
      }
      (Some(a_rest), None) => {
        self.unify_variadic_with_fixed(a_params, *a_rest, b_params)?;
      }
      (None, Some(b_rest)) => {
        self.unify_variadic_with_fixed(b_params, *b_rest, a_params)?;
      }
      (Some(a_rest), Some(b_rest)) => {
        if a_params.len() != b_params.len() {
          return Err(TypeError::new(format!(
            "function arity mismatch: expected at least {}, got at least {}",
            a_params.len(),
            b_params.len()
          )));
        }
        for (a, b) in a_params.into_iter().zip(b_params) {
          self.unify(a, b)?;
        }
        self.unify(*a_rest, *b_rest)?;
      }
    }
    Ok(())
  }

  fn unify_variadic_with_fixed(
    &mut self,
    params: Vec<Type>,
    rest: Type,
    fixed_params: Vec<Type>,
  ) -> Result<(), TypeError> {
    let minimum = params.len();
    if fixed_params.len() < minimum {
      return Err(TypeError::new(format!(
        "function arity mismatch: expected at least {}, got {}",
        minimum,
        fixed_params.len()
      )));
    }
    for (declared, actual) in params.into_iter().zip(fixed_params.iter().cloned()) {
      self.unify(declared, actual)?;
    }
    for actual in fixed_params.into_iter().skip(minimum) {
      self.unify(rest.clone(), actual)?;
    }
    Ok(())
  }

  fn bind_var(&mut self, var: TvRef, ty: Type) -> Result<(), TypeError> {
    let state = var.borrow().clone();
    match state {
      TypeVar::Link(link) => self.unify(link, ty),
      TypeVar::Rigid { name, bounds } => match prune(&ty) {
        Type::Var(other) if Rc::ptr_eq(&var, &other) => Ok(()),
        Type::Var(other) => {
          let other_state = other.borrow().clone();
          match other_state {
            TypeVar::Unbound {
              bounds: required, ..
            } => {
              ensure_bounds_available(&required, &bounds, &name)?;
              *other.borrow_mut() = TypeVar::Link(Type::Var(var));
              Ok(())
            }
            TypeVar::Link(link) => self.bind_var(var, link),
            TypeVar::Rigid {
              name: other_name, ..
            } => Err(TypeError::new(format!(
              "rigid type variable `{name}` does not match `{other_name}`"
            ))),
          }
        }
        concrete => Err(TypeError::new(format!(
          "rigid type variable `{name}` does not match `{}`",
          display_type(&concrete)
        ))),
      },
      TypeVar::Unbound {
        bounds,
        origin: _,
        id: _,
      } => {
        let ty = prune(&ty);
        if occurs(&var, &ty) {
          return Err(TypeError::new(format!(
            "infinite type: `{}` occurs in `{}`",
            display_type(&Type::Var(var)),
            display_type(&ty)
          )));
        }
        if let Type::Var(other) = &ty {
          let other_state = other.borrow().clone();
          match other_state {
            TypeVar::Unbound {
              bounds: other_bounds,
              origin,
              id,
            } => {
              let mut merged = other_bounds;
              for bound in bounds {
                if !merged.contains(&bound) {
                  merged.push(bound);
                }
              }
              *other.borrow_mut() = TypeVar::Unbound {
                id,
                bounds: merged,
                origin,
              };
              *var.borrow_mut() = TypeVar::Link(ty.clone());
              return Ok(());
            }
            TypeVar::Rigid {
              name,
              bounds: available,
            } => ensure_bounds_available(&bounds, &available, &name)?,
            TypeVar::Link(_) => unreachable!("prune chased links"),
          }
        } else {
          for bound in &bounds {
            if !satisfies(&ty, *bound) {
              return Err(TypeError::new(format!(
                "type `{}` does not satisfy trait `{:?}`",
                display_type(&ty),
                bound
              )));
            }
          }
        }
        *var.borrow_mut() = TypeVar::Link(ty);
        Ok(())
      }
    }
  }

  fn reject_unresolved(&self, checkpoint: usize) -> Result<(), TypeError> {
    for var in &self.inference_vars[checkpoint..] {
      if let TypeVar::Unbound { origin, .. } = &*var.borrow() {
        let hint = origin
          .as_ref()
          .map(|origin| format!(" for {origin}"))
          .unwrap_or_default();
        return Err(TypeError::new(format!(
          "type annotation needed: unresolved inference variable{hint}"
        )));
      }
    }
    Ok(())
  }

  fn resolve_type(&self, ast: &TypeAst, vars: &TypeVars) -> Result<Type, TypeError> {
    resolve_type(ast, vars, &self.types)
  }

  fn collect_type_vars(&self, ast: &TypeAst, names: &mut HashSet<String>) -> Result<(), TypeError> {
    collect_type_vars(ast, names, &self.types)
  }
}

fn intersect_compatible_bindings(then_env: Env, else_env: &Env) -> Env {
  then_env
    .into_iter()
    .filter(|(name, then_binding)| {
      else_env
        .get(name)
        .is_some_and(|else_binding| bindings_compatible(then_binding, else_binding))
    })
    .collect()
}

fn nested_function_group_end(expressions: &[AST], start: usize) -> usize {
  let mut names = HashSet::new();
  let mut end = start;
  while let Some(AST {
    kind: ASTKind::DefineFn(function),
    ..
  }) = expressions.get(end)
  {
    if !names.insert(function.name.as_str()) {
      break;
    }
    end += 1;
  }
  end
}

fn bindings_compatible(left: &Binding, right: &Binding) -> bool {
  match (left, right) {
    (Binding::Mono(left), Binding::Mono(right)) => types_equivalent(left, right),
    (Binding::PolyFn(left), Binding::PolyFn(right)) => schemes_equivalent(left, right),
    _ => false,
  }
}

fn schemes_equivalent(left: &FnScheme, right: &FnScheme) -> bool {
  left.params.len() == right.params.len()
    && left
      .params
      .iter()
      .zip(&right.params)
      .all(|(left, right)| types_equivalent(left, right))
    && match (&left.rest, &right.rest) {
      (Some(left), Some(right)) => types_equivalent(left, right),
      (None, None) => true,
      _ => false,
    }
    && types_equivalent(&left.ret, &right.ret)
    && left.quantified.len() == right.quantified.len()
    && left
      .quantified
      .iter()
      .zip(&right.quantified)
      .all(|(left, right)| Rc::ptr_eq(left, right))
}

fn types_equivalent(left: &Type, right: &Type) -> bool {
  match (prune(left), prune(right)) {
    (Type::Int, Type::Int)
    | (Type::Float, Type::Float)
    | (Type::String, Type::String)
    | (Type::Bool, Type::Bool)
    | (Type::Void, Type::Void)
    | (Type::Diverges, Type::Diverges) => true,
    (Type::Struct(left), Type::Struct(right)) => left == right,
    (Type::Enum(left), Type::Enum(right)) => left == right,
    (Type::Cell(left), Type::Cell(right))
    | (Type::List(left), Type::List(right))
    | (Type::Option(left), Type::Option(right)) => types_equivalent(&left, &right),
    (Type::Tuple(left), Type::Tuple(right)) => {
      left.len() == right.len()
        && left
          .iter()
          .zip(&right)
          .all(|(left, right)| types_equivalent(left, right))
    }
    (
      Type::Fn {
        params: left_params,
        rest: left_rest,
        ret: left_ret,
      },
      Type::Fn {
        params: right_params,
        rest: right_rest,
        ret: right_ret,
      },
    ) => {
      left_params.len() == right_params.len()
        && left_params
          .iter()
          .zip(&right_params)
          .all(|(left, right)| types_equivalent(left, right))
        && match (&left_rest, &right_rest) {
          (Some(left), Some(right)) => types_equivalent(left, right),
          (None, None) => true,
          _ => false,
        }
        && types_equivalent(&left_ret, &right_ret)
    }
    (Type::Var(left), Type::Var(right)) => Rc::ptr_eq(&left, &right),
    _ => false,
  }
}

/// Names that are built-in type constructors and cannot be reused for
/// user-defined or library-defined types.
fn is_reserved_type_constructor(name: &str) -> bool {
  matches!(name, "List" | "Cell" | "Fn" | "Tuple" | "Option")
}

fn resolve_type(
  ast: &TypeAst,
  vars: &TypeVars,
  types: &HashMap<QualifiedTypeName, UserType>,
) -> Result<Type, TypeError> {
  match ast {
    TypeAst::Named(name) => {
      if let TypeNameAst::Bare(name) = name {
        match name.as_str() {
          "Int" => return Ok(Type::Int),
          "Float" => return Ok(Type::Float),
          "String" => return Ok(Type::String),
          "Bool" => return Ok(Type::Bool),
          "Void" => return Ok(Type::Void),
          "List" | "Cell" | "Fn" | "Tuple" | "Option" => {
            return Err(TypeError::new(format!(
              "type constructor `{name}` requires arguments"
            )))
          }
          _ => {}
        }
      }

      if let Some((type_name, user_type)) = resolve_user_type(name, types)? {
        if type_name.module() == OPTION_MODULE && type_name.name() == OPTION_NAME {
          return Err(TypeError::new("type constructor Option requires arguments"));
        }
        return match user_type {
          UserType::Struct(_) => Ok(Type::Struct(type_name)),
          UserType::Enum(_) => Ok(Type::Enum(type_name)),
        };
      }

      match name {
        TypeNameAst::Bare(name) => vars
          .get(name)
          .cloned()
          .map(Type::Var)
          .ok_or_else(|| TypeError::new(format!("unknown type `{name}`"))),
        TypeNameAst::Qualified(_) => Err(TypeError::new(format!("unknown type `{name}`"))),
      }
    }
    TypeAst::Apply(name, args) => {
      if name == "Tuple" {
        if args.len() < 2 {
          return Err(TypeError::new(format!(
            "type constructor `Tuple` expects at least two arguments, got {}",
            args.len()
          )));
        }
        let mut elements = Vec::with_capacity(args.len());
        for arg in args {
          elements.push(resolve_type(arg, vars, types)?);
        }
        return Ok(Type::Tuple(elements));
      }
      match (name.as_str(), args.as_slice()) {
        ("List", [item]) => Ok(Type::List(Box::new(resolve_type(item, vars, types)?))),
        ("Cell", [item]) => Ok(Type::Cell(Box::new(resolve_type(item, vars, types)?))),
        ("Option", [item]) => Ok(Type::Option(Box::new(resolve_type(item, vars, types)?))),
        ("List" | "Cell" | "Option", _) => Err(TypeError::new(format!(
          "type constructor `{name}` expects one argument, got {}",
          args.len()
        ))),
        _ => Err(TypeError::new(format!("unknown type constructor `{name}`"))),
      }
    }
    TypeAst::Fn(params, rest, ret) => Ok(Type::Fn {
      params: params
        .iter()
        .map(|param| resolve_type(param, vars, types))
        .collect::<Result<Vec<_>, _>>()?,
      rest: rest
        .as_ref()
        .map(|rest| resolve_type(rest, vars, types).map(Box::new))
        .transpose()?,
      ret: Box::new(resolve_type(ret, vars, types)?),
    }),
  }
}

fn collect_type_vars(
  ast: &TypeAst,
  names: &mut HashSet<String>,
  types: &HashMap<QualifiedTypeName, UserType>,
) -> Result<(), TypeError> {
  match ast {
    TypeAst::Named(type_name) => match type_name {
      TypeNameAst::Bare(name) => match name.as_str() {
        "Int" | "Float" | "String" | "Bool" | "Void" => {}
        "List" | "Cell" | "Fn" | "Tuple" | "Option" => {
          return Err(TypeError::new(format!(
            "type constructor `{name}` requires arguments"
          )))
        }
        _ => {
          if resolve_user_type(type_name, types)?.is_some() {
            return Ok(());
          }
          if name.chars().next().is_some_and(char::is_uppercase) {
            names.insert(name.clone());
            return Ok(());
          }
          return Err(TypeError::new(format!("unknown type `{name}`")));
        }
      },
      TypeNameAst::Qualified(_) => {
        if resolve_user_type(type_name, types)?.is_none() {
          return Err(TypeError::new(format!("unknown type `{type_name}`")));
        }
      }
    },
    TypeAst::Apply(name, args) => match name.as_str() {
      "List" | "Cell" | "Option" => {
        if args.len() != 1 {
          return Err(TypeError::new(format!(
            "type constructor `{name}` expects one argument, got {}",
            args.len()
          )));
        }
        collect_type_vars(&args[0], names, types)?;
      }
      "Tuple" => {
        if args.len() < 2 {
          return Err(TypeError::new(format!(
            "type constructor `Tuple` expects at least two arguments, got {}",
            args.len()
          )));
        }
        for arg in args {
          collect_type_vars(arg, names, types)?;
        }
      }
      _ => {
        return Err(TypeError::new(format!("unknown type constructor `{name}`")));
      }
    },
    TypeAst::Fn(params, rest, ret) => {
      for param in params {
        collect_type_vars(param, names, types)?;
      }
      if let Some(rest) = rest {
        collect_type_vars(rest, names, types)?;
      }
      collect_type_vars(ret, names, types)?;
    }
  }
  Ok(())
}

fn resolve_user_type<'a>(
  name: &TypeNameAst,
  types: &'a HashMap<QualifiedTypeName, UserType>,
) -> Result<Option<(QualifiedTypeName, &'a UserType)>, TypeError> {
  match name {
    TypeNameAst::Qualified(type_name) => {
      let type_name = type_name.clone();
      Ok(
        types
          .get(&type_name)
          .map(|user_type| (type_name, user_type)),
      )
    }
    TypeNameAst::Bare(name) => {
      let mut matches = types
        .iter()
        .filter(|(type_name, _)| type_name.name() == name)
        .map(|(type_name, user_type)| (type_name.clone(), user_type))
        .collect::<Vec<_>>();
      match matches.len() {
        0 => Ok(None),
        1 => Ok(matches.pop()),
        _ => {
          let mut labels = matches
            .iter()
            .map(|(type_name, _)| type_name.to_string())
            .collect::<Vec<_>>();
          labels.sort();
          Err(TypeError::new(format!(
            "ambiguous type `{name}`: {}",
            labels.join(", ")
          )))
        }
      }
    }
  }
}

fn parse_trait(name: &str) -> Result<Trait, TypeError> {
  match name {
    "Add" => Ok(Trait::Add),
    "Sub" => Ok(Trait::Sub),
    "Mul" => Ok(Trait::Mul),
    "Div" => Ok(Trait::Div),
    "Eq" => Ok(Trait::Eq),
    "Ord" => Ok(Trait::Ord),
    "Concat" => Ok(Trait::Concat),
    "Slice" => Ok(Trait::Slice),
    _ => Err(TypeError::new(format!("unknown trait `{name}`"))),
  }
}

pub fn satisfies(ty: &Type, trait_: Trait) -> bool {
  let ty = prune(ty);
  if trait_ == Trait::Eq {
    return true;
  }
  match (&ty, trait_) {
    (Type::Int | Type::Float, Trait::Add | Trait::Sub | Trait::Mul | Trait::Div) => true,
    (Type::Int | Type::Float | Type::String, Trait::Ord) => true,
    (Type::String | Type::List(_), Trait::Concat | Trait::Slice) => true,
    (Type::Var(var), required) => match &*var.borrow() {
      TypeVar::Rigid { bounds, .. } | TypeVar::Unbound { bounds, .. } => bounds.contains(&required),
      TypeVar::Link(link) => satisfies(link, required),
    },
    _ => false,
  }
}

fn ensure_bounds_available(
  required: &[Trait],
  available: &[Trait],
  rigid_name: &str,
) -> Result<(), TypeError> {
  for required in required {
    if !available.contains(required) {
      return Err(TypeError::new(format!(
        "type variable `{rigid_name}` requires trait `{required:?}` here, but its declared bounds are `{available:?}`"
      )));
    }
  }
  Ok(())
}

fn type_ast_from_signature(ty: &Signature) -> TypeAst {
  match ty {
    Signature::Int => TypeAst::Named(TypeNameAst::bare("Int")),
    Signature::Float => TypeAst::Named(TypeNameAst::bare("Float")),
    Signature::String => TypeAst::Named(TypeNameAst::bare("String")),
    Signature::Bool => TypeAst::Named(TypeNameAst::bare("Bool")),
    Signature::Void => TypeAst::Named(TypeNameAst::bare("Void")),
    Signature::Cell(item) => {
      TypeAst::Apply("Cell".to_string(), vec![type_ast_from_signature(item)])
    }
    Signature::List(item) => {
      TypeAst::Apply("List".to_string(), vec![type_ast_from_signature(item)])
    }
    Signature::Option(item) => {
      TypeAst::Apply("Option".to_string(), vec![type_ast_from_signature(item)])
    }
    Signature::Tuple(elements) => TypeAst::Apply(
      "Tuple".to_string(),
      elements.iter().map(type_ast_from_signature).collect(),
    ),
    Signature::Fn { params, ret } => TypeAst::Fn(
      params.iter().map(type_ast_from_signature).collect(),
      None,
      Box::new(type_ast_from_signature(ret)),
    ),
    Signature::VariadicFn { params, rest, ret } => TypeAst::Fn(
      params.iter().map(type_ast_from_signature).collect(),
      Some(Box::new(type_ast_from_signature(rest))),
      Box::new(type_ast_from_signature(ret)),
    ),
    Signature::Named(name) => TypeAst::Named(TypeNameAst::Qualified(name.clone())),
    Signature::Var(name) => TypeAst::Named(TypeNameAst::bare(name.clone())),
  }
}

fn type_from_signature(
  ty: &Signature,
  vars: &HashMap<String, TvRef>,
  types: &HashMap<QualifiedTypeName, UserType>,
) -> Result<Type, TypeError> {
  match ty {
    Signature::Int => Ok(Type::Int),
    Signature::Float => Ok(Type::Float),
    Signature::String => Ok(Type::String),
    Signature::Bool => Ok(Type::Bool),
    Signature::Void => Ok(Type::Void),
    Signature::Cell(item) => Ok(Type::Cell(Box::new(type_from_signature(
      item, vars, types,
    )?))),
    Signature::List(item) => Ok(Type::List(Box::new(type_from_signature(
      item, vars, types,
    )?))),
    Signature::Option(item) => Ok(Type::Option(Box::new(type_from_signature(
      item, vars, types,
    )?))),
    Signature::Tuple(elements) => {
      let mut types_out = Vec::with_capacity(elements.len());
      for element in elements {
        types_out.push(type_from_signature(element, vars, types)?);
      }
      Ok(Type::Tuple(types_out))
    }
    Signature::Fn { params, ret } => Ok(Type::fixed_fn(
      params
        .iter()
        .map(|param| type_from_signature(param, vars, types))
        .collect::<Result<Vec<_>, _>>()?,
      type_from_signature(ret, vars, types)?,
    )),
    Signature::VariadicFn { params, rest, ret } => Ok(Type::Fn {
      params: params
        .iter()
        .map(|ty| type_from_signature(ty, vars, types))
        .collect::<Result<_, _>>()?,
      rest: Some(Box::new(type_from_signature(rest, vars, types)?)),
      ret: Box::new(type_from_signature(ret, vars, types)?),
    }),
    Signature::Named(type_name)
      if type_name.module() == OPTION_MODULE && type_name.name() == OPTION_NAME =>
    {
      Err(TypeError::new("type constructor Option requires arguments"))
    }
    Signature::Named(type_name) => match types.get(type_name) {
      Some(UserType::Struct(_)) => Ok(Type::Struct(type_name.clone())),
      Some(UserType::Enum(_)) => Ok(Type::Enum(type_name.clone())),
      None => Err(TypeError::new(format!("unknown type `{type_name}`"))),
    },
    Signature::Var(name) => vars
      .get(name)
      .cloned()
      .map(Type::Var)
      .ok_or_else(|| TypeError::new(format!("unknown type variable `{name}`"))),
  }
}

fn rigid_vars_by_name(vars: &[TvRef]) -> TypeVars {
  vars
    .iter()
    .map(|var| match &*var.borrow() {
      TypeVar::Rigid { name, .. } => (name.clone(), var.clone()),
      _ => unreachable!(),
    })
    .collect()
}

fn replace_quantified(ty: &Type, replacements: &HashMap<usize, Type>) -> Type {
  match prune(ty) {
    Type::Cell(item) => Type::Cell(Box::new(replace_quantified(&item, replacements))),
    Type::List(item) => Type::List(Box::new(replace_quantified(&item, replacements))),
    Type::Option(item) => Type::Option(Box::new(replace_quantified(&item, replacements))),
    Type::Tuple(elements) => Type::Tuple(
      elements
        .iter()
        .map(|element| replace_quantified(element, replacements))
        .collect(),
    ),
    Type::Fn { params, rest, ret } => Type::Fn {
      params: params
        .iter()
        .map(|param| replace_quantified(param, replacements))
        .collect(),
      rest: rest
        .as_ref()
        .map(|rest| Box::new(replace_quantified(rest, replacements))),
      ret: Box::new(replace_quantified(&ret, replacements)),
    },
    Type::Var(var) => replacements
      .get(&(Rc::as_ptr(&var) as usize))
      .cloned()
      .unwrap_or(Type::Var(var)),
    concrete => concrete,
  }
}

fn prune(ty: &Type) -> Type {
  let Type::Var(var) = ty else {
    return ty.clone();
  };
  let link = match &*var.borrow() {
    TypeVar::Link(link) => Some(link.clone()),
    _ => None,
  };
  if let Some(link) = link {
    let pruned = prune(&link);
    *var.borrow_mut() = TypeVar::Link(pruned.clone());
    pruned
  } else {
    ty.clone()
  }
}

fn occurs(needle: &TvRef, ty: &Type) -> bool {
  match prune(ty) {
    Type::Var(var) => Rc::ptr_eq(needle, &var),
    Type::Cell(item) | Type::List(item) | Type::Option(item) => occurs(needle, &item),
    Type::Tuple(elements) => elements.iter().any(|element| occurs(needle, element)),
    Type::Fn { params, rest, ret } => {
      params.iter().any(|param| occurs(needle, param))
        || rest.as_ref().is_some_and(|rest| occurs(needle, rest))
        || occurs(needle, &ret)
    }
    _ => false,
  }
}

fn display_type(ty: &Type) -> String {
  match prune(ty) {
    Type::Int => "Int".to_string(),
    Type::Float => "Float".to_string(),
    Type::String => "String".to_string(),
    Type::Bool => "Bool".to_string(),
    Type::Void => "Void".to_string(),
    Type::Diverges => "Never".to_string(),
    Type::Struct(name) => name.to_string(),
    Type::Enum(name) => name.to_string(),
    Type::Cell(item) => format!("[Cell {}]", display_type(&item)),
    Type::List(item) => format!("[List {}]", display_type(&item)),
    Type::Option(item) => format!("[Option {}]", display_type(&item)),
    Type::Tuple(elements) => {
      let parts = elements
        .iter()
        .map(display_type)
        .collect::<Vec<_>>()
        .join(" ");
      format!("[Tuple {parts}]")
    }
    Type::Fn { params, rest, ret } => {
      let mut params = params.iter().map(display_type).collect::<Vec<_>>();
      if let Some(rest) = rest {
        params.push(format!("...{}", display_type(&rest)));
      }
      format!("[Fn [{}] -> {}]", params.join(" "), display_type(&ret))
    }
    Type::Var(var) => match &*var.borrow() {
      TypeVar::Unbound { id, .. } => format!("?{id}"),
      TypeVar::Rigid { name, .. } => name.clone(),
      TypeVar::Link(link) => display_type(link),
    },
  }
}

#[cfg(test)]
mod typecheck_tests;
