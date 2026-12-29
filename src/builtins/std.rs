//! The standard Safelisp builtin library.

use gc_arena::{Gc, RefLock};

use crate::interpreter::{CellContents, HostCtx, HostPoll, MemoryReservation, SLVal, Value};
use crate::types::Signature;

use super::{sig, Builtin, HostError, Library, Trait};

/// Construct the standard builtin library.
pub fn library() -> Library {
  Library::new()
    .with_builtin(Builtin::binary(
      "std",
      "+",
      sig(
        &[("A", &[Trait::Add])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::var("A"),
      ),
      add,
    ).with_library_documentation(&["a", "b"], None, "Numeric addition. Infix `(a + b)`. Use concat to join strings."))
    .with_builtin(Builtin::binary(
      "std",
      "-",
      sig(
        &[("A", &[Trait::Sub])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::var("A"),
      ),
      subtract,
    ).with_library_documentation(&["a", "b"], None, "Numeric subtraction. Infix `(a - b)`."))
    .with_builtin(Builtin::binary(
      "std",
      "*",
      sig(
        &[("A", &[Trait::Mul])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::var("A"),
      ),
      multiply,
    ).with_library_documentation(&["a", "b"], None, "Numeric multiplication. Infix `(a * b)`."))
    .with_builtin(Builtin::binary(
      "std",
      "/",
      sig(
        &[("A", &[Trait::Div])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::var("A"),
      ),
      divide,
    ).with_library_documentation(&["a", "b"], None, "Numeric division. Infix `(a / b)`."))
    .with_builtin(Builtin::binary(
      "std",
      "==",
      sig(
        &[("A", &[Trait::Eq])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      equal,
    ).with_library_documentation(&["a", "b"], None, "Equality. Infix `(a == b)`."))
    .with_builtin(Builtin::binary(
      "std",
      "!=",
      sig(
        &[("A", &[Trait::Eq])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      not_equal,
    ).with_library_documentation(&["a", "b"], None, "Inequality. Infix `(a != b)`."))
    .with_builtin(Builtin::unary(
      "std",
      "not",
      sig(&[], vec![Signature::Bool], None, Signature::Bool),
      not,
    ).with_library_documentation(&["value"], None, "Boolean negation."))
    .with_builtin(Builtin::binary(
      "std",
      "<",
      sig(
        &[("A", &[Trait::Ord])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      less_than,
    ).with_library_documentation(&["a", "b"], None, "Less-than comparison. Infix `(a < b)`."))
    .with_builtin(Builtin::binary(
      "std",
      ">",
      sig(
        &[("A", &[Trait::Ord])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      greater_than,
    ).with_library_documentation(&["a", "b"], None, "Greater-than comparison. Infix `(a > b)`."))
    .with_builtin(Builtin::binary(
      "std",
      "<=",
      sig(
        &[("A", &[Trait::Ord])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      less_or_equal,
    ).with_library_documentation(&["a", "b"], None, "Less-than or equal comparison."))
    .with_builtin(Builtin::binary(
      "std",
      ">=",
      sig(
        &[("A", &[Trait::Ord])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::Bool,
      ),
      greater_or_equal,
    ).with_library_documentation(&["a", "b"], None, "Greater-than or equal comparison."))
    .with_builtin(Builtin::contextual(
      "std",
      "concat",
      Some(2),
      sig(
        &[("A", &[Trait::Concat])],
        vec![Signature::var("A"), Signature::var("A")],
        None,
        Signature::var("A"),
      ),
      concat,
    ).with_library_documentation(&["a", "b"], None, "Concatenate two strings or two lists of the same type."))
    .with_builtin(Builtin::contextual(
      "std",
      "list",
      None,
      sig(
        &[("A", &[])],
        vec![],
        Some(Signature::var("A")),
        Signature::list(Signature::var("A")),
      ),
      list,
    ).with_library_documentation(&[], Some("values"), "Create a list of zero or more values of the same type."))
    .with_builtin(Builtin::contextual_value(
      "std",
      "cell",
      Some(1),
      sig(
        &[("A", &[])],
        vec![Signature::var("A")],
        None,
        Signature::cell(Signature::var("A")),
      ),
      cell,
    ).with_library_documentation(&["value"], None, "Create a mutable cell holding a value."))
    .with_builtin(Builtin::contextual_value(
      "std",
      "get",
      Some(1),
      sig(
        &[("A", &[])],
        vec![Signature::cell(Signature::var("A"))],
        None,
        Signature::var("A"),
      ),
      get,
    ).with_library_documentation(&["cell"], None, "Read the current value of a cell."))
    .with_builtin(Builtin::contextual_value(
      "std",
      "set!",
      Some(2),
      sig(
        &[("A", &[])],
        vec![Signature::cell(Signature::var("A")), Signature::var("A")],
        None,
        Signature::Void,
      ),
      set,
    ).with_library_documentation(&["cell", "value"], None, "Replace the value in a mutable cell."))
    .with_builtin(Builtin::unary(
      "std",
      "len",
      sig(
        &[("A", &[])],
        vec![Signature::list(Signature::var("A"))],
        None,
        Signature::Int,
      ),
      len,
    ).with_library_documentation(&["items"], None, "Return the number of items in a list."))
    .with_builtin(Builtin::contextual_value(
      "std",
      "idx",
      Some(2),
      sig(
        &[("A", &[])],
        vec![Signature::list(Signature::var("A")), Signature::Int],
        None,
        Signature::var("A"),
      ),
      idx,
    ).with_library_documentation(&["items", "index"], None, "Return the item at a zero-based index. A negative index counts from the end. An out-of-range index is an error."))
    .with_builtin(Builtin::contextual_value(
      "std",
      "remove-idx",
      Some(2),
      sig(
        &[("A", &[])],
        vec![Signature::list(Signature::var("A")), Signature::Int],
        None,
        Signature::tuple(vec![
          Signature::var("A"),
          Signature::list(Signature::var("A")),
        ]),
      ),
      remove_idx,
    ).with_library_documentation(&["items", "index"], None, "Return a tuple of the removed item and the shortened list. A negative index counts from the end. An out-of-range index is an error."))
    .with_builtin(Builtin::contextual(
      "std",
      "push",
      Some(2),
      sig(
        &[("A", &[])],
        vec![Signature::list(Signature::var("A")), Signature::var("A")],
        None,
        Signature::list(Signature::var("A")),
      ),
      push,
    ).with_library_documentation(&["items", "value"], None, "Return a new list with the value appended."))
    // [std::range start stop] -> List<Int>
    //   Like Python's `list(range(start, stop))`: half-open, `[start, stop)`.
    //   `start >= stop` yields the empty list.
    .with_builtin(Builtin::contextual(
      "std",
      "range",
      Some(2),
      sig(
        &[],
        vec![Signature::Int, Signature::Int],
        None,
        Signature::list(Signature::Int),
      ),
      range,
    ).with_library_documentation(&["start", "stop"], None, "Create a list of integers from start (inclusive) to stop (exclusive). Empty if start is not less than stop."))
    // [std::map list fn] -> List
    //   Applies `fn` (a callable value: FunctionRef or Partial) to each element
    //   of `list` and collects the results into a new list. Implemented as a
    //   builtin with [`HostCtx`] access so callback execution is scheduled
    //   through the ordinary resumable interpreter loop.
    .with_builtin(Builtin::resumable(
      "std",
      "map",
      Some(2),
      sig(
        &[("A", &[]), ("B", &[])],
        vec![
          Signature::list(Signature::var("A")),
          Signature::function(vec![Signature::var("A")], Signature::var("B")),
        ],
        None,
        Signature::list(Signature::var("B")),
      ),
      |ctx, args| iteration_start(ctx, ListOperation::Map.name(), args),
      |ctx, result| iteration_resume(ctx, ListOperation::Map, result),
    ).with_library_documentation(&["items", "function"], None, "Apply a callable to each list item and collect the results in order."))
    // [std::filter list pred] -> List
    //   Calls `pred` (a callable value: FunctionRef or Partial) with each
    //   element of `list` and collects the elements for which it returned
    //   `true`, preserving their original order. Like [`map`], it is a
    //   [`HostCtx`] builtin so the predicate runs through the ordinary
    //   resumable interpreter loop.
    .with_builtin(Builtin::resumable(
      "std",
      "filter",
      Some(2),
      sig(
        &[("A", &[])],
        vec![
          Signature::list(Signature::var("A")),
          Signature::function(vec![Signature::var("A")], Signature::Bool),
        ],
        None,
        Signature::list(Signature::var("A")),
      ),
      |ctx, args| iteration_start(ctx, ListOperation::Filter.name(), args),
      |ctx, result| iteration_resume(ctx, ListOperation::Filter, result),
    ).with_library_documentation(&["items", "predicate"], None, "Keep list items for which the predicate returns true, preserving order."))
    .with_builtin(Builtin::contextual(
      "std",
      "slice",
      Some(3),
      sig(
        &[("A", &[Trait::Slice])],
        vec![Signature::var("A"), Signature::Int, Signature::Int],
        None,
        Signature::var("A"),
      ),
      slice,
    ).with_library_documentation(&["value", "start", "stop"], None, "Return a string or list slice with an inclusive start and exclusive stop. Negative indices count from the end; indices are clamped. String indices count Unicode characters."))
}

/// Set up the durable stack state shared by the list-walking builtins
/// (`std::map`, `std::filter`): the source list, the callback, the index we're
/// currently working on, and the results accumulated so far. `op` labels the
/// operation for error messages.
fn iteration_start<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  op: &'static str,
  args: &[Value<'gc>],
) -> Result<(), HostError> {
  ctx.args(op, args).list(0)?;
  let (list, func) = (args[0], args[1]);
  let results = ctx.empty_list();
  let results = ctx.alloc_heap(SLVal::List(results));
  ctx.push(list);
  ctx.push(func);
  ctx.push(Value::Int(0)); // index we're currently working on
  ctx.push(results);
  Ok(())
}

fn pop_iteration_state<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  op: &str,
) -> Result<(Value<'gc>, Value<'gc>, usize, Value<'gc>), String> {
  let results = ctx.pop()?;
  results
    .as_list()
    .map_err(|_| format!("{op}: expected result List, got {}", results.type_name()))?;
  let index = match ctx.pop()? {
    Value::Int(value) if value >= 0 => {
      usize::try_from(value).map_err(|_| format!("{op}: index does not fit usize"))?
    }
    other => {
      return Err(format!(
        "{op}: expected index Int, got {}",
        other.type_name()
      ))
    }
  };
  let func = ctx.pop()?;
  let source_list = ctx.pop()?;
  Ok((source_list, func, index, results))
}

fn push_iteration_state<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  op: &str,
  source_list: Value<'gc>,
  func: Value<'gc>,
  index: usize,
  results: Value<'gc>,
) -> Result<(), String> {
  let index = i64::try_from(index).map_err(|_| format!("{op}: index overflow"))?;
  ctx.push(source_list);
  ctx.push(func);
  ctx.push(Value::Int(index));
  ctx.push(results);
  Ok(())
}

fn append_iteration_result<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  op: &str,
  results: Value<'gc>,
  value: Value<'gc>,
) -> Result<Value<'gc>, String> {
  let items = results
    .as_list()
    .map_err(|_| format!("{op}: expected result List, got {}", results.type_name()))?;
  let appended = items.append(ctx.mc(), value);
  Ok(ctx.alloc_heap(SLVal::List(appended)))
}

/// Fetch the element the walk is currently positioned on, or `None` when the
/// index is one past the end (the walk is finished).
fn iteration_item<'gc>(
  source_list: Value<'gc>,
  op: &str,
  index: usize,
) -> Result<Option<Value<'gc>>, String> {
  let items = source_list.as_list().map_err(|e| format!("{op}: {e}"))?;
  let len = items.len();
  if index == len {
    return Ok(None);
  }
  items
    .get(index)
    .ok_or_else(|| format!("{op}: index {index} out of range for list of length {len}"))
    .map(Some)
}

#[derive(Clone, Copy)]
enum ListOperation {
  Map,
  Filter,
}

impl ListOperation {
  fn name(self) -> &'static str {
    match self {
      Self::Map => "std::map",
      Self::Filter => "std::filter",
    }
  }
}

fn iteration_resume<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  operation: ListOperation,
  pending_result: Option<Value<'gc>>,
) -> Result<HostPoll<'gc>, HostError> {
  let op = operation.name();
  let (source_list, func, index, results) = pop_iteration_state(ctx, op)?;
  if let Some(callback_result) = pending_result {
    let (next_index, results) = match operation {
      ListOperation::Map => {
        let next_index = next_iteration_index(op, index)?;
        let results = append_iteration_result(ctx, op, results, callback_result)?;
        (next_index, results)
      }
      ListOperation::Filter => {
        let keep = callback_result
          .as_bool()
          .map_err(|e| format!("{op}: predicate {e}"))?;
        let results = if keep {
          let item = iteration_item(source_list, op, index)?
            .ok_or_else(|| format!("{op}: index {index} out of range while collecting result"))?;
          append_iteration_result(ctx, op, results, item)?
        } else {
          results
        };
        (next_iteration_index(op, index)?, results)
      }
    };
    push_iteration_state(ctx, op, source_list, func, next_index, results)?;
    return Ok(HostPoll::Pending);
  }

  match iteration_item(source_list, op, index)? {
    None => Ok(HostPoll::Ready(results)),
    Some(item) => {
      push_iteration_state(ctx, op, source_list, func, index, results)?;
      ctx.call(func, &[item])?;
      Ok(HostPoll::Pending)
    }
  }
}

fn next_iteration_index(op: &str, index: usize) -> Result<usize, String> {
  index
    .checked_add(1)
    .ok_or_else(|| format!("{op}: index overflow"))
}

fn add<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  if let (Ok(x), Ok(y)) = (a.as_int(), b.as_int()) {
    x.checked_add(y)
      .map(Value::Int)
      .ok_or_else(|| format!("+: integer overflow adding {x} and {y}").into())
  } else if let (Ok(x), Ok(y)) = (a.as_float(), b.as_float()) {
    Ok(Value::Float(x + y))
  } else {
    Err(HostError::Runtime(format!(
      "Couldn't add {} and {}",
      a.type_name(),
      b.type_name()
    )))
  }
}

fn subtract<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  if let (Ok(x), Ok(y)) = (a.as_int(), b.as_int()) {
    // `a` is the left operand, `b` is the right operand: left - right.
    x.checked_sub(y)
      .map(Value::Int)
      .ok_or_else(|| format!("-: integer underflow subtracting {y} from {x}").into())
  } else if let (Ok(x), Ok(y)) = (a.as_float(), b.as_float()) {
    Ok(Value::Float(x - y))
  } else {
    Err(HostError::Runtime(format!(
      "Couldn't sub {} and {}",
      a.type_name(),
      b.type_name()
    )))
  }
}

fn multiply<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  if let (Ok(x), Ok(y)) = (a.as_int(), b.as_int()) {
    x.checked_mul(y)
      .map(Value::Int)
      .ok_or_else(|| format!("*: integer overflow multiplying {x} by {y}").into())
  } else if let (Ok(x), Ok(y)) = (a.as_float(), b.as_float()) {
    Ok(Value::Float(x * y))
  } else {
    Err(HostError::Runtime(format!(
      "Couldn't mul {} and {}",
      a.type_name(),
      b.type_name()
    )))
  }
}

fn divide<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  if let (Ok(x), Ok(y)) = (a.as_int(), b.as_int()) {
    if y == 0 {
      return Err(HostError::Runtime(format!(
        "/: integer division by zero dividing {x} by {y}"
      )));
    }
    x.checked_div(y)
      .map(Value::Int)
      .ok_or_else(|| format!("/: integer overflow dividing {x} by {y}").into())
  } else if let (Ok(x), Ok(y)) = (a.as_float(), b.as_float()) {
    if y == 0.0 {
      return Err(HostError::Runtime(format!(
        "/: float division by zero dividing {x} by {y}"
      )));
    }
    Ok(Value::Float(x / y))
  } else {
    Err(HostError::Runtime(format!(
      "Couldn't div {} and {}",
      a.type_name(),
      b.type_name()
    )))
  }
}

fn equal<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(a == b))
}

fn not_equal<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(a != b))
}

fn not<'gc>(value: Value<'gc>) -> Result<Value<'gc>, HostError> {
  let value = value.as_bool().map_err(|e| format!("std::not: {e}"))?;
  Ok(Value::Bool(!value))
}

/// Compare two orderable values, returning the [`std::cmp::Ordering`]. Ints
/// compare with ints, floats with floats, and strings with strings; any other
/// pairing (including mixed numeric kinds) is a runtime type error. `op`
/// labels the operation for error messages.
fn compare<'gc>(a: Value<'gc>, b: Value<'gc>, op: &str) -> Result<::std::cmp::Ordering, HostError> {
  if let (Ok(x), Ok(y)) = (a.as_int(), b.as_int()) {
    Ok(x.cmp(&y))
  } else if let (Ok(x), Ok(y)) = (a.as_float(), b.as_float()) {
    Ok(x.partial_cmp(&y).unwrap_or(::std::cmp::Ordering::Equal))
  } else if let (Ok(x), Ok(y)) = (a.as_string(), b.as_string()) {
    Ok(x.cmp(y))
  } else {
    Err(HostError::Runtime(format!(
      "Couldn't {op} {} and {}",
      a.type_name(),
      b.type_name()
    )))
  }
}

fn less_than<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(
    compare(a, b, "compare")? == ::std::cmp::Ordering::Less,
  ))
}

fn greater_than<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(
    compare(a, b, "compare")? == ::std::cmp::Ordering::Greater,
  ))
}

fn less_or_equal<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(
    compare(a, b, "compare")? != ::std::cmp::Ordering::Greater,
  ))
}

fn greater_or_equal<'gc>(a: Value<'gc>, b: Value<'gc>) -> Result<Value<'gc>, HostError> {
  Ok(Value::Bool(
    compare(a, b, "compare")? != ::std::cmp::Ordering::Less,
  ))
}

fn concat<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<SLVal<'gc>, HostError> {
  let (a, b) = (args[0], args[1]);
  match (a.as_string(), b.as_string()) {
    (Ok(x), Ok(y)) => {
      let len = x
        .len()
        .checked_add(y.len())
        .ok_or_else(|| "concat: string length overflow".to_string())?;
      let (mut combined, _reservation) = reserved_string(ctx, len, "concat")?;
      combined.push_str(x);
      combined.push_str(y);
      Ok(SLVal::String(combined))
    }
    _ => match (a.as_list(), b.as_list()) {
      (Ok(x), Ok(y)) => {
        let len = x
          .len()
          .checked_add(y.len())
          .ok_or_else(|| "concat: list length overflow".to_string())?;
        let _reservation = reserve_value_slots(ctx, len, "concat")?;
        Ok(SLVal::List(x.concat(ctx.mc(), y)))
      }
      _ => Err(HostError::Runtime(format!(
        "Couldn't concat {} and {}",
        a.type_name(),
        b.type_name()
      ))),
    },
  }
}

fn list<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<SLVal<'gc>, HostError> {
  Ok(SLVal::List(ctx.list_from_iter(args.iter().copied())?))
}

fn cell<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let contents = CellContents::new(args[0]);
  Ok(Value::Cell(Gc::new(ctx.mc(), RefLock::new(contents))))
}

fn get<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let cell = ctx.args("std::get", args).cell(0)?;
  Ok(cell.borrow().value)
}

fn set<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let a = ctx.args("std::set!", args);
  let cell = a.cell(0)?;
  let value = a.value(1)?;
  Gc::write(ctx.mc(), cell).unlock().borrow_mut().set(value);
  Ok(Value::Void)
}

fn len<'gc>(value: Value<'gc>) -> Result<Value<'gc>, HostError> {
  let items = value.as_list().map_err(|e| format!("len: {e}"))?;
  Ok(Value::Int(items.len() as i64))
}

fn idx<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let a = ctx.args("std::idx", args);
  let items = a.list(0)?;
  let index = a.int(1)?;
  let len = items.len() as i64;
  let normalized = if index < 0 { index + len } else { index };
  if normalized < 0 || normalized >= len {
    Err(HostError::Runtime(format!(
      "std::idx: index {} out of range for list of length {}",
      index, len
    )))
  } else {
    items
      .get(normalized as usize)
      .ok_or_else(|| "std::idx: normalized index is out of range".into())
  }
}

fn remove_idx<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<Value<'gc>, HostError> {
  let a = ctx.args("std::remove-idx", args);
  let items = a.list(0)?;
  let index = a.int(1)?;
  let len = items.len() as i64;
  let normalized = if index < 0 { index + len } else { index };
  if normalized < 0 || normalized >= len {
    Err(HostError::Runtime(format!(
      "std::remove-idx: index {} out of range for list of length {}",
      index, len
    )))
  } else {
    let r = items
      .remove(ctx.mc(), normalized as usize)
      .ok_or_else(|| "std::remove-idx: normalized index is out of range".to_string())?;
    let new_list = ctx.alloc_heap(SLVal::List(r.1));
    ctx.alloc_tuple(vec![r.0, new_list]).map_err(Into::into)
  }
}

fn push<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<SLVal<'gc>, HostError> {
  let a = ctx.args("std::push", args);
  let items = a.list(0)?;
  let value = a.value(1)?;
  let len = items
    .len()
    .checked_add(1)
    .ok_or_else(|| "std::push: list length overflow".to_string())?;
  let _reservation = reserve_value_slots(ctx, len, "std::push")?;
  Ok(SLVal::List(items.append(ctx.mc(), value)))
}

fn range<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<SLVal<'gc>, HostError> {
  let a = ctx.args("std::range", args);
  let start = a.int(0)?;
  let stop = a.int(1)?;
  if stop <= start {
    Ok(SLVal::List(ctx.empty_list()))
  } else {
    let values = (start..stop).map(Value::Int);
    Ok(SLVal::List(ctx.list_from_iter(values)?))
  }
}

fn slice<'gc, 'call>(
  ctx: &mut HostCtx<'gc, 'call>,
  args: &[Value<'gc>],
) -> Result<SLVal<'gc>, HostError> {
  let a = ctx.args("std::slice", args);
  let value = a.value(0)?;
  let start = a.int(1)?;
  let stop = a.int(2)?;
  if let Ok(items) = value.as_list() {
    let len = items.len() as i64;
    let start = norm_index(start, len).clamp(0, len);
    let stop = norm_index(stop, len).clamp(0, len);
    if start >= stop {
      return Ok(SLVal::List(ctx.empty_list()));
    }
    let result_len = (stop - start) as usize;
    let values = items.iter().skip(start as usize).take(result_len);
    return Ok(SLVal::List(ctx.list_from_iter(values)?));
  }
  if let Ok(string) = value.as_string() {
    let len = string.chars().count() as i64;
    let start = norm_index(start, len).clamp(0, len) as usize;
    let stop = norm_index(stop, len).clamp(0, len) as usize;
    if start >= stop {
      return Ok(SLVal::String(String::new()));
    }
    let start_byte = char_boundary(string, start);
    let end_byte = char_boundary(string, stop);
    let source = &string[start_byte..end_byte];
    let (mut result, _reservation) = reserved_string(ctx, source.len(), "std::slice")?;
    result.push_str(source);
    return Ok(SLVal::String(result));
  }
  Err(HostError::Runtime(format!(
    "std::slice: expected [List, Int, Int] or [String, Int, Int], got [{}, {}, {}]",
    args[0].type_name(),
    args[1].type_name(),
    args[2].type_name()
  )))
}

/// Return the UTF-8 byte offset for a character boundary. `char_index` may
/// equal the character count, in which case this returns `value.len()`.
fn char_boundary(value: &str, char_index: usize) -> usize {
  value
    .char_indices()
    .nth(char_index)
    .map_or(value.len(), |(byte_index, _)| byte_index)
}

/// Normalize a possibly-negative index into a non-negative clamped index, using
/// Python's `l[start:stop]` semantics: a negative index counts from the end.
/// The result is *not* clamped to `[0, len]`; the caller does that after both
/// bounds are normalized (so `l[2:100]` works on a length-3 list).
fn norm_index(i: i64, len: i64) -> i64 {
  if i < 0 {
    i + len
  } else {
    i
  }
}

fn reserve_value_slots(
  ctx: &HostCtx<'_, '_>,
  len: usize,
  operation: &str,
) -> Result<MemoryReservation, String> {
  let requested_bytes = len
    .checked_mul(::std::mem::size_of::<Value<'static>>())
    .ok_or_else(|| format!("{operation}: allocation size overflow"))?;
  ctx.reserve_memory(requested_bytes)
}

fn reserved_string(
  ctx: &HostCtx<'_, '_>,
  len: usize,
  operation: &str,
) -> Result<(String, MemoryReservation), String> {
  let mut reservation = ctx.reserve_memory(len)?;
  let mut value = String::new();
  value
    .try_reserve_exact(len)
    .map_err(|_| format!("{operation}: failed to allocate {len} string bytes"))?;
  ctx.reconcile_reservation(&mut reservation, value.capacity())?;
  Ok((value, reservation))
}
