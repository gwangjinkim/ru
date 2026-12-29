//! What a variable or an element of `...` holds, without forcing it: the classification and the
//! promise accessors behind both the C API's `R_GetBindingType` family and base R's `.Internal`
//! functions of the same names.

use {
    crate::{
        R,
        builtins::{BuiltinDef, Call, internal},
        unwind::error,
        values::{self, symbols},
    },
    heap::object::{Sexp, SexpType, gp},
    std::ffi::c_int,
};

pub const BUILTINS: &[BuiltinDef] = &[
    internal("getBindingType", 2, do_get_binding_type),
    internal("delayedBindingExpression", 2, do_delayed_binding_expression),
    internal(
        "delayedBindingEnvironment",
        2,
        do_delayed_binding_environment,
    ),
    internal("forcedBindingExpression", 2, do_forced_binding_expression),
    internal("dotsExist", 2, do_dots_exist),
    internal("getDotType", 3, do_get_dot_type),
    internal("dotDelayedExpression", 3, do_dot_delayed_expression),
    internal("dotDelayedEnvironment", 3, do_dot_delayed_environment),
    internal("dotForcedExpression", 3, do_dot_forced_expression),
    internal("dotsLength", 2, do_dots_length),
    internal("dotsNames", 2, do_dots_names),
    internal("dotsElt", 3, do_dots_element),
];

/// `R_BindingType_t`, with GNU R's numbering.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BindingType {
    Unbound = 0,
    Value = 1,
    Missing = 2,
    Delayed = 3,
    Forced = 4,
    Active = 5,
}

/// `R_DotType_t`, with GNU R's numbering.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DotType {
    Value = 0,
    Missing = 1,
    Delayed = 2,
    Forced = 3,
}

/// `object` as an environment that `what` was asked to look in.
unsafe fn environment(object: Sexp, what: &str) -> R<Sexp> {
    match object.kind() {
        SexpType::Environment => Ok(object),
        SexpType::Nil => Err(error("use of NULL environment is defunct")),
        kind => Err(error(format!(
            "argument to '{what}' is not an environment, but a '{}'",
            kind.name()
        ))),
    }
}

/// GNU R's `R_MissingArg` is a symbol whose base value is itself (`mkSymMarker`), so the base
/// frames report a binding for it. rlang's `captureArgInfo()` relies on that: it looks up the
/// missing argument as a symbol and finds it bound, as missing, in base.
pub unsafe fn base_binds_missing_arg(env: Sexp, symbol: Sexp) -> bool {
    let known = crate::heap().known();
    symbol == known.missing_arg && (env == known.base_env || env == known.base_namespace)
}

/// A promise whose value is a promise again (as `delayedAssign` of a promise produces) is
/// classified and read through to the innermost one.
pub unsafe fn innermost_promise(mut promise: Sexp) -> Sexp {
    let unbound = crate::heap().known().unbound;
    while promise.car() != unbound && promise.car().kind() == SexpType::Promise {
        promise = promise.car();
    }
    promise
}

unsafe fn promise_is_forced(promise: Sexp) -> bool {
    innermost_promise(promise).car() != crate::heap().known().unbound
}

/// What `env`'s own frame binds `symbol` to.
pub unsafe fn binding_type(symbol: Sexp, env: Sexp) -> R<BindingType> {
    if symbol.kind() != SexpType::Symbol {
        return Err(error("not a symbol"));
    }
    Ok(classify_binding(
        symbol,
        environment(env, "R_GetBindingType")?,
    ))
}

/// [`binding_type`] of a symbol and an environment.
pub unsafe fn classify_binding(symbol: Sexp, env: Sexp) -> BindingType {
    let heap = crate::heap();
    let Some(cell) = heap.frame_cell(env, symbol) else {
        return if base_binds_missing_arg(env, symbol) {
            BindingType::Missing
        } else {
            BindingType::Unbound
        };
    };
    if cell.has_gp(gp::ACTIVE_BINDING) {
        return BindingType::Active;
    }
    let value = cell.cdr();
    if value == heap.known().missing_arg {
        BindingType::Missing
    } else if value.kind() == SexpType::Promise {
        if promise_is_forced(value) {
            BindingType::Forced
        } else {
            BindingType::Delayed
        }
    } else {
        BindingType::Value
    }
}

/// The value of `symbol`'s binding in `env`'s frame, which must be of the `wanted` type: the
/// function of an active binding, the innermost promise of a delayed or forced one.
pub unsafe fn binding_of_type(symbol: Sexp, env: Sexp, wanted: BindingType) -> R<Sexp> {
    let found = binding_type(symbol, env)?;
    let name = || values::symbol_name(symbol);
    let refusal = match wanted {
        BindingType::Active if found == BindingType::Unbound => {
            format!("no binding for \"{}\"", name())
        }
        BindingType::Active => format!("no active binding for \"{}\"", name()),
        BindingType::Forced => "not a forced binding".to_owned(),
        _ => "not a delayed binding".to_owned(),
    };
    match crate::heap().frame_cell(env, symbol) {
        Some(cell) if found == wanted => Ok(match wanted {
            BindingType::Delayed | BindingType::Forced => innermost_promise(cell.cdr()),
            _ => cell.cdr(),
        }),
        _ => Err(error(refusal)),
    }
}

/// Whether `value`, found under the name `...`, is what a call binds there: a `DOTSXP` list, or
/// the missing argument when the call passed no dots.
unsafe fn is_dots(value: Sexp) -> bool {
    value == crate::heap().known().missing_arg || value.kind() == SexpType::Dots
}

/// Whether `env`'s own frame has a `...`. Unlike the accessors below, a `...` bound to anything
/// else answers false instead of an error.
pub unsafe fn dots_exist(env: Sexp) -> R<bool> {
    let env = environment(env, "dots")?;
    Ok(crate::heap()
        .frame_cell(env, symbols().dots)
        .is_some_and(|cell| is_dots(cell.cdr())))
}

/// The first of `env` and its enclosures whose frame has a `...`, or the empty environment.
pub unsafe fn find_dots_environment(env: Sexp) -> R<Sexp> {
    let empty = crate::heap().known().empty_env;
    let mut env = environment(env, "R_findDotsEnv")?;
    while env != empty && !dots_exist(env)? {
        env = environment(env.enclosure(), "R_findDotsEnv")?;
    }
    Ok(env)
}

/// `...` bound in `env`'s own frame, which must have one. The error speaks of the element
/// `index` when one was asked for.
unsafe fn required_dots(env: Sexp, index: Option<c_int>) -> R<Sexp> {
    let env = environment(env, "dots")?;
    match crate::heap().frame_cell(env, symbols().dots) {
        None => Err(error(match index {
            Some(index) => {
                format!("..{index} used in an incorrect context, no ... to look in")
            }
            None => "incorrect context: the current call has no '...' to look in".into(),
        })),
        Some(cell) if is_dots(cell.cdr()) => Ok(cell.cdr()),
        Some(_) => Err(error("bad ... value")),
    }
}

/// How many elements `...` holds in `env`'s frame.
pub unsafe fn dots_length(env: Sexp) -> R<usize> {
    Ok(count_dots(required_dots(env, None)?))
}

unsafe fn count_dots(dots: Sexp) -> usize {
    let mut count = 0;
    let mut cell = dots;
    while cell.kind() == SexpType::Dots {
        count += 1;
        cell = cell.cdr();
    }
    count
}

/// The `index`th (from one) element of `...` in `env`'s frame.
pub unsafe fn dot(index: c_int, env: Sexp) -> R<Sexp> {
    if index <= 0 {
        return Err(error(format!(
            "indexing '...' with non-positive index {index}"
        )));
    }
    let dots = required_dots(env, Some(index))?;
    let mut cell = dots;
    let mut position = 1;
    while cell.kind() == SexpType::Dots {
        if position == index {
            return Ok(cell.car());
        }
        position += 1;
        cell = cell.cdr();
    }
    let plural = if index == 1 { "" } else { "s" };
    Err(error(format!(
        "the ... list contains fewer than {index} element{plural}"
    )))
}

/// The names of `...`, with `""` for unnamed elements, or `NULL` when none is named.
pub unsafe fn dots_names(env: Sexp) -> R<Sexp> {
    let dots = required_dots(env, None)?;
    let mut names: Vec<String> = Vec::new();
    let mut named = false;
    let mut cell = dots;
    while cell.kind() == SexpType::Dots {
        let tagged = cell.tag().kind() == SexpType::Symbol;
        named |= tagged;
        names.push(if tagged {
            values::symbol_name(cell.tag()).into()
        } else {
            String::new()
        });
        cell = cell.cdr();
    }
    if named {
        values::string_vector(&names)
    } else {
        Ok(values::nil())
    }
}

/// The `index`th element of `...`, evaluated.
pub unsafe fn dots_element(index: c_int, env: Sexp) -> R<Sexp> {
    let value = dot(index, env)?;
    if value.kind() == SexpType::Promise || value == crate::heap().known().missing_arg {
        return crate::eval::eval(value, env);
    }
    Ok(value)
}

/// What the `index`th element of `...` holds.
pub unsafe fn dot_type(index: c_int, env: Sexp) -> R<DotType> {
    let value = dot(index, env)?;
    Ok(if value == crate::heap().known().missing_arg {
        DotType::Missing
    } else if value.kind() == SexpType::Promise {
        if promise_is_forced(value) {
            DotType::Forced
        } else {
            DotType::Delayed
        }
    } else {
        DotType::Value
    })
}

/// The innermost promise of the `index`th element of `...`, which must be of the `wanted` type.
pub unsafe fn dot_promise(index: c_int, env: Sexp, wanted: DotType) -> R<Sexp> {
    if dot_type(index, env)? != wanted {
        return Err(error(if wanted == DotType::Forced {
            "not a forced ... element"
        } else {
            "not a delayed ... element"
        }));
    }
    Ok(innermost_promise(dot(index, env)?))
}

unsafe fn do_get_binding_type(call: &Call<'_>) -> R<Sexp> {
    values::scalar_string(match binding_type(call.arg(0), call.arg(1))? {
        BindingType::Unbound => "unbound",
        BindingType::Value => "value",
        BindingType::Missing => "missing",
        BindingType::Delayed => "delayed",
        BindingType::Forced => "forced",
        BindingType::Active => "active",
    })
}

unsafe fn do_delayed_binding_expression(call: &Call<'_>) -> R<Sexp> {
    Ok(binding_of_type(call.arg(0), call.arg(1), BindingType::Delayed)?.cdr())
}

unsafe fn do_delayed_binding_environment(call: &Call<'_>) -> R<Sexp> {
    let promise = binding_of_type(call.arg(0), call.arg(1), BindingType::Delayed)?;
    crate::eval::promise_env(promise)
}

unsafe fn do_forced_binding_expression(call: &Call<'_>) -> R<Sexp> {
    Ok(binding_of_type(call.arg(0), call.arg(1), BindingType::Forced)?.cdr())
}

/// The environment whose `...` a `.Internal` reads: the one given, or with `inherits` the first
/// one from there outward that has a `...`.
unsafe fn dots_environment(env: Sexp, inherits: Sexp) -> R<Sexp> {
    if values::as_logical_scalar(inherits) != 0 {
        find_dots_environment(env)
    } else {
        Ok(env)
    }
}

unsafe fn do_dots_exist(call: &Call<'_>) -> R<Sexp> {
    values::scalar_bool(dots_exist(dots_environment(call.arg(0), call.arg(1))?)?)
}

/// The index and the environment that the functions of one element of `...` take.
unsafe fn element_arguments(call: &Call<'_>) -> R<(c_int, Sexp)> {
    let index = values::as_integer_scalar_warning(call.arg(0))?;
    Ok((index, dots_environment(call.arg(1), call.arg(2))?))
}

unsafe fn do_get_dot_type(call: &Call<'_>) -> R<Sexp> {
    let (index, env) = element_arguments(call)?;
    values::scalar_string(match dot_type(index, env)? {
        DotType::Value => "value",
        DotType::Missing => "missing",
        DotType::Delayed => "delayed",
        DotType::Forced => "forced",
    })
}

unsafe fn do_dot_delayed_expression(call: &Call<'_>) -> R<Sexp> {
    let (index, env) = element_arguments(call)?;
    Ok(dot_promise(index, env, DotType::Delayed)?.cdr())
}

unsafe fn do_dot_delayed_environment(call: &Call<'_>) -> R<Sexp> {
    let (index, env) = element_arguments(call)?;
    crate::eval::promise_env(dot_promise(index, env, DotType::Delayed)?)
}

unsafe fn do_dot_forced_expression(call: &Call<'_>) -> R<Sexp> {
    let (index, env) = element_arguments(call)?;
    Ok(dot_promise(index, env, DotType::Forced)?.cdr())
}

unsafe fn do_dots_length(call: &Call<'_>) -> R<Sexp> {
    let env = dots_environment(call.arg(0), call.arg(1))?;
    values::scalar_integer(dots_length(env)? as i32)
}

unsafe fn do_dots_names(call: &Call<'_>) -> R<Sexp> {
    dots_names(dots_environment(call.arg(0), call.arg(1))?)
}

unsafe fn do_dots_element(call: &Call<'_>) -> R<Sexp> {
    let (index, env) = element_arguments(call)?;
    dots_element(index, env)
}
