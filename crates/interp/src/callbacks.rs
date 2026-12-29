//! `lapply` and `vapply` with a function of numbers, such as `function(x) x * 2 + 1`, without a
//! call per element.
//!
//! [`Program::compile`] translates a closure whose body only computes with scalars: arithmetic,
//! comparisons, `if`, local variables, one-argument math functions, elements of vectors it
//! closes over and fields of a list element. Such a body has no effect but its value, so an
//! element whose computation meets anything unusual (an `NA` or `NaN`, an integer overflow, a
//! subscript out of range, a value of another type) is left to the ordinary call, which gives
//! the value, warning or error as if nothing had run. Everything a program was compiled from
//! is looked up anew after each such call and each stretch of elements, because a condition
//! handler or a finalizer may have rebound a name.

use {
    crate::{
        arith::{self, Math, integer_divide, integer_modulo, math_index, math_value, power},
        base_fast_paths::fast_paths_enabled,
        eval, handles, interp, long_double,
        values::{self, get_attr, ints, length, nil, reals, symbol_name, symbols},
    },
    heap::{
        handle::Gc,
        object::{NA_INTEGER, NA_LOGICAL, Sexp, SexpType},
    },
};

/// Elements a caller computes between two looks at the bindings and at a user's interrupt.
pub const STRETCH: usize = 1024;
/// Below this many elements the calls cost less than compiling.
pub const SMALLEST: usize = 16;
const REGISTERS: usize = 48;
const LONGEST: usize = 96;

type Register = u8;
type Registers = [u64; REGISTERS];

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Type {
    Real,
    Integer,
    Logical,
}

impl Type {
    fn of(kind: SexpType) -> Option<Type> {
        match kind {
            SexpType::Real => Some(Type::Real),
            SexpType::Integer => Some(Type::Integer),
            SexpType::Logical => Some(Type::Logical),
            _ => None,
        }
    }

    fn kind(self) -> SexpType {
        match self {
            Type::Real => SexpType::Real,
            Type::Integer => SexpType::Integer,
            Type::Logical => SexpType::Logical,
        }
    }
}

#[derive(Clone, Copy)]
enum Binary {
    Add,
    Subtract,
    Multiply,
    Divide,
    Power,
    Modulo,
    IntegerDivide,
    Equal,
    NotEqual,
    Less,
    Greater,
    LessEqual,
    GreaterEqual,
}

impl Binary {
    fn named(name: &str) -> Option<Binary> {
        Some(match name {
            "+" => Binary::Add,
            "-" => Binary::Subtract,
            "*" => Binary::Multiply,
            "/" => Binary::Divide,
            "^" => Binary::Power,
            "%%" => Binary::Modulo,
            "%/%" => Binary::IntegerDivide,
            "==" => Binary::Equal,
            "!=" => Binary::NotEqual,
            "<" => Binary::Less,
            ">" => Binary::Greater,
            "<=" => Binary::LessEqual,
            ">=" => Binary::GreaterEqual,
            _ => return None,
        })
    }

    fn compares(self) -> bool {
        !matches!(
            self,
            Binary::Add
                | Binary::Subtract
                | Binary::Multiply
                | Binary::Divide
                | Binary::Power
                | Binary::Modulo
                | Binary::IntegerDivide
        )
    }
}

/// One step. `to` is the register written, the others are read.
#[derive(Clone, Copy)]
enum Step {
    Reals(Binary, Register, Register, Register),
    Integers(Binary, Register, Register, Register),
    /// An integer or logical as a double.
    Widen(Register, Register),
    NegateReal(Register, Register),
    NegateInteger(Register, Register),
    Not(Register, Register),
    Math(Math, Register, Register),
    Log(Register, Register),
    AbsoluteInteger(Register, Register),
    RealIsNa(Register, Register),
    IntegerIsNa(Register, Register),
    /// Element `[.., index]` of the vector at a position in [`Program::vectors`].
    Element(u8, Register, Register),
    Move(Register, Register),
    JumpUnless(Register, u8),
    Jump(u8),
}

#[derive(Clone, Copy)]
enum Elements {
    Reals(&'static [f64]),
    Integers(&'static [i32]),
}

/// What the function's argument is for each element.
#[derive(Clone, Copy)]
enum Source {
    Reals(&'static [f64]),
    /// Integers or logicals, as the type says.
    Integers(&'static [i32], Type),
    /// The integers from the first on, 1 apart.
    Sequence(i32),
    /// Elements of a list, each a scalar of the type.
    Scalars(Sexp, Type),
}

pub struct Program {
    steps: Vec<Step>,
    registers: Registers,
    vectors: Vec<Elements>,
    source: Source,
    /// Fields of the argument read before the steps run: the name, its type and its register.
    fields: Vec<(Sexp, Type, Register)>,
    /// Whether the argument itself is read.
    uses_argument: bool,
    result: Register,
    result_type: Type,
}

const ARGUMENT: Register = 0;

impl Program {
    /// The program of `function` for the elements of `list` from `start` on, or `None` when
    /// the calls must be made.
    ///
    /// # Safety
    ///
    /// The program borrows from `function`'s environment and from `list`, so it must not
    /// outlive any allocation or evaluation.
    pub unsafe fn compile(function: Sexp, list: Sexp, start: usize) -> Option<Program> {
        unsafe {
            if !fast_paths_enabled()
                || function.kind() != SexpType::Closure
                || function.is_object()
                || interp().debugger.is_some()
                || crate::annotations::typed_closure(Gc::adopt(function))
            {
                return None;
            }
            let formals = function.car();
            if formals.kind() != SexpType::Pairlist || formals.tag() == symbols().dots {
                return None;
            }
            let source = Source::of(list, start)?;
            let mut compiler = Compiler {
                environment: function.tag(),
                formals,
                argument: match source {
                    Some(source) => Argument::Scalar(source.kind()),
                    None => Argument::List(list.element(start)),
                },
                locals: Vec::new(),
                next: 1,
                in_branch: 0,
                program: Program {
                    steps: Vec::new(),
                    registers: [0; REGISTERS],
                    vectors: Vec::new(),
                    source: source.unwrap_or(Source::Scalars(list, Type::Real)),
                    fields: Vec::new(),
                    uses_argument: false,
                    result: 0,
                    result_type: Type::Real,
                },
            };
            let body = crate::bytecode::closure_body(function);
            let (result, result_type) = compiler.value(body, Place::Last)?;
            let mut program = compiler.program;
            if program.steps.len() > LONGEST {
                return None;
            }
            program.result = result;
            program.result_type = result_type;
            Some(program)
        }
    }

    pub fn result_type(&self) -> Type {
        self.result_type
    }

    /// Computes the elements from `start` on into `output`, as bits of the result type, until
    /// one needs the ordinary call. Returns how many it computed.
    ///
    /// # Safety
    ///
    /// As for [`Program::compile`], and `start + output.len()` must not exceed the list.
    pub unsafe fn run(&self, start: usize, output: &mut [u64]) -> usize {
        let mut registers = self.registers;
        for (offset, slot) in output.iter_mut().enumerate() {
            let index = start + offset;
            let argument = match self.source {
                Source::Reals(values) => values[index].to_bits(),
                Source::Integers(values, _) => integer_bits(values[index]),
                Source::Sequence(first) => integer_bits(first + index as i32),
                Source::Scalars(list, kind) => unsafe {
                    let element = list.element(index);
                    if self.uses_argument {
                        match scalar(element, kind) {
                            Some(bits) => bits,
                            None => return offset,
                        }
                    } else {
                        for &(name, kind, register) in &self.fields {
                            let found = field(element, name).and_then(|value| scalar(value, kind));
                            match found {
                                Some(bits) => registers[register as usize] = bits,
                                None => return offset,
                            }
                        }
                        0
                    }
                },
            };
            registers[ARGUMENT as usize] = argument;
            if self.steps(&mut registers).is_none() {
                return offset;
            }
            *slot = registers[self.result as usize];
        }
        output.len()
    }

    /// Runs the steps, or returns `None` when the element needs the ordinary call.
    #[inline(always)]
    fn steps(&self, registers: &mut Registers) -> Option<()> {
        let real = |registers: &Registers, at: Register| f64::from_bits(registers[at as usize]);
        let integer = |registers: &Registers, at: Register| registers[at as usize] as u32 as i32;
        // No step gives a `NaN`: which one R gives, and whether it warns, is the call's to say.
        let number = |value: f64| (!value.is_nan()).then_some(value.to_bits());
        let present = |value: i32| (value != NA_INTEGER).then_some(value);
        let mut at = 0;
        while let Some(&step) = self.steps.get(at) {
            at += 1;
            let (to, bits) = match step {
                Step::Reals(operator, to, left, right) => {
                    let (a, b) = (real(registers, left), real(registers, right));
                    let bits = match operator {
                        Binary::Add => number(a + b)?,
                        Binary::Subtract => number(a - b)?,
                        Binary::Multiply => number(a * b)?,
                        Binary::Divide => number(a / b)?,
                        Binary::Power => number(if b == 2.0 { a * a } else { power(a, b) })?,
                        Binary::Modulo | Binary::IntegerDivide => {
                            // Large operands can lose accuracy, which R warns of.
                            let small = |value: f64| value.abs() < 2_147_483_648.0;
                            if !small(a) || !small(b) || b == 0.0 {
                                return None;
                            }
                            number(if matches!(operator, Binary::Modulo) {
                                long_double::real_modulo(a, b)
                            } else {
                                long_double::real_integer_divide(a, b)
                            })?
                        }
                        _ if a.is_nan() || b.is_nan() => return None,
                        _ => compare(operator, &a, &b),
                    };
                    (to, bits)
                }
                Step::Integers(operator, to, left, right) => {
                    let a = present(integer(registers, left))?;
                    let b = present(integer(registers, right))?;
                    let bits = match operator {
                        Binary::Add => integer_bits(present(a.checked_add(b)?)?),
                        Binary::Subtract => integer_bits(present(a.checked_sub(b)?)?),
                        Binary::Multiply => integer_bits(present(a.checked_mul(b)?)?),
                        Binary::Modulo => integer_bits(present(integer_modulo(a, b))?),
                        Binary::IntegerDivide => integer_bits(present(integer_divide(a, b))?),
                        Binary::Divide | Binary::Power => return None,
                        _ => compare(operator, &a, &b),
                    };
                    (to, bits)
                }
                Step::Widen(to, from) => {
                    let value = present(integer(registers, from))?;
                    (to, f64::from(value).to_bits())
                }
                Step::NegateReal(to, from) => (to, number(-real(registers, from))?),
                Step::NegateInteger(to, from) => {
                    (to, integer_bits(-present(integer(registers, from))?))
                }
                Step::Not(to, from) => {
                    let value = present(integer(registers, from))?;
                    (to, u64::from(value == 0))
                }
                Step::Math(function, to, from) => {
                    let value = real(registers, from);
                    if value.is_nan() {
                        return None;
                    }
                    (to, number(math_value(function, value))?)
                }
                Step::Log(to, from) => {
                    let value = real(registers, from);
                    (to, number(if value > 0.0 { value.ln() } else { f64::NAN })?)
                }
                Step::AbsoluteInteger(to, from) => {
                    (to, integer_bits(present(integer(registers, from))?.abs()))
                }
                Step::RealIsNa(to, from) => (to, u64::from(real(registers, from).is_nan())),
                Step::IntegerIsNa(to, from) => {
                    (to, u64::from(integer(registers, from) == NA_INTEGER))
                }
                Step::Element(vector, to, index) => {
                    let index = present(integer(registers, index))?;
                    let index = usize::try_from(index).ok()?.checked_sub(1)?;
                    let bits = match self.vectors[vector as usize] {
                        Elements::Reals(values) => values.get(index)?.to_bits(),
                        Elements::Integers(values) => integer_bits(*values.get(index)?),
                    };
                    (to, bits)
                }
                Step::Move(to, from) => (to, registers[from as usize]),
                Step::JumpUnless(from, target) => {
                    if present(integer(registers, from))? == 0 {
                        at = target as usize;
                    }
                    continue;
                }
                Step::Jump(target) => {
                    at = target as usize;
                    continue;
                }
            };
            registers[to as usize] = bits;
        }
        Some(())
    }
}

fn integer_bits(value: i32) -> u64 {
    u64::from(value as u32)
}

#[inline(always)]
fn compare<T: PartialOrd>(operator: Binary, a: &T, b: &T) -> u64 {
    u64::from(match operator {
        Binary::Equal => a == b,
        Binary::NotEqual => a != b,
        Binary::Less => a < b,
        Binary::Greater => a > b,
        Binary::LessEqual => a <= b,
        _ => a >= b,
    })
}

/// The bits of a scalar without attributes of the type.
unsafe fn scalar(value: Sexp, kind: Type) -> Option<u64> {
    unsafe {
        if !value.is_plain_scalar(kind.kind(), nil()) {
            return None;
        }
        Some(match kind {
            Type::Real => reals(value)[0].to_bits(),
            _ => integer_bits(ints(value)[0]),
        })
    }
}

/// `element$name` of a list without a class whose names hold `name`: the first such field.
unsafe fn field(element: Sexp, name: Sexp) -> Option<Sexp> {
    unsafe {
        if element.kind() != SexpType::List || element.is_object() || element.is_altrep() {
            return None;
        }
        let names = get_attr(element, symbols().names);
        if names.kind() != SexpType::String || names.is_altrep() {
            return None;
        }
        // One string has one object, unless its encodings differ, which then finds no field.
        (0..length(names))
            .find(|&at| names.element(at) == name)
            .map(|at| element.element(at))
    }
}

impl Source {
    /// How to read `list`, or `Some(None)` when its elements are lists. `None` when it has to
    /// be read by `[[`.
    unsafe fn of(list: Sexp, start: usize) -> Option<Option<Source>> {
        unsafe {
            if list.is_object() || list.is_array() {
                return None;
            }
            if let Some((count, first, increment)) = values::compact_sequence(list) {
                let last = first + count as f64 - 1.0;
                let fits = first >= f64::from(-i32::MAX) && last <= f64::from(i32::MAX);
                return (list.kind() == SexpType::Integer && increment == 1.0 && fits)
                    .then_some(Some(Source::Sequence(first as i32)));
            }
            if list.is_altrep() {
                return None;
            }
            Some(match list.kind() {
                SexpType::Real => Some(Source::Reals(reals(list))),
                SexpType::Integer | SexpType::Logical => {
                    Some(Source::Integers(ints(list), Type::of(list.kind())?))
                }
                SexpType::List => {
                    let element = list.element(start);
                    match Type::of(element.kind()) {
                        Some(kind) => Some(Source::Scalars(list, kind)),
                        None if element.kind() == SexpType::List => None,
                        None => return None,
                    }
                }
                _ => return None,
            })
        }
    }

    fn kind(self) -> Type {
        match self {
            Source::Reals(_) => Type::Real,
            Source::Sequence(_) => Type::Integer,
            Source::Integers(_, kind) | Source::Scalars(_, kind) => kind,
        }
    }
}

/// Where an expression stands.
#[derive(Clone, Copy, PartialEq)]
enum Place {
    /// Inside another expression, which may hold a register already read, so nothing here may
    /// assign a variable.
    Nested,
    /// A statement with others after it.
    Statement,
    /// What gives the function's value.
    Last,
}

enum Argument {
    Scalar(Type),
    /// The list element the types of its fields are taken from.
    List(Sexp),
}

struct Compiler {
    environment: Sexp,
    formals: Sexp,
    argument: Argument,
    locals: Vec<(Sexp, Register, Type)>,
    next: Register,
    /// How many `if`s surround the code being compiled.
    in_branch: u32,
    program: Program,
}

type Value = (Register, Type);

impl Compiler {
    fn register(&mut self) -> Option<Register> {
        let register = self.next;
        self.next += 1;
        ((register as usize) < REGISTERS).then_some(register)
    }

    fn step(&mut self, step: Step) {
        self.program.steps.push(step);
    }

    /// The next step's position, as a jump's target.
    fn here(&self) -> Option<u8> {
        let here = self.program.steps.len();
        (here <= LONGEST).then_some(here as u8)
    }

    fn constant(&mut self, bits: u64) -> Option<Register> {
        let register = self.register()?;
        self.program.registers[register as usize] = bits;
        Some(register)
    }

    unsafe fn value(&mut self, expression: Sexp, place: Place) -> Option<Value> {
        unsafe {
            match expression.kind() {
                SexpType::Symbol => self.variable(expression),
                SexpType::Language => self.call(expression, place),
                kind => {
                    let kind = Type::of(kind)?;
                    let register = self.constant(scalar(expression, kind)?)?;
                    Some((register, kind))
                }
            }
        }
    }

    unsafe fn is_formal(&self, symbol: Sexp) -> bool {
        unsafe {
            let mut formal = self.formals;
            while formal.kind() == SexpType::Pairlist {
                if formal.tag() == symbol {
                    return true;
                }
                formal = formal.cdr();
            }
            false
        }
    }

    unsafe fn variable(&mut self, symbol: Sexp) -> Option<Value> {
        unsafe {
            if let Some(&(_, register, kind)) = self.local(symbol) {
                return Some((register, kind));
            }
            if symbol == self.formals.tag() {
                self.program.uses_argument = true;
                let Argument::Scalar(kind) = self.argument else {
                    return None;
                };
                return Some((ARGUMENT, kind));
            }
            let value = self.free(symbol)?;
            let kind = Type::of(value.kind())?;
            let register = self.constant(scalar(value, kind)?)?;
            Some((register, kind))
        }
    }

    fn local(&self, symbol: Sexp) -> Option<&(Sexp, Register, Type)> {
        self.locals.iter().rev().find(|local| local.0 == symbol)
    }

    /// The value the function closes over under `symbol`, when reading it runs no code.
    unsafe fn free(&self, symbol: Sexp) -> Option<Sexp> {
        unsafe {
            if self.is_formal(symbol) || self.local(symbol).is_some() {
                return None;
            }
            let found = handles::reading(|context| {
                let (symbol, environment) = (Gc::adopt(symbol), Gc::adopt(self.environment));
                match eval::find_variable(context, symbol, environment, false) {
                    Ok(eval::Found::Value(value)) => Some(value.raw()),
                    _ => None,
                }
            })?;
            if found.kind() == SexpType::Promise {
                let value = found.car();
                return (value != values::unbound()).then_some(value);
            }
            Some(found)
        }
    }

    /// The name of the builtin that a call of `head` reaches, when base's own is what it finds.
    unsafe fn builtin(&self, head: Sexp) -> Option<&'static str> {
        unsafe {
            if head.kind() != SexpType::Symbol {
                return None;
            }
            let function = self.free(head)?;
            if !matches!(function.kind(), SexpType::Builtin | SexpType::Special) {
                return None;
            }
            let name = interp().builtin(function.primitive_index())?.name;
            (name == &*symbol_name(head)).then_some(name)
        }
    }

    unsafe fn call(&mut self, call: Sexp, place: Place) -> Option<Value> {
        unsafe {
            let name = self.builtin(call.car())?;
            let mut arguments: [Sexp; 3] = [nil(); 3];
            let mut count = 0;
            let mut cell = call.cdr();
            if name == "{" {
                return self.block(cell, place);
            }
            while cell.kind() == SexpType::Pairlist {
                if count == 3 || cell.tag() != nil() || cell.car() == values::missing_arg() {
                    return None;
                }
                arguments[count] = cell.car();
                count += 1;
                cell = cell.cdr();
            }
            match (name, &arguments[..count]) {
                ("<-" | "=", &[target, value]) if place != Place::Nested => {
                    self.assign(target, value)
                }
                ("(", &[inner]) => self.value(inner, Place::Nested),
                ("if", &[condition, yes, no]) => self.choice(condition, yes, no, place),
                ("&&", &[left, right]) => self.shortcut(left, right, true),
                ("||", &[left, right]) => self.shortcut(left, right, false),
                ("!", &[operand]) => {
                    let (from, kind) = self.value(operand, Place::Nested)?;
                    if kind == Type::Real {
                        return None;
                    }
                    let to = self.register()?;
                    self.step(Step::Not(to, from));
                    Some((to, Type::Logical))
                }
                ("-", &[operand]) => {
                    let (from, kind) = self.value(operand, Place::Nested)?;
                    let to = self.register()?;
                    if kind == Type::Real {
                        self.step(Step::NegateReal(to, from));
                        return Some((to, Type::Real));
                    }
                    self.step(Step::NegateInteger(to, from));
                    Some((to, Type::Integer))
                }
                ("is.na", &[operand]) => {
                    let (from, kind) = self.value(operand, Place::Nested)?;
                    let to = self.register()?;
                    self.step(if kind == Type::Real {
                        Step::RealIsNa(to, from)
                    } else {
                        Step::IntegerIsNa(to, from)
                    });
                    Some((to, Type::Logical))
                }
                ("log", &[operand]) => {
                    let from = self.real(operand)?;
                    let to = self.register()?;
                    self.step(Step::Log(to, from));
                    Some((to, Type::Real))
                }
                ("$", &[object, field]) => self.field(object, field),
                ("[" | "[[", &[vector, index]) => self.element(vector, index, name == "[["),
                (_, &[operand]) => self.math(name, operand),
                (_, &[left, right]) => self.binary(Binary::named(name)?, left, right),
                _ => None,
            }
        }
    }

    /// The value of `{`: each statement in turn, the last one's value.
    unsafe fn block(&mut self, mut cell: Sexp, place: Place) -> Option<Value> {
        unsafe {
            let mut last = None;
            while cell.kind() == SexpType::Pairlist {
                let ends = cell.cdr() == nil();
                last = match place {
                    Place::Nested => Some(self.value(cell.car(), place)?),
                    Place::Last if ends => Some(self.value(cell.car(), place)?),
                    _ => self.statement(cell.car(), ends)?,
                };
                cell = cell.cdr();
            }
            last
        }
    }

    /// A statement of a block. Only the last one's value counts, and only it needs one.
    unsafe fn statement(&mut self, expression: Sexp, ends: bool) -> Option<Option<Value>> {
        unsafe {
            if expression.kind() == SexpType::Language {
                let name = self.builtin(expression.car())?;
                let arguments = expression.cdr();
                if name == "if" && !ends {
                    return self.conditional(arguments).map(|()| None);
                }
            }
            self.value(expression, Place::Statement).map(Some)
        }
    }

    unsafe fn assign(&mut self, target: Sexp, value: Sexp) -> Option<Value> {
        unsafe {
            let argument = target == self.formals.tag();
            if target.kind() != SexpType::Symbol || (self.is_formal(target) && !argument) {
                return None;
            }
            let (from, kind) = self.value(value, Place::Nested)?;
            let to = match self.local(target) {
                Some(&(_, register, known)) if known == kind => register,
                None if argument
                    && matches!(self.argument, Argument::Scalar(own) if own == kind) =>
                {
                    ARGUMENT
                }
                // A branch that changes a variable's type would leave it with two.
                Some(_) if self.in_branch > 0 => return None,
                _ => {
                    let register = self.register()?;
                    self.locals.push((target, register, kind));
                    register
                }
            };
            self.step(Step::Move(to, from));
            Some((to, kind))
        }
    }

    /// `if` for its assignments alone.
    unsafe fn conditional(&mut self, arguments: Sexp) -> Option<()> {
        unsafe {
            let (condition, yes) = (arguments.car(), arguments.cdr().car());
            let otherwise = arguments.cdr().cdr();
            let skip = self.condition(condition)?;
            self.branch(yes)?;
            if otherwise != nil() {
                let done = self.program.steps.len();
                self.step(Step::Jump(0));
                self.land(skip)?;
                self.branch(otherwise.car())?;
                return self.land(done);
            }
            self.land(skip)
        }
    }

    /// Code that may not run: a variable it introduces is unknown after it.
    unsafe fn branch(&mut self, expression: Sexp) -> Option<Option<Value>> {
        unsafe {
            let known = self.locals.len();
            self.in_branch += 1;
            let value = self.statement(expression, false);
            self.in_branch -= 1;
            // The name then means either the new variable or one outside, so no program.
            (self.locals.len() == known).then_some(())?;
            value
        }
    }

    /// Compiles a jump taken when `condition` is false, and returns its position.
    unsafe fn condition(&mut self, condition: Sexp) -> Option<usize> {
        unsafe {
            let (register, kind) = self.value(condition, Place::Nested)?;
            if kind == Type::Real {
                return None;
            }
            self.step(Step::JumpUnless(register, 0));
            Some(self.program.steps.len() - 1)
        }
    }

    /// Points the jump at `position` to the next step.
    fn land(&mut self, position: usize) -> Option<()> {
        let here = self.here()?;
        match &mut self.program.steps[position] {
            Step::JumpUnless(_, target) | Step::Jump(target) => *target = here,
            _ => return None,
        }
        Some(())
    }

    /// `if` for its value.
    unsafe fn choice(
        &mut self,
        condition: Sexp,
        yes: Sexp,
        no: Sexp,
        place: Place,
    ) -> Option<Value> {
        unsafe {
            let skip = self.condition(condition)?;
            let known = self.locals.len();
            let result = self.register()?;
            self.in_branch += 1;
            let (from, kind) = self.value(yes, place)?;
            self.step(Step::Move(result, from));
            let done = self.program.steps.len();
            self.step(Step::Jump(0));
            self.land(skip)?;
            // Where nothing follows, what a branch introduced ends with it. Elsewhere the name
            // would mean either the new variable or one outside, so there is no program.
            if place != Place::Last && self.locals.len() != known {
                return None;
            }
            self.locals.truncate(known);
            let (from, other) = self.value(no, place)?;
            if place != Place::Last && self.locals.len() != known {
                return None;
            }
            self.locals.truncate(known);
            self.in_branch -= 1;
            if other != kind {
                return None;
            }
            self.step(Step::Move(result, from));
            self.land(done)?;
            Some((result, kind))
        }
    }

    /// `&&` or `||` of logicals.
    unsafe fn shortcut(&mut self, left: Sexp, right: Sexp, is_and: bool) -> Option<Value> {
        unsafe {
            let to = self.register()?;
            let operand = |compiler: &mut Compiler, expression| {
                let (from, kind) = compiler.value(expression, Place::Nested)?;
                if kind != Type::Logical {
                    return None;
                }
                // Twice negated, a missing value goes to the ordinary call.
                compiler.step(Step::Not(to, from));
                Some(())
            };
            // `to` holds the operand negated, and `||` goes on where that is true.
            operand(self, left)?;
            if is_and {
                self.step(Step::Not(to, to));
            }
            let skip = self.program.steps.len();
            self.step(Step::JumpUnless(to, 0));
            operand(self, right)?;
            if is_and {
                self.step(Step::Not(to, to));
            }
            self.land(skip)?;
            if !is_and {
                self.step(Step::Not(to, to));
            }
            Some((to, Type::Logical))
        }
    }

    /// `expression` as a double.
    unsafe fn real(&mut self, expression: Sexp) -> Option<Register> {
        unsafe {
            let value = self.value(expression, Place::Nested)?;
            self.widened(value)
        }
    }

    fn widened(&mut self, (from, kind): Value) -> Option<Register> {
        if kind == Type::Real {
            return Some(from);
        }
        let to = self.register()?;
        self.step(Step::Widen(to, from));
        Some(to)
    }

    unsafe fn binary(&mut self, operator: Binary, left: Sexp, right: Sexp) -> Option<Value> {
        unsafe {
            let left = self.value(left, Place::Nested)?;
            let right = self.value(right, Place::Nested)?;
            let real = left.1 == Type::Real
                || right.1 == Type::Real
                || matches!(operator, Binary::Divide | Binary::Power);
            let kind = match (operator.compares(), real) {
                (true, _) => Type::Logical,
                (false, true) => Type::Real,
                (false, false) => Type::Integer,
            };
            let step = if real {
                let (left, right) = (self.widened(left)?, self.widened(right)?);
                let to = self.register()?;
                (to, Step::Reals(operator, to, left, right))
            } else {
                let to = self.register()?;
                (to, Step::Integers(operator, to, left.0, right.0))
            };
            self.step(step.1);
            Some((step.0, kind))
        }
    }

    unsafe fn math(&mut self, name: &str, operand: Sexp) -> Option<Value> {
        unsafe {
            let function = arith::MATHS[math_index(name)?].0;
            let whole = match function {
                Math::Abs => true,
                Math::Floor | Math::Ceiling | Math::Trunc | Math::Sign => false,
                Math::Sqrt
                | Math::Exp
                | Math::Cos
                | Math::Sin
                | Math::Tan
                | Math::Atan
                | Math::Tanh => {
                    let from = self.real(operand)?;
                    let to = self.register()?;
                    self.step(Step::Math(function, to, from));
                    return Some((to, Type::Real));
                }
                _ => return None,
            };
            let (from, kind) = self.value(operand, Place::Nested)?;
            let to = self.register()?;
            if kind == Type::Real {
                self.step(Step::Math(function, to, from));
                return Some((to, Type::Real));
            }
            if !whole {
                return None;
            }
            self.step(Step::AbsoluteInteger(to, from));
            Some((to, Type::Integer))
        }
    }

    /// `vector[index]` or `vector[[index]]` of a vector the function closes over, or
    /// `argument[["name"]]`.
    unsafe fn element(&mut self, vector: Sexp, index: Sexp, double: bool) -> Option<Value> {
        unsafe {
            if vector.kind() != SexpType::Symbol {
                return None;
            }
            if vector == self.formals.tag() {
                let named = double && index.kind() == SexpType::String && length(index) == 1;
                return if named {
                    self.named(vector, index.element(0))
                } else {
                    None
                };
            }
            let values = self.free(vector)?;
            let kind = Type::of(values.kind())?;
            let names = get_attr(values, symbols().names) != nil();
            if values.is_altrep()
                || values.is_object()
                || values.is_array()
                || (names && !double)
                || (!names && values::has_attributes(values))
                || (names && values.attrib().cdr() != nil())
            {
                return None;
            }
            let (from, index_type) = self.value(index, Place::Nested)?;
            if index_type != Type::Integer {
                return None;
            }
            let position = u8::try_from(self.program.vectors.len()).ok()?;
            self.program.vectors.push(if kind == Type::Real {
                Elements::Reals(reals(values))
            } else {
                Elements::Integers(ints(values))
            });
            let to = self.register()?;
            self.step(Step::Element(position, to, from));
            Some((to, kind))
        }
    }

    /// `argument$field`.
    unsafe fn field(&mut self, object: Sexp, name: Sexp) -> Option<Value> {
        unsafe {
            let name = match name.kind() {
                SexpType::Symbol => name.car(),
                SexpType::String if length(name) == 1 => name.element(0),
                _ => return None,
            };
            self.named(object, name)
        }
    }

    unsafe fn named(&mut self, object: Sexp, name: Sexp) -> Option<Value> {
        unsafe {
            if object != self.formals.tag() || self.local(object).is_some() {
                return None;
            }
            let Argument::List(first) = self.argument else {
                return None;
            };
            if let Some(known) = self.program.fields.iter().find(|field| field.0 == name) {
                return Some((known.2, known.1));
            }
            let kind = Type::of(field(first, name)?.kind())?;
            let register = self.register()?;
            self.program.fields.push((name, kind, register));
            Some((register, kind))
        }
    }
}

/// The bits of a result as an R scalar.
pub unsafe fn boxed(bits: u64, kind: Type) -> crate::unwind::R<Sexp> {
    unsafe {
        match kind {
            Type::Real => values::scalar_real(f64::from_bits(bits)),
            Type::Integer => values::scalar_integer(bits as u32 as i32),
            Type::Logical => values::scalar_logical(bits as u32 as i32),
        }
    }
}

const _: () = assert!(NA_LOGICAL == NA_INTEGER);
