//! Random typed arithmetic, and what `agc::arith::fixed` says each expression gives: the
//! generated half of the differential test (architecture section 10).
//!
//! A [`Program`] is a set of typed variables and a list of [`Test`]s over them: expressions, and
//! comparisons of two, which store 1 or 0. Each expression is built to type-check (semantics 3.1),
//! with scales close enough that the arithmetic is interesting and far enough apart that alignment
//! drops bits. The generator looks at the values it has so far when it picks the scale of a
//! quotient or a conversion, so most of them fit and some don't. [`Test::evaluate`] gives the
//! model's answer, and [`Program::test_program`] a moonshot program that checks it, for
//! `crates/moonshot/tests/differential.rs` to compile and run.
//!
//! The leaves are `var`s, because the compiler knows a `var` only by its type's range (semantics
//! 3.2); with `let`s it would fold every expression with this same model, and the AGC would
//! check nothing.

use std::{
    cmp::Ordering,
    fmt::{self, Write as _},
};

use agc::{
    Word,
    arith::{Fault, Fixed, Precision, Scale, Ty, Words},
};

use crate::rng::Rng;

/// How a `+` or `-` handles overflow (semantics 3.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Overflow {
    /// A failed check.
    Checked,
    /// `saturate(a + b)`.
    Saturate,
    /// `wrap(a + b)`.
    Wrap,
}

/// How a division or an `as` handles a result that doesn't fit: `wrap` doesn't apply to them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Guard {
    Checked,
    Saturate,
}

/// A variable of a [`Program`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VarId(usize);

impl fmt::Display for VarId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "v{}", self.0)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expr {
    Var(VarId),
    Neg(Box<Expr>),
    Abs(Box<Expr>),
    Add(Box<Expr>, Box<Expr>, Overflow),
    Sub(Box<Expr>, Box<Expr>, Overflow),
    /// `a * b`: with `b` single precision, basic code; with both double, the interpreter's `DMP`.
    Mul(Box<Expr>, Box<Expr>),
    /// `(a / b) as T`: for an `sp` `b`, `T` is an `sp` (basic code's `DV`) or a `dp` (two `DV`s);
    /// for a `dp` one it is a `dp` (the interpreter's `DDV`).
    Div {
        dividend: Box<Expr>,
        divisor: Box<Expr>,
        quotient: Ty,
        guard: Guard,
    },
    /// `e as T`.
    Convert(Box<Expr>, Ty, Guard),
    /// `clamp(x, lo: a, hi: b)`, the ends variables of a type `x`'s holds, in either order.
    Clamp {
        value: Box<Expr>,
        lo: Box<Expr>,
        hi: Box<Expr>,
    },
}

/// What an expression gives under the `continue` policy: its value, with each failed check's
/// substitute in place of its result, and the failed checks in the order they ran.
///
/// The substitutes are what `saturate` would give (semantics 10.2). Under `restart` or `abort`
/// the first failure ends the job instead: that's [`Evaluation::checked`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Evaluation {
    pub value: Fixed,
    pub faults: Vec<Fault>,
}

impl Evaluation {
    /// The value, or the first failed check.
    pub fn checked(&self) -> Result<Fixed, Fault> {
        match self.faults.first() {
            Some(&fault) => Err(fault),
            None => Ok(self.value),
        }
    }
}

impl Expr {
    /// The model's answer, given the variables' values.
    pub fn evaluate(&self, vars: &[Fixed]) -> Evaluation {
        let mut faults = Vec::new();
        let value = self.eval(vars, &mut faults);
        Evaluation { value, faults }
    }

    fn eval(&self, vars: &[Fixed], faults: &mut Vec<Fault>) -> Fixed {
        match self {
            Expr::Var(id) => vars[id.0],
            Expr::Neg(e) => -e.eval(vars, faults),
            Expr::Abs(e) => e.eval(vars, faults).abs(),
            Expr::Add(a, b, overflow) | Expr::Sub(a, b, overflow) => {
                let (a, b) = (a.eval(vars, faults), b.eval(vars, faults));
                let b = if matches!(self, Expr::Sub(..)) { -b } else { b };
                match overflow {
                    Overflow::Checked => {
                        let substitute = Fixed::saturating_add(a, b);
                        checked(faults, Fixed::checked_add(a, b), substitute)
                    }
                    Overflow::Saturate => Fixed::saturating_add(a, b),
                    Overflow::Wrap => Fixed::wrapping_add(a, b),
                }
            }
            Expr::Mul(a, b) => {
                let (a, b) = (a.eval(vars, faults), b.eval(vars, faults));
                a.product(b)
            }
            Expr::Div {
                dividend,
                divisor,
                quotient,
                guard,
            } => {
                let a = dividend.eval(vars, faults);
                let b = divisor.eval(vars, faults);
                let into = *quotient;
                let substitute = Fixed::saturating_div(a, b, into);
                match guard {
                    Guard::Checked => checked(faults, Fixed::checked_div(a, b, into), substitute),
                    Guard::Saturate => substitute,
                }
            }
            Expr::Convert(e, ty, guard) => {
                let value = e.eval(vars, faults);
                let substitute = value.saturating_convert(*ty);
                match guard {
                    Guard::Checked => checked(faults, value.convert(*ty), substitute),
                    Guard::Saturate => substitute,
                }
            }
            Expr::Clamp { value, lo, hi } => {
                let value = value.eval(vars, faults);
                let ty = value.ty();
                let (lo, hi) = (lo.eval(vars, faults).widen(ty), hi.eval(vars, faults).widen(ty));
                // Raised to `lo`, then lowered to `hi`: `hi` when the ends are out of order.
                let raised = if Fixed::compare(value, lo).is_lt() { lo } else { value };
                if Fixed::compare(raised, hi).is_gt() { hi } else { raised }
            }
        }
    }

    /// The moonshot source, fully parenthesised.
    pub fn source(&self) -> String {
        let mut text = String::new();
        self.render(&mut text);
        text
    }

    fn render(&self, out: &mut String) {
        let binary = |out: &mut String, a: &Expr, op: &str, b: &Expr| {
            out.push('(');
            a.render(out);
            write!(out, " {op} ").unwrap();
            b.render(out);
            out.push(')');
        };
        match self {
            Expr::Var(id) => write!(out, "{id}").unwrap(),
            Expr::Neg(e) => {
                out.push('-');
                e.render(out);
            }
            Expr::Abs(e) => {
                out.push_str("abs(");
                e.render(out);
                out.push(')');
            }
            Expr::Add(a, b, overflow) | Expr::Sub(a, b, overflow) => {
                let op = if matches!(self, Expr::Sub(..)) { "-" } else { "+" };
                match overflow {
                    Overflow::Checked => binary(out, a, op, b),
                    Overflow::Saturate | Overflow::Wrap => {
                        let name = if *overflow == Overflow::Wrap { "wrap" } else { "saturate" };
                        write!(out, "{name}").unwrap();
                        binary(out, a, op, b);
                    }
                }
            }
            Expr::Mul(a, b) => binary(out, a, "*", b),
            Expr::Div {
                dividend,
                divisor,
                quotient,
                guard,
            } => {
                if *guard == Guard::Saturate {
                    out.push_str("saturate");
                }
                out.push('(');
                binary(out, dividend, "/", divisor);
                write!(out, " as {quotient})").unwrap();
            }
            Expr::Convert(e, ty, guard) => {
                if *guard == Guard::Saturate {
                    out.push_str("saturate");
                }
                out.push('(');
                e.render(out);
                write!(out, " as {ty})").unwrap();
            }
            Expr::Clamp { value, lo, hi } => {
                out.push_str("clamp(");
                value.render(out);
                out.push_str(", lo: ");
                lo.render(out);
                out.push_str(", hi: ");
                hi.render(out);
                out.push(')');
            }
        }
    }
}

/// A checked operation's result: on failure, the failure is recorded and the substitute goes on.
fn checked(faults: &mut Vec<Fault>, result: Result<Fixed, Fault>, substitute: Fixed) -> Fixed {
    result.unwrap_or_else(|fault| {
        faults.push(fault);
        substitute
    })
}

/// Typed variables and expressions over them, with the model's answer for each expression.
#[derive(Debug, Clone)]
pub struct Program {
    pub seed: u64,
    vars: Vec<Fixed>,
    pub cases: Vec<Case>,
}

#[derive(Debug, Clone)]
pub struct Case {
    pub test: Test,
    pub expected: Evaluation,
}

/// What a case stores in the test words.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Test {
    /// The expression's words.
    Value(Expr),
    /// An `int`: 1 if `lhs op rhs` holds, else 0, chosen by an `if`.
    Compare(CmpOp, Expr, Expr),
}

/// A comparison (semantics 3.1): exact, whatever the operands' types, with ±0 equal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CmpOp {
    Lt,
    Le,
    Eq,
    Ne,
    Ge,
    Gt,
}

impl CmpOp {
    const ALL: [CmpOp; 6] = [CmpOp::Lt, CmpOp::Le, CmpOp::Eq, CmpOp::Ne, CmpOp::Ge, CmpOp::Gt];

    fn symbol(self) -> &'static str {
        match self {
            CmpOp::Lt => "<",
            CmpOp::Le => "<=",
            CmpOp::Eq => "==",
            CmpOp::Ne => "!=",
            CmpOp::Ge => ">=",
            CmpOp::Gt => ">",
        }
    }

    fn holds(self, order: Ordering) -> bool {
        match self {
            CmpOp::Lt => order.is_lt(),
            CmpOp::Le => order.is_le(),
            CmpOp::Eq => order.is_eq(),
            CmpOp::Ne => order.is_ne(),
            CmpOp::Ge => order.is_ge(),
            CmpOp::Gt => order.is_gt(),
        }
    }
}

impl Test {
    /// The model's answer: for a comparison, the `int` it stores, with the failed checks of the
    /// left operand and then the right one's.
    pub fn evaluate(&self, vars: &[Fixed]) -> Evaluation {
        match self {
            Test::Value(expr) => expr.evaluate(vars),
            Test::Compare(op, lhs, rhs) => {
                let mut faults = Vec::new();
                let (a, b) = (lhs.eval(vars, &mut faults), rhs.eval(vars, &mut faults));
                let holds = op.holds(Fixed::compare(a, b));
                let value = Fixed::from_units(Ty::INT, i32::from(holds)).expect("0 and 1 are ints");
                Evaluation { value, faults }
            }
        }
    }

    /// The statement that stores the result at `slot`.
    fn statement(&self, slot: usize) -> String {
        match self {
            Test::Value(expr) => format!("$tests::set_raw(slot: {slot}, value: {});", expr.source()),
            Test::Compare(op, lhs, rhs) => format!(
                "if {} {} {} {{ $tests::set_raw(slot: {slot}, value: 1); }} \
                 else {{ $tests::set_raw(slot: {slot}, value: 0); }}",
                lhs.source(),
                op.symbol(),
                rhs.source()
            ),
        }
    }
}

/// Whether the compiler can compare an `a` with a `b`: the type that holds both exactly, at the
/// larger scale with the finer resolution, takes at most two words (`typeck::exact_common`).
fn comparable(a: Ty, b: Ty) -> bool {
    let finest = |t: Ty| i32::from(t.scale.exponent()) - t.precision.fraction_bits() as i32;
    let bits = i32::from(a.scale.max(b.scale).exponent()) - finest(a).min(finest(b));
    bits <= Precision::Double.fraction_bits() as i32
}

/// The shape of what [`Program::generate`] builds.
#[derive(Debug, Clone, Copy)]
pub struct Shape {
    pub cases: usize,
    /// The deepest an expression nests; a variable is depth 0.
    pub max_depth: u32,
    /// Whether expressions use `saturate(…)` and `wrap(…)`, or only checked arithmetic.
    pub saturate_and_wrap: bool,
}

impl Default for Shape {
    fn default() -> Self {
        Shape {
            cases: 16,
            max_depth: 3,
            saturate_and_wrap: true,
        }
    }
}

/// The scales variables are drawn from: the range Luminary's own quantities use, from B-6
/// fractions up to B20 positions, which keeps the products and quotients of two of them within
/// what a program would write.
const SCALES: std::ops::RangeInclusive<i64> = -6..=20;

impl Program {
    /// A program from `seed`. The same seed always gives the same program.
    pub fn generate(seed: u64, shape: Shape) -> Program {
        let mut rng = Rng::new(seed);
        let mut generator = Generator {
            rng: &mut rng,
            vars: Vec::new(),
            max_depth: shape.max_depth,
            saturate_and_wrap: shape.saturate_and_wrap,
        };
        let tests: Vec<Test> = (0..shape.cases).map(|_| generator.test()).collect();
        let vars = generator.vars;
        let cases = tests
            .into_iter()
            .map(|test| {
                let expected = test.evaluate(&vars);
                Case { test, expected }
            })
            .collect();
        Program { seed, vars, cases }
    }

    pub fn vars(&self) -> &[Fixed] {
        &self.vars
    }

    /// The variables' declarations, one a line: `var v0: sp<B3> = 0.375;`.
    pub fn declarations(&self) -> String {
        let mut text = String::new();
        for (index, value) in self.vars.iter().enumerate() {
            let (numerator, exponent) = value.exact();
            writeln!(
                text,
                "var {}: {} = {};",
                VarId(index),
                value.ty(),
                agc::arith::fixed::decimal(numerator, exponent)
            )
            .unwrap();
        }
        text
    }

    /// A program for `tests/programs` that stores the results of the cases, as many as fit, in
    /// the test words with `$tests::set_raw`, with an `expect:` header for each word.
    ///
    /// It runs under the `continue` policy, so a failed check gives its substitute (which the
    /// model's value has) and the program goes on. `alarm_code` gives each failed check's code,
    /// which the compiler owns: the `expect-alarm:` header says what `FAILREG` keeps of them, the
    /// first, the second and the most recent, with bit 15 set on it after more than three.
    pub fn test_program(&self, alarm_code: impl Fn(Fault) -> u16) -> String {
        let mut stores = String::new();
        let mut expects = String::new();
        let mut faults = Vec::new();
        let mut slot = 0;
        for case in &self.cases {
            let words = case.expected.value.words();
            let words: &[Word] = match &words {
                Words::Single(word) => std::slice::from_ref(word),
                Words::Double(double) => &[double.hi, double.lo],
            };
            if slot + words.len() > TEST_WORDS {
                break;
            }
            writeln!(stores, "    {}", case.test.statement(slot)).unwrap();
            for word in words {
                writeln!(expects, "// expect: TESTW{slot} = {}", word.as_i16()).unwrap();
                slot += 1;
            }
            faults.extend(case.expected.faults.iter().map(|&fault| alarm_code(fault)));
        }
        let mut text = format!("// Generated by harness::generate from seed {}.\n", self.seed);
        let failreg = match *faults.as_slice() {
            [] => vec![],
            [first] => vec![first],
            [first, second] => vec![first, second],
            [first, second, .., last] => {
                let more = if faults.len() > 3 { 0o40000 } else { 0 };
                vec![first, second, last | more]
            }
        };
        if !failreg.is_empty() {
            let codes: Vec<String> = failreg.iter().map(|code| format!("{code:05o}")).collect();
            writeln!(text, "// expect-alarm: {}", codes.join(" ")).unwrap();
        }
        text.push_str(&expects);
        // A job of its own, so that a failed check goes on with its substitute value.
        text.push_str("job TEST (priority: 10, on_error: OnError::Continue) {\n    state start () {\n");
        for line in self.declarations().lines() {
            writeln!(text, "        {line}").unwrap();
        }
        for line in stores.lines() {
            writeln!(text, "    {line}").unwrap();
        }
        text.push_str("        done;\n    }\n}\n\nstate main () {\n    $core::start(TEST);\n    done;\n}\n");
        text
    }
}

/// The words `$tests::set_raw` can fill: `TESTW0` to `TESTW15`.
pub const TEST_WORDS: usize = 16;

struct Generator<'a> {
    rng: &'a mut Rng,
    vars: Vec<Fixed>,
    max_depth: u32,
    saturate_and_wrap: bool,
}

impl Generator<'_> {
    /// A case: a comparison one time in three, otherwise an expression's value.
    fn test(&mut self) -> Test {
        if !self.rng.one_in(3) {
            return Test::Value(self.expr(self.max_depth, false));
        }
        let mut lhs = self.expr(self.max_depth - 1, false);
        // A difference of two equal values: zero, which the AGC may give as −0.
        if self.rng.one_in(6) {
            let same = self.near(&lhs, 0);
            lhs = Expr::Sub(Box::new(lhs), Box::new(same), Overflow::Checked);
        }
        // The other side is a value at or next to this one a third of the time, so equality and
        // the boundaries come up, a variable near its scale a third, and anything the rest.
        let rhs = match self.rng.below(3) {
            0 => {
                let offset = *self.rng.pick(&[-1, 0, 0, 1]);
                self.near(&lhs, offset)
            }
            1 => {
                let near = i64::from(self.ty(&lhs).scale.exponent()) + self.rng.range(-3, 3);
                let near = near.clamp(*SCALES.start(), *SCALES.end()) as i16;
                let sp = self.rng.one_in(2);
                self.var(sp, Some(Scale::new(near)))
            }
            _ => self.expr(self.max_depth - 1, false),
        };
        // An operand at a scale past the variables' (a quotient's, say) may still be too fine for
        // a variable at the nearest scale they have: then the case is the value instead.
        let rhs = if comparable(self.ty(&lhs), self.ty(&rhs)) {
            rhs
        } else {
            let scale = i64::from(self.ty(&lhs).scale.exponent()).clamp(*SCALES.start(), *SCALES.end());
            let var = self.var(false, Some(Scale::new(scale as i16)));
            if !comparable(self.ty(&lhs), self.ty(&var)) {
                return Test::Value(lhs);
            }
            var
        };
        let (lhs, rhs) = if self.rng.one_in(2) { (lhs, rhs) } else { (rhs, lhs) };
        Test::Compare(*self.rng.pick(&CmpOp::ALL), lhs, rhs)
    }

    /// A new variable `offset` units of its type from `e`'s value (truncated to the type), of a
    /// type the same as or next to `e`'s.
    fn near(&mut self, e: &Expr, offset: i32) -> Expr {
        let value = self.value(e);
        // Half the time the value's own type, so the variable is the value exactly (when that's
        // a type a variable can have); otherwise one next to it, which may drop bits.
        let own = value.ty();
        let ty = if SCALES.contains(&i64::from(own.scale.exponent())) && self.rng.one_in(2) {
            own
        } else {
            let precision = if self.rng.one_in(2) {
                Precision::Single
            } else {
                Precision::Double
            };
            let exponent = i64::from(own.scale.exponent()) + self.rng.range(-2, 2);
            Ty {
                precision,
                scale: Scale::new(exponent.clamp(*SCALES.start(), *SCALES.end()) as i16),
            }
        };
        let units = value.saturating_convert(ty).units().saturating_add(offset);
        let value = Fixed::from_units(ty, units).unwrap_or(Fixed::limit(ty, units < 0));
        self.vars.push(value);
        Expr::Var(VarId(self.vars.len() - 1))
    }

    /// An expression at most `depth` deep; single precision if `sp`.
    fn expr(&mut self, depth: u32, sp: bool) -> Expr {
        // Leaves get likelier further down, and the top is never one.
        if depth == 0 || (depth < self.max_depth && self.rng.one_in(u64::from(depth) + 1)) {
            return self.var(sp, None);
        }
        let below = depth - 1;
        // Weights: + and - most (they're most of real code), then the rest evenly. `*` makes a
        // `dp`, so it isn't a choice where an `sp` is needed.
        let choice = self.rng.below(if sp { 10 } else { 12 });
        match choice {
            0..=2 => {
                let (a, b) = self.operands(below, sp);
                Expr::Add(Box::new(a), Box::new(b), self.overflow())
            }
            3..=4 => {
                let (a, b) = self.operands(below, sp);
                Expr::Sub(Box::new(a), Box::new(b), self.overflow())
            }
            5 => Expr::Neg(Box::new(self.expr(below, sp))),
            6 => Expr::Abs(Box::new(self.expr(below, sp))),
            7 => self.div(below, sp),
            8 => self.convert(below, sp),
            9 => self.clamp(below, sp),
            _ => {
                let a = self.expr(below, false);
                let sp = !self.rng.one_in(3);
                let b = self.expr(below, sp);
                Expr::Mul(Box::new(a), Box::new(b))
            }
        }
    }

    /// Two operands for `+` or `-`: the second is a variable near the first's scale half the
    /// time, so values meet both at the same scale and a few bits apart. It stays in [`SCALES`]:
    /// a `dp` much finer than B-6 has more digits than a literal may (38).
    fn operands(&mut self, depth: u32, sp: bool) -> (Expr, Expr) {
        let a = self.expr(depth, sp);
        let b = if self.rng.one_in(2) {
            let near = i64::from(self.ty(&a).scale.exponent()) + self.rng.range(-3, 3);
            let near = near.clamp(*SCALES.start(), *SCALES.end()) as i16;
            self.var(sp, Some(Scale::new(near)))
        } else {
            self.expr(depth, sp)
        };
        if self.rng.one_in(2) { (a, b) } else { (b, a) }
    }

    fn overflow(&mut self) -> Overflow {
        match self.rng.below(6) {
            0 if self.saturate_and_wrap => Overflow::Saturate,
            1 if self.saturate_and_wrap => Overflow::Wrap,
            _ => Overflow::Checked,
        }
    }

    fn guard(&mut self) -> Guard {
        if self.rng.one_in(4) && self.saturate_and_wrap {
            Guard::Saturate
        } else {
            Guard::Checked
        }
    }

    /// A division into a scale that, three times in four, holds the quotient. Its divisor is a
    /// `dp` half the time when the quotient may be one (`DDV`), and by an `sp` the quotient is a
    /// `dp` half the time.
    fn div(&mut self, depth: u32, sp: bool) -> Expr {
        let dividend = self.expr(depth, false);
        let divisor = if sp || self.rng.one_in(2) {
            self.expr(depth, true)
        } else {
            // A `dp`: an `sp` widens to one at its scale, which always holds it.
            let e = self.expr(depth, false);
            match self.ty(&e) {
                Ty {
                    precision: Precision::Single,
                    scale,
                } => Expr::Convert(Box::new(e), Ty::dp(scale), Guard::Checked),
                _ => e,
            }
        };
        let (a, b) = (self.value(&dividend), self.value(&divisor));
        let scale = match (magnitude_exponent(a), magnitude_exponent(b)) {
            // log2 |a / b| < ea − eb + 1.
            (Some(ea), Some(eb)) if self.rng.below(4) != 0 => ea - eb + 1 + self.rng.range(0, 2) as i32,
            (Some(ea), Some(eb)) => ea - eb + self.rng.range(-3, 0) as i32,
            _ => i32::from(Scale::quotient(self.ty(&dividend).scale, self.ty(&divisor).scale).exponent()),
        };
        let scale = Scale::new(scale.clamp(-14, 28) as i16);
        // By an `sp`, where a `dp` may go, half the quotients are `dp`s.
        let double = b.ty().precision == Precision::Double || (!sp && self.rng.one_in(2));
        Expr::Div {
            dividend: Box::new(dividend),
            divisor: Box::new(divisor),
            quotient: if double { Ty::dp(scale) } else { Ty::sp(scale) },
            guard: self.guard(),
        }
    }

    /// `clamp` with ends that are variables at the value's scale, so they convert to its type.
    fn clamp(&mut self, depth: u32, sp: bool) -> Expr {
        let value = self.expr(depth, sp);
        let ty = self.ty(&value);
        // A `dp` end only within [`SCALES`], where its literal isn't too long; an `sp` one widens.
        let single = ty.precision == Precision::Single || !SCALES.contains(&i64::from(ty.scale.exponent()));
        let lo = self.var(single, Some(ty.scale));
        let hi = self.var(single, Some(ty.scale));
        Expr::Clamp {
            value: Box::new(value),
            lo: Box::new(lo),
            hi: Box::new(hi),
        }
    }

    /// An `as` to a type near the value: one that holds it three times in four.
    fn convert(&mut self, depth: u32, sp: bool) -> Expr {
        let e = self.expr(depth, false);
        let value = self.value(&e);
        let precision = if sp || self.rng.one_in(2) {
            Precision::Single
        } else {
            Precision::Double
        };
        let exponent = match magnitude_exponent(value) {
            Some(exponent) if self.rng.below(4) != 0 => exponent + self.rng.range(0, 3) as i32,
            Some(exponent) => exponent - self.rng.range(1, 3) as i32,
            None => i32::from(self.ty(&e).scale.exponent()) + self.rng.range(-3, 3) as i32,
        };
        let ty = Ty {
            precision,
            scale: Scale::new(exponent.clamp(-14, 28) as i16),
        };
        Expr::Convert(Box::new(e), ty, self.guard())
    }

    /// A new variable: `sp` three times in four (always if `sp`), at `scale` or a random one.
    fn var(&mut self, sp: bool, scale: Option<Scale>) -> Expr {
        let precision = if sp || self.rng.below(4) != 0 {
            Precision::Single
        } else {
            Precision::Double
        };
        let scale = scale.unwrap_or_else(|| Scale::new(self.rng.range(*SCALES.start(), *SCALES.end()) as i16));
        let ty = Ty { precision, scale };
        let max = precision.max_units();
        // A quarter of the values are the ones where arithmetic goes wrong if it's going to.
        let units = if self.rng.one_in(4) {
            *self.rng.pick(&[0, 1, -1, max, -max, max / 2, -(max / 2) - 1, max - 1])
        } else {
            self.rng.range(-i64::from(max), i64::from(max)) as i32
        };
        let value = Fixed::from_units(ty, units).expect("units are within the type's range");
        self.vars.push(value);
        Expr::Var(VarId(self.vars.len() - 1))
    }

    fn value(&self, e: &Expr) -> Fixed {
        e.evaluate(&self.vars).value
    }

    fn ty(&self, e: &Expr) -> Ty {
        self.value(e).ty()
    }
}

/// `e` with |value| < 2^e and |value| ≥ 2^(e−1), or `None` for zero.
fn magnitude_exponent(value: Fixed) -> Option<i32> {
    let (numerator, exponent) = value.exact();
    (numerator != 0).then(|| exponent + (32 - numerator.unsigned_abs().leading_zeros()) as i32)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_same_seed_gives_the_same_program() {
        let a = Program::generate(7, Shape::default());
        let b = Program::generate(7, Shape::default());
        assert_eq!(a.declarations(), b.declarations());
        let sources = |p: &Program| p.cases.iter().map(|c| c.test.statement(0)).collect::<Vec<_>>();
        assert_eq!(sources(&a), sources(&b));
        assert_ne!(sources(&a), sources(&Program::generate(8, Shape::default())));
    }

    #[test]
    fn rendering() {
        let v = |i| Box::new(Expr::Var(VarId(i)));
        let e = Expr::Div {
            dividend: Box::new(Expr::Mul(v(0), Box::new(Expr::Neg(v(1))))),
            divisor: Box::new(Expr::Add(v(2), v(3), Overflow::Wrap)),
            quotient: Ty::sp(Scale::new(-2)),
            guard: Guard::Saturate,
        };
        assert_eq!(e.source(), "saturate(((v0 * -v1) / wrap(v2 + v3)) as sp<B-2>)");
        let e = Expr::Convert(Box::new(Expr::Abs(v(0))), Ty::dp(Scale::new(9)), Guard::Checked);
        assert_eq!(e.source(), "(abs(v0) as dp<B9>)");
    }

    #[test]
    fn declarations_are_exact() {
        let program = Program {
            seed: 0,
            vars: vec![
                Fixed::from_units(Ty::sp(Scale::new(0)), 6144).unwrap(),
                Fixed::from_units(Ty::dp(Scale::new(24)), -3).unwrap(),
            ],
            cases: Vec::new(),
        };
        assert_eq!(
            program.declarations(),
            "var v0: sp<B0> = 0.375;\nvar v1: dp<B24> = -0.1875;\n"
        );
    }

    /// A test program stores the passing cases' words one after another, and expects each.
    #[test]
    fn test_programs_store_each_passing_result() {
        let sp0 = Ty::sp(Scale::new(0));
        let v = |i| Box::new(Expr::Var(VarId(i)));
        let vars = vec![
            Fixed::limit(sp0, false),
            Fixed::from_units(sp0, 1).unwrap(),
            Fixed::from_units(Ty::sp(Scale::new(1)), -3).unwrap(),
        ];
        let tests = [
            Test::Value(Expr::Mul(v(2), v(1))),
            Test::Value(Expr::Add(v(0), v(1), Overflow::Checked)),
            // 2^-14 < −3 × 2^-13 is false: 0.
            Test::Compare(CmpOp::Lt, *v(1), *v(2)),
            Test::Value(Expr::Neg(v(2))),
        ];
        let cases = tests
            .into_iter()
            .map(|test| Case {
                expected: test.evaluate(&vars),
                test,
            })
            .collect();
        let program = Program { seed: 5, vars, cases };
        assert_eq!(
            program.test_program(|_| 0o3001),
            "// Generated by harness::generate from seed 5.\n\
             // expect-alarm: 03001\n\
             // expect: TESTW0 = 0\n\
             // expect: TESTW1 = -3\n\
             // expect: TESTW2 = 16383\n\
             // expect: TESTW3 = 0\n\
             // expect: TESTW4 = 3\n\
             job TEST (priority: 10, on_error: OnError::Continue) {\n\
             \x20   state start () {\n\
             \x20       var v0: sp<B0> = 0.99993896484375;\n\
             \x20       var v1: sp<B0> = 0.00006103515625;\n\
             \x20       var v2: sp<B1> = -0.0003662109375;\n\
             \x20       $tests::set_raw(slot: 0, value: (v2 * v1));\n\
             \x20       $tests::set_raw(slot: 2, value: (v0 + v1));\n\
             \x20       if v1 < v2 { $tests::set_raw(slot: 3, value: 1); } else { $tests::set_raw(slot: 3, value: 0); }\n\
             \x20       $tests::set_raw(slot: 4, value: -v2);\n\
             \x20       done;\n\
             \x20   }\n\
             }\n\
             \n\
             state main () {\n\
             \x20   $core::start(TEST);\n\
             \x20   done;\n\
             }\n"
        );
        for seed in 0..50 {
            let text = Program::generate(seed, Shape::default()).test_program(|_| 0o3001);
            assert!(text.matches("// expect:").count() <= TEST_WORDS, "{text}");
        }
    }

    #[test]
    fn continue_substitutes_and_records_each_failure() {
        let max = Fixed::limit(Ty::sp(Scale::new(0)), false);
        let one = Fixed::from_units(Ty::sp(Scale::new(0)), 1).unwrap();
        let vars = [max, one];
        let v = |i| Box::new(Expr::Var(VarId(i)));
        // (max + 1) fails and gives max; max − (max + 1) is then 0, and fits.
        let e = Expr::Sub(v(0), Box::new(Expr::Add(v(0), v(1), Overflow::Checked)), Overflow::Checked);
        let evaluation = e.evaluate(&vars);
        assert_eq!(evaluation.faults, vec![Fault::Overflow]);
        assert!(evaluation.value.is_zero());
        assert_eq!(evaluation.checked(), Err(Fault::Overflow));
        // The same with saturate inside: no failure at all.
        let e = Expr::Sub(v(0), Box::new(Expr::Add(v(0), v(1), Overflow::Saturate)), Overflow::Checked);
        assert_eq!(e.evaluate(&vars).checked(), Ok(Fixed::zero(Ty::sp(Scale::new(0)))));
    }

    /// Over many seeds, every kind of expression (`dp * dp` apart from `dp * sp`) and every failure
    /// comes up, and most expressions pass: a generator that only made failures would test only the checks. Each
    /// comparison comes out both ways, and some compare equal values.
    #[test]
    fn programs_cover_the_arithmetic() {
        let mut kinds = [0usize; 12];
        let mut faults = [0usize; 4];
        // For each comparison, how often it fails and holds; how many compare equal values, and
        // how many an `sp` with a `dp`.
        let mut outcomes = [[0usize; 2]; 6];
        let (mut equal, mut mixed) = (0, 0);
        let mut passing = 0;
        let mut total = 0;
        for seed in 0..300 {
            let program = Program::generate(seed, Shape::default());
            let is_dp = |e: &Expr| e.evaluate(program.vars()).value.ty().precision == Precision::Double;
            for case in &program.cases {
                total += 1;
                match &case.test {
                    Test::Value(expr) => count_kinds(expr, &mut kinds, &is_dp),
                    Test::Compare(op, lhs, rhs) => {
                        count_kinds(lhs, &mut kinds, &is_dp);
                        count_kinds(rhs, &mut kinds, &is_dp);
                        let (a, b) = (lhs.evaluate(program.vars()).value, rhs.evaluate(program.vars()).value);
                        let index = CmpOp::ALL.iter().position(|o| o == op).unwrap();
                        let holds = case.expected.value.units() == 1;
                        outcomes[index][usize::from(holds)] += 1;
                        equal += usize::from(Fixed::compare(a, b).is_eq());
                        mixed += usize::from(a.ty().precision != b.ty().precision);
                    }
                }
                match case.expected.checked() {
                    Ok(value) => {
                        passing += 1;
                        assert!(Fixed::from_units(value.ty(), value.units()).is_some());
                    }
                    Err(fault) => faults[fault as usize] += 1,
                }
            }
        }
        assert!(kinds.iter().all(|&n| n > 100), "kinds of expression: {kinds:?}");
        assert!(faults.iter().all(|&n| n > 10), "failures: {faults:?}");
        assert!(outcomes.iter().flatten().all(|&n| n > 5), "comparisons: {outcomes:?}");
        assert!(equal > 100 && mixed > 100, "{equal} equal, {mixed} sp with dp");
        let share = passing as f64 / total as f64;
        assert!((0.5..0.9).contains(&share), "{passing} of {total} pass");
    }

    fn count_kinds(e: &Expr, kinds: &mut [usize; 12], is_dp: &impl Fn(&Expr) -> bool) {
        let (kind, children): (usize, Vec<&Expr>) = match e {
            Expr::Var(_) => (0, vec![]),
            Expr::Neg(a) => (1, vec![a]),
            Expr::Abs(a) => (2, vec![a]),
            Expr::Add(a, b, _) => (3, vec![a, b]),
            Expr::Sub(a, b, _) => (4, vec![a, b]),
            Expr::Mul(a, b) if is_dp(b) => (9, vec![a, b]),
            Expr::Mul(a, b) => (5, vec![a, b]),
            Expr::Div { dividend, divisor, .. } if is_dp(divisor) => (10, vec![dividend, divisor]),
            Expr::Div {
                dividend,
                divisor,
                quotient,
                ..
            } if quotient.precision == Precision::Double => (11, vec![dividend, divisor]),
            Expr::Div { dividend, divisor, .. } => (6, vec![dividend, divisor]),
            Expr::Convert(a, ..) => (7, vec![a]),
            Expr::Clamp { value, lo, hi } => (8, vec![value, lo, hi]),
        };
        kinds[kind] += 1;
        for child in children {
            count_kinds(child, kinds, is_dp);
        }
    }
}
