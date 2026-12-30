//! The runtime's interface, runtime/interface.moon, read into types: what each routine compiled
//! code calls reads and writes, how it goes on (returns, yields, leaves the job), and what it costs.
//! docs/runtime.md section 5 describes the file.
//!
//! The file is Moonshot syntax with forms programs can't write (`extern fn`, `extern output`), so
//! it has its own small parser over the syntax crate's lexer.

use std::{
    collections::HashMap,
    fmt,
    ops::{Add, Mul},
    sync::LazyLock,
};

use agc::runtime::{Symbol, SymbolKind};
use syntax::{
    FileId,
    index::Idx,
    lexer::{self, Spanned, Tok},
};

/// Memory cycles, 11.72 µs each: the unit every cost is in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
pub struct Mct(u64);

impl Mct {
    #[must_use]
    pub const fn new(cycles: u64) -> Self {
        Mct(cycles)
    }

    #[must_use]
    pub const fn get(self) -> u64 {
        self.0
    }
}

impl Add for Mct {
    type Output = Mct;
    fn add(self, other: Mct) -> Mct {
        Mct(self.0.checked_add(other.0).expect("a cost in MCT overflows u64"))
    }
}

impl Mul<u64> for Mct {
    type Output = Mct;
    fn mul(self, n: u64) -> Mct {
        Mct(self.0.checked_mul(n).expect("a cost in MCT overflows u64"))
    }
}

impl fmt::Display for Mct {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} mct", self.0)
    }
}

/// What a cost grows with, counted in the program being built.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Quantity {
    Jobs,
    Tasks,
    /// Entries on the timer list.
    Timers,
}

/// A cost that may grow with the program: `base + Σ per × quantity + per × quantity²`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cost {
    pub base: Mct,
    pub terms: Vec<(Quantity, Mct)>,
    pub square: Option<(Quantity, Mct)>,
}

impl Cost {
    #[must_use]
    pub fn fixed(base: Mct) -> Self {
        Cost {
            base,
            terms: Vec::new(),
            square: None,
        }
    }

    /// The cost when each quantity is `count(q)`.
    #[must_use]
    pub fn at(&self, count: impl Fn(Quantity) -> u64) -> Mct {
        let terms = self.terms.iter().fold(self.base, |sum, &(q, per)| sum + per * count(q));
        match self.square {
            Some((q, per)) => terms + per * count(q) * count(q),
            None => terms,
        }
    }
}

/// A call's cost: the whole of it, and the part with interrupts inhibited, which is no more.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuntimeCost {
    pub path: Cost,
    pub inhibited: Cost,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CostShape {
    Call(RuntimeCost),
}

/// How control goes on after the call.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Behaviour {
    /// To the instruction after the calling sequence.
    Returns,
    /// There too, but the job gives way first and goes on when the scheduler picks it again.
    Yields,
    /// Never back: the job, the task or the program ends, or the computer restarts.
    Leaves,
    /// Back, or out of the job (`OWNWORD`).
    ReturnsOrLeaves,
    /// To an entry the compiler knows from what came before: a save's return, an exit's arm.
    ContinuesToEntry,
    /// Back, unless the running root's `on_error` says to stop (`CHKFAIL`).
    DependsOnError,
}

impl Behaviour {
    /// Whether the call may come back past its calling sequence.
    #[must_use]
    pub fn returns(self) -> bool {
        matches!(
            self,
            Behaviour::Returns | Behaviour::Yields | Behaviour::ReturnsOrLeaves | Behaviour::DependsOnError
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Reg {
    A,
    L,
}

/// Where an argument or a result goes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    A,
    L,
    /// A double, in A and L.
    AL,
    /// The word after the `TC`.
    Inline,
    /// The two words after it, a `2CADR`.
    Inline2,
}

impl Place {
    #[must_use]
    pub fn regs(self) -> &'static [Reg] {
        match self {
            Place::A => &[Reg::A],
            Place::L => &[Reg::L],
            Place::AL => &[Reg::A, Reg::L],
            Place::Inline | Place::Inline2 => &[],
        }
    }
}

/// Where a call may be made (semantics 8.4).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Context {
    Job,
    Interrupt,
    Pinball,
    Restart,
}

/// `None` is `any`.
pub type Contexts = Option<Vec<Context>>;

/// What a call asks of interrupts and gives back (docs/runtime.md section 4).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Interrupts {
    Any,
    /// The caller must hold `INHINT`, and gets it back.
    Inhibited,
    /// It returns inhibited however it was called.
    Inhibits,
    /// It returns with interrupts enabled.
    Releases,
}

/// A name a program writes: `$clock::now`, or bare for an intrinsic (`alarm`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Name {
    pub module: Option<String>,
    pub name: String,
}

impl fmt::Display for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.module {
            Some(module) => write!(f, "{module}::{}", self.name),
            None => f.write_str(&self.name),
        }
    }
}

/// One `extern fn` or `extern output`.
#[derive(Debug, Clone)]
pub struct Call {
    pub name: Name,
    pub symbol: Symbol,
    /// For an output, the erasable word or flag that holds the commanded value.
    pub latch: Option<String>,
    pub behaviour: Behaviour,
    /// `None` where it isn't declared yet.
    pub cost: Option<CostShape>,
    /// The registers it reads (its arguments) and writes (its result and what it loses), besides
    /// the Q every `TC` writes.
    pub reads: Vec<Reg>,
    pub writes: Vec<Reg>,
    /// It returns with no overflow in A, so an interrupt can be taken after it.
    pub a_clean_on_return: bool,
    pub contexts: Contexts,
    pub interrupts: Option<Interrupts>,
    pub interp: bool,
    /// Each parameter and where its argument goes, in the order they're written.
    pub pass: Vec<(String, Place)>,
    pub result: Option<Place>,
}

pub struct Interface {
    calls: HashMap<Symbol, Call>,
    by_name: HashMap<Name, Symbol>,
}

impl Interface {
    /// The entry for a symbol that is code: every one has one.
    #[must_use]
    pub fn call(&self, symbol: Symbol) -> Option<&Call> {
        self.calls.get(&symbol)
    }

    /// The routine a program's name for it calls.
    #[must_use]
    pub fn named(&self, module: Option<&str>, name: &str) -> Option<&Call> {
        let name = Name {
            module: module.map(str::to_owned),
            name: name.to_owned(),
        };
        self.calls.get(self.by_name.get(&name)?)
    }

    pub fn calls(&self) -> impl Iterator<Item = &Call> {
        self.calls.values()
    }
}

pub const SOURCE: &str = include_str!("../../../runtime/interface.moon");

static INTERFACE: LazyLock<Interface> = LazyLock::new(|| parse(SOURCE).unwrap_or_else(|e| panic!("runtime/interface.moon: {e}")));

/// The runtime's interface. The file is part of the compiler, and a test parses it, so this can't
/// fail in a build that passed its tests.
#[must_use]
pub fn interface() -> &'static Interface {
    &INTERFACE
}

/// An error in the file: where, and what.
#[derive(Debug, PartialEq, Eq)]
pub struct Error {
    pub line: usize,
    pub message: String,
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "line {}: {}", self.line, self.message)
    }
}

/// Reads an interface file.
///
/// # Errors
///
/// The first thing wrong with it: a token out of place, an unknown field or value, a label that
/// isn't an `agc::runtime::Symbol` of code, two entries for one, or a symbol of code with none.
pub fn parse(text: &str) -> Result<Interface, Error> {
    let (tokens, diagnostics) = lexer::lex(FileId::new(0), text);
    if let Some(d) = diagnostics.iter().next() {
        let at = d.primary.span.lo as usize;
        return Err(Error {
            line: line_of(text, at),
            message: d.message.clone(),
        });
    }
    let mut p = Parser { text, tokens, pos: 0 };
    let mut calls = HashMap::new();
    let mut by_name = HashMap::new();
    while p.peek().is_some() {
        let line = p.line();
        let call = p.extern_()?;
        let err = |message| Err(Error { line, message });
        if by_name.insert(call.name.clone(), call.symbol).is_some() {
            return err(format!("`{}` is declared twice", call.name));
        }
        if let Some(other) = calls.insert(call.symbol, call) {
            return err(format!("{} is the label of two entries", other.symbol));
        }
    }
    let missing: Vec<_> = Symbol::ALL
        .into_iter()
        .filter(|s| s.kind() == SymbolKind::Code && !calls.contains_key(s))
        .map(Symbol::name)
        .collect();
    if !missing.is_empty() {
        return Err(Error {
            line: line_of(text, text.len()),
            message: format!("no entry for {}", missing.join(", ")),
        });
    }
    Ok(Interface { calls, by_name })
}

fn line_of(text: &str, at: usize) -> usize {
    text[..at.min(text.len())].matches('\n').count() + 1
}

struct Parser<'t> {
    text: &'t str,
    tokens: Vec<Spanned<'t>>,
    pos: usize,
}

/// A field's value.
enum Value<'t> {
    Word(&'t str),
    List(Vec<&'t str>),
    Map(Vec<(&'t str, Value<'t>)>),
    Cost(Cost),
}

impl<'t> Parser<'t> {
    fn peek(&self) -> Option<Tok<'t>> {
        self.tokens.get(self.pos).map(|t| t.1)
    }

    fn line(&self) -> usize {
        let at = self.tokens.get(self.pos).map_or(self.text.len(), |t| t.0 as usize);
        line_of(self.text, at)
    }

    fn fail<T>(&self, message: impl Into<String>) -> Result<T, Error> {
        Err(Error {
            line: self.line(),
            message: message.into(),
        })
    }

    fn next(&mut self) -> Result<Tok<'t>, Error> {
        let tok = self.peek();
        self.pos += 1;
        tok.map_or_else(|| self.fail("the file ends early"), Ok)
    }

    fn expect(&mut self, want: Tok<'_>) -> Result<(), Error> {
        match self.peek() {
            Some(tok) if tok == want => {
                self.pos += 1;
                Ok(())
            }
            Some(tok) => self.fail(format!("expected `{want}`, found `{tok}`")),
            None => self.fail(format!("expected `{want}`, found the end")),
        }
    }

    fn eat(&mut self, want: Tok<'_>) -> bool {
        let found = self.peek() == Some(want);
        self.pos += usize::from(found);
        found
    }

    /// A name, which may be a keyword: `$runtime::exit`, `task: Task`.
    fn word(&mut self) -> Result<&'t str, Error> {
        let start = self.tokens.get(self.pos).map(|t| (t.0, t.2));
        match self.next()? {
            Tok::Ident(name) => Ok(name),
            tok if tok.to_string().chars().all(|c| c.is_ascii_lowercase()) => {
                let (lo, hi) = start.expect("next returned a token");
                Ok(&self.text[lo as usize..hi as usize])
            }
            tok => {
                self.pos -= 1;
                self.fail(format!("expected a name, found `{tok}`"))
            }
        }
    }

    fn extern_(&mut self) -> Result<Call, Error> {
        let line = self.line();
        if self.word()? != "extern" {
            self.pos -= 1;
            return self.fail("expected `extern`");
        }
        let output = match self.word()? {
            "fn" => false,
            "output" => true,
            other => return self.fail(format!("expected `fn` or `output`, found `{other}`")),
        };
        let first = self.word()?;
        let name = if self.eat(Tok::ColonColon) {
            Name {
                module: Some(first.to_owned()),
                name: self.word()?.to_owned(),
            }
        } else {
            Name {
                module: None,
                name: first.to_owned(),
            }
        };
        self.expect(Tok::LParen)?;
        let mut params = Vec::new();
        while !self.eat(Tok::RParen) {
            let param = self.word()?;
            self.expect(Tok::Colon)?;
            self.word()?;
            params.push(param);
            if !self.eat(Tok::Comma) {
                self.expect(Tok::RParen)?;
                break;
            }
        }
        let returns_value = self.eat(Tok::Arrow);
        if returns_value {
            self.word()?;
        }
        let fields = self.map()?;
        let err = |message: String| Error { line, message };
        let entry = Entry::from_fields(fields).map_err(|message| err(format!("`{name}`: {message}")))?;
        let Some(symbol) = Symbol::from_name(entry.label) else {
            return Err(err(format!("`{name}`'s label {} isn't an agc::runtime::Symbol", entry.label)));
        };
        if symbol.kind() != SymbolKind::Code {
            return Err(err(format!("`{name}`'s label {symbol} isn't code")));
        }
        if output != entry.latch.is_some() {
            return Err(err(format!("`{name}`: an output has a latch, and only an output")));
        }
        if returns_value != entry.result.is_some() {
            return Err(err(format!("`{name}`: a result is where the value it returns goes")));
        }
        let mut pass = Vec::new();
        for param in &params {
            match entry.pass.iter().find(|(p, _)| p == param) {
                Some(&(_, place)) => pass.push(((*param).to_owned(), place)),
                None => return Err(err(format!("`{name}` doesn't say where `{param}` goes"))),
            }
        }
        if let Some((extra, _)) = entry.pass.iter().find(|(p, _)| !params.contains(p)) {
            return Err(err(format!("`{name}` has no parameter `{extra}`")));
        }
        if entry.behaviour.returns() && entry.interrupts.is_none() {
            return Err(err(format!("`{name}` returns, so it needs `interrupts`")));
        }
        let mut reads: Vec<Reg> = pass.iter().flat_map(|(_, place)| place.regs()).copied().collect();
        reads.dedup();
        let mut writes: Vec<Reg> = entry.result.map_or(&[][..], Place::regs).to_vec();
        writes.extend(entry.writes.iter().filter(|r| !writes.contains(r)).collect::<Vec<_>>());
        Ok(Call {
            name,
            symbol,
            latch: entry.latch.map(str::to_owned),
            behaviour: entry.behaviour,
            cost: entry.cost,
            reads,
            writes,
            a_clean_on_return: entry.a_clean_on_return,
            contexts: entry.contexts,
            interrupts: entry.interrupts,
            interp: entry.interp,
            pass,
            result: entry.result,
        })
    }

    /// `{ field, field: value, … }`, with a trailing comma allowed.
    fn map(&mut self) -> Result<Vec<(&'t str, Option<Value<'t>>)>, Error> {
        if !self.eat(Tok::RecordLBrace) {
            self.expect(Tok::LBrace)?;
        }
        let mut fields = Vec::new();
        while !self.eat(Tok::RBrace) {
            let field = self.word()?;
            let value = if self.eat(Tok::Colon) { Some(self.value()?) } else { None };
            fields.push((field, value));
            if !self.eat(Tok::Comma) {
                self.expect(Tok::RBrace)?;
                break;
            }
        }
        Ok(fields)
    }

    fn value(&mut self) -> Result<Value<'t>, Error> {
        match self.peek() {
            Some(Tok::LBracket) => {
                self.pos += 1;
                let mut words = Vec::new();
                while !self.eat(Tok::RBracket) {
                    words.push(self.word()?);
                    if !self.eat(Tok::Comma) {
                        self.expect(Tok::RBracket)?;
                        break;
                    }
                }
                Ok(Value::List(words))
            }
            Some(Tok::LBrace | Tok::RecordLBrace) => {
                let fields = self.map()?;
                let mut map = Vec::new();
                for (field, value) in fields {
                    match value {
                        Some(value) => map.push((field, value)),
                        None => return self.fail(format!("`{field}` needs a value here")),
                    }
                }
                Ok(Value::Map(map))
            }
            Some(Tok::Number(_)) => Ok(Value::Cost(self.cost()?)),
            _ => Ok(Value::Word(self.word()?)),
        }
    }

    /// `7mct`, `31mct + 24mct * jobs`, `3mct * jobs * jobs`.
    fn cost(&mut self) -> Result<Cost, Error> {
        let mut cost = Cost::fixed(Mct(0));
        loop {
            let Tok::Number(n) = self.next()? else {
                self.pos -= 1;
                return self.fail("expected a cost, `Nmct`");
            };
            let mct = match n.unit {
                Some((_, "mct")) if n.value.is_whole() => u64::try_from(n.value.digits).ok(),
                _ => None,
            };
            let Some(mct) = mct.map(Mct) else {
                self.pos -= 1;
                return self.fail(format!("`{}` isn't a whole number of mct", n.text));
            };
            let mut quantities = Vec::new();
            while self.eat(Tok::Star) {
                quantities.push(match self.word()? {
                    "jobs" => Quantity::Jobs,
                    "tasks" => Quantity::Tasks,
                    "timers" => Quantity::Timers,
                    other => return self.fail(format!("`{other}` isn't jobs, tasks or timers")),
                });
            }
            match quantities[..] {
                [] => cost.base = cost.base + mct,
                [q] => cost.terms.push((q, mct)),
                [q, r] if q == r && cost.square.is_none() => cost.square = Some((q, mct)),
                _ => return self.fail("a cost has terms of one quantity, and at most one square"),
            }
            if !self.eat(Tok::Plus) {
                return Ok(cost);
            }
        }
    }
}

/// An entry's fields, checked one by one.
struct Entry<'t> {
    label: &'t str,
    latch: Option<&'t str>,
    behaviour: Behaviour,
    cost: Option<CostShape>,
    writes: Vec<Reg>,
    a_clean_on_return: bool,
    contexts: Contexts,
    interrupts: Option<Interrupts>,
    interp: bool,
    pass: Vec<(&'t str, Place)>,
    result: Option<Place>,
}

impl<'t> Entry<'t> {
    fn from_fields(fields: Vec<(&'t str, Option<Value<'t>>)>) -> Result<Self, String> {
        let mut entry = Entry {
            label: "",
            latch: None,
            behaviour: Behaviour::Returns,
            cost: None,
            writes: Vec::new(),
            a_clean_on_return: false,
            contexts: Some(Vec::new()),
            interrupts: None,
            interp: false,
            pass: Vec::new(),
            result: None,
        };
        let mut seen = Vec::new();
        let mut contexts = false;
        for (field, value) in fields {
            if seen.contains(&field) {
                return Err(format!("`{field}` is given twice"));
            }
            seen.push(field);
            let word = |value: &Option<Value<'t>>| match value {
                Some(Value::Word(w)) => Ok(*w),
                _ => Err(format!("`{field}` takes a name")),
            };
            let place = |w: &str| match w {
                "A" => Ok(Place::A),
                "L" => Ok(Place::L),
                "AL" => Ok(Place::AL),
                "inline" => Ok(Place::Inline),
                "inline2" => Ok(Place::Inline2),
                _ => Err(format!("`{w}` isn't A, L, AL, inline or inline2")),
            };
            let behaviour = match field {
                "yields" => Some(Behaviour::Yields),
                "leaves" => Some(Behaviour::Leaves),
                "returns_or_leaves" => Some(Behaviour::ReturnsOrLeaves),
                "continues_to_entry" => Some(Behaviour::ContinuesToEntry),
                "depends_on_error" => Some(Behaviour::DependsOnError),
                _ => None,
            };
            if let Some(behaviour) = behaviour {
                if value.is_some() {
                    return Err(format!("`{field}` takes no value"));
                }
                if entry.behaviour != Behaviour::Returns {
                    return Err(format!("`{field}` and another of how it goes on"));
                }
                entry.behaviour = behaviour;
                continue;
            }
            match field {
                "label" => entry.label = word(&value)?,
                "latch" => entry.latch = Some(word(&value)?),
                "a_clean_on_return" if value.is_none() => entry.a_clean_on_return = true,
                "interp" if value.is_none() => entry.interp = true,
                "cost" => {
                    entry.cost = Some(match value {
                        Some(Value::Cost(cost)) => CostShape::Call(RuntimeCost {
                            inhibited: cost.clone(),
                            path: cost,
                        }),
                        _ => return Err("`cost` takes a cost, `Nmct`".to_string()),
                    });
                }
                "contexts" => {
                    contexts = true;
                    entry.contexts = match value {
                        Some(Value::Word("any")) => None,
                        Some(Value::List(words)) => Some(
                            words
                                .into_iter()
                                .map(|w| match w {
                                    "job" => Ok(Context::Job),
                                    "interrupt" => Ok(Context::Interrupt),
                                    "pinball" => Ok(Context::Pinball),
                                    "restart" => Ok(Context::Restart),
                                    _ => Err(format!("`{w}` isn't job, interrupt, pinball or restart")),
                                })
                                .collect::<Result<_, _>>()?,
                        ),
                        _ => return Err("`contexts` takes `any` or a list".to_string()),
                    };
                }
                "interrupts" => {
                    entry.interrupts = Some(match word(&value)? {
                        "any" => Interrupts::Any,
                        "inhibited" => Interrupts::Inhibited,
                        "inhibits" => Interrupts::Inhibits,
                        "releases" => Interrupts::Releases,
                        w => return Err(format!("`{w}` isn't any, inhibited, inhibits or releases")),
                    });
                }
                "pass" => {
                    let Some(Value::Map(map)) = value else {
                        return Err("`pass` takes `{ param: place, … }`".to_string());
                    };
                    for (param, value) in map {
                        let Value::Word(w) = value else {
                            return Err(format!("`{param}` takes a place"));
                        };
                        entry.pass.push((param, place(w)?));
                    }
                }
                "result" => entry.result = Some(place(word(&value)?)?),
                "writes" => {
                    let Some(Value::List(words)) = value else {
                        return Err("`writes` takes a list of registers".to_string());
                    };
                    for w in words {
                        entry.writes.push(match w {
                            "A" => Reg::A,
                            "L" => Reg::L,
                            _ => return Err(format!("`{w}` isn't A or L")),
                        });
                    }
                }
                _ => return Err(format!("no field `{field}`")),
            }
        }
        if entry.label.is_empty() {
            return Err("it has no label".to_string());
        }
        if !contexts {
            return Err("it has no contexts".to_string());
        }
        Ok(entry)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_runtimes_interface_parses() {
        let interface = parse(SOURCE).unwrap_or_else(|e| panic!("runtime/interface.moon: {e}"));
        let now = interface.named(Some("$clock"), "now").unwrap();
        assert_eq!(now.symbol, Symbol::Clocknow);
        assert_eq!(now.writes, [Reg::A, Reg::L]);
        assert_eq!(
            now.cost,
            Some(CostShape::Call(RuntimeCost {
                path: Cost::fixed(Mct(7)),
                inhibited: Cost::fixed(Mct(7)),
            }))
        );
        let sleep = interface.call(Symbol::Sleepjob).unwrap();
        assert_eq!(
            (sleep.behaviour, &sleep.reads[..], &sleep.writes[..]),
            (Behaviour::Yields, &[Reg::A, Reg::L][..], &[Reg::A, Reg::L][..])
        );
        assert_eq!(interface.call(Symbol::Ownword).unwrap().behaviour, Behaviour::ReturnsOrLeaves);
        assert!(interface.call(Symbol::Ownword).unwrap().a_clean_on_return);
        assert_eq!(interface.call(Symbol::Failreg).map(|c| c.symbol), None);
    }

    /// The interface with `fields` in place of `$runtime::t5_stop`'s.
    fn one(fields: &str) -> Result<Interface, Error> {
        parse(&SOURCE.replace("label: T5STOP, cost: 7mct, contexts: any,\n    interrupts: any,", fields))
    }

    #[test]
    fn costs_read_their_terms() {
        let interface =
            one("label: T5STOP, cost: 31mct + 24mct * jobs + 2mct * timers * timers + 1mct, contexts: any, interrupts: any,")
                .unwrap();
        let Some(CostShape::Call(cost)) = &interface.call(Symbol::T5stop).unwrap().cost else {
            panic!()
        };
        assert_eq!(
            cost.path,
            Cost {
                base: Mct(32),
                terms: vec![(Quantity::Jobs, Mct(24))],
                square: Some((Quantity::Timers, Mct(2))),
            }
        );
        assert_eq!(cost.path.at(|q| if q == Quantity::Jobs { 2 } else { 3 }), Mct(32 + 48 + 18));
    }

    #[test]
    fn mistakes_are_refused() {
        let cases = [
            ("label: T5STOP, contexts: any,", "returns, so it needs `interrupts`"),
            (
                "label: T5STOP, contexts: any, interrupts: any, colour: red,",
                "no field `colour`",
            ),
            (
                "label: T5STOP, contexts: any, leaves, yields,",
                "`yields` and another of how it goes on",
            ),
            (
                "label: T5STOP, cost: 7s, contexts: any, interrupts: any,",
                "`7s` isn't a whole number of mct",
            ),
            ("label: FAILREG, contexts: any, leaves,", "isn't code"),
            ("label: NOSUCH, contexts: any, leaves,", "isn't an agc::runtime::Symbol"),
            (
                "label: CLOCKNOW, contexts: any, leaves,",
                "CLOCKNOW is the label of two entries",
            ),
            (
                "label: T5STOP, contexts: any, interrupts: any, pass: { x: A },",
                "has no parameter `x`",
            ),
            ("contexts: any, leaves,", "it has no label"),
        ];
        for (fields, message) in cases {
            let error = one(fields).err().unwrap_or_else(|| panic!("{fields} was accepted"));
            assert!(error.message.contains(message), "{fields}: {error}");
        }
        let error = parse(&SOURCE.replace("label: T5STOP", "label: T5START")).err().unwrap();
        assert!(error.message.contains("T5START is the label of two entries"), "{error}");
        let entry = "extern fn $runtime::t5_stop() {\n    label: T5STOP, cost: 7mct, contexts: any,\n    interrupts: any,\n}\n";
        assert!(SOURCE.contains(entry));
        let error = parse(&SOURCE.replace(entry, "")).err().unwrap();
        assert_eq!(error.message, "no entry for T5STOP");
    }
}
