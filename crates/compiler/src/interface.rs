//! The runtime's interface, runtime/interface.moon, read into types: what each routine compiled
//! code calls reads and writes, how it goes on (returns, yields, leaves the job), and what it costs.
//! docs/runtime.md section 5 describes the file.
//!
//! The file is Moonshot syntax with forms programs can't write (`extern fn`, `extern output`,
//! `extern path`), so it has its own small parser over the syntax crate's lexer.

use std::{
    collections::HashMap,
    fmt,
    ops::{Add, Mul},
    sync::LazyLock,
};

use agc::runtime::{Symbol, SymbolKind};

use crate::effect::Effect;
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
    /// `TASKNEXT`'s steps: the periods it moves a task's due time on, 1 to 4 (load.md 8.4).
    Steps,
    /// 1 when a job of the program calls the interpreter, and so has its state and work area in
    /// its slot for every switch to save and restore; 0 when none does.
    Interpreting,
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

impl fmt::Display for Quantity {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Quantity::Jobs => "jobs",
            Quantity::Tasks => "tasks",
            Quantity::Timers => "timers",
            Quantity::Steps => "steps",
            Quantity::Interpreting => "interpreting",
        })
    }
}

/// As the interface file writes it, in MCT: `98 + 60 × jobs`.
impl fmt::Display for Cost {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.base.get())?;
        for (q, per) in &self.terms {
            write!(f, " + {} × {q}", per.get())?;
        }
        if let Some((q, per)) = self.square {
            write!(f, " + {} × {q}²", per.get())?;
        }
        Ok(())
    }
}

/// How control goes on after the call, and what getting there costs, from its calling `TC`: to the
/// instruction after the calling sequence when it comes back, to the entry it reaches when it
/// continues to one, or into the scheduler (`CHANJOB`, to `CHJREL` after its `RELINT`) when it
/// leaves the job or sleeps. A yield's
/// cost is to its return, and the dispatch that brings the job back is the dispatch's own.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Behaviour {
    /// To the instruction after the calling sequence.
    Returns(Cost),
    /// There too, but the job gives way first and goes on when the scheduler picks it again.
    Yields(Cost),
    /// There too, but the job is out until a time: it goes on when its wake is due and the
    /// scheduler picks it (`SLEEPJOB`). The way back in is a dispatch, so it starts a segment.
    Sleeps(Cost),
    /// Never back: the job, the task or the program ends, or the computer restarts. No cost where
    /// nothing after it is a job's: a restart, or the end of the run.
    Leaves(Option<Cost>),
    /// Back, or out of the job (`OWNWORD`).
    ReturnsOrLeaves { ret: Cost, leave: Cost },
    /// To an entry the compiler knows from what came before: a save's return, an exit's arm.
    ContinuesToEntry(Cost),
    /// Back, unless the running root's `on_error` says to stop (`CHKFAIL`).
    DependsOnError(Cost),
}

impl Behaviour {
    /// Whether the call may come back past its calling sequence.
    #[must_use]
    pub fn returns(&self) -> bool {
        !matches!(self, Behaviour::Leaves(_) | Behaviour::ContinuesToEntry(_))
    }

    /// What the call costs to where it goes on: back past it, at an entry, or for one that
    /// leaves, at the scheduler. `None` for one that leaves with no cost.
    #[must_use]
    pub fn cost(&self) -> Option<&Cost> {
        match self {
            Behaviour::Returns(cost)
            | Behaviour::Yields(cost)
            | Behaviour::Sleeps(cost)
            | Behaviour::ContinuesToEntry(cost)
            | Behaviour::DependsOnError(cost)
            | Behaviour::ReturnsOrLeaves { ret: cost, .. } => Some(cost),
            Behaviour::Leaves(cost) => cost.as_ref(),
        }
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
    /// What it declares, as a sub does: `once` between `)` and `->`. The report lists it as
    /// trusted (semantics 12.5).
    pub effect: Effect,
    /// For an output, the erasable word or flag that holds the commanded value.
    pub latch: Option<String>,
    pub behaviour: Behaviour,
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
    /// The DSKY job's items, for the entry that hands it one a call (`items:`): how often each
    /// kind comes at most, which the load check charges it at.
    pub items: Option<Items>,
    /// Each call brings the DSKY job a round that may ask its hooks (`dsky_round`): the load
    /// check counts it as one of that job's rounds, started by the calling job.
    pub dsky_round: bool,
    /// The DSKY job shows a noun with it (`dsky_show`), the one thing a job's display or flash asks
    /// the job's hooks for: the job's states that don't call it answer only a key, in the display slot.
    pub dsky_show: bool,
    /// For a sleep, the least time between two of its wakes, in centiseconds (`gap:`), where the
    /// runtime knows one: the crew's pace for a sleep the DSKY job wakes.
    pub gap: Option<u32>,
}

/// How often the DSKY job's items come at most, each in centiseconds: a key, at the crew's least
/// gap, but past the first `burst` only one each `refill` (pinball's key bucket); a round in the
/// display slot, which may ask the hooks; the lights test's end; a key's answer that selects a
/// program (V37), one each `select` (pinball holds one that comes sooner).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Items {
    pub key: u32,
    pub refill: u32,
    pub burst: u32,
    pub slot: u32,
    pub lights: u32,
    pub select: u32,
}

/// The interrupts the runtime takes: `extern interrupt`. `Stub` is every one that comes when it
/// comes (T6RUPT, KEYRUPT1/2, MARKRUPT, UPRUPT, RADARUPT); DOWNRUPT comes every 20 ms.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Rupt {
    T3,
    T4,
    T5,
    Down,
    Stub,
}

impl Rupt {
    pub const ALL: [Rupt; 5] = [Rupt::T3, Rupt::T4, Rupt::T5, Rupt::Down, Rupt::Stub];

    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            Rupt::T3 => "T3RUPT",
            Rupt::T4 => "T4RUPT",
            Rupt::T5 => "T5RUPT",
            Rupt::Down => "DOWNRUPT",
            Rupt::Stub => "stub",
        }
    }
}

/// One interrupt's run, from the instruction it comes in after to that instruction's next: the
/// way in, the lead-in, the handler and its `RESUME`. T3RUPT's is with nothing due; each entry
/// due adds its [`PerDue`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Handler {
    pub cost: Cost,
    /// The longest time between two of it, in centiseconds, when it always comes: `every`.
    pub every: Option<u64>,
    /// T5RUPT's run with the program's T5 task, the task's own code aside: `task`. `cost` is its
    /// run when the task doesn't run.
    pub task: Option<Cost>,
    /// What T5RUPT's run with the T5 task adds when a select left the task's row to step
    /// (`STCATCH`): `step`. It comes once a select at most, so the load check charges it with the
    /// select, not every run.
    pub step: Option<Mct>,
    /// T4RUPT's runs by kind: [`Tick`]. `cost` is the dearest run, the 120 ms one with pinball's
    /// tick (PINT4) at its dearest, which comes at most once each `tick`.
    pub tick: Option<Tick>,
    /// The most it can be taken late, from its request to its way in, in centiseconds: `late`.
    /// The load check bounds every handler's latency and fails a program past this.
    pub late: Option<u64>,
}

/// T4RUPT's runs, one each [`Handler::every`]: the 120 ms run with pinball's tick at most once
/// each `every` cs (the `tick`), at most `cost`; the 20 ms runs between that turn the relays off
/// after a send (QUIKOFF) at most `pass`, and the others, which look for a DSKY word to send, at
/// most `send`. Each run after a send turns the relays off, and a look that sends nothing goes
/// back to the 120 ms run on its grid, so the looks, the 120 ms run among them, are every other run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Tick {
    pub pass: Mct,
    pub send: Mct,
    pub every: u64,
}

/// What each due entry adds to a T3RUPT run, by what the entry is: a job's wake, a disarmed
/// entry, or a task, whose cost is its way in and its way back from `TASKOVER` or `TASKEND`
/// (the task's own code is its run's).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PerDue {
    pub wake: Cost,
    pub disarmed: Cost,
    pub task: Cost,
}

/// The hardware's counters, which take cycles from whatever runs: `cost` every `every`
/// centiseconds for each of `clocks`, and one more each `overflow` centiseconds (TIME1 into
/// TIME2).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Counters {
    pub cost: Mct,
    pub every: u64,
    pub clocks: u64,
    pub overflow: u64,
}

/// A run of the downlist's word pairs that a program may fill, `extern downlist`'s
/// `RN: { slot: 50, pairs: 3 }`, or one word of a slot's pair, `CDUXD: { slot: 33, word: 1 }`:
/// Luminary's name for the words and where they go on the list.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DownSlot {
    pub name: String,
    /// Its first slot, from 1.
    pub slot: u32,
    pub fill: Fill,
}

/// What of the list a [`DownSlot`] fills.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Fill {
    /// Its slot and the pairs after it, whole.
    Pairs(u32),
    /// The first (1) or second (2) word of its slot's pair.
    Word(u32),
}

impl DownSlot {
    /// The words a place that fills it has.
    #[must_use]
    pub fn words(&self) -> u32 {
        match self.fill {
            Fill::Pairs(pairs) => 2 * pairs,
            Fill::Word(_) => 1,
        }
    }

    /// The slots it is in.
    #[must_use]
    pub fn slots(&self) -> std::ops::Range<u32> {
        match self.fill {
            Fill::Pairs(pairs) => self.slot..self.slot + pairs,
            Fill::Word(_) => self.slot..self.slot + 1,
        }
    }
}

/// The slots a list has, the ID's aside (downlink.agc's DNTAB).
pub const DOWNLIST_SLOTS: u32 = 98;

pub struct Interface {
    calls: HashMap<Symbol, Call>,
    by_name: HashMap<Name, Symbol>,
    dispatch: Cost,
    idle: Cost,
    handlers: HashMap<Rupt, Handler>,
    per_due: PerDue,
    counters: Counters,
    downlist: Vec<DownSlot>,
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

    /// Every entry, in the order of [`Symbol::ALL`].
    pub fn calls(&self) -> impl Iterator<Item = &Call> {
        Symbol::ALL.into_iter().filter_map(|s| self.calls.get(&s))
    }

    /// The scheduler's way into a job, from its last arrival at `CHJREL` (in `CHANJOB`) to the job's next
    /// instruction: `extern path dispatch`.
    #[must_use]
    pub fn dispatch(&self) -> &Cost {
        &self.dispatch
    }

    /// The scheduler finding no job ready, inhibited from its last arrival at `CHANJOB` to the
    /// idle loop's `RELINT`: `extern path idle`.
    #[must_use]
    pub fn idle(&self) -> &Cost {
        &self.idle
    }

    #[must_use]
    pub fn handler(&self, rupt: Rupt) -> &Handler {
        &self.handlers[&rupt]
    }

    /// T5RUPT's `task`: its run with the T5 task, the task's own code aside.
    #[must_use]
    pub fn t5_task(&self) -> &Cost {
        self.handlers[&Rupt::T5]
            .task
            .as_ref()
            .expect("T5RUPT has a `task`, or it wasn't read")
    }

    /// T5RUPT's `step`: what its run with the T5 task adds with the task's row left to step by a
    /// select.
    #[must_use]
    pub fn t5_step(&self) -> Mct {
        self.handlers[&Rupt::T5].step.expect("T5RUPT has a `step`, or it wasn't read")
    }

    /// T3RUPT's `per_due`.
    #[must_use]
    pub fn per_due(&self) -> &PerDue {
        &self.per_due
    }

    #[must_use]
    pub fn counters(&self) -> Counters {
        self.counters
    }

    /// The downlist's slots a program may fill, in slot order: `extern downlist`.
    #[must_use]
    pub fn downlist(&self) -> &[DownSlot] {
        &self.downlist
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
    let mut paths: HashMap<&str, Cost> = HashMap::new();
    let mut handlers = HashMap::new();
    let mut per_due = None;
    let mut counters = None;
    let mut downlist = None;
    while p.peek().is_some() {
        let line = p.line();
        let twice = |what: String| {
            Err(Error {
                line,
                message: format!("`{what}` is declared twice"),
            })
        };
        if let Some(item) = p.item()? {
            match item {
                Item::Path(name, cost) => {
                    if paths.insert(name, cost).is_some() {
                        return twice(format!("extern path {name}"));
                    }
                }
                Item::Interrupt(rupt, handler, due) => {
                    if handlers.insert(rupt, *handler).is_some() {
                        return twice(format!("extern interrupt {}", rupt.name()));
                    }
                    per_due = per_due.or(due);
                }
                Item::Counters(c) => {
                    if counters.replace(c).is_some() {
                        return twice("extern counters".to_string());
                    }
                }
                Item::Downlist(slots) => {
                    if downlist.replace(slots).is_some() {
                        return twice("extern downlist".to_string());
                    }
                }
            }
            continue;
        }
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
    let end = |message: String| Error {
        line: line_of(text, text.len()),
        message,
    };
    let mut path = |name: &str| paths.remove(name).ok_or_else(|| end(format!("no `extern path {name}`")));
    let (dispatch, idle) = (path("dispatch")?, path("idle")?);
    for rupt in Rupt::ALL {
        if !handlers.contains_key(&rupt) {
            return Err(end(format!("no `extern interrupt {}`", rupt.name())));
        }
    }
    let per_due = per_due.expect("T3RUPT has a per_due, or it wasn't read");
    let Some(counters) = counters else {
        return Err(end("no `extern counters`".to_string()));
    };
    let Some(downlist) = downlist else {
        return Err(end("no `extern downlist`".to_string()));
    };
    Ok(Interface {
        calls,
        by_name,
        dispatch,
        idle,
        handlers,
        per_due,
        counters,
        downlist,
    })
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
    /// `12cs`.
    Centis(u64),
    /// A number with no unit.
    Count(u64),
}

/// An entry that isn't a call.
enum Item<'t> {
    Path(&'t str, Cost),
    Interrupt(Rupt, Box<Handler>, Option<PerDue>),
    Counters(Counters),
    Downlist(Vec<DownSlot>),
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

    /// `extern path`, `extern interrupt` or `extern counters`: runtime code no instruction calls,
    /// or `None` with nothing read when the next entry is another kind.
    fn item(&mut self) -> Result<Option<Item<'t>>, Error> {
        let start = self.pos;
        let kind = match (self.word(), self.word()) {
            (Ok("extern"), Ok(kind @ ("path" | "interrupt" | "counters"))) => kind,
            (Ok("extern"), Ok("downlist")) => return self.downlist().map(|slots| Some(Item::Downlist(slots))),
            _ => {
                self.pos = start;
                return Ok(None);
            }
        };
        let name = if kind == "counters" { "counters" } else { self.word()? };
        let rupt = Rupt::ALL.into_iter().find(|r| r.name() == name);
        match (kind, rupt) {
            ("path", _) if ["dispatch", "idle"].contains(&name) => {}
            ("counters", _) | ("interrupt", Some(_)) => {}
            ("path", _) => {
                self.pos -= 1;
                return self.fail(format!("no path `{name}`: the paths are `dispatch` and `idle`"));
            }
            _ => {
                self.pos -= 1;
                return self.fail(format!(
                    "no interrupt `{name}`: they are T3RUPT, T4RUPT, T5RUPT, DOWNRUPT and stub"
                ));
            }
        }
        let allowed: &[&str] = match (kind, rupt) {
            ("path", _) => &["cost"],
            ("counters", _) => &["cost", "every", "clocks", "overflow"],
            (_, Some(Rupt::T3)) => &["cost", "per_due", "late"],
            (_, Some(Rupt::Stub)) => &["cost", "late"],
            (_, Some(Rupt::T5)) => &["cost", "every", "task", "step", "late"],
            (_, Some(Rupt::Down)) => &["cost", "every", "late"],
            _ => &["cost", "every", "pass", "send", "tick", "late"],
        };
        let mut fields: HashMap<&str, Value<'t>> = HashMap::new();
        for (field, value) in self.map()? {
            if !allowed.contains(&field) {
                return self.fail(format!("`{name}` has no field `{field}`"));
            }
            let Some(value) = value else {
                return self.fail(format!("`{field}` needs a value"));
            };
            if fields.insert(field, value).is_some() {
                return self.fail(format!("`{name}` has `{field}` twice"));
            }
        }
        for field in allowed {
            if *field != "late" && !fields.contains_key(field) {
                return self.fail(format!("`{name}` has no `{field}`"));
            }
        }
        let (mut cost, mut task, mut pass, mut send, mut step) = (None, None, None, None, None);
        let (mut cs, mut count, mut per_due) = (HashMap::new(), None, None);
        for (field, value) in fields {
            match (field, value) {
                ("cost", Value::Cost(c)) => cost = Some(c),
                ("task", Value::Cost(c)) => task = Some(c),
                ("pass", Value::Cost(c)) if c.terms.is_empty() && c.square.is_none() => pass = Some(c.base),
                ("send", Value::Cost(c)) if c.terms.is_empty() && c.square.is_none() => send = Some(c.base),
                ("step", Value::Cost(c)) if c.terms.is_empty() && c.square.is_none() => step = Some(c.base),
                ("pass" | "send" | "step", _) => return self.fail(format!("`{field}` is fixed, `Nmct`")),
                ("every" | "overflow" | "tick" | "late", Value::Centis(n)) => {
                    cs.insert(field, n);
                }
                ("clocks", Value::Count(n)) => count = Some(n),
                ("per_due", Value::Map(map)) => per_due = Some(self.per_due(map)?),
                ("cost" | "task", _) => return self.fail(format!("`{name}`'s {field} is `Nmct + …`")),
                ("every" | "overflow" | "tick" | "late", _) => return self.fail(format!("`{field}` is a time, `Ncs`")),
                ("clocks", _) => return self.fail("`clocks` is a number"),
                _ => return self.fail("`per_due` takes `{ wake: …, disarmed: …, task: … }`"),
            }
        }
        let cost = cost.expect("every item has a cost");
        if let (Some(pass), Some(send)) = (pass, send)
            && !(pass <= send && send <= cost.base)
        {
            return self.fail("T4RUPT's runs are `pass` <= `send` <= `cost`");
        }
        Ok(Some(match rupt {
            _ if kind == "path" => Item::Path(name, cost),
            _ if kind == "counters" => {
                if !cost.terms.is_empty() || cost.square.is_some() {
                    return self.fail("the counters' cost is fixed, `Nmct`");
                }
                Item::Counters(Counters {
                    cost: cost.base,
                    every: cs["every"],
                    clocks: count.expect("checked above"),
                    overflow: cs["overflow"],
                })
            }
            Some(rupt) => Item::Interrupt(
                rupt,
                Box::new(Handler {
                    cost,
                    every: cs.get("every").copied(),
                    task,
                    step,
                    tick: pass.zip(send).map(|(pass, send)| Tick {
                        pass,
                        send,
                        every: cs["tick"],
                    }),
                    late: cs.get("late").copied(),
                }),
                per_due,
            ),
            None => unreachable!("an interrupt has its name"),
        }))
    }

    /// `extern downlist`'s body: `{ RN: { slot: 50, pairs: 3 }, CDUXD: { slot: 33, word: 1 }, … }`.
    /// A run of pairs shares its slots with no other entry; a word shares its slot only with the
    /// slot's other word.
    fn downlist(&mut self) -> Result<Vec<DownSlot>, Error> {
        const FORM: &str = "`{ slot: N, pairs: N }` or `{ slot: N, word: 1 }`";
        let mut slots: Vec<DownSlot> = Vec::new();
        for (name, value) in self.map()? {
            let Some(Value::Map(fields)) = value else {
                return self.fail(format!("`{name}` takes {FORM}"));
            };
            let (mut slot, mut fill) = (None, None);
            for (field, value) in fields {
                match (field, value) {
                    ("slot", Value::Count(n)) if slot.is_none() => slot = u32::try_from(n).ok(),
                    ("pairs", Value::Count(n)) if fill.is_none() => fill = u32::try_from(n).ok().map(Fill::Pairs),
                    ("word", Value::Count(n @ (1 | 2))) if fill.is_none() => fill = u32::try_from(n).ok().map(Fill::Word),
                    _ => return self.fail(format!("`{name}` takes {FORM}, not `{field}`")),
                }
            }
            let (Some(slot), Some(fill)) = (slot, fill) else {
                return self.fail(format!("`{name}` takes {FORM}"));
            };
            let new = DownSlot {
                name: name.to_owned(),
                slot,
                fill,
            };
            if slot == 0 || new.slots().is_empty() || new.slots().end - 1 > DOWNLIST_SLOTS {
                return self.fail(format!("`{name}`'s slots aren't in 1 to {DOWNLIST_SLOTS}"));
            }
            let clash = |s: &DownSlot| match (s.fill, new.fill) {
                (Fill::Word(a), Fill::Word(b)) => s.slot == slot && a == b,
                _ => s.slots().start < new.slots().end && new.slots().start < s.slots().end,
            };
            if let Some(other) = slots.iter().find(|s| s.name == name || clash(s)) {
                return self.fail(format!("`{name}` and `{}` share a name or a slot", other.name));
            }
            slots.push(new);
        }
        slots.sort_by_key(|s| (s.slot, s.fill == Fill::Word(2)));
        Ok(slots)
    }

    /// T3RUPT's `per_due: { wake: …, disarmed: …, task: … }`.
    fn per_due(&self, map: Vec<(&'t str, Value<'t>)>) -> Result<PerDue, Error> {
        let mut costs = HashMap::new();
        for (field, value) in map {
            let Value::Cost(cost) = value else {
                return self.fail(format!("`{field}`'s cost is `Nmct + …`"));
            };
            if !["wake", "disarmed", "task"].contains(&field) || costs.insert(field, cost).is_some() {
                return self.fail(format!("`per_due` has one each of wake, disarmed and task, not `{field}`"));
            }
        }
        let mut take = |what| costs.remove(what).ok_or(what);
        match (take("wake"), take("disarmed"), take("task")) {
            (Ok(wake), Ok(disarmed), Ok(task)) => Ok(PerDue { wake, disarmed, task }),
            (Err(what), ..) | (_, Err(what), _) | (.., Err(what)) => self.fail(format!("`per_due` has no `{what}`")),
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
        let effect = if self.peek() == Some(Tok::Ident("once")) {
            self.pos += 1;
            Effect::Once
        } else {
            Effect::Repeatable
        };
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
            effect,
            latch: entry.latch.map(str::to_owned),
            behaviour: entry.behaviour,
            reads,
            writes,
            a_clean_on_return: entry.a_clean_on_return,
            contexts: entry.contexts,
            interrupts: entry.interrupts,
            interp: entry.interp,
            pass,
            result: entry.result,
            items: entry.items,
            dsky_round: entry.dsky_round,
            dsky_show: entry.dsky_show,
            gap: entry.gap,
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
            Some(Tok::Number(n)) if n.unit.is_none_or(|(_, unit)| unit == "cs") => {
                self.pos += 1;
                let whole = if n.value.is_whole() {
                    u64::try_from(n.value.digits).ok()
                } else {
                    None
                };
                match (whole, n.unit) {
                    (Some(n), Some(_)) => Ok(Value::Centis(n)),
                    (Some(n), None) => Ok(Value::Count(n)),
                    (None, _) => {
                        self.pos -= 1;
                        self.fail(format!("`{}` isn't a whole number", n.text))
                    }
                }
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
                    "steps" => Quantity::Steps,
                    "interpreting" => Quantity::Interpreting,
                    other => {
                        return self.fail(format!("`{other}` isn't jobs, tasks, timers, steps or interpreting"));
                    }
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
    /// Set last, from how it goes on and its cost.
    behaviour: Behaviour,
    writes: Vec<Reg>,
    a_clean_on_return: bool,
    contexts: Contexts,
    interrupts: Option<Interrupts>,
    interp: bool,
    pass: Vec<(&'t str, Place)>,
    result: Option<Place>,
    items: Option<Items>,
    dsky_round: bool,
    dsky_show: bool,
    gap: Option<u32>,
}

impl<'t> Entry<'t> {
    fn from_fields(fields: Vec<(&'t str, Option<Value<'t>>)>) -> Result<Self, String> {
        let mut entry = Entry {
            label: "",
            latch: None,
            behaviour: Behaviour::Leaves(None),
            writes: Vec::new(),
            a_clean_on_return: false,
            contexts: Some(Vec::new()),
            interrupts: None,
            interp: false,
            pass: Vec::new(),
            result: None,
            items: None,
            dsky_round: false,
            dsky_show: false,
            gap: None,
        };
        let mut seen = Vec::new();
        let mut contexts = false;
        let mut how = None;
        let mut cost = None;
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
            if [
                "yields",
                "sleeps",
                "leaves",
                "returns_or_leaves",
                "continues_to_entry",
                "depends_on_error",
            ]
            .contains(&field)
            {
                if value.is_some() {
                    return Err(format!("`{field}` takes no value"));
                }
                if how.replace(field).is_some() {
                    return Err(format!("`{field}` and another of how it goes on"));
                }
                continue;
            }
            match field {
                "label" => entry.label = word(&value)?,
                "latch" => entry.latch = Some(word(&value)?),
                "a_clean_on_return" if value.is_none() => entry.a_clean_on_return = true,
                "interp" if value.is_none() => entry.interp = true,
                "cost" => {
                    cost = Some(match value {
                        Some(Value::Cost(cost)) => (cost, None),
                        Some(Value::Map(map)) => match &map[..] {
                            [("ret", Value::Cost(ret)), ("leave", Value::Cost(leave))] => (ret.clone(), Some(leave.clone())),
                            _ => return Err("`cost` takes `{ ret: Nmct, leave: Nmct }`".to_string()),
                        },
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
                "dsky_round" if value.is_none() => entry.dsky_round = true,
                "dsky_show" if value.is_none() => entry.dsky_show = true,
                "gap" => match value {
                    Some(Value::Centis(n)) if n > 0 => {
                        entry.gap = Some(u32::try_from(n).map_err(|_| "`gap` is too long".to_string())?);
                    }
                    _ => return Err("`gap` takes a time, `Ncs`".to_string()),
                },
                "items" => {
                    const SHAPE: &str =
                        "`items` takes `{ key: Ncs, refill: Ncs, burst: N, slot: Ncs, lights: Ncs, select: Ncs }`";
                    let Some(Value::Map(map)) = value else {
                        return Err(SHAPE.to_string());
                    };
                    let mut given = HashMap::new();
                    for (kind, value) in map {
                        let n = match (kind, value) {
                            ("key" | "refill" | "slot" | "lights" | "select", Value::Centis(n)) | ("burst", Value::Count(n))
                                if n > 0 =>
                            {
                                u32::try_from(n).map_err(|_| format!("`{kind}` is too long"))?
                            }
                            ("key" | "refill" | "slot" | "lights" | "select", _) => {
                                return Err(format!("`{kind}` takes a time, `Ncs`"));
                            }
                            ("burst", _) => return Err("`burst` takes a count of keys".to_string()),
                            _ => return Err(format!("`items` has no `{kind}`")),
                        };
                        if given.insert(kind, n).is_some() {
                            return Err(format!("`{kind}` is given twice"));
                        }
                    }
                    let [
                        Some(&key),
                        Some(&refill),
                        Some(&burst),
                        Some(&slot),
                        Some(&lights),
                        Some(&select),
                    ] = ["key", "refill", "burst", "slot", "lights", "select"].map(|k| given.get(k))
                    else {
                        return Err(SHAPE.to_string());
                    };
                    entry.items = Some(Items {
                        key,
                        refill,
                        burst,
                        slot,
                        lights,
                        select,
                    });
                }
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
        entry.behaviour = match (how, cost) {
            (Some("leaves"), None) => Behaviour::Leaves(None),
            (_, None) => return Err("it has no cost: only an entry that leaves may have none".to_string()),
            (Some("returns_or_leaves"), Some((ret, Some(leave)))) => Behaviour::ReturnsOrLeaves { ret, leave },
            (Some("returns_or_leaves"), Some((_, None))) => {
                return Err("one that returns or leaves costs `{ ret: Nmct, leave: Nmct }`".to_string());
            }
            (_, Some((_, Some(_)))) => {
                return Err("`{ ret, leave }` is the cost of one that returns or leaves".to_string());
            }
            (None, Some((cost, None))) => Behaviour::Returns(cost),
            (Some("yields"), Some((cost, None))) => Behaviour::Yields(cost),
            (Some("sleeps"), Some((cost, None))) => Behaviour::Sleeps(cost),
            (Some("leaves"), Some((cost, None))) => Behaviour::Leaves(Some(cost)),
            (Some("continues_to_entry"), Some((cost, None))) => Behaviour::ContinuesToEntry(cost),
            (Some(_), Some((cost, None))) => Behaviour::DependsOnError(cost),
        };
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
        assert_eq!(now.behaviour, Behaviour::Returns(Cost::fixed(Mct(7))));
        let sleep = interface.call(Symbol::Sleepjob).unwrap();
        assert_eq!(
            (
                matches!(sleep.behaviour, Behaviour::Sleeps(_)),
                &sleep.reads[..],
                &sleep.writes[..]
            ),
            (true, &[Reg::A, Reg::L][..], &[Reg::A, Reg::L][..])
        );
        assert!(matches!(
            interface.call(Symbol::Ownword).unwrap().behaviour,
            Behaviour::ReturnsOrLeaves { .. }
        ));
        assert!(interface.call(Symbol::Ownword).unwrap().a_clean_on_return);
        assert_eq!(interface.call(Symbol::Failreg).map(|c| c.symbol), None);
        assert_eq!(
            interface.call(Symbol::Pinjkey).unwrap().items,
            Some(Items {
                key: 20,
                refill: 100,
                burst: 8,
                slot: 96,
                lights: 500,
                select: 3000,
            })
        );
        assert_eq!(interface.call(Symbol::Ownword).unwrap().items, None);
        assert!(interface.call(Symbol::Pinflash).unwrap().dsky_round);
        assert!(!interface.call(Symbol::Pinjkey).unwrap().dsky_round);
        assert!(interface.call(Symbol::Pinshow).unwrap().dsky_show);
        assert!(!interface.call(Symbol::Pinflash).unwrap().dsky_show);
        assert_eq!(interface.call(Symbol::Jobsleep).unwrap().gap, Some(20));
        assert_eq!(interface.call(Symbol::Sleepjob).unwrap().gap, None);
    }

    /// `extern downlist`: runs of pairs and single words, a slot's two words in order, and the
    /// shapes and clashes it refuses.
    #[test]
    fn the_downlist_has_pairs_and_single_words() {
        let slots = interface().downlist();
        let find = |name: &str| slots.iter().find(|s| s.name == name).unwrap();
        assert_eq!((find("RN").fill, find("RN").words()), (Fill::Pairs(3), 6));
        assert_eq!(
            (find("CDUYD").slot, find("CDUYD").fill, find("CDUYD").words()),
            (33, Fill::Word(2), 1)
        );
        let at = |name: &str| slots.iter().position(|s| s.name == name).unwrap();
        assert_eq!(at("CDUXD") + 1, at("CDUYD"));
        let list = |body: &str| {
            let start = SOURCE.find("extern downlist {").unwrap();
            let end = start + SOURCE[start..].find("\n}\n").unwrap() + 3;
            parse(&format!(
                "{}extern downlist {{ {body} }}\n{}",
                &SOURCE[..start],
                &SOURCE[end..]
            ))
        };
        assert!(list("A: { slot: 33, word: 1 }, B: { slot: 33, word: 2 },").is_ok());
        for (body, why) in [
            (
                "A: { slot: 33, word: 1 }, B: { slot: 33, word: 1 },",
                "share a name or a slot",
            ),
            (
                "A: { slot: 32, pairs: 2 }, B: { slot: 33, word: 2 },",
                "share a name or a slot",
            ),
            ("A: { slot: 33, word: 3 },", "takes"),
            ("A: { slot: 33, word: 1, pairs: 1 },", "takes"),
            ("A: { slot: 99, word: 1 },", "aren't in 1 to"),
        ] {
            let Err(e) = list(body) else { panic!("{body}: parsed") };
            assert!(e.to_string().contains(why), "{body}: {e}");
        }
    }

    /// The interface with `fields` in place of `$runtime::oper_err`'s.
    fn one(fields: &str) -> Result<Interface, Error> {
        parse(&SOURCE.replace(
            "label: OPERERR, cost: 90mct, contexts: [job], interrupts: any, writes: [A],",
            fields,
        ))
    }

    #[test]
    fn costs_read_their_terms() {
        let interface =
            one("label: OPERERR, cost: 31mct + 24mct * jobs + 2mct * timers * timers + 1mct, contexts: any, interrupts: any,")
                .unwrap();
        let Behaviour::Returns(cost) = &interface.call(Symbol::Opererr).unwrap().behaviour else {
            panic!()
        };
        assert_eq!(
            *cost,
            Cost {
                base: Mct(32),
                terms: vec![(Quantity::Jobs, Mct(24))],
                square: Some((Quantity::Timers, Mct(2))),
            }
        );
        assert_eq!(cost.at(|q| if q == Quantity::Jobs { 2 } else { 3 }), Mct(32 + 48 + 18));
    }

    #[test]
    fn mistakes_are_refused() {
        let cases = [
            (
                "label: OPERERR, cost: 7mct, contexts: any,",
                "returns, so it needs `interrupts`",
            ),
            (
                "label: OPERERR, contexts: any, interrupts: any,",
                "only an entry that leaves may have none",
            ),
            (
                "label: OPERERR, cost: { ret: 1mct, leave: 2mct }, contexts: any, interrupts: any,",
                "`{ ret, leave }` is the cost of one that returns or leaves",
            ),
            (
                "label: OPERERR, cost: { ret: 1mct }, contexts: any, interrupts: any,",
                "`cost` takes `{ ret: Nmct, leave: Nmct }`",
            ),
            (
                "label: OPERERR, contexts: any, interrupts: any, colour: red,",
                "no field `colour`",
            ),
            (
                "label: OPERERR, contexts: any, leaves, yields,",
                "`yields` and another of how it goes on",
            ),
            (
                "label: OPERERR, cost: 7s, contexts: any, interrupts: any,",
                "`7s` isn't a whole number of mct",
            ),
            (
                "label: OPERERR, cost: 7mct, contexts: any, interrupts: any, gap: 2mct,",
                "`gap` takes a time, `Ncs`",
            ),
            (
                "label: OPERERR, cost: 7mct, contexts: any, interrupts: any, items: { key: 2cs },",
                "`items` takes `{ key: Ncs, refill: Ncs, burst: N, slot: Ncs, lights: Ncs, select: Ncs }`",
            ),
            (
                "label: OPERERR, cost: 7mct, contexts: any, interrupts: any, items: { key: 2cs, refill: 9cs, burst: 8, slot: 9cs, lights: 5cs, select: 9cs, pro: 1cs },",
                "`items` has no `pro`",
            ),
            ("label: FAILREG, contexts: any, leaves,", "isn't code"),
            ("label: NOSUCH, contexts: any, leaves,", "isn't an agc::runtime::Symbol"),
            (
                "label: CLOCKNOW, contexts: any, leaves,",
                "CLOCKNOW is the label of two entries",
            ),
            (
                "label: OPERERR, cost: 7mct, contexts: any, interrupts: any, pass: { x: A },",
                "has no parameter `x`",
            ),
            ("contexts: any, leaves,", "it has no label"),
        ];
        for (fields, message) in cases {
            let error = one(fields).err().unwrap_or_else(|| panic!("{fields} was accepted"));
            assert!(error.message.contains(message), "{fields}: {error}");
        }
        let error = parse(&SOURCE.replace("label: OPERERR", "label: PINANSR")).err().unwrap();
        assert!(error.message.contains("PINANSR is the label of two entries"), "{error}");
        let entry = "extern fn $runtime::oper_err() {\n    label: OPERERR, cost: 90mct, contexts: [job], interrupts: any, writes: [A],\n}\n";
        assert!(SOURCE.contains(entry));
        let error = parse(&SOURCE.replace(entry, "")).err().unwrap();
        assert_eq!(error.message, "no entry for OPERERR");
        let path = "extern path dispatch {
    cost: 146mct + 60mct * jobs + 67mct * interpreting,
}
";
        assert!(SOURCE.contains(path));
        let paths = [
            ("", "no `extern path dispatch`"),
            (
                "extern path switch { cost: 1mct }\n",
                "no path `switch`: the paths are `dispatch` and `idle`",
            ),
            (
                "extern path dispatch { cost: 1mct, cost: 2mct }\n",
                "`dispatch` has `cost` twice",
            ),
            ("extern path dispatch { jobs: 1mct }\n", "`dispatch` has no field `jobs`"),
            ("extern path dispatch {}\n", "`dispatch` has no `cost`"),
            (&format!("{path}{path}"), "`extern path dispatch` is declared twice"),
        ];
        for (text, message) in paths {
            let error = parse(&SOURCE.replace(path, text))
                .err()
                .unwrap_or_else(|| panic!("{text} was accepted"));
            assert!(error.message.contains(message), "{text}: {error}");
        }
        let interface = parse(SOURCE).unwrap();
        assert_eq!(interface.dispatch().at(|_| 3), Mct(146 + 180 + 201));
        assert_eq!(interface.handler(Rupt::T4).every, Some(2));
        assert_eq!(interface.handler(Rupt::Stub).every, None);
        assert_eq!(interface.handler(Rupt::Down).every, Some(2));
        assert_eq!(interface.handler(Rupt::T4).tick.map(|t| t.every), Some(12));
        assert_eq!(interface.counters().overflow, 16384);

        let t4 = "extern interrupt T4RUPT {\n    cost: ";
        let counters = "extern counters {\n    cost: 1mct, every: 1cs, clocks: 4, overflow: 16384cs,\n}\n";
        assert!(SOURCE.contains(t4) && SOURCE.contains(counters));
        let items = [
            (t4, "extern interrupt T7RUPT {\n    cost: ", "no interrupt `T7RUPT`"),
            (
                t4,
                "extern interrupt T4RUPT {\n    per_due: {}, cost: ",
                "`T4RUPT` has no field `per_due`",
            ),
            ("every: 2cs", "every: 2mct", "`every` is a time, `Ncs`"),
            ("every: 2cs", "every: 1.5cs", "`1.5cs` isn't a whole number"),
            ("cost: 263mct, every: 2cs,", "cost: 263mct,", "`T4RUPT` has no `every`"),
            ("tick: 12cs", "tick: 12mct", "`tick` is a time, `Ncs`"),
            ("pass: 6", "pass: 1mct * jobs + 6", "`pass` is fixed"),
            ("send: 1", "send: 1mct * jobs + 1", "`send` is fixed"),
            ("send: 164mct", "send: 60mct", "runs are `pass` <= `send` <= `cost`"),
            ("cost: 263mct, every: 2cs,", "cost: 100mct, every: 2cs,", "<= `cost`"),
            ("wake: ", "colour: 1mct, wake: ", "not `colour`"),
            ("disarmed: ", "wake: 1mct, disarmed: ", "not `wake`"),
            (counters, "", "no `extern counters`"),
            (
                "cost: 1mct, every: 1cs,",
                "cost: 1mct * jobs, every: 1cs,",
                "the counters' cost is fixed",
            ),
            ("clocks: 4", "clocks: 4cs", "`clocks` is a number"),
        ];
        for (from, to, message) in items {
            assert!(SOURCE.contains(from), "{from}");
            let error = parse(&SOURCE.replacen(from, to, 1))
                .err()
                .unwrap_or_else(|| panic!("{to} was accepted"));
            assert!(error.message.contains(message), "{to}: {error}");
        }
    }
}
