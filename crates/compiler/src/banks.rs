//! Banks: which bank of fixed memory each part of the program's code goes in, and the transfers
//! between banks (proposal memory, 3).
//!
//! The parts are units, each in one bank: the fresh start (`PROGINIT`, with `EXIT`), each
//! instance's code, and each job's resume table. They go in order: the fresh start, then for each
//! context its states (or the tasks' `run`s), its job's resume table, and its subs depth first
//! along the calls, so that most gotos and calls stay in one bank. Each goes in the open bank if
//! it fits, else it opens the next one ([`runtime::PROGRAM_BANKS`]).
//!
//! A unit is sized with its gotos and calls near, except those a [`Far`] set says are far. The
//! first placement's set is empty; after each, the transfers it made far that the set didn't
//! have join it, and the units are placed again, until a placement makes no transfer far that
//! its sizes took as near. The set only grows, so that ends, and every bank then has room for
//! what it holds: a transfer sized far that the last placement left near only leaves room over.
//!
//! A goto to a state in another bank, and a call to a sub any of whose callers is in another
//! bank, is far: `EXTEND`/`DCA K`/`DXCH FBANK` (`DTCF`), where `K` is the target's bank and
//! address, a pair in the caller's bank. Every call to a far sub is far, even from its bank, so
//! each sub has one entry: its prologue keeps the caller's bank and address, which `DXCH FBANK`
//! left in A and L, and its return gives them back to `DXCH FBANK`.
//!
//! `CAF` and the like reach only the bank they are in and fixed-fixed, so each bank has its own
//! constants, save routines' CADRs and far pairs, after its units. A one-word constant the
//! runtime's fixed-fixed pool has is named there instead ([`runtime_constant`]): no copy.
//!
//! An interpretive operand names fixed memory by its address in the interpretive code's half of
//! memory, and the interpreter takes every address below 04000 as erasable: the first two banks of
//! each half (00 and 01, 20 and 21) it can't reach. A unit whose interpretive code has constants
//! goes in another bank ([`interp_reaches`]).

use std::{
    collections::{HashMap, HashSet},
    sync::OnceLock,
};

use agc::{
    Op,
    arith::Words,
    runtime::{self, Symbol as Rt},
};
use syntax::index::{Idx, IndexVec};

use crate::{
    hir::GlobalId,
    lir::{ConstId, Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, SlotRef},
    mir::BodyKind,
    symbol::Interner,
    verify::{VerifyError, Where},
};

/// A fixed bank's number, 00 to 43 (octal).
pub type Bank = u8;

/// The template's code in bank 02: `AGREE`, `LIMIT` and `EXIT` (program.agc.in), which compiled
/// code reaches with `TC` from any bank, and the runtime with `TCF EXIT`.
pub const TEMPLATE_BANK02: u32 = 43;

/// `VAGREE`'s words (vagree.agc), in bank 02 after the template's when the program calls it.
pub const VAGREE_WORDS: u32 = 17;

/// `SPSIN` and `SPCOS`'s words (spsin.agc), in bank 03 after the tables when the program calls them.
pub const SPSIN_WORDS: u32 = 32;

/// The order spreading takes the banks in: the banks the runtime shares first, so that a program
/// of a few units still uses them.
const SPREAD_BANKS: [Bank; 29] = {
    let mut order = [0; 29];
    order[0] = 0o04;
    order[1] = 0o01;
    let mut i = 0;
    while i < 27 {
        order[2 + i] = runtime::PROGRAM_BANKS[i];
        i += 1;
    }
    order
};

/// A part of the program that goes in one bank.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Unit {
    /// The fresh start, `PROGINIT`, which gives each `var` its first value. The runtime calls it
    /// through a CADR, so it can be in any bank.
    Init,
    Instance(InstanceId),
    /// A job's resume table, by the job's index in [`Lir::jobs`]: a 2CADR a point, which the
    /// scheduler reads through the job table's CADR of it (`RESUMEAT`).
    Resume(usize),
}

/// What a bank holds of the program: its units in order, then its pools.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BankCode {
    pub bank: Bank,
    pub units: Vec<Unit>,
    /// The constants its code names, each once, in the order first named.
    pub consts: Vec<ConstId>,
    /// The CADRs of its save routines, for `CAF` before `TC SAVE`.
    pub cadrs: Vec<Label>,
    /// The bank and address of each body it transfers to in another bank, or calls far.
    pub fars: Vec<InstanceId>,
}

/// Where each unit is.
#[derive(Debug, Clone)]
pub struct Placement {
    /// The banks the program uses, in the order they were filled.
    pub banks: Vec<BankCode>,
    instances: IndexVec<InstanceId, Bank>,
    init: Bank,
    resume: Vec<Bank>,
}

/// Why the program doesn't fit in fixed memory (E0819), or has more jobs than the dispatch finds (E0920).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Full {
    /// A unit bigger than a bank: `words`, as placement sizes it.
    Unit { unit: Unit, words: u32 },
    /// No bank has room left for `unit`.
    Banks { unit: Unit },
    /// The tables in bank 03 take `words`, more than the runtime leaves there.
    Tables { words: u32 },
    /// More job rows than the dispatch's ready word has bits for ([`crate::emit::READY_BITS`]).
    Jobs,
}

/// What a unit needs of a bank: its code's words, with the transfers [`Far`] says are far sized
/// so, and the pool entries it names.
struct Needs {
    unit: Unit,
    code: u32,
    consts: Vec<ConstId>,
    cadrs: Vec<Label>,
    fars: Vec<InstanceId>,
    /// Its interpretive code names constants, which its bank's pool must hold where the
    /// interpreter reaches ([`interp_reaches`]).
    interp_consts: bool,
}

/// Whether the interpreter reaches `bank`'s words from interpretive code in its half of memory:
/// it takes the half's addresses 00000 to 03777 (banks 00 and 01, or 20 and 21) as erasable
/// (`IERASTST` in INTERPRETER.agc).
#[must_use]
pub const fn interp_reaches(bank: Bank) -> bool {
    bank % 0o20 >= 2
}

/// A bank being filled.
#[derive(Clone)]
struct Open {
    bank: Bank,
    room: u32,
    used: u32,
    units: Vec<Unit>,
    consts: HashSet<ConstId>,
    cadrs: HashSet<Label>,
    fars: HashSet<InstanceId>,
}

impl Open {
    fn new(bank: Bank) -> Self {
        Open {
            bank,
            room: runtime::program_words(bank),
            used: 0,
            units: Vec::new(),
            consts: HashSet::new(),
            cadrs: HashSet::new(),
            fars: HashSet::new(),
        }
    }

    /// The words `needs` adds here: its code, and what it names that the bank doesn't have yet.
    fn cost(&self, lir: &Lir, needs: &Needs) -> u32 {
        let consts: u32 = needs
            .consts
            .iter()
            .filter(|k| !self.consts.contains(k))
            .map(|&k| const_words(lir, k))
            .sum();
        let cadrs = needs.cadrs.iter().filter(|l| !self.cadrs.contains(l)).count();
        let fars = needs.fars.iter().filter(|i| !self.fars.contains(i)).count();
        needs.code + consts + count(cadrs) + 2 * count(fars)
    }

    fn fits(&self, lir: &Lir, needs: &Needs) -> bool {
        (!needs.interp_consts || interp_reaches(self.bank)) && self.used + self.cost(lir, needs) <= self.room
    }

    fn add(&mut self, lir: &Lir, needs: &Needs) {
        self.used += self.cost(lir, needs);
        self.units.push(needs.unit);
        self.consts.extend(needs.consts.iter().copied());
        self.cadrs.extend(needs.cadrs.iter().copied());
        self.fars.extend(needs.fars.iter().copied());
    }
}

fn count(n: usize) -> u32 {
    u32::try_from(n).expect("fewer words than memory has")
}

/// The runtime's fixed-fixed constant pools, whose one-word constants every bank can name
/// (proposal memory, 3.5). The harness's tests/runtime.rs checks each is where and what this
/// reads.
const FIXED_FIXED_POOLS: [&str; 2] = [
    include_str!("../../../runtime/luminary/FIXED-FIXED_CONSTANT_POOL.agc"),
    include_str!("../../../runtime/constants.agc"),
];

/// Every value the runtime's fixed-fixed pools hold in a word of their own, with its first label:
/// each `LABEL OCT n` or `LABEL DEC n` line with a whole `n`.
#[must_use]
pub fn runtime_constants() -> &'static HashMap<u16, &'static str> {
    static TABLE: OnceLock<HashMap<u16, &'static str>> = OnceLock::new();
    TABLE.get_or_init(|| {
        let mut table = HashMap::new();
        for line in FIXED_FIXED_POOLS.iter().flat_map(|pool| pool.lines()) {
            if line.starts_with(char::is_whitespace) {
                continue;
            }
            let code = line.split('#').next().unwrap_or_default();
            let &[label, kind, value] = code.split_whitespace().collect::<Vec<_>>().as_slice() else {
                continue;
            };
            let (radix, digits) = match kind {
                "OCT" => (8, value),
                "DEC" => (10, value),
                _ => continue,
            };
            let (negative, digits) = match digits.strip_prefix('-') {
                Some(d) => (true, d),
                None => (false, digits.strip_prefix('+').unwrap_or(digits)),
            };
            let Ok(magnitude) = u16::from_str_radix(digits, radix) else {
                continue;
            };
            // An octal word may set bit 15; a signed one is 14 bits and a sign.
            let largest = if radix == 8 && !negative { 0o77777 } else { 0o37777 };
            if magnitude > largest {
                continue;
            }
            let bits = if negative { 0o77777 & !magnitude } else { magnitude };
            table.entry(bits).or_insert(label);
        }
        table
    })
}

/// The runtime's name for constant `k`, if it's a word the fixed-fixed pool has: then no bank's
/// pool has a copy.
#[must_use]
pub fn runtime_constant(lir: &Lir, k: ConstId) -> Option<&'static str> {
    match lir.consts[k] {
        Words::Single(word) => runtime_constants().get(&word.bits()).copied(),
        Words::Double(_) => None,
    }
}

fn const_words(lir: &Lir, k: ConstId) -> u32 {
    match lir.consts[k] {
        Words::Single(_) => 1,
        Words::Double(_) => 2,
    }
}

/// The fresh start's code but its `TCF SWRETURN`: per constant of each `var`'s first value,
/// `CAF`/`TS`, or `EXTEND`/`DCA`/`DXCH`.
/// The words the fresh start takes to set a constant.
fn init_const_words(lir: &Lir, k: ConstId) -> u32 {
    if const_words(lir, k) == 2 { 3 } else { 2 }
}

/// The first var whose first value takes the fresh start past a bank: its code, from `PROGINIT`
/// to the `TCF`, and the constants it names.
#[must_use]
pub fn init_overflow(lir: &Lir) -> GlobalId {
    let mut consts = HashSet::new();
    let mut words = 1;
    lir.globals
        .iter_enumerated()
        .find(|(_, g)| {
            for &k in &g.init {
                words += init_const_words(lir, k);
                if runtime_constant(lir, k).is_none() && consts.insert(k) {
                    words += const_words(lir, k);
                }
            }
            words > bank_room()
        })
        .map_or(GlobalId::new(0), |(g, _)| g)
}

fn init_words(lir: &Lir) -> u32 {
    lir.globals
        .iter()
        .flat_map(|g| &g.init)
        .map(|&k| init_const_words(lir, k))
        .sum()
}

/// The transfers a placement's sizes take as far: gotos and calls from one body to another's
/// entry that cross banks, and the subs some caller reaches from another bank, which every call
/// reaches far, and which return far.
#[derive(Default)]
struct Far {
    edges: HashSet<(InstanceId, InstanceId)>,
    subs: HashSet<InstanceId>,
}

impl Far {
    /// Whether the `op` from `from` to `to`'s entry is far.
    fn transfer(&self, from: InstanceId, op: Op, to: InstanceId) -> bool {
        (op == Op::Tc && self.subs.contains(&to)) || self.edges.contains(&(from, to))
    }

    /// What `banks` makes far, as [`Placement::apply`] does.
    fn of(lir: &Lir, bank: &IndexVec<InstanceId, Bank>) -> Far {
        let mut far = Far::default();
        for (id, body) in lir.instances.iter_enumerated() {
            for item in &body.items {
                if let Some((op, t)) = transfer(item)
                    && bank[t] != bank[id]
                {
                    far.edges.insert((id, t));
                    if op == Op::Tc {
                        far.subs.insert(t);
                    }
                }
            }
        }
        far
    }

    /// Adds `other`'s; whether that added any.
    fn grow(&mut self, other: Far) -> bool {
        let before = self.edges.len() + self.subs.len();
        self.edges.extend(other.edges);
        self.subs.extend(other.subs);
        self.edges.len() + self.subs.len() > before
    }
}

fn insn_words(op: Op) -> u32 {
    1 + u32::from(op.is_extended())
}

/// The words the tables in bank 03 take (emit.rs): `DSKYROW`, `T5ROW`, `T5LAST` and `T5SET`, a
/// word a T5 task, one with none; per job its
/// row of `JOBTAB` (4), `RDYMASK`, `JOBPOL` and `JOBPRGS`; per task its row of `TASKTAB` (3), `TASKPOL`, `TASKPRGS` and `TASKPER`; per program
/// `PROGNUM`, `PROGBIT` and `PROGABT`; and the select's row masks, `SELALL` and each program's
/// `LISTED`, [`Lir::select_words`] each; the downlist's stubs (emit's `downlist_stubs`); and
/// `SPSIN`'s code, if the program calls it.
#[must_use]
pub fn table_words(lir: &Lir) -> u32 {
    let stubs = crate::emit::word_slots(&lir.downlist)
        .iter()
        .filter(|(.., read)| matches!(read, crate::emit::WordSlot::Stub(..)))
        .count();
    3 + count(lir.t5_round().len().max(1))
        + JOB_TABLE_WORDS * count(lir.jobs.len())
        + crate::emit::STUB_WORDS * count(stubs)
        + TASK_TABLE_WORDS * count(lir.tasks.len())
        + PROGRAM_TABLE_WORDS * count(lir.programs.len())
        + count(lir.select_words()) * (1 + count(lir.programs.len()))
        + if lir.calls_spsin() { SPSIN_WORDS } else { 0 }
}

/// The words of bank 03's tables a job takes ([`table_words`]).
pub const JOB_TABLE_WORDS: u32 = 7;
/// The words of bank 03's tables a task takes.
pub const TASK_TABLE_WORDS: u32 = 6;
/// The words of bank 03's tables a program takes.
pub const PROGRAM_TABLE_WORDS: u32 = 3;

/// The most words a bank has room for, of the program's.
#[must_use]
pub fn bank_room() -> u32 {
    runtime::PROGRAM_BANKS
        .iter()
        .map(|&b| runtime::program_words(b))
        .max()
        .unwrap_or(0)
}

/// The words of bank 03 the tables can have.
#[must_use]
pub fn table_room() -> u32 {
    runtime::bank_words(0o03) - runtime::RUNTIME_FIXED[0o03]
}

/// The words of bank 02 the template's code and `VAGREE` can have. Nothing a program declares
/// grows them, so no diagnostic names them: `the_largest_bank02_fits` fails instead when the
/// runtime's code there grows past them.
#[must_use]
pub fn bank02_room() -> u32 {
    runtime::bank_words(0o02) - runtime::RUNTIME_FIXED[0o02]
}

/// The program's words of bank 02: the template's code, and `VAGREE`'s if it calls it.
#[must_use]
pub fn bank02_words(lir: &Lir) -> u32 {
    TEMPLATE_BANK02 + if lir.calls_vagree() { VAGREE_WORDS } else { 0 }
}

/// The units in the order they are placed.
fn order(lir: &Lir) -> Vec<Unit> {
    let mut units = vec![Unit::Init];
    let mut placed: IndexVec<InstanceId, bool> = lir.instances.iter().map(|_| false).collect();
    let mut contexts: Vec<Context> = Vec::new();
    for body in lir.instances.iter() {
        if !contexts.contains(&body.context) {
            contexts.push(body.context);
        }
    }
    for context in contexts {
        let mine: Vec<InstanceId> = lir
            .instances
            .iter_enumerated()
            .filter(|(_, body)| body.context == context)
            .map(|(id, _)| id)
            .collect();
        let entered = |id: &InstanceId| lir.instances[*id].kind != BodyKind::Sub;
        // A job's states goto each other, so they go together; a task's `run` has only its
        // calls, so its subs follow it.
        if context != Context::Interrupt {
            for &id in mine.iter().filter(|id| entered(id)) {
                placed[id] = true;
                units.push(Unit::Instance(id));
            }
        }
        if let Context::Job(row) = context {
            units.push(Unit::Resume(usize::from(row.number()) - 1));
        }
        let mut stack: Vec<InstanceId> = mine.iter().copied().filter(entered).rev().collect();
        let mut rest = mine.iter().copied().filter(|id| !entered(id));
        while let Some(id) = stack.pop().or_else(|| rest.find(|id| !placed[*id])) {
            if !placed[id] {
                placed[id] = true;
                units.push(Unit::Instance(id));
            }
            // Its callees next, the first called first.
            let callees: Vec<InstanceId> = callees(&lir.instances[id].items).filter(|t| !placed[*t]).collect();
            for &callee in callees.iter().rev() {
                stack.push(callee);
            }
        }
    }
    units
}

/// The subs `items` call, in the order of the calls.
fn callees(items: &[Item]) -> impl Iterator<Item = InstanceId> + '_ {
    items.iter().filter_map(|item| match transfer(item) {
        Some((Op::Tc, t)) => Some(t),
        _ => None,
    })
}

/// A goto or call to a body's entry: `TCF` to a state or `TC` to a sub, and the body.
fn transfer(item: &Item) -> Option<(Op, InstanceId)> {
    match item {
        Item::Insn {
            op: op @ (Op::Tc | Op::Tcf),
            operand: Operand::Label(Label::Entry(t)),
            ..
        } => Some((*op, *t)),
        _ => None,
    }
}

fn needs(lir: &Lir, unit: Unit, far: &Far) -> Needs {
    let mut needs = Needs {
        unit,
        code: 0,
        consts: Vec::new(),
        cadrs: Vec::new(),
        fars: Vec::new(),
        interp_consts: false,
    };
    match unit {
        Unit::Init => {
            for &k in lir.globals.iter().flat_map(|g| &g.init) {
                if !needs.consts.contains(&k) && runtime_constant(lir, k).is_none() {
                    needs.consts.push(k);
                }
            }
            // `TCF SWRETURN`.
            needs.code = init_words(lir) + 1;
        }
        Unit::Resume(job) => needs.code = 2 * u32::from(lir.jobs[job].resume.count()),
        Unit::Instance(id) => {
            let items = &lir.instances[id].items;
            for item in items {
                match item {
                    Item::Label(_) | Item::Fits => {}
                    Item::Data(_) | Item::Cadr(_) => needs.code += 1,
                    Item::Interp(region) => {
                        needs.code += region.words();
                        for op in &region.ops {
                            if let Some(Operand::Const(k)) = op.operand() {
                                needs.interp_consts = true;
                                if !needs.consts.contains(k) && runtime_constant(lir, *k).is_none() {
                                    needs.consts.push(*k);
                                }
                            }
                        }
                    }
                    Item::Insn { op, operand, .. } => {
                        match transfer(item) {
                            // `EXTEND`/`DCA`/`DXCH FBANK`, and the pair.
                            Some((op, t)) if far.transfer(id, op, t) => {
                                needs.code += 3;
                                if !needs.fars.contains(&t) {
                                    needs.fars.push(t);
                                }
                            }
                            // A far sub's return, `EXTEND`/`QXCH ra` and `RETURN`, becomes `EXTEND`/`DCA ra`
                            // and `DXCH FBANK` (`apply`): three words either way, so it costs as written.
                            _ => needs.code += insn_words(*op),
                        }
                        match operand {
                            Operand::Const(k) if !needs.consts.contains(k) && runtime_constant(lir, *k).is_none() => {
                                needs.consts.push(*k)
                            }
                            Operand::Cadr(l) if !needs.cadrs.contains(l) => needs.cadrs.push(*l),
                            _ => {}
                        }
                    }
                }
            }
            needs.code += trailing_label(&lir.instances[id].items);
        }
    }
    needs
}

/// Places every unit, or says why they don't fit. `spread` is for tests: each unit goes in the
/// next bank after the last one's that has room, so that nearly every goto and call is far and
/// the resume tables are in banks of their own.
pub fn place(lir: &Lir, spread: bool) -> Result<Placement, Full> {
    if lir.jobs.len() > crate::emit::READY_BITS {
        return Err(Full::Jobs);
    }
    let words = table_words(lir);
    if words > table_room() {
        return Err(Full::Tables { words });
    }
    let order = order(lir);
    for &unit in &order {
        let words = unit_size(lir, unit);
        if words > bank_room() {
            return Err(Full::Unit { unit, words });
        }
    }
    let mut far = Far::default();
    loop {
        let units: Vec<Needs> = order.iter().map(|&unit| needs(lir, unit, &far)).collect();
        let placement = fill(lir, &units, spread)?;
        if !far.grow(Far::of(lir, &placement.instances)) {
            return Ok(placement);
        }
    }
}

/// How many of `units` are a task's `run` and the subs placed after it, if the first is a `run`.
fn task_group(lir: &Lir, units: &[Needs]) -> usize {
    let body = |needs: &Needs| match needs.unit {
        Unit::Instance(id) => Some(&lir.instances[id]),
        _ => None,
    };
    match units.first().and_then(body) {
        Some(run) if run.context == Context::Interrupt && run.kind != BodyKind::Sub => {
            1 + units[1..]
                .iter()
                .take_while(|needs| body(needs).is_some_and(|b| b.context == Context::Interrupt && b.kind == BodyKind::Sub))
                .count()
        }
        _ => 0,
    }
}

/// Puts `units` in banks, sized as they are.
fn fill(lir: &Lir, units: &[Needs], spread: bool) -> Result<Placement, Full> {
    let banks: Vec<Open> = if spread {
        let mut open: Vec<Open> = SPREAD_BANKS.iter().map(|&b| Open::new(b)).collect();
        let mut next = 0;
        for needs in units {
            let at = (0..open.len())
                .map(|k| (next + k) % open.len())
                .find(|&at| open[at].fits(lir, needs))
                .ok_or(Full::Banks { unit: needs.unit })?;
            open[at].add(lir, needs);
            next = at + 1;
        }
        open.into_iter().filter(|b| !b.units.is_empty()).collect()
    } else {
        let mut order = runtime::PROGRAM_BANKS.iter();
        let mut done = Vec::new();
        let mut open = Open::new(*order.next().expect("banks"));
        for (k, needs) in units.iter().enumerate() {
            // A task's `run` and the subs after it go in a bank of their own when they don't
            // fit what is left of this one but fit a bank, so that its calls stay near.
            let group = task_group(lir, &units[k..]);
            if group > 0 && !open.units.is_empty() {
                let fits = |mut bank: Open| {
                    units[k..k + group].iter().all(|needs| {
                        let fits = bank.fits(lir, needs);
                        bank.add(lir, needs);
                        fits
                    })
                };
                if !fits(open.clone()) && fits(Open::new(open.bank)) {
                    let bank = *order.next().ok_or(Full::Banks { unit: needs.unit })?;
                    done.push(std::mem::replace(&mut open, Open::new(bank)));
                }
            }
            while !open.fits(lir, needs) {
                let bank = *order.next().ok_or(Full::Banks { unit: needs.unit })?;
                done.push(std::mem::replace(&mut open, Open::new(bank)));
            }
            open.add(lir, needs);
        }
        done.push(open);
        done.into_iter().filter(|b| !b.units.is_empty()).collect()
    };

    let mut instances: IndexVec<InstanceId, Bank> = lir.instances.iter().map(|_| 0).collect();
    let mut init = 0;
    let mut resume = vec![0; lir.jobs.len()];
    for open in &banks {
        for unit in &open.units {
            match *unit {
                Unit::Init => init = open.bank,
                Unit::Instance(id) => instances[id] = open.bank,
                Unit::Resume(job) => resume[job] = open.bank,
            }
        }
    }
    Ok(Placement {
        banks: banks
            .into_iter()
            .map(|open| BankCode {
                bank: open.bank,
                units: open.units,
                consts: Vec::new(),
                cadrs: Vec::new(),
                fars: Vec::new(),
            })
            .collect(),
        instances,
        init,
        resume,
    })
}

impl Placement {
    #[must_use]
    pub fn bank(&self, unit: Unit) -> Bank {
        match unit {
            Unit::Init => self.init,
            Unit::Instance(id) => self.instances[id],
            Unit::Resume(job) => self.resume[job],
        }
    }

    /// Makes every goto and call to another bank far, and each far sub's prologue and returns
    /// with it; then fills each bank's pools from what its code names.
    pub fn apply(&mut self, lir: &mut Lir) {
        let bank = |id: InstanceId| self.instances[id];
        let mut far: IndexVec<InstanceId, bool> = lir.instances.iter().map(|_| false).collect();
        for (id, body) in lir.instances.iter_enumerated() {
            for t in callees(&body.items) {
                if bank(t) != bank(id) {
                    far[t] = true;
                }
            }
        }
        for id in lir.instances.ids() {
            let body = &mut lir.instances[id];
            if far[id] {
                body.frame.header.as_mut().expect("only a sub is called").far = true;
            }
            let ra = Operand::Slot(SlotRef {
                instance: id,
                slot: FrameSlot::ReturnAddress,
                word: 0,
            });
            let mut items = Vec::with_capacity(body.items.len());
            let mut old = std::mem::take(&mut body.items).into_iter().peekable();
            while let Some(item) = old.next() {
                match item {
                    Item::Insn {
                        op: op @ (Op::Tc | Op::Tcf),
                        operand: Operand::Label(Label::Entry(t)),
                        span,
                    } if (op == Op::Tc && far[t]) || bank(t) != bank(id) => {
                        items.push(Item::Insn {
                            op: Op::Dca,
                            operand: Operand::Far(t),
                            span,
                        });
                        items.push(Item::Insn {
                            op: Op::Dxch,
                            operand: Operand::Runtime(Rt::Fbank),
                            span,
                        });
                    }
                    Item::Insn {
                        op: Op::Qxch,
                        operand,
                        span,
                    } if far[id] && operand == ra => {
                        let returns = matches!(old.peek(), Some(Item::Insn { op: Op::Return, .. }));
                        if returns {
                            // The return: the caller's bank and address back to `DXCH FBANK`.
                            old.next();
                            items.push(Item::Insn {
                                op: Op::Dca,
                                operand: ra.clone(),
                                span,
                            });
                            items.push(Item::Insn {
                                op: Op::Dxch,
                                operand: Operand::Runtime(Rt::Fbank),
                                span,
                            });
                        } else {
                            // The prologue: keep them.
                            items.push(Item::Insn {
                                op: Op::Dxch,
                                operand: ra.clone(),
                                span,
                            });
                        }
                    }
                    item => items.push(item),
                }
            }
            body.items = items;
        }
        for code in &mut self.banks {
            code.consts.clear();
            code.cadrs.clear();
            code.fars.clear();
            for unit in &code.units {
                match *unit {
                    Unit::Init => {
                        for &k in lir.globals.iter().flat_map(|g| &g.init) {
                            if !code.consts.contains(&k) && runtime_constant(lir, k).is_none() {
                                code.consts.push(k);
                            }
                        }
                    }
                    Unit::Resume(_) => {}
                    Unit::Instance(id) => {
                        for item in &lir.instances[id].items {
                            match item {
                                // An interpretive region's constants are the bank's too.
                                Item::Interp(region) => {
                                    for op in &region.ops {
                                        if let Some(Operand::Const(k)) = op.operand()
                                            && !code.consts.contains(k)
                                            && runtime_constant(lir, *k).is_none()
                                        {
                                            code.consts.push(*k);
                                        }
                                    }
                                }
                                Item::Insn {
                                    operand: Operand::Const(k),
                                    ..
                                } if !code.consts.contains(k) && runtime_constant(lir, *k).is_none() => code.consts.push(*k),
                                Item::Insn {
                                    operand: Operand::Cadr(l),
                                    ..
                                } if !code.cadrs.contains(l) => code.cadrs.push(*l),
                                Item::Insn {
                                    operand: Operand::Far(t),
                                    ..
                                } if !code.fars.contains(t) => code.fars.push(*t),
                                _ => {}
                            }
                        }
                    }
                }
            }
        }
    }

    /// The words of a unit's code, as it is now.
    #[must_use]
    pub fn unit_words(lir: &Lir, unit: Unit) -> u32 {
        match unit {
            Unit::Init => init_words(lir) + 1,
            Unit::Resume(job) => 2 * u32::from(lir.jobs[job].resume.count()),
            Unit::Instance(id) => code_words(&lir.instances[id].items),
        }
    }

    /// The words of a bank's pools.
    #[must_use]
    pub fn pool_words(lir: &Lir, code: &BankCode) -> u32 {
        code.consts.iter().map(|&k| const_words(lir, k)).sum::<u32>() + count(code.cadrs.len()) + 2 * count(code.fars.len())
    }

    /// The words of a bank the program has: its units and pools.
    #[must_use]
    pub fn bank_words(lir: &Lir, code: &BankCode) -> u32 {
        code.units.iter().map(|&u| Self::unit_words(lir, u)).sum::<u32>() + Self::pool_words(lir, code)
    }

    /// The words of each bank the compiled program has, as yaYUL's usage table counts them less
    /// the runtime's ([`runtime::RUNTIME_FIXED`]): the template's code in bank 02, the tables in
    /// bank 03 and the dispatch's in bank 42, then each bank placement filled. In bank order.
    #[must_use]
    pub fn used(&self, lir: &Lir) -> Vec<(Bank, u32)> {
        let mut used = vec![
            (0o02, bank02_words(lir)),
            (0o03, table_words(lir)),
            (0o42, crate::emit::READY_TABLE_WORDS),
        ];
        used.extend(self.banks.iter().map(|code| (code.bank, Self::bank_words(lir, code))));
        used.sort_unstable();
        used
    }

    /// Checks what emit relies on, once [`Placement::apply`] has run: code reaches another bank
    /// only through a far transfer, a far sub is entered only that way, and interpretive code's
    /// constants are where the interpreter reaches ([`interp_reaches`]). Whether every bank fits
    /// is [`Placement::overflows`].
    #[must_use]
    pub fn verify(&self, lir: &Lir) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        let owner = |label: &Label| match *label {
            Label::Entry(i) | Label::Block(i, _) | Label::Local(i, _) | Label::Save(i, _) | Label::Checkpoint(i, _) => i,
        };
        for (id, body) in lir.instances.iter_enumerated() {
            let fail = |what: String| VerifyError::new(Where::Lir(Some(id)), what);
            let far = body.frame.header.is_some_and(|h| h.far);
            let pooled = body.items.iter().any(|item| match item {
                Item::Interp(region) => region.ops.iter().any(|op| matches!(op.operand(), Some(Operand::Const(_)))),
                _ => false,
            });
            if pooled && !interp_reaches(self.instances[id]) {
                errors.push(fail(format!(
                    "interpretive constants in bank {:02o}, which the interpreter can't reach",
                    self.instances[id]
                )));
            }
            let mut items = body.items.iter().filter(|item| !matches!(item, Item::Label(_))).peekable();
            while let Some(item) = items.next() {
                let Item::Insn { op, operand, .. } = item else { continue };
                match operand {
                    Operand::Label(label) | Operand::Cadr(label) if self.instances[owner(label)] != self.instances[id] => {
                        errors.push(fail(format!("`{op} {operand}` names a label in another bank")));
                    }
                    Operand::Label(Label::Entry(t)) if lir.instances[*t].frame.header.is_some_and(|h| h.far) => {
                        errors.push(fail(format!("`{op} {operand}`, a near call to a far sub")));
                    }
                    Operand::Far(t) => {
                        let next = items.peek();
                        let transfers = matches!(
                            next,
                            Some(Item::Insn {
                                op: Op::Dxch,
                                operand: Operand::Runtime(Rt::Fbank),
                                ..
                            })
                        );
                        let reason =
                            self.instances[*t] != self.instances[id] || lir.instances[*t].frame.header.is_some_and(|h| h.far);
                        if *op != Op::Dca || !transfers || !reason {
                            errors.push(fail(format!("`{op} {operand}` isn't a transfer that needs to be far")));
                        }
                    }
                    Operand::Slot(SlotRef {
                        instance,
                        slot: FrameSlot::ReturnAddress,
                        ..
                    }) if *instance == id => {
                        let fits = if far {
                            matches!(op, Op::Dxch | Op::Dca)
                        } else {
                            *op == Op::Qxch
                        };
                        if !fits {
                            errors.push(fail(format!("`{op} {operand}`, the wrong return for its sub")));
                        }
                    }
                    _ => {}
                }
            }
        }
        errors
    }

    /// The banks that hold more words than their room: none, if [`place`] sized every unit right.
    /// Run in every build, since the far set [`place`] grows is the only thing that keeps them in.
    #[must_use]
    pub fn overflows(&self, lir: &Lir) -> Vec<String> {
        self.banks
            .iter()
            .filter_map(|code| {
                let words = Self::bank_words(lir, code);
                (words > runtime::program_words(code.bank))
                    .then(|| format!("bank {:02o} has {words} words, more than its room", code.bank))
            })
            .collect()
    }
}

fn code_words(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => insn_words(*op),
            Item::Data(_) | Item::Cadr(_) => 1,
            Item::Interp(region) => region.words(),
            Item::Label(_) | Item::Fits => 0,
        })
        .sum::<u32>()
        + trailing_label(items)
}

/// A label after a body's last instruction marks its place with a `NOOP` (emit.rs).
fn trailing_label(items: &[Item]) -> u32 {
    u32::from(matches!(items.last(), Some(Item::Label(_))))
}

/// The fewest words of fixed memory the program's code could take: every unit with its gotos and
/// calls near, and each constant and CADR once. A program over [`available`] can't fit.
#[must_use]
pub fn least(lir: &Lir) -> u32 {
    let mut consts = HashSet::new();
    let mut cadrs = HashSet::new();
    let mut words = 0;
    for unit in order(lir) {
        words += Placement::unit_words(lir, unit);
        if let Unit::Instance(id) = unit {
            for item in &lir.instances[id].items {
                match item {
                    Item::Insn {
                        operand: Operand::Const(k),
                        ..
                    } if consts.insert(*k) => words += const_words(lir, *k),
                    Item::Insn {
                        operand: Operand::Cadr(l),
                        ..
                    } if cadrs.insert(*l) => words += 1,
                    Item::Interp(region) => {
                        for op in &region.ops {
                            if let Some(Operand::Const(k)) = op.operand()
                                && runtime_constant(lir, *k).is_none()
                                && consts.insert(*k)
                            {
                                words += const_words(lir, *k);
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
    }
    words
        + lir
            .globals
            .iter()
            .flat_map(|g| &g.init)
            .filter(|&&k| consts.insert(k))
            .map(|&k| const_words(lir, k))
            .sum::<u32>()
}

/// The words of fixed memory there are for the program's code: the banks of
/// [`runtime::PROGRAM_BANKS`].
#[must_use]
pub fn available() -> u32 {
    runtime::PROGRAM_BANKS.iter().map(|&b| runtime::program_words(b)).sum()
}

/// A unit's words alone in a bank, with its pools and its gotos and calls near, as E0819 gives
/// them: no placement makes it smaller.
#[must_use]
pub fn unit_size(lir: &Lir, unit: Unit) -> u32 {
    Open::new(0o05).cost(lir, &needs(lir, unit, &Far::default()))
}

/// The largest units, at most `n`, largest first, with their [`unit_size`].
#[must_use]
pub fn largest(lir: &Lir, n: usize) -> Vec<(Unit, u32)> {
    let mut units: Vec<(Unit, u32)> = order(lir).into_iter().map(|u| (u, unit_size(lir, u))).collect();
    units.sort_by_key(|&(_, words)| std::cmp::Reverse(words));
    units.truncate(n);
    units
}

/// A unit as a diagnostic or the report names it.
#[must_use]
pub fn unit_name(lir: &Lir, unit: Unit, interner: &Interner, quote: &str) -> String {
    let context = |context: Context| match context {
        Context::Job(row) => format!("{quote}{}{quote}", interner.get(lir.jobs[usize::from(row.number()) - 1].name)),
        Context::Interrupt => "the tasks".to_string(),
        Context::Shared => "every job".to_string(),
    };
    match unit {
        Unit::Init => "the fresh start".to_string(),
        Unit::Instance(id) => {
            let body = &lir.instances[id];
            let name = interner.get(body.name);
            match body.kind {
                BodyKind::Sub => format!("{quote}{name}{quote} in {}", context(body.context)),
                BodyKind::State | BodyKind::Run => format!("{quote}{name}{quote}"),
            }
        }
        Unit::Resume(job) => format!("{quote}{}{quote}'s resume table", interner.get(lir.jobs[job].name)),
    }
}

/// The instance a unit's diagnostics point at: its body, a resume table's job's start, or for the
/// fresh start `MAIN`'s.
#[must_use]
pub fn unit_instance(lir: &Lir, unit: Unit) -> InstanceId {
    let start = |job: usize| match lir.jobs[job].resume.start() {
        Label::Entry(i) => i,
        _ => InstanceId::new(0),
    };
    match unit {
        Unit::Instance(id) => id,
        Unit::Resume(job) => start(job),
        Unit::Init => start(0),
    }
}
