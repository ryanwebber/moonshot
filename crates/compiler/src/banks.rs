//! Banks: which bank of fixed memory each part of the program's code goes in, and the transfers
//! between banks (proposal memory, 3).
//!
//! The parts are units, each in one bank: the fresh start (`PROGINIT`, with `EXIT`), each
//! instance's code, and each job's resume table. They go in order: the fresh start, then for each
//! context its states (or the tasks' `run`s), its job's resume table, and its subs depth first
//! along the calls, so that most gotos and calls stay in one bank. Each goes in the open bank if
//! it fits, else it opens the next one ([`runtime::PROGRAM_BANKS`]). A unit is sized as it would
//! be with every goto and call to another instance far, which a unit never outgrows.
//!
//! A goto to a state in another bank, and a call to a sub any of whose callers is in another
//! bank, is far: `EXTEND`/`DCA K`/`DXCH FBANK` (`DTCF`), where `K` is the target's bank and
//! address, a pair in the caller's bank. Every call to a far sub is far, even from its bank, so
//! each sub has one entry: its prologue keeps the caller's bank and address, which `DXCH FBANK`
//! left in A and L, and its return gives them back to `DXCH FBANK`.
//!
//! `CAF` and the like reach only the bank they are in and fixed-fixed, so each bank has its own
//! constants, save routines' CADRs and far pairs, after its units.

use std::collections::HashSet;

use agc::{
    Op,
    arith::Words,
    runtime::{self, Symbol as Rt},
};
use syntax::index::{Idx, IndexVec};

use crate::{
    lir::{ConstId, Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, SlotRef},
    mir::BodyKind,
    symbol::Interner,
    verify::{VerifyError, Where},
};

/// A fixed bank's number, 00 to 43 (octal).
pub type Bank = u8;

/// The template's code in bank 02: `AGREE`, `LIMIT` and `EXIT` (program.agc.in), which compiled
/// code reaches with `TC` from any bank, and the runtime with `TCF EXIT`.
pub const TEMPLATE_BANK02: u32 = 38;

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

/// Why the program doesn't fit in fixed memory (E0819).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Full {
    /// A unit bigger than a bank: `words`, as placement sizes it.
    Unit { unit: Unit, words: u32 },
    /// No bank has room left for `unit`.
    Banks { unit: Unit },
    /// The tables in bank 03 take `words`, more than the runtime leaves there.
    Tables { words: u32 },
}

/// What a unit needs of a bank: its code's words, sized with every transfer to another body far,
/// and the pool entries it names.
struct Needs {
    unit: Unit,
    code: u32,
    consts: Vec<ConstId>,
    cadrs: Vec<Label>,
    fars: Vec<InstanceId>,
}

/// A bank being filled.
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
        self.used + self.cost(lir, needs) <= self.room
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

fn const_words(lir: &Lir, k: ConstId) -> u32 {
    match lir.consts[k] {
        Words::Single(_) => 1,
        Words::Double(_) => 2,
    }
}

/// The fresh start's code but its `TCF SWRETURN`: per constant of each `var`'s first value,
/// `CAF`/`TS`, or `EXTEND`/`DCA`/`DXCH`.
fn init_words(lir: &Lir) -> u32 {
    lir.globals
        .iter()
        .flat_map(|g| &g.init)
        .map(|&k| if const_words(lir, k) == 2 { 3 } else { 2 })
        .sum()
}

fn insn_words(op: Op) -> u32 {
    1 + u32::from(op.is_extended())
}

/// The words the tables in bank 03 take (emit.rs): per job its row of `JOBTAB` (5), `JOBPOL` and
/// `JOBPRGS`; per task its row of `TASKTAB` (3), `TASKPOL`, `TASKPRGS` and `TASKPER`; per program
/// `PROGNUM`, `PROGBIT` and `PROGABT`.
#[must_use]
pub fn table_words(lir: &Lir) -> u32 {
    7 * count(lir.jobs.len()) + 6 * count(lir.tasks.len()) + 3 * count(lir.programs.len())
}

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
        for &id in mine.iter().filter(|id| entered(id)) {
            placed[id] = true;
            units.push(Unit::Instance(id));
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
            let callees: Vec<InstanceId> = callees(lir, id).filter(|t| !placed[*t]).collect();
            for &callee in callees.iter().rev() {
                stack.push(callee);
            }
        }
    }
    units
}

/// The subs `id` calls, in the order of the calls.
fn callees(lir: &Lir, id: InstanceId) -> impl Iterator<Item = InstanceId> + '_ {
    lir.instances[id].items.iter().filter_map(|item| match item {
        Item::Insn {
            op: Op::Tc,
            operand: Operand::Label(Label::Entry(t)),
            ..
        } => Some(*t),
        _ => None,
    })
}

/// The bodies an instance's code goes to: the subs it calls and the states it goes to.
fn targets(item: &Item) -> Option<InstanceId> {
    match item {
        Item::Insn {
            op: Op::Tc | Op::Tcf,
            operand: Operand::Label(Label::Entry(t)),
            ..
        } => Some(*t),
        _ => None,
    }
}

fn needs(lir: &Lir, unit: Unit) -> Needs {
    let mut needs = Needs {
        unit,
        code: 0,
        consts: Vec::new(),
        cadrs: Vec::new(),
        fars: Vec::new(),
    };
    match unit {
        Unit::Init => {
            for &k in lir.globals.iter().flat_map(|g| &g.init) {
                if !needs.consts.contains(&k) {
                    needs.consts.push(k);
                }
            }
            // `TCF SWRETURN`.
            needs.code = init_words(lir) + 1;
        }
        Unit::Resume(job) => needs.code = 2 * u32::from(lir.jobs[job].resume.count()),
        Unit::Instance(id) => {
            for item in &lir.instances[id].items {
                match item {
                    Item::Label(_) | Item::Fits => {}
                    Item::Data(_) => needs.code += 1,
                    Item::Insn { op, operand, .. } => {
                        match targets(item) {
                            // Far, at worst: `EXTEND`/`DCA`/`DXCH FBANK`, and the pair.
                            Some(t) if t != id => {
                                needs.code += 3;
                                if !needs.fars.contains(&t) {
                                    needs.fars.push(t);
                                }
                            }
                            _ => needs.code += insn_words(*op),
                        }
                        match operand {
                            Operand::Const(k) if !needs.consts.contains(k) => needs.consts.push(*k),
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
    let words = table_words(lir);
    if words > table_room() {
        return Err(Full::Tables { words });
    }
    let units: Vec<Needs> = order(lir).into_iter().map(|unit| needs(lir, unit)).collect();
    for needs in &units {
        let alone = Open::new(0o05).cost(lir, needs);
        if alone > bank_room() {
            return Err(Full::Unit {
                unit: needs.unit,
                words: alone,
            });
        }
    }
    let banks: Vec<Open> = if spread {
        let mut open: Vec<Open> = SPREAD_BANKS.iter().map(|&b| Open::new(b)).collect();
        let mut next = 0;
        for needs in &units {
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
        for needs in &units {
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
            for t in callees_of(&body.items) {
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
                            if !code.consts.contains(&k) {
                                code.consts.push(k);
                            }
                        }
                    }
                    Unit::Resume(_) => {}
                    Unit::Instance(id) => {
                        for item in &lir.instances[id].items {
                            match item {
                                Item::Insn {
                                    operand: Operand::Const(k),
                                    ..
                                } if !code.consts.contains(k) => code.consts.push(*k),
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
    /// bank 03, then each bank placement filled. In bank order.
    #[must_use]
    pub fn used(&self, lir: &Lir) -> Vec<(Bank, u32)> {
        let mut used = vec![(0o02, TEMPLATE_BANK02), (0o03, table_words(lir))];
        used.extend(self.banks.iter().map(|code| (code.bank, Self::bank_words(lir, code))));
        used.sort_unstable();
        used
    }

    /// Checks what emit relies on, once [`Placement::apply`] has run: code reaches another bank
    /// only through a far transfer, a far sub is entered only that way, and every bank fits.
    #[must_use]
    pub fn verify(&self, lir: &Lir) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        let owner = |label: &Label| match *label {
            Label::Entry(i) | Label::Block(i, _) | Label::Local(i, _) | Label::Save(i, _) | Label::Checkpoint(i, _) => i,
        };
        for (id, body) in lir.instances.iter_enumerated() {
            let fail = |what: String| VerifyError::new(Where::Lir(Some(id)), what);
            let far = body.frame.header.is_some_and(|h| h.far);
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
        for code in &self.banks {
            let words = Self::bank_words(lir, code);
            if words > runtime::program_words(code.bank) {
                errors.push(VerifyError::new(
                    Where::Lir(None),
                    format!("bank {:02o} has {words} words, more than its room", code.bank),
                ));
            }
        }
        errors
    }
}

fn callees_of(items: &[Item]) -> impl Iterator<Item = InstanceId> + '_ {
    items.iter().filter_map(|item| match item {
        Item::Insn {
            op: Op::Tc,
            operand: Operand::Label(Label::Entry(t)),
            ..
        } => Some(*t),
        _ => None,
    })
}

fn code_words(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => insn_words(*op),
            Item::Data(_) => 1,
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

/// The largest units, at most `n`, largest first, with their words as they are now.
#[must_use]
pub fn largest(lir: &Lir, n: usize) -> Vec<(Unit, u32)> {
    let mut units: Vec<(Unit, u32)> = order(lir).into_iter().map(|u| (u, Placement::unit_words(lir, u))).collect();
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
