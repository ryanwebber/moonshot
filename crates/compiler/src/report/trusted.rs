//! The report's trusted part (semantics 12.5): what the compiler takes on faith. The code copied
//! from Luminary, each runtime call with the effect and cost runtime/interface.moon declares for
//! it, every `@asm` block with the effect it declares, and the claims of range analysis that the
//! timing bounds rest on. The harness tests some of them (the costs, in
//! crates/harness/tests/costs.rs), but the compiler can't check any.

use std::{collections::HashSet, fmt::Write};

use agc::{Op, runtime::Symbol};
use syntax::SourceMap;

use super::{Location, location, plural, string};
use crate::{
    analysis::wcet::{self, CallCost},
    effect::Effect,
    interface::{Cost, Mct, interface},
    lir::{Item, Lir, Operand},
    mir::{AsmOperand, BodyId, Mir, SlotKind, Stmt},
    symbol::Interner,
};

/// The runtime's sources, as runtime/runtime.agc assembles them.
const RUNTIME: &str = include_str!("../../../../runtime/runtime.agc");

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Trusted {
    /// The runtime's sources that come from Luminary 099, in the order they're assembled: every
    /// program links the whole runtime.
    pub luminary: Vec<LuminarySource>,
    /// The interface's dispatch, at this program's jobs.
    pub dispatch: (Cost, Mct),
    /// Each runtime call the code makes, in the order of `Symbol::ALL`.
    pub runtime: Vec<RuntimeCall>,
    /// Each `@asm` block in the code, in source order.
    pub asm: Vec<AsmBlock>,
    /// How many `TS` range analysis said can't overflow, so their skips are pruned.
    pub fits: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LuminarySource {
    /// From the repository's root: `runtime/luminary/INTERPRETER.agc`.
    pub file: String,
    /// Copied from Luminary (runtime/luminary/), or adapted from its code (runtime/adapted/ and
    /// runtime/pinball/, Luminary's PINBALL cut down).
    pub copied: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuntimeCall {
    pub symbol: Symbol,
    /// The name its interface entry has: `$dps::set_thrust`, `$runtime::save`.
    pub name: String,
    pub effect: Effect,
    /// Its declared cost, at this program's jobs, tasks and timers; none for one that leaves
    /// with nothing of the program's after it (the exit, a restart).
    pub cost: Option<CallCost>,
}

/// Consecutive `@asm` lines: one block, for the effect rule (semantics 13).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AsmBlock {
    pub at: Location,
    pub body: String,
    /// Each instruction: `CA pulses`, `TC SETTHRST`, `INHINT`.
    pub instructions: Vec<String>,
    /// What the block declares, which the compiler can't check: `once` unless it says
    /// `repeatable`. A block of both is `once`.
    pub effect: Effect,
}

impl Trusted {
    #[must_use]
    pub fn of(timing: &wcet::Timing, mir: &Mir, lir: &Lir, interner: &Interner, sources: &SourceMap) -> Trusted {
        let luminary = RUNTIME
            .lines()
            .filter_map(|line| {
                let file = line.strip_prefix('$')?;
                let copied = file.starts_with("runtime/luminary/");
                (copied || file.starts_with("runtime/adapted/") || file.starts_with("runtime/pinball/")).then(|| LuminarySource {
                    file: file.trim().to_string(),
                    copied,
                })
            })
            .collect();
        let mut called: HashSet<Symbol> = lir
            .instances
            .iter()
            .flat_map(|body| &body.items)
            .filter_map(|item| match item {
                Item::Insn {
                    op: Op::Tc | Op::Tcf,
                    operand: Operand::Runtime(s),
                    ..
                } => Some(*s),
                _ => None,
            })
            .collect();
        // A save routine ends in `TCF SWRETURN`, which the code doesn't name.
        called.extend(timing.calls.iter().map(|c| c.symbol));
        let runtime = interface()
            .calls()
            .filter(|call| called.contains(&call.symbol))
            .map(|call| RuntimeCall {
                symbol: call.symbol,
                name: call.name.to_string(),
                effect: call.effect,
                cost: timing.calls.iter().find(|c| c.symbol == call.symbol).cloned(),
            })
            .collect();
        let fits = lir
            .instances
            .iter()
            .flat_map(|body| &body.items)
            .filter(|item| matches!(item, Item::Fits))
            .count();
        Trusted {
            luminary,
            dispatch: timing.dispatch.clone(),
            runtime,
            asm: asm_blocks(mir, lir, interner, sources),
            fits,
        }
    }

    pub(super) fn text(&self, out: &mut String) {
        let _ = writeln!(out, "Trusted (semantics 12.5):");
        let names = |copied: bool| {
            self.luminary
                .iter()
                .filter(|s| s.copied == copied)
                .map(|s| s.file.rsplit('/').next().unwrap_or(&s.file).trim_end_matches(".agc"))
                .collect::<Vec<_>>()
        };
        let (copied, adapted) = (names(true), names(false));
        let _ = writeln!(
            out,
            "  from Luminary 099: {} {} copied ({}), {} adapted ({})",
            copied.len(),
            plural(copied.len(), "file", "files"),
            copied.join(", "),
            adapted.len(),
            adapted.join(", ")
        );
        let at = |cost: &Cost, mct: Mct| {
            if cost.terms.is_empty() && cost.square.is_none() {
                cost.to_string()
            } else {
                format!("{cost} = {}", mct.get())
            }
        };
        let mut calls = vec![format!("dispatch {}", at(&self.dispatch.0, self.dispatch.1))];
        calls.extend(self.runtime.iter().map(|r| {
            let once = if r.effect == Effect::Once { " once" } else { "" };
            match &r.cost {
                None => format!("{}{once}, leaves", r.symbol),
                Some(CallCost {
                    cost,
                    at: mct,
                    leave: Some((leave, leave_mct)),
                    ..
                }) => format!("{}{once} {}, leaves {}", r.symbol, at(cost, *mct), at(leave, *leave_mct)),
                Some(c) => format!("{}{once} {}", r.symbol, at(&c.cost, c.at)),
            }
        }));
        let effects = if self.runtime.iter().any(|r| r.effect == Effect::Once) {
            "repeatable unless marked once"
        } else {
            "each repeatable"
        };
        let _ = writeln!(out, "  runtime calls, {effects}, in mct: {}", calls.join(" · "));
        let _ = writeln!(
            out,
            "  @asm: {} {}",
            self.asm.len(),
            plural(self.asm.len(), "block", "blocks")
        );
        for b in &self.asm {
            let _ = writeln!(
                out,
                "    {}:{}:{} in {}: {}; {}",
                b.at.file,
                b.at.line,
                b.at.column,
                b.body,
                b.instructions.join(", "),
                b.effect
            );
        }
        let _ = writeln!(
            out,
            "  ranges: {} TS {} pruned (Fits)",
            self.fits,
            plural(self.fits, "skip", "skips")
        );
    }

    pub(super) fn json(&self, out: &mut String) {
        let luminary: Vec<String> = self
            .luminary
            .iter()
            .map(|s| format!("{{\"file\": {}, \"copied\": {}}}", string(&s.file), s.copied))
            .collect();
        let runtime: Vec<String> = self
            .runtime
            .iter()
            .map(|r| {
                let cost = |cost: &Cost, mct: Mct| format!("{{\"cost\": {}, \"mct\": {}}}", string(&cost.to_string()), mct.get());
                let (ret, leave) = match &r.cost {
                    None => ("null".to_string(), "null".to_string()),
                    Some(c) => (
                        cost(&c.cost, c.at),
                        c.leave.as_ref().map_or_else(|| "null".to_string(), |(l, m)| cost(l, *m)),
                    ),
                };
                format!(
                    "{{\"call\": \"{}\", \"name\": {}, \"effect\": \"{}\", \"cost\": {ret}, \"leave\": {leave}}}",
                    r.symbol,
                    string(&r.name),
                    r.effect,
                )
            })
            .collect();
        let asm: Vec<String> = self
            .asm
            .iter()
            .map(|b| {
                let instructions: Vec<String> = b.instructions.iter().map(|i| string(i)).collect();
                format!(
                    "{{\"file\": {}, \"line\": {}, \"column\": {}, \"body\": {}, \"instructions\": [{}], \"effect\": \"{}\"}}",
                    string(&b.at.file),
                    b.at.line,
                    b.at.column,
                    string(&b.body),
                    instructions.join(", "),
                    b.effect
                )
            })
            .collect();
        let _ = write!(
            out,
            "\"trusted\": {{\"luminary\": [{}], \"dispatch\": {{\"cost\": {}, \"mct\": {}}}, \"runtime\": [{}], \"asm\": [{}], \"fits\": {}}}",
            luminary.join(", "),
            string(&self.dispatch.0.to_string()),
            self.dispatch.1.get(),
            runtime.join(", "),
            asm.join(", "),
            self.fits
        );
    }
}

/// The `@asm` blocks of the bodies the program has code for, in source order: each run of
/// `@asm` statements, one after another in a block.
fn asm_blocks(mir: &Mir, lir: &Lir, interner: &Interner, sources: &SourceMap) -> Vec<AsmBlock> {
    let emitted: HashSet<BodyId> = lir.instances.iter().map(|instance| instance.body).collect();
    let mut blocks: Vec<(syntax::Span, AsmBlock)> = Vec::new();
    for (id, body) in mir.bodies.iter_enumerated() {
        if !emitted.contains(&id) {
            continue;
        }
        let name = interner.get(body.name).to_string();
        for block in body.blocks.iter() {
            let mut run: Option<(syntax::Span, AsmBlock)> = None;
            for stmt in &block.stmts {
                let Stmt::Asm {
                    op,
                    operand,
                    effect,
                    span,
                } = stmt
                else {
                    blocks.extend(run.take());
                    continue;
                };
                let instruction = instruction(*op, operand, body, interner);
                match &mut run {
                    Some((_, b)) => {
                        b.instructions.push(instruction);
                        b.effect = b.effect.join(*effect);
                    }
                    None => {
                        run = Some((
                            *span,
                            AsmBlock {
                                at: location(sources, *span),
                                body: name.clone(),
                                instructions: vec![instruction],
                                effect: *effect,
                            },
                        ));
                    }
                }
            }
            blocks.extend(run);
        }
    }
    blocks.sort_by_key(|(span, _)| (span.file, span.lo));
    blocks.dedup_by_key(|(span, _)| *span);
    blocks.into_iter().map(|(_, b)| b).collect()
}

fn instruction(op: Op, operand: &AsmOperand, body: &crate::mir::Body, interner: &Interner) -> String {
    match operand {
        AsmOperand::None => op.to_string(),
        AsmOperand::Runtime(symbol) => format!("{op} {symbol}"),
        AsmOperand::Slot(slot) => match body.slots[*slot].kind {
            SlotKind::Param(name) | SlotKind::Local(name) | SlotKind::Var(name) => {
                format!("{op} {}", interner.get(name))
            }
            SlotKind::Temp => format!("{op} (a temporary)"),
        },
    }
}
