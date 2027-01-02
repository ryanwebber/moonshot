//! MIR → LIR: picks the instructions for each statement and terminator.
//!
//! The calling convention, for now: each body has a static frame (its workspace). The caller
//! writes the arguments into the callee's parameter slots and does `TC`, which leaves the return
//! address in Q. The callee saves Q in its frame, and to return, puts the result in its return
//! value slot, restores Q and does `RETURN`. The caller copies the result out before anything
//! else can call the callee again.
//!
//! Blocks are laid out in MIR order, skipping those no path reaches. A jump to the block that
//! comes next is left out, and so is a label nothing jumps to.
//!
//! Numbers: an `int`, `bool` or `sp` is a word, a `dp` two, upper first. A `dp` in memory always
//! has words that agree in sign (or an upper word of ±0): a `DAS` can leave them disagreeing, so
//! its result goes through the template's `AGREE`. Dividing, comparing and narrowing a `dp` rely
//! on it. Changing a number's scale is a shift, done with `MP` by a power of two: a shift right
//! drops bits towards zero, as semantics 3.1 says, and one left drops the bits that don't fit.

use std::collections::{BTreeSet, HashMap, HashSet};

use agc::{
    Op, Word,
    arith::{
        self, Precision, Scale, Words,
        machine::{DoubleWord, negate},
    },
    runtime::Symbol,
};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, Span,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::{ANALYSIS_WRONG, Check},
    analysis::{
        ranges::{Facts, Point},
        roots::{Context, Reached, Roots, Writer},
        yields::Yields,
    },
    copies::Copies,
    hir::{ArithOp, CmpOp, GlobalId, Guard, JobId, ProgramId, RuntimeState, SiteIdx, TaskId, Timer, VecProduct},
    lir::{
        self, CallHeader, ConstId, Frame, FrameSlot, FrameSlotInfo, InstanceId, Interpretive, Item, Job, Label, Lir, LirBody,
        Operand, ProgramRow, Region, Requested, ResumeTable, Row, SlotRef, SlotUse, Staging, TaskRow,
    },
    mir::{
        self, AsmOperand, BlockId, Body, BodyId, BodyKind, Cond, Const, Mir, Place, Rvalue, SlotId, SlotKind, Stmt, Terminator,
        VecArith,
    },
    symbol::Interner,
    types::{OptionLayout, Ty, TyId, Types},
    verify::{VerifyError, Where},
};

/// With `verify`, what range analysis removed is compiled anyway, raising
/// [`alarm::ANALYSIS_WRONG`](crate::alarm::ANALYSIS_WRONG) where the analysis was wrong (see
/// `Lowerer::verify`).
///
/// Each job gets its own row of the job table, and its own instance of every body its code
/// reaches (proposal jobs-and-scheduler, 3.1), so no two jobs share a workspace; except a
/// yield-free sub whose code comes out the same in every job that calls it, which has one
/// instance for them all ([`shared_subs`], `lir::Context::Shared`). Each task gets a
/// row of the task table, and all of them share one more instance of what their code reaches,
/// the interrupt context's (2.4): interrupts don't nest, so no two tasks run at once.
///
/// A job with more restart points than its resume word numbers below `JSNEW` is an error
/// (E0817).
pub fn lower(
    mir: &Mir,
    types: &Types,
    analyses: Analyses<'_>,
    verify: bool,
    mutation: Option<Mutation>,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) -> Result<Lir, ErrorReported> {
    let Analyses { facts, roots, yields } = analyses;
    let copies = match mutation {
        Some(Mutation::StoreInPlace) => Copies::none(),
        Some(Mutation::ReadBeforeWrite(_)) | None => Copies::find(mir),
    };
    let mut pool = Pool::default();
    let shared = shared_subs(mir, types, facts, (roots, yields, &copies, mutation), verify, &pool);
    let instance_of = Instances::new(roots, &shared);
    let rows = Rows::new(roots);
    let programs = program_table(mir, roots, &rows);
    let mut jobs = Vec::new();
    let mut points = HashMap::new();
    for (root, &id) in roots.jobs.iter().enumerate() {
        let job = &mir.jobs[id];
        let context = Context::Job(root);
        // Each job's restart points: its start, then each other state's entry, in body order.
        let states: Vec<BodyId> = std::iter::once(job.start)
            .chain(
                roots
                    .reached(context)
                    .bodies
                    .iter()
                    .copied()
                    .filter(|&b| b != job.start && mir.bodies[b].kind == BodyKind::State),
            )
            .collect();
        let resume = ResumeTable::new(states.iter().map(|&b| Label::Entry(instance_of.of(context, b))).collect())
            .map_err(|too_many| {
                let state = &mir.bodies[states[usize::from(lir::Point::MAX.number())]];
                diagnostics.emit(
                    Diagnostic::error(
                        Code::TooManyRestartPoints,
                        format!(
                            "the job `{}` has {} restart points, and a job has at most {}",
                            interner.get(job.name),
                            too_many.points,
                            lir::Point::MAX.number()
                        ),
                        state.span,
                        format!("`{}` is the first state past them", interner.get(state.name)),
                    )
                    .with_note("a restart point is each state's entry, arms and waits too: the job's resume table, a 2CADR each, is in one bank of 1023 words"),
                )
            })?;
        points.extend(resume.iter().map(|(point, label)| (label, point)));
        jobs.push(Job {
            name: job.name,
            row: Row::of(root),
            priority: job.priority,
            on_error: job.on_error,
            staging: staging(roots, context),
            resume,
        });
    }
    let tasks = roots
        .tasks
        .iter()
        .enumerate()
        .map(|(i, &id)| {
            let task = &mir.tasks[id];
            lir::Task {
                name: task.name,
                row: TaskRow::of(i),
                every: task.every,
                on_error: task.on_error,
                timer: task.timer,
                run: instance_of.of(Context::Interrupt, task.run),
            }
        })
        .collect();
    let interrupt = if roots.tasks.is_empty() {
        Staging::default()
    } else {
        staging(roots, Context::Interrupt)
    };
    let program = Program {
        verify,
        instance_of: &instance_of,
        roots,
        yields,
        rows,
        points,
        sites: exit_tables(mir, facts, &instance_of),
        by_ref: by_reference(mir, facts, &instance_of),
        copies: &copies,
        mutation,
    };
    let globals = mir
        .globals
        .iter_enumerated()
        .map(|(g, global)| {
            // A stdlib module's var no root touches, one the program doesn't use, takes no words.
            // The program's own keep theirs, so that a pad load (`pad_load`) lays them out alike.
            let kept = !global.stdlib || roots.touched(g) || mir.downlist.iter().any(|d| d.global == g);
            lir::Global {
                name: global.name,
                words: if kept {
                    u8::try_from(types.words(global.ty)).expect("a `var` is at most 255 words (E0136)")
                } else {
                    0
                },
                // A pad var's words are the ground's: the fresh start stores none of them.
                init: if global.pad || !kept {
                    Vec::new()
                } else {
                    init_words(global, types, &program.rows)
                }
                .chunks(2)
                .map(|chunk| {
                    let words = match *chunk {
                        [hi, lo] => Words::Double(DoubleWord { hi, lo }),
                        [word] => Words::Single(word),
                        _ => unreachable!("chunks of 2"),
                    };
                    match pool.get(words) {
                        Operand::Const(k) => k,
                        _ => unreachable!("the pool gives a constant"),
                    }
                })
                .collect(),
                pad: global.pad.then(|| {
                    let mut numbers = Vec::new();
                    pad_numbers(interner.get(global.name), global.ty, 0, types, interner, &mut numbers);
                    numbers
                }),
                copy: roots.writers(g).next().is_some() && program.copies.copied(g),
                writers: roots
                    .writers(g)
                    .map(|w| match w {
                        Writer::Job(i) => lir::Writer::Job(Row::of(i)),
                        Writer::Task(i) => lir::Writer::Task(TaskRow::of(i)),
                    })
                    .collect(),
            }
        })
        .collect();
    let mut instances: IndexVec<InstanceId, LirBody> = instance_of
        .0
        .iter()
        .enumerate()
        .map(|(i, &(context, id))| {
            let body = &mir.bodies[id];
            let (items, scratch) = lower_body(mir, types, facts, &program, context, id, &mut pool);
            LirBody {
                body: id,
                context: if instance_of.is_shared(InstanceId::new(i)) {
                    lir::Context::Shared
                } else {
                    lir_context(context)
                },
                kind: body.kind,
                name: body.name,
                frame: frame(body, types, scratch, |s| {
                    program.by_ref.contains_key(&(InstanceId::new(i), s))
                }),
                items,
                loops: body
                    .loops
                    .iter()
                    .filter(|l| facts.live(id, l.back))
                    .map(|l| lir::LoopBound {
                        head: Label::Block(InstanceId::new(i), l.head),
                        back_edges: l.back_edges,
                    })
                    .collect(),
                span: body.span,
                poisoned: 0..0,
            }
        })
        .collect();
    if let Some(Mutation::ReadBeforeWrite(sub)) = mutation {
        read_before_write(&mut instances, sub, interner);
    }
    Ok(Lir {
        instances,
        jobs,
        tasks,
        programs,
        interrupt,
        consts: pool.consts,
        globals,
        downlist: mir.downlist.clone(),
        stores_in_place: mutation == Some(Mutation::StoreInPlace),
    })
}

/// The parameters each sub reads by reference: where every call of the instance passes the one
/// place of a caller (a slot, or a part of one) and the sub never writes the parameter, the
/// sub reads that place itself, and the parameter takes no words. The caller's code is
/// suspended for the call, and no other context's code writes a workspace word, so the place
/// keeps its value until the sub returns; a restart in the sub resumes the job where the call is
/// made again. Chains resolve: a sub passing its own by-reference parameter on passes the
/// place it reads.
fn by_reference(mir: &Mir, facts: &Facts, instance_of: &Instances) -> HashMap<(InstanceId, SlotId), SlotRef> {
    // Each (instance, parameter)'s one place, or `None` once two calls pass different ones or a
    // call passes a constant.
    let mut passed: HashMap<(InstanceId, SlotId), Option<SlotRef>> = HashMap::new();
    for (caller, &(context, id)) in instance_of.0.iter_enumerated() {
        let body = &mir.bodies[id];
        // Only live blocks are lowered; a dead one's callee may have no instance here.
        let live = body.blocks.iter_enumerated().filter(|&(b, _)| facts.live(id, b));
        for stmt in live.flat_map(|(_, block)| &block.stmts) {
            let Stmt::Call { callee, args, .. } = stmt else { continue };
            let target = instance_of.of(context, *callee);
            for (arg, param) in args.iter().zip(mir.bodies[*callee].params()) {
                let place = match arg {
                    mir::Operand::Slot(s) => Some((*s, 0)),
                    mir::Operand::Part(p) => Some((p.slot, p.word)),
                    mir::Operand::Const(_) => None,
                };
                let place = place.map(|(slot, word)| match body.in_place(slot) {
                    Some(at) => SlotRef {
                        instance: instance_of.of(context, at.body),
                        slot: FrameSlot::Mir(at.slot),
                        word,
                    },
                    None => SlotRef {
                        instance: caller,
                        slot: FrameSlot::Mir(slot),
                        word,
                    },
                });
                passed
                    .entry((target, param))
                    .and_modify(|seen| {
                        if *seen != place {
                            *seen = None;
                        }
                    })
                    .or_insert(place);
            }
        }
    }
    let written: HashMap<BodyId, HashSet<SlotId>> = instance_of.0.iter().map(|&(_, id)| (id, mir.bodies[id].written())).collect();
    let direct: HashMap<(InstanceId, SlotId), SlotRef> = passed
        .into_iter()
        .filter_map(|(key, place)| Some((key, place?)))
        .filter(|&((target, param), _)| {
            let id = instance_of.0[target].1;
            mir.bodies[id].kind == BodyKind::Sub && !written[&id].contains(&param)
        })
        .collect();
    // The call graph is acyclic (E0105), so each chain ends.
    let resolve = |mut at: SlotRef| {
        while let FrameSlot::Mir(slot) = at.slot
            && let Some(next) = direct.get(&(at.instance, slot))
        {
            at = SlotRef {
                word: next.word + at.word,
                ..*next
            };
        }
        at
    };
    direct.iter().map(|(&key, &place)| (key, resolve(place))).collect()
}

/// Each exit's table in each context: the sites of its state that the context's live blocks
/// save, in site order. A site's number is its place in its state's table, so the numbers a
/// `goto … then` writes and the rows an `exit` dispatches through are the one list.
fn exit_tables(mir: &Mir, facts: &Facts, instance_of: &Instances) -> HashMap<(Context, BodyId), Vec<SiteIdx>> {
    let mut tables: HashMap<(Context, BodyId), Vec<SiteIdx>> = HashMap::new();
    for &(context, id) in instance_of.0.iter() {
        for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
            if !facts.live(id, block) {
                continue;
            }
            for op in b.operands() {
                if let mir::Operand::Const(Const::Site(state, site)) = op {
                    tables.entry((context, state)).or_default().push(site);
                }
            }
        }
    }
    for sites in tables.values_mut() {
        sites.sort();
        sites.dedup();
    }
    tables
}

/// Checks each exit's dispatch against the numbers the emitted code writes, not against
/// [`exit_tables`]: it reads the LIR's code, and from MIR only which block each label is, the
/// terminators' states, arms and `$site` parameters, and which blocks analysis found live. A
/// `goto … then`'s save routine writes its site's number into the state's `$site` (a `CAF` of
/// the constant, then an `XCH` or `TS` of the slot). In each context, each site of a state must
/// get one number and the numbers must be 0 up; a live exit of the state with 2 or more numbered
/// sites is lowered, as a dispatch through a table with a row for each, `INDEX`ed by the state's
/// `$site`, row `n` the save routine of the `goto` into the arm of the site numbered `n`; one
/// with fewer has no table. Each arm a context compiles is of a site it numbers. (A state that
/// never takes its exit numbers sites with no arm: no exit dispatches on them.) A failure is a
/// compiler bug.
pub(crate) fn verify_exits(lir: &Lir, mir: &Mir, facts: &Facts) -> Vec<VerifyError> {
    let mut errors = Vec::new();
    // The number each site's saves write, by context and state.
    let mut numbers: HashMap<(lir::Context, BodyId), HashMap<SiteIdx, u16>> = HashMap::new();
    for (whose, body) in lir.instances.iter_enumerated() {
        let mir_body = &mir.bodies[body.body];
        for (i, item) in body.items.iter().enumerate() {
            let Item::Label(Label::Save(owner, block)) = *item else {
                continue;
            };
            if owner != whose {
                continue;
            }
            let Terminator::GotoState { state, ref args, .. } = mir_body.blocks[block].term else {
                continue;
            };
            let Some((site, param)) = args
                .iter()
                .zip(mir.bodies[state].saved_params())
                .find_map(|(arg, param)| match arg {
                    mir::Operand::Const(Const::Site(of, site)) if *of == state => Some((*site, param)),
                    _ => None,
                })
            else {
                continue;
            };
            let fail = |what: String| VerifyError::new(Where::Lir(Some(whose)), what);
            let routine = body.items[i..].iter().take_while(|item| {
                !matches!(
                    item,
                    Item::Insn {
                        op: Op::Tcf,
                        operand: Operand::Runtime(Symbol::Swreturn),
                        ..
                    }
                )
            });
            let mut written = None;
            let mut loaded = None;
            for item in routine {
                match item {
                    Item::Insn {
                        op: Op::Caf,
                        operand: Operand::Const(k),
                        ..
                    } => loaded = Some(*k),
                    Item::Insn {
                        op: Op::Xch | Op::Ts,
                        operand:
                            Operand::Slot(SlotRef {
                                instance,
                                slot: FrameSlot::Mir(slot),
                                word: 0,
                            }),
                        ..
                    } if lir.instances[*instance].body == state && *slot == param => {
                        written = loaded.map(|k| (lir.instances[*instance].context, k));
                    }
                    Item::Insn { .. } => loaded = None,
                    _ => {}
                }
            }
            let Some((context, k)) = written else {
                errors.push(fail(format!("the save of {block} writes no number into {state}'s $site")));
                continue;
            };
            let Words::Single(word) = lir.consts[k] else {
                errors.push(fail(format!("the save of {block} writes a double word into {state}'s $site")));
                continue;
            };
            let n = word.bits();
            match numbers.entry((context, state)).or_default().insert(site, n) {
                Some(other) if other != n => {
                    errors.push(fail(format!(
                        "the save of {block} numbers {site} of {state} {n}, another save {other}"
                    )));
                }
                _ => {}
            }
        }
    }
    // Site by number, for each state that has its numbers 0 up, one each.
    let mut by_number: HashMap<(lir::Context, BodyId), Vec<SiteIdx>> = HashMap::new();
    for (&(context, state), sites) in &numbers {
        let mut order: Vec<(u16, SiteIdx)> = sites.iter().map(|(&site, &n)| (n, site)).collect();
        order.sort();
        if order.iter().enumerate().any(|(i, &(n, _))| usize::from(n) != i) {
            let listed: Vec<String> = order.iter().map(|(n, site)| format!("{site} {n}")).collect();
            errors.push(VerifyError::new(
                Where::Lir(None),
                format!(
                    "{context} numbers the sites of {state} {}, not 0 up, one each",
                    listed.join(", ")
                ),
            ));
            continue;
        }
        by_number.insert((context, state), order.into_iter().map(|(_, site)| site).collect());
    }
    for (whose, body) in lir.instances.iter_enumerated() {
        let fail = |what: String| VerifyError::new(Where::Lir(Some(whose)), what);
        let mir_body = &mir.bodies[body.body];
        if let Some(of) = mir_body.arm_of
            && numbers
                .get(&(body.context, of.state))
                .is_none_or(|sites| !sites.contains_key(&of.site))
        {
            errors.push(fail(format!("an arm of {} of {}, which no save numbers", of.site, of.state)));
        }
        // An exit's code starts at its block's label, or at its checkpoint when it dispatches
        // through a table. One of fewer than 2 sites may have neither, as its label goes when
        // nothing jumps to it; one of more that is live must have its table's. A live one of
        // exactly 1 site goes to that site's goto, so its save routine must be there.
        for (block, b) in mir_body.blocks.iter_enumerated() {
            let Terminator::Exit { state, ref blocks, .. } = b.term else {
                continue;
            };
            if let Some(&[only]) = by_number.get(&(body.context, state)).map(Vec::as_slice)
                && facts.live(body.body, block)
                && !body.items.contains(&Item::Label(Label::Save(whose, blocks[only.index()])))
            {
                errors.push(fail(format!(
                    "the exit of {block} is live and goes to {only}, but that site's goto isn't lowered"
                )));
            }
            let emitted = [Label::Block(whose, block), Label::Checkpoint(whose, block)];
            if !body
                .items
                .iter()
                .any(|item| matches!(item, Item::Label(label) if emitted.contains(label)))
            {
                let numbered = numbers.get(&(body.context, state)).map_or(0, HashMap::len);
                if numbered > 1 && facts.live(body.body, block) {
                    errors.push(fail(format!(
                        "the exit of {block} is live and {numbered} sites are numbered, but it isn't lowered"
                    )));
                }
                continue;
            }
            let Some(sites) = by_number.get(&(body.context, state)) else {
                if numbers.contains_key(&(body.context, state)) {
                    continue; // reported above
                }
                if exit_rows(&body.items, Label::Checkpoint(whose, block)).is_some() {
                    errors.push(fail(format!("the exit of {block} has a table, but no site is numbered")));
                }
                continue;
            };
            let rows = exit_rows(&body.items, Label::Checkpoint(whose, block));
            let rows = match (rows, sites.len()) {
                (None, 0 | 1) => continue,
                (Some(_), 0 | 1) => {
                    errors.push(fail(format!(
                        "the exit of {block} has a table, but {} site is numbered",
                        sites.len()
                    )));
                    continue;
                }
                (None, n) => {
                    errors.push(fail(format!("the exit of {block} has no table, but {n} sites are numbered")));
                    continue;
                }
                (Some(rows), _) => rows,
            };
            let (index, rows) = rows;
            let site = mir.bodies[state].saved_params().last();
            let indexes_site = match index {
                Operand::Slot(SlotRef {
                    instance,
                    slot: FrameSlot::Mir(slot),
                    word: 0,
                }) => {
                    let of = &lir.instances[instance];
                    of.body == state && of.context == body.context && Some(slot) == site
                }
                _ => false,
            };
            if !indexes_site {
                errors.push(fail(format!(
                    "the exit of {block} indexes its table by {index:?}, not {state}'s $site"
                )));
            }
            if rows.len() != sites.len() {
                errors.push(fail(format!(
                    "the exit of {block} has {} rows, but {} sites are numbered",
                    rows.len(),
                    sites.len()
                )));
            }
            for (n, (row, &site)) in rows.iter().zip(sites).enumerate() {
                let into = match row {
                    Label::Save(owner, b) if *owner == whose => match mir_body.blocks[*b].term {
                        Terminator::GotoState { state: arm, .. } => mir.bodies[arm].arm_of,
                        _ => None,
                    },
                    _ => None,
                };
                if into.is_none_or(|of| of.state != state || of.site != site) {
                    errors.push(fail(format!(
                        "row {n} of the exit of {block} isn't the goto into the arm of {site}, numbered {n}"
                    )));
                }
            }
        }
    }
    errors
}

/// The table the exit whose checkpoint is `at` dispatches through, if it has one: what it's
/// `INDEX`ed by and its rows. That's the checkpoint's `INHINT`, `TC OWNWORD` and row, then
/// `INDEX` of the site and `CAF` of the table's label, and the `CADR`s at that label.
fn exit_rows(items: &[Item], at: Label) -> Option<(Operand, Vec<Label>)> {
    let start = items.iter().position(|item| *item == Item::Label(at))?;
    let (index, table) = match items.get(start + 1..start + 6)? {
        [
            Item::Insn { op: Op::Inhint, .. },
            Item::Insn {
                op: Op::Tc,
                operand: Operand::Runtime(Symbol::Ownword),
                ..
            },
            Item::Data(_),
            Item::Insn {
                op: Op::Index,
                operand: index,
                ..
            },
            Item::Insn {
                op: Op::Caf,
                operand: Operand::Label(table),
                ..
            },
        ] => (index.clone(), *table),
        _ => return None,
    };
    let rows = items.iter().position(|item| *item == Item::Label(table))? + 1;
    let rows = items[rows..]
        .iter()
        .map_while(|item| match item {
            Item::Cadr(row) => Some(*row),
            _ => None,
        })
        .collect();
    Some((index, rows))
}

/// The program table, in row order: each program's number, its `abort`'s row, and the rows of
/// what it lists.
fn program_table(mir: &Mir, roots: &Roots, rows: &Rows) -> Vec<lir::Program> {
    roots
        .programs
        .iter()
        .map(|&id| {
            let p = &mir.programs[id];
            let mut jobs: Vec<Row> = p.jobs.iter().map(|j| rows.jobs[j]).collect();
            let mut tasks: Vec<TaskRow> = p.tasks.iter().map(|t| rows.tasks[t]).collect();
            jobs.sort();
            tasks.sort();
            lir::Program {
                name: p.name,
                row: rows.programs[&id],
                number: p.number,
                abort: rows.programs[&p.abort],
                is_abort: roots.programs.iter().any(|&other| mir.programs[other].abort == id),
                jobs,
                tasks,
            }
        })
        .collect()
}

/// What `context` stages for its saves: the requests it makes, and a due time for each task it
/// names if it arms.
fn staging(roots: &Roots, context: Context) -> Staging {
    let reached = roots.reached(context);
    Staging {
        requests: reached.requests,
        arms: if reached.requests.arm {
            reached.tasks.iter().map(|&t| TaskRow::of(t)).collect()
        } else {
            Vec::new()
        },
    }
}

fn lir_context(context: Context) -> lir::Context {
    match context {
        Context::Job(i) => lir::Context::Job(Row::of(i)),
        Context::Interrupt => lir::Context::Interrupt,
    }
}

/// A save at a checkpoint, between two tests of the job's own word (proposal jobs-and-scheduler,
/// 3.3): under `INHINT`, a job a select or an abort has stopped ends at `OWNWORD` before saving,
/// or after its own save stopped it; else `SAVE` marks the save pending, runs `routine` and clears
/// it, and a restart in the middle runs the routine again. Then the new state starts (`then`), or
/// for a `done`, the second `OWNWORD` ends the job its save stopped.
fn save(routine: Label, row: Row, then: Operand, span: Span) -> [Item; 10] {
    [
        insn(Op::Inhint, Operand::None, span),
        insn(Op::Tc, Operand::Runtime(Symbol::Ownword), span),
        Item::Data(row.word()),
        insn(Op::Caf, Operand::Cadr(routine), span),
        insn(Op::Tc, Operand::Runtime(Symbol::Save), span),
        Item::Data(row.word()),
        insn(Op::Tc, Operand::Runtime(Symbol::Ownword), span),
        Item::Data(row.word()),
        insn(Op::Relint, Operand::None, span),
        insn(Op::Tcf, then, span),
    ]
}

/// A task's end save (proposal jobs-and-scheduler, 4.3), inline: already in an interrupt, so with
/// no `INHINT` and no own word to test, one `TS` of the routine's CADR marks the interrupt
/// context's save pending, `JSAVE +0`, with the EBANK in `SAVEB` as `SAVE` would keep it, and the
/// routine follows. It saves `SAVE` and `SWRETURN`, some 85 MCT a run, where a job's save can't:
/// a job's routine runs under `INHINT` between its own-word tests, in the scheduler's banks.
fn end_save(routine: Label, span: Span) -> [Item; 4] {
    [
        insn(Op::Ca, Operand::Runtime(Symbol::Ebank), span),
        insn(Op::Ts, Operand::Runtime(Symbol::Saveb), span),
        insn(Op::Caf, Operand::Cadr(routine), span),
        insn(Op::Ts, Operand::Runtime(Symbol::Jsave), span),
    ]
}

/// The end of a task's end save routine: after a run, `SVREDO` is +0, so `CCS` skips to the
/// `TS`, whose +0 clears `JSAVE`, and `over` ends the run. When `REDOSAVS` runs the routine again
/// after a restart, through `SWCALL`, `SVREDO` is positive and the routine returns there.
fn end_save_end(over: Symbol, span: Span) -> [Item; 4] {
    [
        insn(Op::Ccs, Operand::Runtime(Symbol::Svredo), span),
        insn(Op::Tcf, Operand::Runtime(Symbol::Swreturn), span),
        insn(Op::Ts, Operand::Runtime(Symbol::Jsave), span),
        insn(Op::Tcf, Operand::Runtime(over), span),
    ]
}

fn insn(op: Op, operand: Operand, span: Span) -> Item {
    Item::Insn { op, operand, span }
}

/// The instances: one of each body for each context whose code reaches it, by context, then
/// body; except that the subs in `shared` have one instance for every job, at the place of the
/// first job's, whose context it keeps here as the one to lower it in.
struct Instances(
    IndexVec<InstanceId, (Context, BodyId)>,
    HashMap<(Context, BodyId), InstanceId>,
    HashSet<InstanceId>,
);

impl Instances {
    fn new(roots: &Roots, shared: &HashSet<BodyId>) -> Self {
        let mut keys: IndexVec<InstanceId, (Context, BodyId)> = IndexVec::new();
        let mut index = HashMap::new();
        let mut copies: HashMap<BodyId, InstanceId> = HashMap::new();
        for context in roots.contexts() {
            for &b in &roots.reached(context).bodies {
                let id = if matches!(context, Context::Job(_)) && shared.contains(&b) {
                    *copies.entry(b).or_insert_with(|| keys.push((context, b)))
                } else {
                    keys.push((context, b))
                };
                index.insert((context, b), id);
            }
        }
        let shared = copies.into_values().collect();
        Instances(keys, index, shared)
    }

    fn of(&self, context: Context, body: BodyId) -> InstanceId {
        self.1[&(context, body)]
    }

    fn is_shared(&self, id: InstanceId) -> bool {
        self.2.contains(&id)
    }
}

/// The subs every job that calls them can share one copy of ([`lir::Context::Shared`]): those
/// two or more jobs reach whose code comes out the same in each of them, and in which nothing
/// yields, saves or captures, nor in what they call. Each round lowers every candidate in each
/// job that reaches it, and drops those whose code differs or isn't yield-free; a caller of one
/// dropped differs in the next round, as its call names another instance.
fn shared_subs(
    mir: &Mir,
    types: &Types,
    facts: &Facts,
    analyses: (&Roots, &Yields, &Copies, Option<Mutation>),
    verify: bool,
    pool: &Pool,
) -> HashSet<BodyId> {
    let (roots, yields, copies, mutation) = analyses;
    let jobs = |b: BodyId| -> Vec<Context> {
        (0..roots.jobs.len())
            .map(Context::Job)
            .filter(|&c| roots.reached(c).bodies.contains(&b))
            .collect()
    };
    let captured: HashSet<BodyId> = mir
        .bodies
        .iter()
        .flat_map(|body| body.in_place.iter().map(|at| at.body))
        .collect();
    let mut shared: HashSet<BodyId> = mir
        .bodies
        .iter_enumerated()
        .filter(|&(b, body)| body.kind == BodyKind::Sub && !captured.contains(&b) && jobs(b).len() > 1)
        .map(|(b, _)| b)
        .collect();
    while !shared.is_empty() {
        let instance_of = Instances::new(roots, &shared);
        let program = Program {
            verify,
            instance_of: &instance_of,
            roots,
            yields,
            rows: Rows::new(roots),
            // Only a state's save writes a restart point, and only subs are lowered here.
            points: HashMap::new(),
            sites: exit_tables(mir, facts, &instance_of),
            by_ref: by_reference(mir, facts, &instance_of),
            copies,
            mutation,
        };
        let differs = |&b: &BodyId| {
            let mut copies = jobs(b).into_iter().map(|c| {
                let mut pool = pool.clone();
                lower_body(mir, types, facts, &program, c, b, &mut pool)
            });
            let first = copies.next().expect("two jobs reach it");
            !yield_free(&first.0) || copies.any(|copy| copy != first)
        };
        let dropped: HashSet<BodyId> = shared.iter().copied().filter(differs).collect();
        if dropped.is_empty() {
            break;
        }
        shared.retain(|b| !dropped.contains(b));
    }
    shared
}

/// Whether code neither yields nor saves (the overlay's rule 3): it has no checkpoint or save
/// routine, and goes to none of `CHANG1`, `SLEEPJOB`, `JOBSLEEP` and `INTPRET`.
fn yield_free(items: &[Item]) -> bool {
    !items.iter().any(|item| match item {
        Item::Label(label) => matches!(label, Label::Checkpoint(..) | Label::Save(..)),
        Item::Insn {
            operand: Operand::Runtime(symbol),
            ..
        } => matches!(
            symbol,
            Symbol::Chang1 | Symbol::Sleepjob | Symbol::Jobsleep | Symbol::Intpret | Symbol::Newjob
        ),
        _ => false,
    })
}

/// What the analyses found that lowering reads.
#[derive(Clone, Copy)]
pub struct Analyses<'a> {
    pub facts: &'a Facts,
    pub roots: &'a Roots,
    pub yields: &'a Yields,
}

/// A rule of lowering broken on purpose, for the tests that show it matters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mutation {
    /// No `var` has a working copy, and a store goes straight to the `var` where it is, not in
    /// the save ([`Copies::none`]): a restart between the store and the save keeps what it
    /// should drop. The LIR verifier lets the stores through.
    StoreInPlace,
    /// The named sub's first store to a local is dropped, so the local is read before it is
    /// written: it reads what its words held, which, where another call's frame shares them, is
    /// what that call left. The overlay verifier refuses it; a poisoned run reads poison.
    ReadBeforeWrite(&'static str),
}

/// [`Mutation::ReadBeforeWrite`]'s change: drops `sub`'s first `TS` of one of its locals.
fn read_before_write(instances: &mut IndexVec<InstanceId, LirBody>, sub: &str, interner: &Interner) {
    for id in instances.ids() {
        let body = &mut instances[id];
        if body.kind != BodyKind::Sub || interner.get(body.name) != sub {
            continue;
        }
        let frame = &body.frame;
        let store = body.items.iter().position(|item| {
            matches!(item, Item::Insn { op: Op::Ts, operand: Operand::Slot(at), .. }
                if at.instance == id
                    && matches!(at.slot, FrameSlot::Mir(s) if matches!(frame.slots[s].what, SlotUse::Local(_))))
        });
        body.items.remove(store.expect("a store to a local"));
    }
}

/// Each root's row, the value of its name: a job's in the job table, a task's in the task table.
struct Rows {
    jobs: HashMap<JobId, Row>,
    tasks: HashMap<TaskId, TaskRow>,
    programs: HashMap<ProgramId, ProgramRow>,
}

impl Rows {
    fn new(roots: &Roots) -> Self {
        Rows {
            jobs: roots.jobs.iter().enumerate().map(|(i, &job)| (job, Row::of(i))).collect(),
            tasks: roots
                .tasks
                .iter()
                .enumerate()
                .map(|(i, &task)| (task, TaskRow::of(i)))
                .collect(),
            programs: roots
                .programs
                .iter()
                .enumerate()
                .map(|(i, &program)| (program, ProgramRow::of(i)))
                .collect(),
        }
    }
}

/// What lowering a body needs to know of the others.
struct Program<'a> {
    /// Whether to compile what range analysis removed anyway, to check it (`--verify-analyses`).
    verify: bool,
    instance_of: &'a Instances,
    roots: &'a Roots,
    yields: &'a Yields,
    rows: Rows,
    /// Each state entry's restart point, which a save routine into it writes.
    points: HashMap<Label, lir::Point>,
    /// Each state's exit table in each context ([`exit_tables`]): the sites the context's code
    /// makes, whose places in it are their numbers.
    sites: HashMap<(Context, BodyId), Vec<SiteIdx>>,
    /// The parameters subs read by reference, and the place each reads ([`by_reference`]).
    by_ref: HashMap<(InstanceId, SlotId), SlotRef>,
    /// Which `var`s have working copies, and what the saves commit to those that don't.
    copies: &'a Copies,
    mutation: Option<Mutation>,
}

impl Program<'_> {
    /// The sites of `state` that `context`'s code makes, in their numbers' order.
    fn sites(&self, context: Context, state: BodyId) -> &[SiteIdx] {
        self.sites.get(&(context, state)).map_or(&[], Vec::as_slice)
    }

    /// The number a `goto … then` in `context` saves for `site` of `state`: its place in the
    /// state's table.
    fn site_number(&self, context: Context, state: BodyId, site: SiteIdx) -> u16 {
        let n = self
            .sites(context, state)
            .binary_search(&site)
            .expect("compiler bug: a site saved by a block the table doesn't count");
        u16::try_from(n).expect("a state has fewer than 2^15 sites")
    }
}

/// The module-level `var`s a state's own code reads or stores to, and those it stores to: its
/// body's and the subs' it calls, not the states it goes to.
#[derive(Default)]
struct StateVars {
    touched: BTreeSet<GlobalId>,
    stored: BTreeSet<GlobalId>,
}

impl StateVars {
    fn of(mir: &Mir, state: BodyId) -> Self {
        let mut vars = StateVars::default();
        let mut seen = HashSet::new();
        let mut stack = vec![state];
        while let Some(id) = stack.pop() {
            if !seen.insert(id) {
                continue;
            }
            for stmt in mir.bodies[id].blocks.iter().flat_map(|b| &b.stmts) {
                match stmt {
                    Stmt::Call { callee, .. } => stack.push(*callee),
                    Stmt::StoreGlobal { global, .. } => {
                        vars.stored.insert(*global);
                        vars.touched.insert(*global);
                    }
                    Stmt::Assign {
                        rv: Rvalue::Global(global),
                        ..
                    } => _ = vars.touched.insert(*global),
                    _ => {}
                }
            }
        }
        vars
    }
}

/// The frame's parts, each as big as its type, and the scratch words its code uses.
fn frame(body: &Body, types: &Types, scratch: u8, by_ref: impl Fn(SlotId) -> bool) -> Frame {
    let words = |ty: TyId| u8::try_from(types.words(ty)).expect("a value is at most 255 words (E0136)");
    let header = (body.kind == BodyKind::Sub).then(|| CallHeader {
        ret_words: words(body.ret),
        far: false,
    });
    // A temporary MIR's copies coalesced away is in no statement.
    let mut used: HashSet<SlotId> = HashSet::new();
    for block in body.blocks.iter() {
        for op in block.operands() {
            if let mir::Operand::Slot(s) | mir::Operand::Part(mir::Part { slot: s, .. }) = op {
                used.insert(s);
            }
        }
        for stmt in &block.stmts {
            used.extend(stmt.written());
            if let Stmt::Asm {
                operand: AsmOperand::Slot(s),
                ..
            } = stmt
            {
                used.insert(*s);
            }
        }
    }
    let slots = body
        .slots
        .iter_enumerated()
        // An arm's parameter read in place takes no words: it is its caller's slot. Nor does a
        // sub's parameter read by reference, or a temporary nothing uses.
        .map(|(s, decl)| FrameSlotInfo {
            words: if body.in_place(s).is_some() || by_ref(s) || (decl.kind == SlotKind::Temp && !used.contains(&s)) {
                0
            } else {
                words(decl.ty)
            },
            what: match decl.kind {
                SlotKind::Param(name) => SlotUse::Param(name),
                SlotKind::Local(name) | SlotKind::Var(name) => SlotUse::Local(name),
                SlotKind::Temp => SlotUse::Temp,
            },
        })
        .collect();
    Frame { header, slots, scratch }
}

/// The constant pool: each distinct word or pair of words once.
#[derive(Default, Clone)]
struct Pool {
    consts: IndexVec<ConstId, Words>,
    index: HashMap<Words, ConstId>,
}

impl Pool {
    fn get(&mut self, words: Words) -> Operand {
        let k = *self.index.entry(words).or_insert_with(|| self.consts.push(words));
        Operand::Const(k)
    }
}

struct Lowerer<'a> {
    mir: &'a Mir,
    types: &'a Types,
    facts: &'a Facts,
    /// Verification mode: a check range analysis removed is kept, and fails with
    /// `ANALYSIS_WRONG` instead of its own code (`claimed`); a branch it decided is kept, and
    /// its other edge goes through a trap that raises `ANALYSIS_WRONG` (`decided`, `traps`).
    verify: bool,
    /// The checks of the statement being lowered that range analysis removed, in verification
    /// mode.
    claimed: Vec<Check>,
    /// Where the branch being lowered always goes, by range analysis, in verification mode.
    decided: Option<BlockId>,
    /// The traps on the edges `decided` says aren't taken: each one's label, and where the edge
    /// goes.
    traps: Vec<(Label, BlockId, Span)>,
    id: BodyId,
    body: &'a Body,
    program: &'a Program<'a>,
    instance_of: &'a Instances,
    /// The context whose instance this is.
    context: Context,
    instance: InstanceId,
    items: Vec<Item>,
    pool: &'a mut Pool,
    /// The next local label's number.
    locals: u32,
    /// The most scratch words a statement uses.
    scratch: u8,
    /// The block being lowered.
    block: BlockId,
    /// The blocks lowered so far that end in a `goto`, whose save routines go after the code.
    gotos: Vec<BlockId>,
    /// The exits' tables of save routines, which go after the code.
    tables: Vec<Item>,
}

/// The scratch words a division uses: the dividend's two, then the divisor's, then the divisor's
/// magnitude less one, for the guard, then for a `dp` quotient by an `sp` the dividend's third word.
const DIVIDEND: u8 = 0;
const DIVISOR: u8 = 2;
const BOUND: u8 = 3;
const THIRD: u8 = 4;

/// The tests before a `DV` that range analysis proved can't fail.
#[derive(Clone, Copy)]
struct Tests {
    /// The divisor is never ±0.
    nonzero: bool,
    /// The quotient always fits.
    fits: bool,
}

/// What a request stages: a bit of its kind, and for an arm, the due time too.
#[derive(Clone, Copy)]
enum Staged<'m> {
    Request(Requested),
    Arm(&'m mir::Operand),
}

impl Staged<'_> {
    fn kind(self) -> Requested {
        match self {
            Staged::Request(kind) => kind,
            Staged::Arm(_) => Requested::Arm,
        }
    }
}

/// A row a context names: a job's, which starts and stops take, or a task's, which arms and
/// disarms do.
#[derive(Clone, Copy)]
enum Named {
    Job(Row),
    Task(TaskRow),
}

impl Named {
    fn number(self) -> u16 {
        match self {
            Named::Job(row) => row.number(),
            Named::Task(row) => row.number(),
        }
    }

    fn word(self) -> Word {
        match self {
            Named::Job(row) => row.word(),
            Named::Task(row) => row.word(),
        }
    }
}

/// Whether converting a `from` to an `into` can lose bits off the top: only a shift left can.
fn narrows(from: arith::Ty, into: arith::Ty) -> bool {
    into.scale.exponent() < from.scale.exponent()
}

fn lower_body(
    mir: &Mir,
    types: &Types,
    facts: &Facts,
    program: &Program<'_>,
    context: Context,
    id: BodyId,
    pool: &mut Pool,
) -> (Vec<Item>, u8) {
    let instance_of = program.instance_of;
    let body = &mir.bodies[id];
    let instance = instance_of.of(context, id);
    let mut l = Lowerer {
        mir,
        types,
        facts,
        verify: program.verify,
        claimed: Vec::new(),
        decided: None,
        traps: Vec::new(),
        id,
        body,
        program,
        instance_of,
        context,
        instance,
        items: vec![Item::Label(Label::Entry(instance))],
        pool,
        locals: 0,
        scratch: 0,
        block: BlockId::new(0),
        gotos: Vec::new(),
        tables: Vec::new(),
    };
    // A sub's prologue keeps its return address. A state is never called, so has none.
    if body.kind == BodyKind::Sub {
        l.emit(Op::Qxch, l.frame(FrameSlot::ReturnAddress), body.span);
    }
    // A state or a task's run starts with no requests made: its saves apply only those since
    // its entry.
    if matches!(body.kind, BodyKind::State | BodyKind::Run) {
        for word in l.request_words() {
            let zero = l.zero();
            l.emit(Op::Caf, zero, body.span);
            l.emit(Op::Ts, word, body.span);
        }
        // The working copies start as what the last save committed: a restart into the state,
        // or a task's run again, drops what its body stored since (proposal jobs-and-scheduler,
        // 4.1, 4.3). Tasks share their copies, so a run loads those it reads too, not only its
        // own: another task's run that a restart cut short may have left one half-done.
        // A job's state loads only those its own code reads or stores to: every save of a state
        // that stores to one commits it, so a state that doesn't finds the copy as committed.
        let run = (body.kind == BodyKind::Run).then(|| Writer::Task(l.task().0));
        let state = (body.kind == BodyKind::State).then(|| StateVars::of(mir, id));
        for g in l.copies() {
            if let Some(task) = run
                && !program.roots.touches(task, g)
            {
                continue;
            }
            if let Some(state) = &state
                && !state.touched.contains(&g)
            {
                continue;
            }
            let words = l.global_words(g);
            l.move_words(
                &Operand::Global { global: g, word: 0 },
                &Operand::WorkingCopy { global: g, word: 0 },
                words,
                body.span,
            );
        }
    }
    if body.kind == BodyKind::State {
        l.yield_here(body.span);
    }
    // A periodic task works out its next due time first, from the one it ran for, so that a
    // restart running it again works out the same. The T5 task's due time is T5RUPT's.
    if body.kind == BodyKind::Run
        && l.task().1.timer == Timer::T3
        && let Some(every) = l.task().1.every
    {
        // Centiseconds, as TIME2 and TIME1 count them.
        let [hi, lo] =
            [every >> 14, every & 0o37777].map(|w| Word::from_bits(u16::try_from(w).expect("`every` is in `hir::Task::EVERY`")));
        let words = l.pool.get(Words::Double(DoubleWord { hi, lo }));
        l.emit(Op::Dca, words, body.span);
        l.emit(Op::Tc, Operand::Runtime(Symbol::Tasknext), body.span);
    }

    // An exit's gotos are only their save routines when it dispatches through a table, and
    // those into arms this context doesn't reach aren't compiled at all.
    let mut dispatched: HashSet<BlockId> = HashSet::new();
    for b in body.blocks.ids().filter(|&b| facts.live(id, b)) {
        if let Terminator::Exit { state, blocks, .. } = &body.blocks[b].term {
            let sites = l.exit_sites(*state, blocks);
            dispatched.extend(blocks.iter().filter(|t| sites.len() > 1 || !sites.contains(t)));
        }
    }
    let mut order: Vec<BlockId> = body
        .blocks
        .ids()
        .filter(|&b| facts.live(id, b) && !dispatched.contains(&b))
        .collect();
    if body.kind == BodyKind::Sub {
        order = forward(body, order);
    }
    for (i, &block) in order.iter().enumerate() {
        let next = order.get(i + 1).copied();
        l.block = block;
        l.items.push(Item::Label(l.block_label(block)));
        if let Context::Job(root) = context
            && program.yields.at_head(root, id, block)
        {
            l.yield_here(body.blocks[block].term.span());
        }
        let b = &body.blocks[block];
        for (s, stmt) in b.stmts.iter().enumerate() {
            l.stmt(stmt, Point { block, stmt: s });
        }
        match facts.decided(id, block) {
            Some(target) if !program.verify => l.jump(target, next, b.term.span()),
            decided => {
                l.decided = decided;
                l.term(&b.term, next);
                l.decided = None;
            }
        }
    }
    // A trap records the analysis's mistake, then goes where the edge went: in a root whose
    // `on_error` is `Continue` the program goes on as it would without the analysis. A block the
    // analysis found no path to isn't compiled, so an edge to one ends the root instead.
    for (label, target, span) in std::mem::take(&mut l.traps) {
        l.place(label);
        l.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), span);
        l.items.push(Item::Data(Word::from_bits(ANALYSIS_WRONG)));
        if facts.live(id, target) {
            l.emit(Op::Tcf, Operand::Label(l.block_label(target)), span);
        } else {
            l.end_root(span);
        }
    }

    let tables = std::mem::take(&mut l.tables);
    l.items.extend(tables);
    for block in std::mem::take(&mut l.gotos) {
        l.save_routine(block);
    }

    // Keep only the block labels something jumps to.
    let used: HashSet<Label> = l
        .items
        .iter()
        .filter_map(|item| match item {
            Item::Insn {
                operand: Operand::Label(label),
                ..
            } => Some(*label),
            _ => None,
        })
        .collect();
    l.items
        .retain(|item| !matches!(item, Item::Label(label @ Label::Block(..)) if !used.contains(label)));
    (l.items, l.scratch)
}

/// `order`, the blocks to lower, put so that every jump goes forward if the sub has no loop: a
/// block after all those that jump to it, the lowest-numbered first, so an order that is already
/// forward stays as it is. The overlay shares a sub's locals by where their uses fall, widened
/// over every backward jump they meet (rule 1b); `if not a or b` numbers a block before one that
/// jumps to it, which would look like a loop round all between. A sub with a loop keeps `order`.
fn forward(body: &Body, order: Vec<BlockId>) -> Vec<BlockId> {
    let lowered: HashSet<BlockId> = order.iter().copied().collect();
    let mut preds: HashMap<BlockId, usize> = order.iter().map(|&b| (b, 0)).collect();
    for &b in &order {
        for s in body.blocks[b].term.successors() {
            if let Some(n) = preds.get_mut(&s) {
                *n += 1;
            }
        }
    }
    let mut ready: BTreeSet<BlockId> = order.iter().copied().filter(|b| preds[b] == 0).collect();
    let mut sorted = Vec::with_capacity(order.len());
    while let Some(b) = ready.pop_first() {
        sorted.push(b);
        for s in body.blocks[b].term.successors() {
            if lowered.contains(&s) {
                let n = preds.get_mut(&s).expect("every lowered block has a count");
                *n -= 1;
                if *n == 0 {
                    ready.insert(s);
                }
            }
        }
    }
    if sorted.len() == order.len() && sorted.first() == order.first() {
        sorted
    } else {
        order
    }
}

/// `operand`, `word` words further on: the other word of a `dp`.
fn at(operand: &Operand, word: u8) -> Operand {
    match *operand {
        Operand::Slot(slot) => Operand::Slot(SlotRef {
            word: slot.word + word,
            ..slot
        }),
        Operand::TestWord(n) => Operand::TestWord(n + word),
        Operand::Global { global, word: w } => Operand::Global { global, word: w + word },
        Operand::WorkingCopy { global, word: w } => Operand::WorkingCopy { global, word: w + word },
        Operand::ArmDue { context, task, word: w } => Operand::ArmDue {
            context,
            task,
            word: w + word,
        },
        _ => unreachable!("only memory has a next word"),
    }
}

/// A module-level `var`'s first value, word by word.
/// The numbers a pad var of type `ty`, `name`, is made of (E0141), from word `offset`.
fn pad_numbers(name: &str, ty: TyId, offset: u32, types: &Types, interner: &Interner, out: &mut Vec<lir::PadNumber>) {
    match types.get(ty) {
        Ty::Num(num) => out.push(lir::PadNumber {
            name: name.to_string(),
            offset,
            num,
        }),
        Ty::Vec(lane) | Ty::Mat(lane) => {
            let words = types.words(lane);
            for i in 0..3 {
                pad_numbers(&format!("{name}[{i}]"), lane, offset + i * words, types, interner, out);
            }
        }
        Ty::Record(r) => {
            for field in types.record_def(r).fields.iter() {
                let name = format!("{name}.{}", interner.get(field.name));
                pad_numbers(&name, field.ty, offset + field.offset, types, interner, out);
            }
        }
        _ => unreachable!("typeck checked a pad var is made of numbers (E0141)"),
    }
}

fn init_words(global: &mir::Global, types: &Types, rows: &Rows) -> Vec<Word> {
    let mut words = vec![Word::from_bits(0); types.words(global.ty) as usize];
    for &(at, c) in &global.init {
        let at = at as usize;
        match const_words(c, types, rows) {
            Words::Single(word) => words[at] = word,
            Words::Double(DoubleWord { hi, lo }) => {
                words[at] = hi;
                words[at + 1] = lo;
            }
        }
    }
    words
}

/// A constant's words: `false` is +0 and `true` is +1, `None` the word its payload doesn't use,
/// and a job or a task its row.
fn const_words(c: Const, types: &Types, rows: &Rows) -> Words {
    match c {
        Const::Job(job) => Words::Single(rows.jobs[&job].word()),
        Const::Task(task) => Words::Single(rows.tasks[&task].word()),
        Const::Program(program) => Words::Single(rows.programs[&program].word()),
        Const::Bool(b) => Words::Single(Word::from_bits(u16::from(b))),
        Const::Num(n) => n.words(),
        Const::Enum(_, v) => Words::Single(Word::from_bits(
            u16::try_from(v.index()).expect("an enum has fewer than 2^15 variants"),
        )),
        Const::None(payload) => match types.option_layout(payload) {
            OptionLayout::Niche { none } => Words::Single(Word::from_bits(none)),
            OptionLayout::Tagged { .. } => unreachable!("compiler bug: a tagged `None` constant"),
        },
        Const::Site(..) => unreachable!("compiler bug: a site number outside a body, which numbers it"),
    }
}

impl<'a> Lowerer<'a> {
    /// A constant's words, with a site's number the one this context gives it.
    fn const_words(&self, c: Const) -> Words {
        match c {
            Const::Site(state, site) => Words::Single(Word::from_bits(self.program.site_number(self.context, state, site))),
            _ => const_words(c, self.types, &self.program.rows),
        }
    }

    fn emit(&mut self, op: Op, operand: Operand, span: Span) {
        self.items.push(insn(op, operand, span));
    }

    /// `TS dst` of a sum that fits, so it never skips: range analysis proved it, or the code
    /// before can't overflow ([`Item::Fits`]).
    fn store_fitting(&mut self, dst: Operand, span: Span) {
        self.items.push(Item::Fits);
        self.emit(Op::Ts, dst, span);
    }

    fn frame(&self, slot: FrameSlot) -> Operand {
        Operand::Slot(SlotRef {
            instance: self.instance,
            slot,
            word: 0,
        })
    }

    /// A slot of this body's frame, or, for an arm's parameter read in place, the caller's
    /// slot it reads, and for a sub's parameter read by reference, the place it reads.
    fn slot(&self, slot: SlotId) -> Operand {
        if let Some(&at) = self.program.by_ref.get(&(self.instance, slot)) {
            return Operand::Slot(at);
        }
        match self.body.in_place(slot) {
            Some(at) => Operand::Slot(SlotRef {
                instance: self.instance_of.of(self.context, at.body),
                slot: FrameSlot::Mir(at.slot),
                word: 0,
            }),
            None => self.frame(FrameSlot::Mir(slot)),
        }
    }

    /// Scratch word `word` of this body's frame, which then has at least `words` of them.
    fn scratch(&mut self, word: u8, words: u8) -> Operand {
        self.scratch = self.scratch.max(words);
        Operand::Slot(SlotRef {
            instance: self.instance,
            slot: FrameSlot::Scratch,
            word,
        })
    }

    fn block_label(&self, block: BlockId) -> Label {
        Label::Block(self.instance, block)
    }

    /// A new label inside a statement's code.
    fn local(&mut self) -> Label {
        self.locals += 1;
        Label::Local(self.instance, self.locals - 1)
    }

    fn place(&mut self, label: Label) {
        self.items.push(Item::Label(label));
    }

    fn ty(&self, op: &mir::Operand) -> Ty {
        match op {
            mir::Operand::Slot(s) => self.types.get(self.body.slots[*s].ty),
            mir::Operand::Part(p) => self.types.get(p.ty),
            mir::Operand::Const(c) => c.ty(),
        }
    }

    /// The number type of `op`. The MIR verifier has checked it is a number.
    fn num(&self, op: &mir::Operand) -> arith::Ty {
        self.ty(op).num().expect("compiler bug: not a number")
    }

    /// How many words `op` has.
    fn words(&self, op: &mir::Operand) -> u32 {
        match op {
            mir::Operand::Slot(s) => self.types.words(self.body.slots[*s].ty),
            mir::Operand::Part(p) => self.types.words(p.ty),
            mir::Operand::Const(c) => match c.ty() {
                Ty::Num(n) => n.words(),
                _ => 1,
            },
        }
    }

    fn is_double(&self, op: &mir::Operand) -> bool {
        self.words(op) == 2
    }

    /// The first word of `op`, which is in memory: a slot or a part of one.
    fn memory(&self, op: &mir::Operand) -> Operand {
        match op {
            mir::Operand::Slot(s) => self.slot(*s),
            mir::Operand::Part(p) => at(&self.slot(p.slot), p.word),
            mir::Operand::Const(c) => unreachable!("compiler bug: {c:?} isn't in memory"),
        }
    }

    fn word_const(&mut self, word: Word) -> Operand {
        self.pool.get(Words::Single(word))
    }

    /// The constant 2^n, for a shift of n bits by `MP`.
    fn power_of_two(&mut self, n: i32) -> Operand {
        assert!((0..14).contains(&n), "compiler bug: 2^{n} isn't a positive word");
        self.word_const(Word::from_bits(1 << n))
    }

    fn zero(&mut self) -> Operand {
        self.word_const(Word::PLUS_ZERO)
    }

    /// Word `word` of `op`, for a single-word instruction: a word of its slot, or a constant.
    fn word(&mut self, op: &mir::Operand, word: u8) -> Operand {
        match op {
            mir::Operand::Slot(_) | mir::Operand::Part(_) => at(&self.memory(op), word),
            mir::Operand::Const(c) => match (self.const_words(*c), word) {
                (Words::Single(w), 0) => self.word_const(w),
                (Words::Double(d), 0) => self.word_const(d.hi),
                (Words::Double(d), 1) => self.word_const(d.lo),
                _ => unreachable!("compiler bug: {c:?} has no word {word}"),
            },
        }
    }

    /// The two words of a `dp`, for a double-word instruction.
    fn pair(&mut self, op: &mir::Operand) -> Operand {
        match op {
            mir::Operand::Slot(_) | mir::Operand::Part(_) => self.memory(op),
            mir::Operand::Const(c) => self.pool.get(self.const_words(*c)),
        }
    }

    /// Loads a word into A: `CAF` from the constant pool, or `CAE` from erasable.
    fn load_word(&mut self, word: Operand, span: Span) {
        let op = if matches!(word, Operand::Const(_)) { Op::Caf } else { Op::Cae };
        self.emit(op, word, span);
    }

    /// Loads a one-word operand into A.
    fn load(&mut self, op: &mir::Operand, span: Span) {
        let word = self.word(op, 0);
        self.load_word(word, span);
    }

    /// Loads minus a one-word operand into A: the negated constant, or `CS`.
    fn load_negated(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(c) => {
                let Words::Single(w) = self.const_words(*c) else {
                    unreachable!("compiler bug: {c:?} isn't one word")
                };
                let k = self.word_const(negate(w));
                self.emit(Op::Caf, k, span);
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => self.emit(Op::Cs, self.memory(op), span),
        }
    }

    /// Subtracts a word from A: `AD` of the negated constant, or `SU`. Subtracting zero leaves A
    /// as it is.
    fn subtract_word(&mut self, word: Operand, span: Span) {
        match word {
            Operand::Const(k) => {
                let Words::Single(w) = self.pool.consts[k] else {
                    unreachable!("compiler bug: a pair isn't a word")
                };
                if w.as_i16() != 0 {
                    let negated = self.word_const(negate(w));
                    self.emit(Op::Ad, negated, span);
                }
            }
            word => self.emit(Op::Su, word, span),
        }
    }

    /// Copies `src` to `dst`: a constant of one word or two, or any number of words in memory.
    fn copy(&mut self, src: &mir::Operand, dst: Operand, span: Span) {
        match src {
            mir::Operand::Const(_) if self.is_double(src) => {
                let pair = self.pair(src);
                self.emit(Op::Dca, pair, span);
                self.emit(Op::Dxch, dst, span);
            }
            mir::Operand::Const(_) => {
                self.load(src, span);
                self.emit(Op::Xch, dst, span);
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => {
                let from = self.memory(src);
                self.move_words(&from, &dst, self.words(src), span);
            }
        }
    }

    /// Copies `words` words from `src` to `dst`, both in memory: two at a time with `DCA` and
    /// `DXCH`, and an odd last one with `CAE` and `XCH`.
    fn move_words(&mut self, src: &Operand, dst: &Operand, words: u32, span: Span) {
        let words = u8::try_from(words).expect("a value is at most 255 words (E0136)");
        for word in (0..words).step_by(2) {
            if word + 1 < words {
                self.emit(Op::Dca, at(src, word), span);
                self.emit(Op::Dxch, at(dst, word), span);
            } else {
                self.emit(Op::Cae, at(src, word), span);
                self.emit(Op::Xch, at(dst, word), span);
            }
        }
    }

    /// Makes the `dp` at `dst` agree in sign, after a `DAS`.
    fn agree(&mut self, dst: &Operand, span: Span) {
        self.emit(Op::Dca, dst.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    fn stmt(&mut self, stmt: &Stmt, point: Point) {
        match stmt {
            Stmt::Assign { dst, rv, span } => self.assign(*dst, rv, point, *span),
            Stmt::Call { dst, callee, args, span } => {
                let target = self.instance_of.of(self.context, *callee);
                let place = |slot| {
                    Operand::Slot(SlotRef {
                        instance: target,
                        slot,
                        word: 0,
                    })
                };
                for (arg, param) in args.iter().zip(self.mir.bodies[*callee].params()) {
                    if !self.program.by_ref.contains_key(&(target, param)) {
                        self.copy(arg, place(FrameSlot::Mir(param)), *span);
                    }
                }
                self.emit(Op::Tc, Operand::Label(Label::Entry(target)), *span);
                if let Some(dst) = dst {
                    // The callee's return value slot is overwritten by its next call.
                    let rv = place(FrameSlot::ReturnValue);
                    let words = self.words(&mir::Operand::Slot(*dst));
                    self.move_words(&rv, &self.slot(*dst), words, *span);
                }
            }
            Stmt::Asm { op, operand, span, .. } => {
                let operand = match operand {
                    AsmOperand::None => Operand::None,
                    AsmOperand::Runtime(symbol) => Operand::Runtime(*symbol),
                    AsmOperand::Slot(s) => self.slot(*s),
                };
                self.emit(*op, operand, *span);
            }
            Stmt::SetRaw { slot, value, span } => self.copy(value, Operand::TestWord(*slot), *span),
            Stmt::TestEnd { end, span } => {
                // Both words at once, so that a restart never finds one without the other.
                let [hi, lo] = end.words().map(Word::from_bits);
                let words = self.pool.get(Words::Double(DoubleWord { hi, lo }));
                self.emit(Op::Dca, words, *span);
                self.emit(Op::Dxch, Operand::Runtime(Symbol::Testend), *span);
            }
            Stmt::Fail { check, span } => self.fail(*check, *span),
            Stmt::Alarm { code, span } => {
                // `ALARM` records the code after the call and returns past it.
                self.emit(Op::Tc, Operand::Runtime(Symbol::Alarm), *span);
                self.items.push(Item::Data(Word::from_bits(code.get())));
            }
            Stmt::Request { request, target, span } => self.stage(Staged::Request((*request).into()), target, *span),
            Stmt::Arm { task, at, span } => self.stage(Staged::Arm(at), task, *span),
            Stmt::StoreGlobal { global, value, span } => {
                debug_assert!(self.writes(*global), "only a `var`'s writer stores to it");
                if self.has_copy(*global) {
                    let copy = Operand::WorkingCopy {
                        global: *global,
                        word: 0,
                    };
                    self.copy(value, copy, *span);
                } else if self.program.mutation == Some(Mutation::StoreInPlace) {
                    self.copy(
                        value,
                        Operand::Global {
                            global: *global,
                            word: 0,
                        },
                        *span,
                    );
                }
                // Otherwise the save commits the value (`Copies`).
            }
        }
    }

    /// What this instance's context reaches.
    fn reached(&self) -> &'a Reached {
        self.program.roots.reached(self.context)
    }

    /// What the root whose save this is reaches: a job's context, or of the interrupt context,
    /// the task whose `run` this is. A task's end save tests only the rows its own code names:
    /// tasks don't nest, so the request bits it finds are its own.
    fn own_reached(&self) -> &'a Reached {
        match self.context {
            Context::Job(_) => self.reached(),
            Context::Interrupt => self.program.roots.task_reached(self.task().0),
        }
    }

    /// The task whose `run` this body is, by index into `Roots::tasks`.
    fn task(&self) -> (usize, &'a mir::Task) {
        let mir = self.mir;
        self.program
            .roots
            .tasks
            .iter()
            .enumerate()
            .find_map(|(i, &t)| (mir.tasks[t].run == self.id).then(|| (i, &mir.tasks[t])))
            .expect("compiler bug: a `run` is a task's")
    }

    /// Whether this context stores to `g`: a job that does, or the interrupt context when any
    /// task does.
    fn writes(&self, g: GlobalId) -> bool {
        let mut writers = self.program.roots.writers(g);
        match self.context {
            Context::Job(i) => writers.any(|w| w == Writer::Job(i)),
            Context::Interrupt => writers.any(|w| matches!(w, Writer::Task(_))),
        }
    }

    /// Whether this context has a working copy of `g`, so reads and writes that: a writer's,
    /// when some store to `g` can't wait for its save ([`Copies`]).
    fn has_copy(&self, g: GlobalId) -> bool {
        self.writes(g) && self.program.copies.copied(g)
    }

    /// The module-level `var`s this context has working copies of.
    fn copies(&self) -> Vec<GlobalId> {
        self.mir
            .globals
            .iter_enumerated()
            .map(|(g, _)| g)
            .filter(|&g| self.has_copy(g))
            .collect()
    }

    fn global_words(&self, g: GlobalId) -> u32 {
        self.types.words(self.mir.globals[g].ty)
    }

    /// Commits what `writer` stored, in the save `block` ends in: the `var`s take what its body
    /// left in their working copies, or for one without, the value the body stored to it on
    /// every path to the save ([`Copies::commit`]). A job's state commits only those its own code
    /// stores to: the others' copies hold what a save committed, or, in another program's writer
    /// stopped part-way, what it didn't.
    fn publish(&mut self, writer: Writer, block: BlockId, span: Span) {
        let state = (self.body.kind == BodyKind::State).then(|| StateVars::of(self.mir, self.id));
        let stores = self.program.roots.stores(writer).keys().copied();
        let stores = stores.filter(|g| state.as_ref().is_none_or(|s| s.stored.contains(g)));
        for g in stores.collect::<Vec<_>>() {
            let to = Operand::Global { global: g, word: 0 };
            if self.has_copy(g) {
                let words = self.global_words(g);
                self.move_words(&Operand::WorkingCopy { global: g, word: 0 }, &to, words, span);
            } else if let Some(value) = self.program.copies.commit(self.id, block, g) {
                self.copy(&value, to, span);
            }
        }
    }

    /// Every request word of this instance's context, each kind it makes.
    fn request_words(&self) -> Vec<Operand> {
        let roots = self.program.roots;
        let context = lir_context(self.context);
        Requested::ALL
            .into_iter()
            .filter(|kind| kind.made(self.reached().requests))
            .flat_map(|request| {
                let words = lir::request_words(request, roots.jobs.len(), roots.tasks.len());
                (0..words).map(move |word| Operand::Request { context, request, word })
            })
            .collect()
    }

    /// The rows this instance's context names, of jobs or of tasks, which are all its handles
    /// can be.
    fn named_rows(&self, tasks: bool) -> Vec<Named> {
        Self::rows(self.reached(), tasks)
    }

    /// The rows `reached` names, of jobs or of tasks.
    fn rows(reached: &Reached, tasks: bool) -> Vec<Named> {
        if tasks {
            reached.tasks.iter().map(|&t| Named::Task(TaskRow::of(t))).collect()
        } else {
            reached.jobs.iter().map(|&j| Named::Job(Row::of(j))).collect()
        }
    }

    /// The rows this save's requests of kind `request` may name, in order: of what the root whose
    /// save it is reaches ([`Self::own_reached`]), those this body's code may have staged since its
    /// entry ([`Roots::staged`]).
    fn targets(&self, request: Requested) -> Vec<Named> {
        let t = &self.own_reached().targets;
        let s = self.program.roots.staged(self.id);
        let (rows, staged, tasks) = match request {
            Requested::Start => (&t.start, &s.start, false),
            Requested::Stop => (&t.stop, &s.stop, false),
            Requested::Arm => (&t.arm, &s.arm, true),
            Requested::Disarm => (&t.disarm, &s.disarm, true),
            Requested::Select => unreachable!("compiler bug: a select names no row"),
        };
        rows.iter()
            .filter(|i| staged.as_ref().is_none_or(|s| s.contains(i)))
            .map(|&i| {
                if tasks {
                    Named::Task(TaskRow::of(i))
                } else {
                    Named::Job(Row::of(i))
                }
            })
            .collect()
    }

    /// Stages a request of the job or task `target` is, for the next save to apply: its bit in
    /// the context's request words, and for an arm, the due time. A handle that isn't a constant
    /// is compared with each row the context names.
    fn stage(&mut self, what: Staged<'_>, target: &mir::Operand, span: Span) {
        if what.kind() == Requested::Select {
            return self.stage_select(target, span);
        }
        match target {
            mir::Operand::Const(Const::Job(job)) => return self.stage_row(what, Named::Job(self.program.rows.jobs[job]), span),
            mir::Operand::Const(Const::Task(task)) => {
                return self.stage_row(what, Named::Task(self.program.rows.tasks[task]), span);
            }
            _ => {}
        }
        let named = self.named_rows(what.kind().of_tasks());
        let Some((&last, rows)) = named.split_last() else {
            unreachable!("a handle's context names the root it holds")
        };
        let end = self.local();
        let mut sets = Vec::new();
        for &row in rows {
            // h is row r when r - h is ±0.
            let set = self.local();
            self.emit(Op::Cs, self.memory(target), span);
            let k = self.word_const(row.word());
            self.emit(Op::Ad, k, span);
            self.emit(Op::Bzf, Operand::Label(set), span);
            sets.push((set, row));
        }
        self.stage_row(what, last, span);
        for (set, row) in sets {
            self.emit(Op::Tcf, Operand::Label(end), span);
            self.place(set);
            self.stage_row(what, row, span);
        }
        self.place(end);
    }

    /// Stages a select of the program `target` is: its row plus one in the context's select word,
    /// over any earlier select's.
    fn stage_select(&mut self, target: &mir::Operand, span: Span) {
        let w = Operand::Request {
            context: lir_context(self.context),
            request: Requested::Select,
            word: 0,
        };
        if let mir::Operand::Const(Const::Program(program)) = target {
            let staged = self.word_const(Word::from_bits(self.program.rows.programs[program].index() + 1));
            self.emit(Op::Caf, staged, span);
        } else {
            self.load(target, span);
            let one = self.word_const(Word::from_bits(1));
            self.emit(Op::Ad, one, span);
        }
        // A row plus one.
        self.store_fitting(w, span);
    }

    fn stage_row(&mut self, what: Staged<'_>, row: Named, span: Span) {
        if let (Staged::Arm(at), Named::Task(task)) = (what, row) {
            let due = Operand::ArmDue {
                context: lir_context(self.context),
                task,
                word: 0,
            };
            self.copy(at, due, span);
        }
        self.set_request(what.kind(), row, span);
    }

    /// Sets `row`'s bit in this context's request words of `request`: `w | bit` is
    /// `w + (bit & ~w)`.
    fn set_request(&mut self, request: Requested, row: Named, span: Span) {
        let (word, bit) = lir::request_bit(row.number());
        let w = Operand::Request {
            context: lir_context(self.context),
            request,
            word,
        };
        let bit = self.word_const(bit);
        self.emit(Op::Cs, w.clone(), span);
        self.emit(Op::Mask, bit, span);
        self.emit(Op::Ad, w.clone(), span);
        // The word with the bit set: below the sign.
        self.store_fitting(w, span);
    }

    /// In a save routine, applies the requests the context made: the select, then each stop, each
    /// disarm, then each start and each arm, of the rows it names (proposal jobs-and-scheduler,
    /// 3.2, 4.3).
    /// `JOBSTART`, `JOBSTOP` and `TASKARM` test words the same routine may have written already:
    /// its own resume word, its own row after a stop of itself, a row it stopped before it starts
    /// it, an entry it disarmed or moved before it arms it. A redone save still gets the same
    /// answer, because each such write comes before the test and is unconditional (it depends on
    /// nothing the routine tests), and a call's own write leaves what a second call would write
    /// (JSNEW stays JSNEW, 0 stays 0, an armed entry stays armed for the same due time). Keep that
    /// order: a write that came after a test of its word, or that depended on one, would make a
    /// redo answer differently.
    fn apply_requests(&mut self, span: Span) {
        // Only what this body's code may have staged: its entry cleared the rest.
        let made = self.own_reached().requests.both(self.program.roots.staged(self.id).requests);
        // The select first, after the own word and before the stops (3.2): `CCS` of the staged
        // row plus one leaves the row in A, and skips the call on +0, no select. `SELECTP` writes
        // only other roots' words, its own and the selected word, each unconditionally, so a
        // redo selects the same.
        if made.select {
            let w = Operand::Request {
                context: lir_context(self.context),
                request: Requested::Select,
                word: 0,
            };
            self.emit(Op::Ccs, w, span);
            let select = match self.context {
                Context::Job(_) => Symbol::Selectp,
                Context::Interrupt => Symbol::Selectt,
            };
            self.emit(Op::Tc, Operand::Runtime(select), span);
        }
        for (request, call) in [
            (Requested::Stop, Symbol::Jobstop),
            (Requested::Disarm, Symbol::Taskdsrm),
            (Requested::Start, Symbol::Jobstart),
            (Requested::Arm, Symbol::Taskarm),
        ] {
            if !request.made(made) {
                continue;
            }
            for row in self.targets(request) {
                let (word, bit) = lir::request_bit(row.number());
                let skip = self.local();
                let w = Operand::Request {
                    context: lir_context(self.context),
                    request,
                    word,
                };
                let bit = self.word_const(bit);
                self.emit(Op::Cae, w, span);
                self.emit(Op::Mask, bit, span);
                self.emit(Op::Bzf, Operand::Label(skip), span);
                if let (Requested::Arm, Named::Task(task)) = (request, row) {
                    let due = Operand::ArmDue {
                        context: lir_context(self.context),
                        task,
                        word: 0,
                    };
                    self.emit(Op::Dca, due, span);
                }
                self.emit(Op::Tc, Operand::Runtime(call), span);
                self.items.push(Item::Data(row.word()));
                self.place(skip);
            }
        }
    }

    /// Ends the root running this code where a save can't: a job with `ENDOFJOB`, a task with
    /// `TASKEND`, which disarms it.
    fn end_root(&mut self, span: Span) {
        let end = match self.context {
            Context::Job(_) => Symbol::Endofjob,
            Context::Interrupt => Symbol::Taskend,
        };
        self.emit(Op::Tcf, Operand::Runtime(end), span);
    }

    /// This job's index into `Roots::jobs`: only a job's code has one.
    fn job_index(&self) -> usize {
        match self.context {
            Context::Job(i) => i,
            Context::Interrupt => unreachable!("compiler bug: a task's code has no job row"),
        }
    }

    fn row(&self) -> Row {
        Row::of(self.job_index())
    }

    /// `dst = rv`. A check the range analysis proved can't fail at `point` lowers as the code
    /// without it: the `Wrap` add, no guard on a conversion, no test before `DV`. In
    /// verification mode it's kept, and claimed: its failure raises `ANALYSIS_WRONG`.
    fn assign(&mut self, dst: Place, rv: &Rvalue, point: Point, span: Span) {
        let to = self.memory(&dst.operand());
        let (facts, id, verify) = (self.facts, self.id, self.verify);
        let removed = |check| facts.removed(id, point, check);
        if verify {
            self.claimed = Check::BUILTIN.into_iter().filter(|&c| removed(c)).collect();
        }
        let proven = |check| !verify && removed(check);
        match rv {
            Rvalue::Use(value) => self.copy(value, to, span),
            // The writer reads its working copy, the others what its saves committed. A job's
            // saves publish under `INHINT` and jobs don't interrupt each other, so a read of a
            // job's `var` is whole however long it is. A task's is at most two words (E0919): one
            // `DCA`, which no task's end save can interrupt halfway (`Lir::verify` checks it).
            Rvalue::Global(g) => {
                let from = if self.has_copy(*g) {
                    Operand::WorkingCopy { global: *g, word: 0 }
                } else {
                    Operand::Global { global: *g, word: 0 }
                };
                self.move_words(&from, &to, self.global_words(*g), span);
            }
            Rvalue::Now => {
                self.emit(Op::Tc, Operand::Runtime(Symbol::Clocknow), span);
                self.emit(Op::Dxch, to, span);
            }
            Rvalue::Neg(value) if self.is_double(value) => {
                let pair = self.pair(value);
                self.emit(Op::Dcs, pair, span);
                self.emit(Op::Dxch, to, span);
            }
            Rvalue::Neg(value) => {
                self.load_negated(value, span);
                self.emit(Op::Xch, to, span);
            }
            Rvalue::Abs(mir::Operand::Const(Const::Num(n))) => {
                self.copy(&mir::Operand::Const(Const::Num(n.abs())), to, span);
            }
            Rvalue::Abs(value) => self.abs(value, &to, span),
            Rvalue::Trig(trig, value) => self.trig(*trig, value, &to, span),
            Rvalue::Binary { op, mode, l, r } => {
                let guard = mode.guard().filter(|_| !proven(Check::Overflow));
                match (self.is_double(l), guard) {
                    (false, None) if mode.guard().is_some() => self.add_fitting(*op, l, r, &to, span),
                    (false, None) => self.add(dst, *op, l, r, span),
                    (false, Some(guard)) => self.add_guarded(*op, l, r, guard, &to, span),
                    (true, guard) => self.add_double(dst, *op, l, r, guard, span),
                }
            }
            Rvalue::Mul { l, r } => self.mul(l, r, &to, span),
            Rvalue::VecProduct {
                op: VecProduct::Dot,
                l,
                r,
            } => self.dot(l, r, proven(Check::Overflow), &to, span),
            Rvalue::Length(v) => self.length(v, proven(Check::Overflow), &to, span),
            Rvalue::Direction(v) => self.direction(v, &to, span),
            Rvalue::VecProduct {
                op: VecProduct::Cross,
                l,
                r,
            } => self.cross(l, r, proven(Check::Overflow), &to, span),
            Rvalue::VecProduct { op, l, r } => self.matrix_product(*op, l, r, proven(Check::Overflow), &to, span),
            Rvalue::VecArith {
                op: VecArith::Scale,
                l,
                r,
            } => self.vec_scale(l, r, &to, span),
            Rvalue::VecArith { op, l, r } => {
                let op = if *op == VecArith::Add { ArithOp::Add } else { ArithOp::Sub };
                if self.program.yields.basic.contains(&(id, point)) {
                    self.vec_add_basic(dst, op, l, r, proven(Check::Overflow), span);
                } else {
                    self.vec_add(op, l, r, proven(Check::Overflow), &to, span);
                }
            }
            Rvalue::Div { l, r, guard } => {
                let quotient = self.ty(&dst.operand()).num().expect("a quotient is a number");
                let proven = Tests {
                    nonzero: proven(Check::DivideByZero),
                    fits: proven(Check::Quotient),
                };
                self.div(l, r, quotient, *guard, proven, &to, span);
            }
            Rvalue::Convert { value, guard } => {
                let into = self.ty(&dst.operand()).num().expect("a conversion makes a number");
                let guard = guard.filter(|_| !proven(Check::Narrowing));
                self.convert_guarded(value, into, guard, &to, span);
            }
        }
        self.claimed.clear();
    }

    /// Records a failed check: `TC CHKFAIL` and its alarm code, or `ANALYSIS_WRONG` for a check
    /// range analysis removed (`claimed`). Under `OnError::Continue` `CHKFAIL` returns past the
    /// code, so what follows runs.
    fn fail(&mut self, check: Check, span: Span) {
        let code = if self.claimed.contains(&check) {
            ANALYSIS_WRONG
        } else {
            check.code()
        };
        self.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), span);
        self.items.push(Item::Data(Word::from_bits(code)));
    }

    /// For a result that doesn't fit, with its sign in A (or in L when A is ±0): puts the largest
    /// value of that sign in `dst`, one word or two, and records `check`'s failure if it's
    /// checked, or claimed by range analysis in verification mode. The saturated value goes in
    /// first, so under continue it's the result.
    fn limit(&mut self, guard: Guard, check: Check, dst: &Operand, double: bool, span: Span) {
        self.emit(Op::Tc, Operand::Runtime(Symbol::Limit), span);
        self.emit(if double { Op::Dxch } else { Op::Xch }, dst.clone(), span);
        if guard == Guard::Checked || self.claimed.contains(&check) {
            self.fail(check, span);
        }
    }

    /// `dst = l + r` or `dst = l - r`, one word each, guarded. `TS` skips on overflow, and leaves
    /// ±1 in A with the sum's sign.
    fn add_guarded(&mut self, op: ArithOp, l: &mir::Operand, r: &mir::Operand, guard: Guard, dst: &Operand, span: Span) {
        let fits = self.local();
        self.load(l, span);
        let r = self.word(r, 0);
        match op {
            ArithOp::Add => self.emit(Op::Ad, r, span),
            ArithOp::Sub => self.subtract_word(r, span),
        }
        self.emit(Op::Ts, dst.clone(), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        self.limit(guard, Check::Overflow, dst, false, span);
        self.place(fits);
    }

    /// `dst = l + r` or `dst = l - r`, one word each, proved to fit: `add_guarded` without the
    /// skip `TS` takes on overflow.
    fn add_fitting(&mut self, op: ArithOp, l: &mir::Operand, r: &mir::Operand, dst: &Operand, span: Span) {
        self.load(l, span);
        let r = self.word(r, 0);
        match op {
            ArithOp::Add => self.emit(Op::Ad, r, span),
            ArithOp::Sub => self.subtract_word(r, span),
        }
        self.store_fitting(dst.clone(), span);
    }

    /// `dst = l + r` or `dst = l - r`, one word each, wrapping. `ADS` adds A into memory, so one
    /// operand goes into `dst` and the other, negated for `-`, is added to it.
    fn add(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, span: Span) {
        let dst_op = dst.operand();
        match op {
            ArithOp::Add if *l == dst_op => self.load(r, span),
            ArithOp::Add if *r == dst_op => self.load(l, span),
            ArithOp::Sub if *l == dst_op => self.load_negated(r, span),
            ArithOp::Add => {
                self.load(r, span);
                self.emit(Op::Xch, self.memory(&dst_op), span);
                self.load(l, span);
            }
            ArithOp::Sub => {
                // `dst` may be `r`: put minus `r` in it first, then add `l`.
                self.load_negated(r, span);
                self.emit(Op::Xch, self.memory(&dst_op), span);
                self.load(l, span);
            }
        }
        self.emit(Op::Ads, self.memory(&dst_op), span);
    }

    /// `dst = l + r` or `dst = l - r` on `dp`s: the same as `add`, with `DAS`. It leaves ±1 in A
    /// on overflow, with the sum's sign, and +0 otherwise; with a guard, an overflow saturates.
    fn add_double(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, guard: Option<Guard>, span: Span) {
        let to = self.das(dst, op, l, r, span);
        if let Some(guard) = guard {
            // The largest value's words agree, so it can go through `AGREE` too.
            let fits = self.local();
            self.emit(Op::Bzf, Operand::Label(fits), span);
            self.limit(guard, Check::Overflow, &to, true, span);
            self.place(fits);
        }
        self.agree(&to, span);
    }

    /// `dst = l + r` or `dst = l - r` of `dp`s by `DAS`, which leaves A ±1 on overflow and +0
    /// otherwise, and the words in `dst`, which it gives, not yet agreeing.
    fn das(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, span: Span) -> Operand {
        let dst_op = dst.operand();
        let to = self.memory(&dst_op);
        let load = match op {
            ArithOp::Add => Op::Dca,
            ArithOp::Sub => Op::Dcs,
        };
        if *l == dst_op {
            let pair = self.pair(r);
            self.emit(load, pair, span);
        } else if *r == dst_op && op == ArithOp::Add {
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        } else {
            // `dst` may be `r`: put `r` or minus `r` in it first, then add `l`.
            let pair = self.pair(r);
            self.emit(load, pair, span);
            self.emit(Op::Dxch, to.clone(), span);
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        }
        self.emit(Op::Das, to.clone(), span);
        to
    }

    /// `sin(value)` or `cos(value)`: `SPSIN` or `SPCOS`, with the angle in A and the result in A.
    /// They keep their state in `TEMK` and `SQ`, which every context's calls share, so a job's
    /// call is under `INHINT`; a task already runs inhibited, and can't release it.
    fn trig(&mut self, trig: mir::Trig, value: &mir::Operand, dst: &Operand, span: Span) {
        self.load(value, span);
        let job = matches!(self.context, Context::Job(_));
        if job {
            self.emit(Op::Inhint, Operand::None, span);
        }
        let routine = match trig {
            mir::Trig::Sin => Symbol::Spsin,
            mir::Trig::Cos => Symbol::Spcos,
        };
        self.emit(Op::Tc, Operand::Runtime(routine), span);
        if job {
            self.emit(Op::Relint, Operand::None, span);
        }
        self.emit(Op::Xch, dst.clone(), span);
    }

    /// `abs(value)`. `CCS` takes |value| − 1 (or +0) into A and skips by its sign; a `dp` with an
    /// upper word of ±0 has the lower word's sign. A word `CCS` skips to can't be `EXTEND`ed.
    fn abs(&mut self, value: &mir::Operand, dst: &Operand, span: Span) {
        let positive = self.local();
        let done = self.local();
        if !self.is_double(value) {
            // > 0 and < 0 add the one back; ±0 is +0.
            let word = self.word(value, 0);
            self.emit(Op::Ccs, word, span);
            self.emit(Op::Tcf, Operand::Label(positive), span);
            self.emit(Op::Tcf, Operand::Label(done), span);
            self.place(positive);
            let one = self.word_const(Word::from_bits(1));
            self.emit(Op::Ad, one, span);
            self.place(done);
            self.emit(Op::Xch, dst.clone(), span);
            return;
        }
        let lower = self.local();
        let negative = self.local();
        let (hi, lo, pair) = (self.word(value, 0), self.word(value, 1), self.pair(value));
        self.emit(Op::Ccs, hi, span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(lower), span);
        self.emit(Op::Tcf, Operand::Label(negative), span);
        self.place(lower);
        self.emit(Op::Ccs, lo, span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(negative), span);
        self.place(positive);
        self.emit(Op::Dca, pair.clone(), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.place(negative);
        self.emit(Op::Dcs, pair, span);
        self.place(done);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    /// The exact product of two `sp`s, or a `dp` times an `sp` to a `dp`'s resolution. `MP`
    /// gives an `sp` × `sp` product as two words. For a `dp`, the upper word of the lower word's
    /// product is added to the upper word's product with `DAS`: its words agree with it, so the
    /// sum does too. The lower word goes first, so `dst` may be the `dp`.
    fn mul(&mut self, l: &mir::Operand, r: &mir::Operand, dst: &Operand, span: Span) {
        if self.is_double(l) && self.is_double(r) {
            return self.mul_interpreted(l, r, dst, span);
        }
        let (wide, sp) = if self.is_double(r) { (r, l) } else { (l, r) };
        let factor = self.word(sp, 0);
        if !self.is_double(wide) {
            self.load(wide, span);
            self.emit(Op::Mp, factor, span);
            self.emit(Op::Dxch, dst.clone(), span);
            return;
        }
        let (hi, lo) = (self.word(wide, 0), self.word(wide, 1));
        self.load_word(lo, span);
        self.emit(Op::Mp, factor.clone(), span);
        self.emit(Op::Xch, at(dst, 1), span);
        let zero = self.zero();
        self.emit(Op::Caf, zero, span);
        if hi == *dst {
            self.emit(Op::Xch, dst.clone(), span);
        } else {
            self.emit(Op::Ts, dst.clone(), span);
            self.load_word(hi, span);
        }
        self.emit(Op::Mp, factor, span);
        self.emit(Op::Das, dst.clone(), span);
    }

    /// `dp × dp` on the interpreter: `DLOAD l`, `DMP r`, `STORE`. `DMP` of agreeing words is the
    /// product truncated toward zero, in agreeing words (agc::interp's tests), so it needs no
    /// `AGREE` after.
    fn mul_interpreted(&mut self, l: &mir::Operand, r: &mir::Operand, dst: &Operand, span: Span) {
        let l = self.interpretive(l, 0, span);
        let r = self.interpretive(r, 2, span);
        let own = matches!(dst, Operand::Slot(at) if at.instance == self.instance);
        let to = if own { dst.clone() } else { self.scratch(4, 6) };
        self.emit(Op::Tc, Operand::Runtime(Symbol::Intpret), span);
        self.items.push(Item::Interp(Region {
            ops: vec![Interpretive::Dload(l), Interpretive::Dmp(r), Interpretive::Store(to.clone())],
        }));
        if !own {
            self.emit(Op::Dca, to, span);
            self.emit(Op::Dxch, dst.clone(), span);
        }
    }

    /// `dot(l, r)` on the interpreter: `VLOAD l`, `DOT r`, `STORE`, then `AGREE`, as the sum's
    /// words need not agree. `DOT` sets OVFIND, with the overflow's sign, when the first two
    /// products' sum or the whole one overflows: the check, unless `proven`, saturates to that
    /// sign and fails.
    fn dot(&mut self, l: &mir::Operand, r: &mir::Operand, proven: bool, dst: &Operand, span: Span) {
        let l = self.interpretive_vec(l, 0, span);
        let r = self.interpretive_vec(r, 6, span);
        self.dp_region(vec![Interpretive::Vload(l), Interpretive::Dot(r)], proven, dst, span);
    }

    /// `abs(v)`, the length of a `vec<dp>`, on the interpreter: `VLOAD v`, `RTB VAGREE`, `ABVAL`,
    /// `STORE`, then `AGREE`. `ABVAL` needs each component's words to agree, zeros too: a lower
    /// word of the other sign's zero, such as a widened negative `sp`'s +0, gives a middle word
    /// of -0 in the sum of the squares, and SQRT a root thousands of units off. `VAGREE` makes
    /// them agree (`AGREE` gives a ±0 lower word the upper word's sign). `ABVAL` sets OVFIND,
    /// positive, when the sum of the squares overflows: the check, unless `proven`, saturates to
    /// the largest `dp` and fails.
    fn length(&mut self, v: &mir::Operand, proven: bool, dst: &Operand, span: Span) {
        let v = self.interpretive_vec(v, 0, span);
        let agree = Interpretive::Rtb(Operand::Runtime(Symbol::Vagree));
        self.dp_region(vec![Interpretive::Vload(v), agree, Interpretive::Abval], proven, dst, span);
    }

    /// `ops`, which leave a `dp` in MPAC and set OVFIND, with the overflow's sign, when it
    /// overflows; then `STORE`, and `AGREE`, as the words need not agree. Unless `proven`, the
    /// check saturates to OVFIND's sign and fails.
    fn dp_region(&mut self, mut ops: Vec<Interpretive>, proven: bool, dst: &Operand, span: Span) {
        let own = matches!(dst, Operand::Slot(at) if at.instance == self.instance);
        let to = if own { dst.clone() } else { self.scratch(12, 14) };
        self.emit(Op::Tc, Operand::Runtime(Symbol::Intpret), span);
        ops.push(Interpretive::Store(to.clone()));
        self.items.push(Item::Interp(Region { ops }));
        self.emit(Op::Dca, to, span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
        if proven {
            return;
        }
        let (over, done) = (self.local(), self.local());
        let ovfind = Operand::Runtime(Symbol::Ovfind);
        self.emit(Op::Ccs, ovfind.clone(), span);
        self.emit(Op::Tcf, Operand::Label(over), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.emit(Op::Tcf, Operand::Label(over), span);
        self.place(over);
        // OVFIND's sign, for LIMIT, and OVFIND cleared.
        let zero = self.zero();
        self.emit(Op::Caf, zero, span);
        self.emit(Op::Xch, ovfind, span);
        self.limit(Guard::Checked, Check::Overflow, dst, true, span);
        self.place(done);
    }

    /// `cross(l, r)` on the interpreter: `VLOAD l`, `VXV r`, `RTB VAGREE`, as a difference's
    /// words need not agree, and `STORE`. `VXV` sets OVFIND when a component overflows, and
    /// leaves that component the exact difference less one (`agc::interp::vxv`): the check,
    /// unless `proven`, fails, and the result under continue is what `VXV` left.
    fn cross(&mut self, l: &mir::Operand, r: &mir::Operand, proven: bool, dst: &Operand, span: Span) {
        let l = self.interpretive_vec(l, 0, span);
        let r = self.interpretive_vec(r, 6, span);
        self.vec_region([Interpretive::Vload(l), Interpretive::Vxv(r)], true, dst, span);
        if !proven {
            self.fail_on_ovfind(None, span);
        }
    }

    /// `m * v` on the interpreter: `VLOAD v`, `MXV m`, or `VXM m` for `transpose(m) * v`, then
    /// `RTB VAGREE`, as a sum's words need not agree, and `STORE`. Each component is a `DOT`'s
    /// sum (`agc::interp::mxv`), which sets OVFIND when it overflows, or its first two products'
    /// sum does: the check, unless `proven`, fails, and the result under continue is what `MXV`
    /// left.
    fn matrix_product(&mut self, op: VecProduct, m: &mir::Operand, v: &mir::Operand, proven: bool, dst: &Operand, span: Span) {
        let v = self.interpretive_vec(v, 0, span);
        let m = self.interpretive_words(m, 6, 18, span);
        let product = match op {
            VecProduct::Mxv => Interpretive::Mxv(m),
            VecProduct::Vxm => Interpretive::Vxm(m),
            VecProduct::Dot | VecProduct::Cross => unreachable!("a `mat` product"),
        };
        self.vec_region([Interpretive::Vload(v), product], true, dst, span);
        if !proven {
            self.fail_on_ovfind(None, span);
        }
    }

    /// `unit(v)` on the interpreter: `VLOAD v`, `UNIT`, `RTB VAGREE`, as a zero component may
    /// keep a lower word of the other zero, and `STORE`. `UNIT` sets OVFIND when the sum of the
    /// squares overflows or its root is too small to divide by (`agc::interp::unit`), and leaves
    /// ±POSMAX: the check fails, and the result under continue is a zero vector.
    fn direction(&mut self, v: &mir::Operand, dst: &Operand, span: Span) {
        let v = self.interpretive_vec(v, 0, span);
        self.vec_region([Interpretive::Vload(v), Interpretive::Unit], true, dst, span);
        self.fail_on_ovfind(Some(dst), span);
    }

    /// `l + r` or `l - r` of two `vec<dp>`s on the interpreter: `VLOAD l`, `VAD r` or `VSU r`,
    /// `RTB VAGREE` and `STORE`. A component that overflows sets OVFIND, and is left wrapped, as
    /// `DAS` leaves it: the check, unless `proven`, fails, and under continue that's the result.
    fn vec_add(&mut self, op: ArithOp, l: &mir::Operand, r: &mir::Operand, proven: bool, dst: &Operand, span: Span) {
        let l = self.interpretive_vec(l, 0, span);
        let r = self.interpretive_vec(r, 6, span);
        let add = match op {
            ArithOp::Add => Interpretive::Vad(r),
            ArithOp::Sub => Interpretive::Vsu(r),
        };
        self.vec_region([Interpretive::Vload(l), add], true, dst, span);
        if !proven {
            self.fail_on_ovfind(None, span);
        }
    }

    /// `vec_add`'s basic form, for where the interpreter can't run: each component's `DAS`, and
    /// `AGREE`. The same words as `VAD`'s and `VSU`'s, and a component that overflows fails the
    /// check, unless `proven`, and is left wrapped.
    fn vec_add_basic(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, proven: bool, span: Span) {
        let Ty::Vec(lane) = self.ty(&dst.operand()) else {
            unreachable!("the MIR verifier checked this is a vec")
        };
        let component = |op: mir::Operand, k: u8| {
            let (slot, word) = match op {
                mir::Operand::Slot(slot) => (slot, 0),
                mir::Operand::Part(p) => (p.slot, p.word),
                mir::Operand::Const(_) => unreachable!("a vec operand is in a slot"),
            };
            mir::Part {
                slot,
                word: word + 2 * k,
                ty: lane,
            }
        };
        for k in 0..3 {
            let to = Place::Part(component(dst.operand(), k));
            let (l, r) = (mir::Operand::Part(component(*l, k)), mir::Operand::Part(component(*r, k)));
            let to_op = self.das(to, op, &l, &r, span);
            if !proven {
                let fits = self.local();
                self.emit(Op::Bzf, Operand::Label(fits), span);
                self.fail(Check::Overflow, span);
                self.place(fits);
            }
            self.agree(&to_op, span);
        }
    }

    /// `v * s` of a `vec<dp>` and a `dp` on the interpreter: `VLOAD v`, `VXSC s`, `STORE`. `VXSC`
    /// rounds each component and its words agree (`agc::interp::vxsc`); it never overflows.
    fn vec_scale(&mut self, v: &mir::Operand, s: &mir::Operand, dst: &Operand, span: Span) {
        let v = self.interpretive_vec(v, 0, span);
        let s = self.interpretive(s, 6, span);
        self.vec_region([Interpretive::Vload(v), Interpretive::Vxsc(s)], false, dst, span);
    }

    /// A region of `ops`, which leave a vector in MPAC, then `RTB VAGREE` if `agree`, and the
    /// vector's `STORE` into `dst`: by way of scratch words 12 to 17 if `dst` isn't this body's
    /// own, as the interpreter reaches only those by address.
    fn vec_region(&mut self, ops: [Interpretive; 2], agree: bool, dst: &Operand, span: Span) {
        let own = matches!(dst, Operand::Slot(at) if at.instance == self.instance);
        let to = if own { dst.clone() } else { self.scratch(12, 18) };
        let mut ops = Vec::from(ops);
        if agree {
            ops.push(Interpretive::Rtb(Operand::Runtime(Symbol::Vagree)));
        }
        ops.push(Interpretive::Vstore(to.clone()));
        self.emit(Op::Tc, Operand::Runtime(Symbol::Intpret), span);
        self.items.push(Item::Interp(Region { ops }));
        if !own {
            for word in [0, 2, 4] {
                self.emit(Op::Dca, at(&to, word), span);
                self.emit(Op::Dxch, at(dst, word), span);
            }
        }
    }

    /// After a region that sets OVFIND on overflow: fails `Overflow` if it's set, and clears it,
    /// and zeroes the vector `zeroed` first if there is one.
    fn fail_on_ovfind(&mut self, zeroed: Option<&Operand>, span: Span) {
        let (over, done) = (self.local(), self.local());
        let ovfind = Operand::Runtime(Symbol::Ovfind);
        self.emit(Op::Ccs, ovfind.clone(), span);
        self.emit(Op::Tcf, Operand::Label(over), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.emit(Op::Tcf, Operand::Label(over), span);
        self.place(over);
        let zero = self.zero();
        self.emit(Op::Caf, zero, span);
        self.emit(Op::Ts, ovfind, span);
        for word in zeroed.map_or(0..0, |_| 0..6) {
            self.emit(Op::Ts, at(zeroed.expect("there is one"), word), span);
        }
        self.fail(Check::Overflow, span);
        self.place(done);
    }

    /// A `vec<dp>` operand for an interpretive op: a slot of this body's frame, which the
    /// interpreter reaches by address, or anything else copied first to scratch words `scratch`
    /// and on.
    fn interpretive_vec(&mut self, op: &mir::Operand, scratch: u8, span: Span) -> Operand {
        self.interpretive_words(op, scratch, 6, span)
    }

    /// `interpretive_vec` for an operand of `words` words: a `vec<dp>`, or a `mat`'s 18.
    fn interpretive_words(&mut self, op: &mir::Operand, scratch: u8, words: u8, span: Span) -> Operand {
        let first = self.memory(op);
        if matches!(&first, Operand::Slot(at) if at.instance == self.instance) {
            return first;
        }
        let copy = self.scratch(scratch, scratch + words);
        for word in (0..words).step_by(2) {
            self.emit(Op::Dca, at(&first, word), span);
            self.emit(Op::Dxch, at(&copy, word), span);
        }
        copy
    }

    /// A `dp` operand for an interpretive op: a constant in the pool or a slot of this body's
    /// frame, which the interpreter reaches by address; anything else (a `var`'s working copy, a
    /// caller's slot an arm reads in place) copied first to scratch words `scratch` and on.
    fn interpretive(&mut self, op: &mir::Operand, scratch: u8, span: Span) -> Operand {
        let pair = self.pair(op);
        match &pair {
            Operand::Const(_) => pair,
            Operand::Slot(at) if at.instance == self.instance => pair,
            _ => {
                let copy = self.scratch(scratch, scratch + 2);
                self.emit(Op::Dca, pair, span);
                self.emit(Op::Dxch, copy.clone(), span);
                copy
            }
        }
    }

    /// `l / r` by an `sp`, to an `sp` or a `dp` at `quotient`'s scale. `DV` divides two words by
    /// one, so the dividend goes to the `dp` scale that makes the quotient's: `B(q + b)` over a
    /// divisor at `Bb`. A `dp` quotient divides again for its lower word ([`Self::quotient_words`]).
    ///
    /// `DV` gives nonsense for a divisor of ±0 or a quotient that doesn't fit, so both are tested
    /// first, and a quotient that wouldn't fit saturates with `guard`. With agreeing words, the
    /// quotient fits when the dividend's upper word is smaller than the divisor in magnitude:
    /// `CCS` gives both magnitudes less one. A dividend that doesn't fit its `dp` is too large
    /// too, and the conversion jumps out with the bits it shifted out in A.
    ///
    /// A test `proven` unnecessary is left out: with both, it's the conversion and `DV`.
    #[expect(clippy::too_many_arguments, reason = "the parts of one division")]
    fn div(
        &mut self,
        l: &mir::Operand,
        r: &mir::Operand,
        quotient: arith::Ty,
        guard: Guard,
        proven: Tests,
        dst: &Operand,
        span: Span,
    ) {
        if self.is_double(r) {
            return self.div_interpreted(l, r, quotient, guard, proven, dst, span);
        }
        let done = self.local();
        let double = quotient.precision == Precision::Double;
        // `DV` takes its divisor from erasable. `bound` is |divisor| − 1, when it's tested.
        let (divisor, bound) = match r {
            mir::Operand::Const(Const::Num(d)) if d.is_zero() => return self.by_zero(l, guard, dst, double, span),
            mir::Operand::Const(Const::Num(d)) => {
                let scratch = self.scratch(DIVISOR, DIVISOR + 1);
                self.load(r, span);
                self.emit(Op::Ts, scratch.clone(), span);
                let magnitude = u16::try_from(d.units().unsigned_abs()).expect("an sp is a word");
                let bound = (!proven.fits).then(|| self.word_const(Word::from_bits(magnitude - 1)));
                (scratch, bound)
            }
            mir::Operand::Const(
                Const::Bool(_)
                | Const::Enum(..)
                | Const::None(_)
                | Const::Job(_)
                | Const::Task(_)
                | Const::Program(_)
                | Const::Site(..),
            ) => {
                unreachable!("compiler bug: a divisor that isn't a number")
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => {
                // `CCS` gives |divisor| − 1 and skips by its sign: ±0 skips once or three times.
                let divisor = self.memory(r);
                let nonzero = self.local();
                if !(proven.nonzero && proven.fits) {
                    self.emit(Op::Ccs, divisor.clone(), span);
                    self.emit(Op::Tcf, Operand::Label(nonzero), span);
                    if proven.nonzero {
                        // ±0 can't happen.
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                    } else {
                        let zero = self.local();
                        self.emit(Op::Tcf, Operand::Label(zero), span);
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                        self.place(zero);
                        self.by_zero(l, guard, dst, double, span);
                        self.emit(Op::Tcf, Operand::Label(done), span);
                    }
                    self.place(nonzero);
                }
                let bound = (!proven.fits).then(|| self.scratch(BOUND, BOUND + 1));
                if let Some(bound) = &bound {
                    // What `CCS` left: it fits.
                    self.store_fitting(bound.clone(), span);
                }
                (divisor, bound)
            }
        };

        let scale = quotient.scale.exponent() + self.num(r).scale.exponent();
        let dividend_ty = arith::Ty::dp(Scale::new(scale));
        let dividend = self.scratch(DIVIDEND, DIVISOR);
        // A quotient proved to fit shifts no bits out of the dividend.
        let shifted_out = (bound.is_some() && narrows(self.num(l), dividend_ty)).then(|| self.local());
        self.convert(l, dividend_ty, &dividend, shifted_out, span);
        let third = double.then(|| self.third_word(l, dividend_ty, span));
        // `DV` needs words that agree, and so does the guard. An upper word of +0 under a
        // negative lower one counts: see yaAGC's quirk in the channel notes.
        self.emit(Op::Dca, dividend.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        let Some(bound) = bound else {
            self.emit(Op::Dv, divisor.clone(), span);
            self.quotient_words(&divisor, third, dst, span);
            return self.place(done);
        };
        self.emit(Op::Dxch, dividend.clone(), span);

        let (upper, fits, large) = (self.local(), self.local(), self.local());
        self.emit(Op::Ccs, dividend.clone(), span);
        self.emit(Op::Tcf, Operand::Label(upper), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        self.emit(Op::Tcf, Operand::Label(upper), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        // It fits if (|divisor| − 1) − (|upper| − 1) > 0.
        self.place(upper);
        self.emit(Op::Ts, Operand::L, span);
        self.load_word(bound, span);
        self.emit(Op::Su, Operand::L, span);
        self.emit(Op::Bzmf, Operand::Label(large), span);
        self.place(fits);
        self.emit(Op::Dca, dividend.clone(), span);
        self.emit(Op::Dv, divisor.clone(), span);
        self.quotient_words(&divisor, third, dst, span);
        self.emit(Op::Tcf, Operand::Label(done), span);

        // Too large: the quotient's sign is the product's of the upper word (or the bits shifted
        // out of the dividend) and the divisor.
        self.place(large);
        self.emit(Op::Cae, dividend, span);
        if let Some(shifted_out) = shifted_out {
            self.place(shifted_out);
        }
        self.emit(Op::Mp, divisor, span);
        self.limit(guard, Check::Quotient, dst, double, span);
        self.place(done);
    }

    /// After `DV`, the quotient in A and the remainder in L, into `dst`. For an `sp` (`third`
    /// `None`), A. For a `dp`, A is its upper word, and its lower word is the remainder and the
    /// dividend's third word (`Some(None)` for +0) divided again: the remainder is smaller than
    /// the divisor, so that `DV` always fits, and the two truncations make the exact quotient's.
    fn quotient_words(&mut self, divisor: &Operand, third: Option<Option<Operand>>, dst: &Operand, span: Span) {
        self.emit(Op::Xch, dst.clone(), span);
        let Some(third) = third else { return };
        match third {
            Some(third) => {
                self.emit(Op::Lxch, third.clone(), span);
                self.emit(Op::Cae, third, span);
            }
            None => {
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Xch, Operand::L, span);
            }
        }
        // The remainder has the dividend's sign, and so has the third word, but either may be a
        // zero of the other sign.
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dv, divisor.clone(), span);
        self.emit(Op::Xch, at(dst, 1), span);
        // A zero upper word may have the other sign than the lower: as memory holds a `dp`.
        self.emit(Op::Dca, dst.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    /// The third word of `value` as a triple-length dividend at `into` (a `dp` scale), the bits
    /// below `into`'s two words, in scratch; `None` when it has none there (it's +0). A `dp`
    /// shifted right by `s` of 1 to 13 leaves the lower word's low bits in L after `MP`; by 14,
    /// they're the lower word; past 14 the upper word is zero, and the value at `into` less 14
    /// is the other two.
    fn third_word(&mut self, value: &mir::Operand, into: arith::Ty, span: Span) -> Option<Operand> {
        let from = self.num(value);
        let shift = i32::from(into.scale.exponent()) - i32::from(from.scale.exponent());
        let double = from.precision == Precision::Double;
        if shift <= 0 || (!double && shift <= 14) {
            return None;
        }
        let third = self.scratch(THIRD, THIRD + 2);
        if shift > 14 {
            let lower = arith::Ty::dp(Scale::new(into.scale.exponent() - 14));
            self.convert(value, lower, &third, None, span);
            return Some(at(&third, 1));
        }
        let lo = self.word(value, 1);
        self.load_word(lo, span);
        if shift == 14 {
            self.emit(Op::Xch, third.clone(), span);
        } else {
            let k = self.power_of_two(14 - shift);
            self.emit(Op::Mp, k, span);
            self.emit(Op::Lxch, third.clone(), span);
        }
        Some(third)
    }

    /// `l / r` by a `dp`, to a `dp` at `quotient`'s scale, on the interpreter: `DLOAD` the
    /// dividend at `B(q + b)`, `DDV r`, `STORE`. Its value is `agc::interp::ddv`'s, its words
    /// made to agree before and after.
    ///
    /// A divisor of ±0 is tested first, in basic code: both words. `DDV` of a quotient that
    /// doesn't fit leaves the largest of its sign in MPAC and sets OVFIND, which is cleared here
    /// and, when the check is wanted, read. A dividend too large for its `dp` saturates, and then
    /// is at least the divisor, so `DDV` finds that too.
    #[expect(clippy::too_many_arguments, reason = "the parts of one division")]
    fn div_interpreted(
        &mut self,
        l: &mir::Operand,
        r: &mir::Operand,
        quotient: arith::Ty,
        guard: Guard,
        proven: Tests,
        dst: &Operand,
        span: Span,
    ) {
        let done = self.local();
        match r {
            mir::Operand::Const(Const::Num(d)) if d.is_zero() => return self.by_zero(l, guard, dst, true, span),
            mir::Operand::Const(_) => {}
            mir::Operand::Slot(_) | mir::Operand::Part(_) if proven.nonzero => {}
            mir::Operand::Slot(_) | mir::Operand::Part(_) => {
                // `CCS` skips by the sign: once for +0, three times for −0. Zero if both are.
                let (upper, nonzero, zero) = (self.local(), self.local(), self.local());
                let hi = self.word(r, 0);
                let lo = self.word(r, 1);
                self.emit(Op::Ccs, hi, span);
                self.emit(Op::Tcf, Operand::Label(nonzero), span);
                self.emit(Op::Tcf, Operand::Label(upper), span);
                self.emit(Op::Tcf, Operand::Label(nonzero), span);
                self.place(upper);
                self.emit(Op::Ccs, lo, span);
                self.emit(Op::Tcf, Operand::Label(nonzero), span);
                self.emit(Op::Tcf, Operand::Label(zero), span);
                self.emit(Op::Tcf, Operand::Label(nonzero), span);
                self.place(zero);
                self.by_zero(l, guard, dst, true, span);
                self.emit(Op::Tcf, Operand::Label(done), span);
                self.place(nonzero);
            }
        }

        let scale = quotient.scale.exponent() + self.num(r).scale.exponent();
        let dividend_ty = arith::Ty::dp(Scale::new(scale));
        let dividend = self.scratch(DIVIDEND, DIVIDEND + 2);
        if narrows(self.num(l), dividend_ty) && !proven.fits {
            let (lost, converted) = (self.local(), self.local());
            self.convert(l, dividend_ty, &dividend, Some(lost), span);
            self.emit(Op::Tcf, Operand::Label(converted), span);
            self.place(lost);
            self.emit(Op::Tc, Operand::Runtime(Symbol::Limit), span);
            self.emit(Op::Dxch, dividend.clone(), span);
            self.place(converted);
        } else {
            self.convert(l, dividend_ty, &dividend, None, span);
        }
        // `DDV` misreads a lower word of +0 under a negative upper one, as yaAGC's `DV` does: AGREE
        // makes it −0.
        self.emit(Op::Dca, dividend.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dividend.clone(), span);
        let divisor = self.interpretive(r, DIVIDEND + 2, span);
        let own = matches!(dst, Operand::Slot(at) if at.instance == self.instance);
        let to = if own { dst.clone() } else { self.scratch(4, 6) };
        self.emit(Op::Tc, Operand::Runtime(Symbol::Intpret), span);
        self.items.push(Item::Interp(Region {
            ops: vec![
                Interpretive::Dload(dividend),
                Interpretive::Ddv(divisor),
                Interpretive::Store(to.clone()),
            ],
        }));
        // `DDV`'s words may not agree, (−H, +L): AGREE makes them, as memory holds a `dp`.
        self.emit(Op::Dca, to, span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
        if !proven.fits {
            let ovfind = Operand::Runtime(Symbol::Ovfind);
            if guard == Guard::Checked || self.claimed.contains(&Check::Quotient) {
                // Nonzero: it didn't fit.
                let over = self.local();
                self.emit(Op::Ccs, ovfind.clone(), span);
                self.emit(Op::Tcf, Operand::Label(over), span);
                self.emit(Op::Tcf, Operand::Label(done), span);
                self.emit(Op::Tcf, Operand::Label(over), span);
                self.place(over);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, ovfind, span);
                self.fail(Check::Quotient, span);
            } else {
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, ovfind, span);
            }
        }
        self.place(done);
    }

    /// The quotient of a division by ±0: the largest with the dividend's sign, + for zero, one
    /// word or (`double`) two.
    fn by_zero(&mut self, l: &mir::Operand, guard: Guard, dst: &Operand, double: bool, span: Span) {
        if self.is_double(l) {
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        } else {
            self.load(l, span);
            self.emit(Op::Ts, Operand::L, span);
        }
        self.limit(guard, Check::DivideByZero, dst, double, span);
    }

    /// `value` converted to `into` in `dst`: with `guard`, a value `into` doesn't hold saturates.
    // Each guarded narrowing is inline (~10-20 words); a shared runtime NARROW routine would
    // save fixed memory in programs with many, if fixed memory gets tight again.
    fn convert_guarded(&mut self, value: &mir::Operand, into: arith::Ty, guard: Option<Guard>, dst: &Operand, span: Span) {
        if let (mir::Operand::Const(Const::Num(n)), Some(Guard::Saturate)) = (value, guard) {
            return self.copy(
                &mir::Operand::Const(Const::Num(n.saturating_convert(into))),
                dst.clone(),
                span,
            );
        }
        let Some(guard) = guard.filter(|_| narrows(self.num(value), into)) else {
            return self.convert(value, into, dst, None, span);
        };
        let (lost, done) = (self.local(), self.local());
        self.convert(value, into, dst, Some(lost), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.place(lost);
        self.limit(guard, Check::Narrowing, dst, into.precision == Precision::Double, span);
        self.place(done);
    }

    /// `value` at `into`'s type and scale in `dst`. The value is the pair (upper, lower) at its
    /// own scale (an `sp`'s lower word is zero), shifted right or left by the difference of
    /// the scales. An `sp` result is the upper word of the shifted pair: with agreeing words,
    /// the lower word only adds bits below it.
    ///
    /// A shift left loses the bits it shifts out of the top. With `lost`, each time A holds some
    /// of them, a nonzero A goes there: it has the value's sign. Without, they're dropped.
    fn convert(&mut self, value: &mir::Operand, into: arith::Ty, dst: &Operand, lost: Option<Label>, span: Span) {
        if let mir::Operand::Const(Const::Num(n)) = value
            && let Ok(n) = n.convert(into)
        {
            // The same truncation the code does.
            return self.copy(&mir::Operand::Const(Const::Num(n)), dst.clone(), span);
        }
        let from = self.num(value);
        let hi = self.word(value, 0);
        let lo = (from.precision == Precision::Double).then(|| self.word(value, 1));
        let shift = i32::from(into.scale.exponent()) - i32::from(from.scale.exponent());
        let to_dp = into.precision == Precision::Double;
        let dst1 = || at(dst, 1);
        match (to_dp, shift) {
            (true, 0) => match lo {
                Some(_) => self.copy(value, dst.clone(), span),
                None => {
                    let zero = self.zero();
                    self.emit(Op::Caf, zero, span);
                    self.emit(Op::Ts, Operand::L, span);
                    self.load_word(hi, span);
                    self.emit(Op::Dxch, dst.clone(), span);
                }
            },
            // Right by 1 to 13: each word's product's upper word is it shifted, and the upper
            // word's lower word is the bits it drops into the lower word.
            (true, m @ 1..=13) => {
                let k = self.power_of_two(14 - m);
                self.load_word(hi, span);
                self.emit(Op::Mp, k.clone(), span);
                self.emit(Op::Dxch, dst.clone(), span);
                if let Some(lo) = lo {
                    self.load_word(lo, span);
                    self.emit(Op::Mp, k, span);
                    self.emit(Op::Ad, dst1(), span);
                    // The lower word's shifted bits and the upper word's dropped ones don't overlap.
                    self.store_fitting(dst1(), span);
                }
            }
            // Right by 14 to 27: the upper word, shifted, is the lower word.
            (true, m @ 14..=27) => {
                self.load_word(hi, span);
                if m > 14 {
                    let k = self.power_of_two(28 - m);
                    self.emit(Op::Mp, k, span);
                }
                self.emit(Op::Xch, Operand::L, span);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Dxch, dst.clone(), span);
            }
            // Left by 1 to 13: the upper word's product's lower word, and the lower word's
            // product's upper word, make the upper word. The upper word's product's upper word
            // is what's shifted out.
            (true, n @ -13..=-1) => {
                let k = self.power_of_two(-n);
                match lo {
                    Some(lo) => {
                        self.load_word(lo, span);
                        self.emit(Op::Mp, k.clone(), span);
                        self.emit(Op::Dxch, dst.clone(), span);
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.lost_if_nonzero(lost, span);
                        self.emit(Op::Xch, Operand::L, span);
                        self.emit(Op::Ad, dst.clone(), span);
                        // Likewise: the two products' bits don't overlap.
                        self.store_fitting(dst.clone(), span);
                    }
                    None => {
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.lost_if_nonzero(lost, span);
                        self.emit(Op::Lxch, dst.clone(), span);
                        let zero = self.zero();
                        self.emit(Op::Caf, zero, span);
                        self.emit(Op::Ts, dst1(), span);
                    }
                }
            }
            // Left by 14 to 27: the lower word, shifted, is the upper word.
            (true, n @ -27..=-14) if lo.is_some() => {
                self.load_word(hi, span);
                self.lost_if_nonzero(lost, span);
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, lost, span);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, dst1(), span);
            }
            (false, 0) => {
                self.load_word(hi, span);
                self.emit(Op::Xch, dst.clone(), span);
            }
            (false, m @ 1..=13) => {
                let k = self.power_of_two(14 - m);
                self.load_word(hi, span);
                self.emit(Op::Mp, k, span);
                self.emit(Op::Xch, dst.clone(), span);
            }
            (false, n @ -13..=-1) => {
                let k = self.power_of_two(-n);
                self.load_word(hi, span);
                self.emit(Op::Mp, k.clone(), span);
                self.lost_if_nonzero(lost, span);
                self.emit(Op::Lxch, dst.clone(), span);
                if let Some(lo) = lo {
                    self.load_word(lo, span);
                    self.emit(Op::Mp, k, span);
                    self.emit(Op::Ads, dst.clone(), span);
                }
            }
            (false, n @ -27..=-14) if lo.is_some() => {
                self.load_word(hi, span);
                self.lost_if_nonzero(lost, span);
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, lost, span);
            }
            // Every bit is shifted out, either way: the result is zero, and one shifted left was
            // lost unless it was zero.
            _ => {
                if shift < 0 {
                    self.load_word(hi, span);
                    self.lost_if_nonzero(lost, span);
                    if let Some(lo) = lo {
                        self.load_word(lo, span);
                        self.lost_if_nonzero(lost, span);
                    }
                }
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                if to_dp {
                    self.emit(Op::Ts, dst.clone(), span);
                    self.emit(Op::Ts, dst1(), span);
                } else {
                    self.emit(Op::Xch, dst.clone(), span);
                }
            }
        }
    }

    /// With A holding bits a conversion shifts out, goes to `lost` unless they're ±0.
    fn lost_if_nonzero(&mut self, lost: Option<Label>, span: Span) {
        if let Some(lost) = lost {
            let kept = self.local();
            self.emit(Op::Bzf, Operand::Label(kept), span);
            self.emit(Op::Tcf, Operand::Label(lost), span);
            self.place(kept);
        }
    }

    /// Stores `lo` shifted left by `n` (0 to 13) in `dst`, going to `lost` with what's shifted
    /// out, if that's given and nonzero.
    fn shifted_lower(&mut self, lo: Operand, n: i32, dst: &Operand, lost: Option<Label>, span: Span) {
        self.load_word(lo, span);
        if n > 0 {
            let k = self.power_of_two(n);
            self.emit(Op::Mp, k, span);
            self.lost_if_nonzero(lost, span);
            self.emit(Op::Lxch, dst.clone(), span);
        } else {
            self.emit(Op::Xch, dst.clone(), span);
        }
    }

    /// A yield point: `CHANG1` when a job of higher priority is ready, which loses A, L and Q.
    fn yield_here(&mut self, span: Span) {
        self.emit(Op::Ccs, Operand::Runtime(Symbol::Newjob), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Chang1), span);
    }

    fn jump(&mut self, target: BlockId, next: Option<BlockId>, span: Span) {
        self.goto(self.block_label(target), next, span);
    }

    /// `TCF label`, unless it's the block that comes next.
    fn goto(&mut self, label: Label, next: Option<BlockId>, span: Span) {
        if next.map(|b| self.block_label(b)) != Some(label) {
            self.emit(Op::Tcf, Operand::Label(label), span);
        }
    }

    /// Where a branch's edge to `to` jumps: the block, or in verification mode, a trap when range
    /// analysis decided the branch goes the other way.
    fn edge(&mut self, to: BlockId, span: Span) -> Label {
        match self.decided {
            Some(decided) if decided != to => {
                let trap = self.local();
                self.traps.push((trap, to, span));
                trap
            }
            _ => self.block_label(to),
        }
    }

    fn term(&mut self, term: &Terminator, next: Option<BlockId>) {
        match term {
            Terminator::Goto { target, span } => self.jump(*target, next, *span),
            Terminator::Branch { cond, then, else_, span } => match cond {
                Cond::Test(op) => {
                    // false is +0: BZF goes to `else_` on it.
                    self.load(op, *span);
                    let (else_, then) = (self.edge(*else_, *span), self.edge(*then, *span));
                    self.emit(Op::Bzf, Operand::Label(else_), *span);
                    self.goto(then, next, *span);
                }
                Cond::Compare { op, l, r } => self.compare(*op, (l, r), *then, *else_, next, *span),
            },
            Terminator::Return { span, .. } if self.body.kind == BodyKind::Run => {
                // The end of a task's run: its end save publishes what it stored, moves or
                // disarms its entry, and applies its requests.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.items.extend(end_save(Label::Save(self.instance, self.block), *span));
                self.save_routine(self.block);
            }
            Terminator::Return { value, span } => {
                if let Some(value) = value {
                    self.copy(value, self.frame(FrameSlot::ReturnValue), *span);
                }
                self.emit(Op::Qxch, self.frame(FrameSlot::ReturnAddress), *span);
                self.emit(Op::Return, Operand::None, *span);
            }
            Terminator::Done { span }
                if self.reached().requests.any() || self.program.roots.writes(Writer::Job(self.job_index())) =>
            {
                // A save that ends the job, commits its working copies and applies its requests,
                // all or none.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.gotos.push(self.block);
                self.items.extend(save(
                    Label::Save(self.instance, self.block),
                    self.row(),
                    Operand::Runtime(Symbol::Endofjob),
                    *span,
                ));
            }
            Terminator::Done { span } => {
                // The job ends: `ENDOFJOB` writes 0 in its word, so a restart leaves it ended.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.emit(Op::Tcf, Operand::Runtime(Symbol::Endofjob), *span);
            }
            Terminator::GotoState { state, span, .. } => {
                // A checkpoint: the save writes the new state's parameters and makes its entry
                // the job's restart point; then the new state starts.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.gotos.push(self.block);
                let entry = Label::Entry(self.instance_of.of(self.context, *state));
                self.items.extend(save(
                    Label::Save(self.instance, self.block),
                    self.row(),
                    Operand::Label(entry),
                    *span,
                ));
            }
            Terminator::GotoRuntime {
                state: RuntimeState::Abort,
                alarm,
                span,
            } => {
                // The abort path (runtime/abort.agc): under `INHINT`, `ABTSTAGE` stages the alarm
                // and the program it selects, and `ABTGO` sets the path's own word and runs it,
                // which records the alarm once, ends this root and selects the abort program.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.emit(Op::Inhint, Operand::None, *span);
                self.emit(Op::Tc, Operand::Runtime(Symbol::Abtstage), *span);
                self.items.push(Item::Data(Word::from_bits(alarm.get())));
                self.emit(Op::Tcf, Operand::Runtime(Symbol::Abtgo), *span);
            }
            Terminator::GotoRuntime {
                state: RuntimeState::Restart,
                alarm,
                span,
            } => {
                // `BAILOUT` records the code after the call and restarts: it doesn't return.
                self.place(Label::Checkpoint(self.instance, self.block));
                self.emit(Op::Tc, Operand::Runtime(Symbol::Bailout), *span);
                self.items.push(Item::Data(Word::from_bits(alarm.get())));
            }
            Terminator::Exit {
                state,
                site,
                blocks,
                span,
            } => self.exit(*state, site, blocks, next, *span),
            Terminator::Unreachable { .. } => unreachable!("only reachable blocks are lowered"),
        }
    }

    /// The blocks of the sites of `state`'s exit that this context's code makes, in their
    /// numbers' order: the rows of its table ([`Program::sites`]).
    fn exit_sites(&self, state: BodyId, blocks: &[BlockId]) -> Vec<BlockId> {
        self.program
            .sites(self.context, state)
            .iter()
            .map(|site| blocks[site.index()])
            .collect()
    }

    /// `exit`: the `goto` into the arm of the site the pending return `site` names. With one site
    /// in this context, that site's `goto`. With more, one save through a table of the sites'
    /// save routines, `INDEX`ed by the site's number: the routine copies the exit's values into
    /// its arm and commits the arm's entry, and `RESUMEGO` goes to the point it committed. That
    /// costs a word and the routine a site, where a test of the number and a whole checkpoint
    /// each would cost some 20.
    fn exit(&mut self, state: BodyId, site: &mir::Operand, blocks: &[BlockId], next: Option<BlockId>, span: Span) {
        let sites = self.exit_sites(state, blocks);
        match sites[..] {
            [] => {
                // No `goto … then` this root makes enters the state, so its pending return never
                // names a site.
                self.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), span);
                self.items.push(Item::Data(Word::from_bits(ANALYSIS_WRONG)));
                self.end_root(span);
            }
            [only] => self.jump(only, next, span),
            _ => {
                self.place(Label::Checkpoint(self.instance, self.block));
                let table = self.local();
                let row = self.row();
                let site = self.memory(site);
                self.items.extend([
                    insn(Op::Inhint, Operand::None, span),
                    insn(Op::Tc, Operand::Runtime(Symbol::Ownword), span),
                    Item::Data(row.word()),
                    insn(Op::Index, site, span),
                    insn(Op::Caf, Operand::Label(table), span),
                    insn(Op::Tc, Operand::Runtime(Symbol::Save), span),
                    Item::Data(row.word()),
                    insn(Op::Tc, Operand::Runtime(Symbol::Ownword), span),
                    Item::Data(row.word()),
                    insn(Op::Tcf, Operand::Runtime(Symbol::Resumego), span),
                ]);
                self.tables.push(Item::Label(table));
                for b in sites {
                    self.tables.push(Item::Cadr(Label::Save(self.instance, b)));
                    self.gotos.push(b);
                }
            }
        }
    }

    /// The save routine of the `goto` that ends `block`, after the state's code: each argument
    /// goes to its new state's parameter; then the job's resume word gets the restart point of the
    /// new state's entry. It runs under `INHINT`, and again if a restart interrupts it, so it only
    /// copies, from what this state's body left, which nothing changes until the new state starts:
    /// a `goto` to itself reads no parameter it writes (MIR's rule), and copies none as itself.
    ///
    /// Both commit the working copies of the `var`s the job writes.
    ///
    /// A `done`'s save routine, in a job that makes requests or writes a `var`, stops the job
    /// itself: the second `OWNWORD` then ends it. Either routine then applies the requests.
    ///
    /// A task's end save routine commits the working copies of the `var`s the task writes, then
    /// moves its entry to the next due time `TASKNEXT` worked out, or for a one-shot task disarms
    /// it, and applies the requests. `TASKAGN` and `TASKDSRM` write the entry whatever it held, so
    /// a request of the task's own row after them tests what they wrote. It follows the run's end,
    /// inline ([`end_save`]), where the others go after the body's code.
    fn save_routine(&mut self, block: BlockId) {
        let (state, args, span) = match &self.body.blocks[block].term {
            Terminator::GotoState { state, args, span } => (state, args, span),
            Terminator::Done { span } => {
                self.place(Label::Save(self.instance, block));
                self.publish(Writer::Job(self.job_index()), block, *span);
                self.emit(Op::Tc, Operand::Runtime(Symbol::Jobstop), *span);
                self.items.push(Item::Data(self.row().word()));
                self.apply_requests(*span);
                self.emit(Op::Tcf, Operand::Runtime(Symbol::Swreturn), *span);
                return;
            }
            Terminator::Return { span, .. } => {
                let (index, task) = self.task();
                self.place(Label::Save(self.instance, block));
                self.publish(Writer::Task(index), block, *span);
                if task.timer == Timer::T5 {
                    // T5RUPT runs it again, armed as it is.
                } else if task.every.is_some() {
                    self.emit(Op::Dca, Operand::Runtime(Symbol::Tasknxt), *span);
                    self.emit(Op::Tc, Operand::Runtime(Symbol::Taskagn), *span);
                } else {
                    self.emit(Op::Tc, Operand::Runtime(Symbol::Taskdsrm), *span);
                    self.items.push(Item::Data(TaskRow::of(index).word()));
                }
                self.apply_requests(*span);
                let over = match task.timer {
                    Timer::T3 => Symbol::Taskover,
                    Timer::T5 => Symbol::T5over,
                };
                self.items.extend(end_save_end(over, *span));
                return;
            }
            _ => unreachable!("a save routine is a goto's, a done's or a run's end"),
        };
        let (state, span) = (*state, *span);
        self.place(Label::Save(self.instance, block));
        let target = self.instance_of.of(self.context, state);
        let to = |slot| {
            Operand::Slot(SlotRef {
                instance: target,
                slot,
                word: 0,
            })
        };
        for (arg, param) in args.iter().zip(self.mir.bodies[state].saved_params()) {
            let dst = to(FrameSlot::Mir(param));
            let onto_itself = matches!(arg, mir::Operand::Slot(_)) && self.memory(arg) == dst;
            if !onto_itself {
                self.copy(arg, dst, span);
            }
        }
        self.publish(Writer::Job(self.job_index()), block, span);
        let point = self.program.points[&Label::Entry(target)];
        let point = self.pool.get(Words::Single(point.word()));
        self.emit(Op::Caf, point, span);
        self.emit(Op::Ts, Operand::ResumeWord(self.row()), span);
        // After the resume word, so that a job that stops itself stays stopped.
        self.apply_requests(span);
        self.emit(Op::Tcf, Operand::Runtime(Symbol::Swreturn), span);
    }

    /// Branches on `l op r`, two numbers of one type or two `bool`s, going to `then` by the jump
    /// and to `else_` by falling through (or a `TCF`). The difference goes in A, and `BZF` (taken
    /// on ±0) or `BZMF` (taken on ±0 or negative) decides. A keeps the overflow bit, so the
    /// sign is right even when the difference doesn't fit in a word, and `x - x` is −0, which
    /// both take as zero.
    ///
    /// Two `dp`s compare by their upper words, and by their lower words when those are equal:
    /// with agreeing words, a lower word is smaller than one unit of the upper.
    fn compare(
        &mut self,
        op: CmpOp,
        (l, r): (&mir::Operand, &mir::Operand),
        then: BlockId,
        else_: BlockId,
        next: Option<BlockId>,
        span: Span,
    ) {
        // (minuend, subtrahend, instruction, whether its jump goes to `then`)
        let (a, b, branch, to_then) = match op {
            CmpOp::Le => (l, r, Op::Bzmf, true),
            CmpOp::Gt => (l, r, Op::Bzmf, false),
            CmpOp::Ge => (r, l, Op::Bzmf, true),
            CmpOp::Lt => (r, l, Op::Bzmf, false),
            CmpOp::Eq => (l, r, Op::Bzf, true),
            CmpOp::Ne => (l, r, Op::Bzf, false),
        };
        let (taken, fall) = if to_then { (then, else_) } else { (else_, then) };
        let (taken, fall) = (self.edge(taken, span), self.edge(fall, span));
        if self.is_double(a) {
            let lower = self.local();
            let (ah, bh) = (self.word(a, 0), self.word(b, 0));
            self.load_word(ah, span);
            self.subtract_word(bh, span);
            self.emit(Op::Bzf, Operand::Label(lower), span);
            // The upper words differ, so the difference isn't zero.
            if branch == Op::Bzmf {
                self.emit(Op::Bzmf, Operand::Label(taken), span);
            }
            self.emit(Op::Tcf, Operand::Label(fall), span);
            self.place(lower);
        }
        let word = u8::from(self.is_double(a));
        let (aw, bw) = (self.word(a, word), self.word(b, word));
        self.load_word(aw, span);
        self.subtract_word(bw, span);
        self.emit(branch, Operand::Label(taken), span);
        self.goto(fall, next, span);
    }
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use super::*;
    use crate::{Compilation, Options, compile};

    fn compiled(text: &str) -> Compilation {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        c
    }

    /// The frame of the instance named `name`, with its slots as (words, what, name).
    fn frame_of(c: &Compilation, name: &str) -> (Option<CallHeader>, Vec<(u8, &'static str, String)>) {
        let lir = c.lir.as_ref().expect("it lowers");
        let body = lir
            .instances
            .iter()
            .find(|b| c.interner.get(b.name) == name)
            .expect("the body is there");
        let slots = body
            .frame
            .slots
            .iter()
            .map(|slot| match slot.what {
                SlotUse::Param(n) => (slot.words, "param", c.interner.get(n).to_string()),
                SlotUse::Local(n) => (slot.words, "local", c.interner.get(n).to_string()),
                SlotUse::Temp => (slot.words, "temp", String::new()),
            })
            .collect();
        (body.frame.header, slots)
    }

    /// The alarm codes `main`'s code raises, in order, compiled with `verify_analyses` or not.
    fn codes_raised(text: &str, verify_analyses: bool) -> Vec<u16> {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let options = Options {
            verify_analyses,
            ..Options::default()
        };
        let c = compile(sources, entry, options);
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let lir = c.lir.as_ref().expect("it lowers");
        let main = lir
            .instances
            .iter()
            .find(|b| c.interner.get(b.name) == "main")
            .expect("main is lowered");
        let items = &main.items;
        items
            .windows(2)
            .filter_map(|pair| match pair {
                [
                    Item::Insn {
                        operand: Operand::Runtime(Symbol::Chkfail | Symbol::Alarm),
                        ..
                    },
                    Item::Data(code),
                ] => Some(code.bits()),
                _ => None,
            })
            .collect()
    }

    /// Whether the code of the instance named `name` loads a `var`'s working copy from the
    /// `var`, and whether it commits one to it.
    fn copies_var(c: &Compilation, name: &str) -> (bool, bool) {
        let lir = c.lir.as_ref().expect("it lowers");
        let body = lir
            .instances
            .iter()
            .find(|b| c.interner.get(b.name) == name)
            .expect("the body is there");
        let (mut loads, mut commits) = (false, false);
        for item in &body.items {
            if let Item::Insn {
                op,
                operand: Operand::Global { .. },
                ..
            } = item
            {
                let stores = matches!(op, Op::Ts | Op::Xch | Op::Dxch);
                commits |= stores;
                loads |= !stores;
            }
        }
        (loads, commits)
    }

    #[test]
    fn a_temporary_copied_into_a_record_s_field_is_computed_there() {
        // Each field's sum goes straight into the record's temporary, past the other field's
        // computation, and takes no frame words of its own. `y2` is a local: its copy stays.
        let c = compiled(
            "type P = { a: int, b: int };\n\
             sub pair(x: int, y: int) -> P { let y2 = wrap(y + y); return P { a: wrap(x + y), b: y2 }; }\n\
             state main () { if pair(x: 1, y: 2).a != 3 { goto $tests::fail(code: 1); } done; }\n",
        );
        let mir = c.dump(crate::Stage::Mir).expect("it built MIR");
        let pair = &mir[mir.find("sub pair").expect("pair is there")..];
        let pair = &pair[..pair.find("\nbody").unwrap_or(pair.len())];
        assert!(pair.contains("[0] = add.wrap s0, s1"), "{pair}");
        assert!(!pair.contains("[0] = s"), "{pair}");
        let (_, slots) = frame_of(&c, "pair");
        let unused = slots.iter().filter(|(words, what, _)| *words == 0 && *what == "temp").count();
        assert_eq!(unused, 1, "{slots:?}");
    }

    #[test]
    fn a_state_copies_only_the_vars_its_own_code_touches() {
        // `bump` stores to `count` (through `add`): it loads the copy and its save commits it.
        // `pass` doesn't touch it, so does neither. `look` only reads it: it loads the copy, and
        // its save commits nothing.
        let c = compiled(
            "var count: int = 0;\n\
             sub add(n: int) { count = wrap(count + n); }\n\
             job COUNTER (priority: 10) {\n\
                 state start () { goto bump(); }\n\
                 state bump () { add(n: 1); goto pass(); }\n\
                 state pass () { goto look(); }\n\
                 state look () { if count < 3 { goto bump(); } done; }\n\
             }\n\
             state main () { $core::start(COUNTER); done; }\n",
        );
        assert_eq!(copies_var(&c, "COUNTER.bump"), (true, true));
        assert_eq!(copies_var(&c, "COUNTER.pass"), (false, false));
        assert_eq!(copies_var(&c, "COUNTER.look"), (true, false));
        assert_eq!(copies_var(&c, "COUNTER.start"), (false, false));
    }

    /// Each `var` of `c`, by name, and whether it has a working copy.
    fn copied(c: &Compilation) -> Vec<(&str, bool)> {
        let lir = c.lir.as_ref().expect("it lowers");
        lir.globals.iter().map(|g| (c.interner.get(g.name), g.copy)).collect()
    }

    #[test]
    fn a_var_has_a_copy_only_when_a_store_to_it_can_t_wait_for_the_save() {
        // `a`'s store waits for `main`'s save, which commits it, `p` a task's for its end. The
        // others' can't: `b` is read after its store, `c` stored on one path only, `d` in a
        // sub, `e` from a local written after, `f` from a parameter, which a save may write,
        // and `g` read by a sub called after the store.
        let c = compiled(
            "var a: int = 0; var b: int = 0; var c: int = 0; var d: int = 0;\n\
             var e: int = 0; var f: int = 0; var g: int = 0; var p: int = 0;\n\
             sub set_d() { d = 1; }\n\
             sub read_g() -> int { return g; }\n\
             task T (every: 10cs) { sub run() { p = wrap(p + 1); } }\n\
             state main () {\n\
                 a = wrap(a + 1);\n\
                 b = 1;\n\
                 if b == 2 { alarm(0o4001); }\n\
                 set_d();\n\
                 var t: int = 1;\n\
                 e = t;\n\
                 t = 2;\n\
                 g = 1;\n\
                 let r = read_g();\n\
                 $core::arm(T, at: $clock::now() + 10cs);\n\
                 goto next(n: wrap(r + t));\n\
             }\n\
             state next (n: int) { f = n; if n == 3 { c = 1; } done; }\n",
        );
        let copied = copied(&c);
        let has = |name| copied.iter().find(|(n, _)| *n == name).expect("a var").1;
        assert_eq!(
            ["a", "b", "c", "d", "e", "f", "g", "p"].map(has),
            [false, true, true, true, true, true, true, false],
            "{copied:?}"
        );
        // `main` loads no copy of `a`, and its save commits it.
        let lir = c.lir.as_ref().expect("it lowers");
        let main = lir.instances.iter().find(|b| c.interner.get(b.name) == "main").expect("main");
        let a = Operand::Global {
            global: GlobalId::new(0),
            word: 0,
        };
        let uses: Vec<(Op, bool)> = main
            .items
            .iter()
            .scan(false, |in_save, item| {
                if let Item::Label(label) = item {
                    *in_save = matches!(label, Label::Save(..));
                }
                Some((item, *in_save))
            })
            .filter_map(|(item, in_save)| match item {
                Item::Insn { op, operand, .. } if *operand == a => Some((*op, in_save)),
                _ => None,
            })
            .collect();
        assert_eq!(uses, [(Op::Cae, false), (Op::Xch, true)], "{uses:?}");
    }

    #[test]
    fn verification_mode_keeps_what_range_analysis_removed_as_traps() {
        // The add can't overflow, and the `if` never goes into its block.
        let program = "type Tiny = int in 0..7;\n\
                       state main () {\n\
                       \x20   var s: Tiny = 5;\n\
                       \x20   let r: int = s + s;\n\
                       \x20   if s > 7 { alarm(0o4001); }\n\
                       \x20   done;\n\
                       }\n";
        assert_eq!(codes_raised(program, false), []);
        // The add's guard, and the trap on the edge into the `if`'s block. That block is still left
        // out: the trap ends the program instead of going there.
        assert_eq!(codes_raised(program, true), [ANALYSIS_WRONG, ANALYSIS_WRONG]);
    }

    #[test]
    fn a_state_has_no_call_header() {
        let c = compiled("state main () { let a: int = 1; done; }\n");
        let (header, slots) = frame_of(&c, "main");
        assert_eq!(header, None);
        assert_eq!(slots, [(1, "local", "a".to_string())]);
    }

    #[test]
    fn a_sub_returns_as_many_words_as_its_type() {
        let c = compiled(
            "state main () { nothing(); let b: int = one(); done; }\n\
             sub nothing() {}\n\
             sub one() -> int { return 1; }\n",
        );
        assert_eq!(
            frame_of(&c, "nothing").0,
            Some(CallHeader {
                ret_words: 0,
                far: false
            })
        );
        assert_eq!(
            frame_of(&c, "one").0,
            Some(CallHeader {
                ret_words: 1,
                far: false
            })
        );
    }

    #[test]
    fn parameters_come_first_in_order() {
        let c = compiled(
            "state main () { f(x: 1, y: 2); done; }\n\
             sub f(x: int, y: int) { let z: int = x + y; }\n",
        );
        let (_, slots) = frame_of(&c, "f");
        let kinds: Vec<(&str, &str)> = slots.iter().map(|(_, what, name)| (*what, name.as_str())).collect();
        assert_eq!(kinds[..2], [("param", "x"), ("param", "y")]);
        assert!(kinds[2..].contains(&("local", "z")), "{kinds:?}");
        assert!(kinds[2..].iter().all(|(what, _)| *what != "param"), "{kinds:?}");
        assert!(
            slots.iter().all(|(words, ..)| *words == 1),
            "every int is one word: {slots:?}"
        );
    }
}
