//! Roots (proposal jobs-and-scheduler, 3.1): the jobs a program runs. Each has its own row of the
//! job table, its own resume table, and its own copy of every state and sub its code reaches.
//!
//! `MAIN` is a root, and so is each job a root's code names. A name counts wherever a path
//! reaches it, whether or not it ever gets to `$core::start`: that's conservative, giving a job
//! that may never run a row and its code, never the other way round.
//!
//! A handle is a constant, a `let`, a parameter or an argument (E0903), and every value of one
//! comes from a job's name in the same root's code. So the jobs a root's handles can be are the
//! ones its code names, and its saves look at the request words for those rows only.
//!
//! [`check_requests`] is E0904: a save applies stops before starts, so starting and stopping one
//! job before the same save would read as either order and do only one.
//!
//! A module-level `var` has one writer, the root whose code stores to it (E0905, [`Roots::check_writers`]):
//! that root works on a copy of it and its saves publish the copy, so the others see only what a
//! save has committed (proposal jobs-and-scheduler, 4.1).

use std::collections::{BTreeMap, BTreeSet, HashMap};

use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    analysis::ranges::Facts,
    hir::{GlobalId, JobId, Request},
    mir::{BlockId, Body, BodyId, BodyKind, Const, Mir, Operand, Stmt, Terminator},
    symbol::Interner,
};

/// The roots of a program, `MAIN` first.
pub struct Roots {
    /// `MAIN`, then the others in the order they're declared: root `i` has row `i + 1`.
    pub jobs: Vec<JobId>,
    /// Each root's bodies: those its code reaches from its job's start, in body order.
    pub bodies: Vec<Vec<BodyId>>,
    /// The roots each root's code names, by index into `jobs`, in order.
    pub named: Vec<Vec<usize>>,
    /// What each root's code requests.
    pub requests: Vec<Requests>,
    /// The module-level `var`s each root's code stores to, each with its first store.
    pub stores: Vec<BTreeMap<GlobalId, Span>>,
}

/// Which requests a root's code makes.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Requests {
    pub start: bool,
    pub stop: bool,
}

impl Requests {
    #[must_use]
    pub fn any(self) -> bool {
        self.start || self.stop
    }

    fn of(&mut self, request: Request) -> &mut bool {
        match request {
            Request::Start => &mut self.start,
            Request::Stop => &mut self.stop,
        }
    }
}

/// What one job's code reaches.
struct Reach {
    bodies: BTreeSet<BodyId>,
    named: BTreeSet<JobId>,
    requests: Requests,
    stores: BTreeMap<GlobalId, Span>,
}

fn reach(mir: &Mir, facts: &Facts, start: BodyId) -> Reach {
    let mut r = Reach {
        bodies: BTreeSet::new(),
        named: BTreeSet::new(),
        requests: Requests::default(),
        stores: BTreeMap::new(),
    };
    // An `exit` goes to the arm of every site of its state, but in this root only to those of
    // the `goto … then`s its code reaches: an arm waits here until its caller is reached.
    let mut arms: Vec<BodyId> = Vec::new();
    let mut stack = vec![start];
    loop {
        while let Some(id) = stack.pop() {
            if let Some(caller) = mir.bodies[id].arm_of
                && !r.bodies.contains(&mir.body_of[caller])
            {
                arms.push(id);
                continue;
            }
            if !r.bodies.insert(id) {
                continue;
            }
            for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
                if !facts.live(id, block) {
                    continue;
                }
                for stmt in &b.stmts {
                    match stmt {
                        Stmt::Call { callee, .. } => stack.push(*callee),
                        Stmt::Request { request, .. } => *r.requests.of(*request) = true,
                        Stmt::StoreGlobal { global, span, .. } => {
                            r.stores.entry(*global).or_insert(*span);
                        }
                        _ => {}
                    }
                }
                if let Terminator::GotoState { state, .. } = b.term {
                    stack.push(state);
                }
                for op in b.operands() {
                    if let Operand::Const(Const::Job(job)) = op {
                        r.named.insert(job);
                    }
                }
            }
        }
        let (ready, waiting): (Vec<BodyId>, Vec<BodyId>) = arms
            .drain(..)
            .partition(|&arm| mir.bodies[arm].arm_of.is_some_and(|c| r.bodies.contains(&mir.body_of[c])));
        arms = waiting;
        if ready.is_empty() {
            return r;
        }
        stack = ready;
    }
}

impl Roots {
    #[must_use]
    pub fn find(mir: &Mir, facts: &Facts) -> Roots {
        let mut reached: HashMap<JobId, Reach> = HashMap::new();
        let mut work = vec![mir.main];
        while let Some(job) = work.pop() {
            if reached.contains_key(&job) {
                continue;
            }
            let r = reach(mir, facts, mir.jobs[job].start);
            work.extend(r.named.iter().copied());
            reached.insert(job, r);
        }
        let mut others: Vec<JobId> = reached.keys().copied().filter(|&j| j != mir.main).collect();
        others.sort();
        let jobs: Vec<JobId> = std::iter::once(mir.main).chain(others).collect();
        let index: HashMap<JobId, usize> = jobs.iter().enumerate().map(|(i, &j)| (j, i)).collect();
        let r = |job: &JobId| &reached[job];
        Roots {
            bodies: jobs.iter().map(|j| r(j).bodies.iter().copied().collect()).collect(),
            named: jobs.iter().map(|j| r(j).named.iter().map(|n| index[n]).collect()).collect(),
            requests: jobs.iter().map(|j| r(j).requests).collect(),
            stores: jobs.iter().map(|j| r(j).stores.clone()).collect(),
            jobs,
        }
    }

    /// The root that stores to `global`, if one does: [`Roots::check_writers`] has kept it to
    /// one.
    #[must_use]
    pub fn writer(&self, global: GlobalId) -> Option<usize> {
        self.stores.iter().position(|stores| stores.contains_key(&global))
    }

    /// Whether root `root` stores to any module-level `var`, so that its saves publish them.
    #[must_use]
    pub fn writes(&self, root: usize) -> bool {
        !self.stores[root].is_empty()
    }

    /// Reports each module-level `var` that the code of two roots stores to (E0905).
    pub fn check_writers(&self, mir: &Mir, interner: &Interner, diagnostics: &mut Diagnostics) {
        for (g, global) in mir.globals.iter_enumerated() {
            let mut writers = self.stores.iter().enumerate().filter_map(|(i, s)| Some((i, *s.get(&g)?)));
            let (Some((first, at)), Some((second, again))) = (writers.next(), writers.next()) else {
                continue;
            };
            let name = interner.get(global.name);
            let job = |i: usize| interner.get(mir.jobs[self.jobs[i]].name);
            diagnostics.emit(
                Diagnostic::error(
                    Code::TwoWriters,
                    format!("`{name}` is stored to by both `{}` and `{}`", job(first), job(second)),
                    again,
                    format!("`{}` stores to it here", job(second)),
                )
                .with_secondary(at, format!("`{}` stores to it here", job(first)))
                .with_secondary(global.span, format!("`{name}` is declared here"))
                .with_note("a module-level `var` has one writer: the others read what its saves commit")
                .with_help(format!("let one job store to `{name}`: the others can read it")),
            );
        }
    }

    /// The root `job` is, if it's one.
    #[must_use]
    pub fn index(&self, job: JobId) -> Option<usize> {
        self.jobs.iter().position(|&j| j == job)
    }
}

/// The requests of named jobs a body may make, each with where it's made first.
type Made = BTreeMap<(Request, JobId), Span>;

/// Reports each job that a state may both start and stop by name before one save (E0904). A
/// call counts as every request its sub may make.
pub fn check_requests(mir: &Mir, facts: &Facts, interner: &Interner, diagnostics: &mut Diagnostics) {
    // What each sub may request, wherever it's called: no recursion, so this ends.
    let mut subs: IndexVec<BodyId, Made> = mir.bodies.iter().map(|_| Made::new()).collect();
    let mut changed = true;
    while changed {
        changed = false;
        for (id, body) in mir.bodies.iter_enumerated() {
            if body.kind != BodyKind::Sub {
                continue;
            }
            let mut made = Made::new();
            for (block, b) in body.blocks.iter_enumerated() {
                if facts.live(id, block) {
                    for stmt in &b.stmts {
                        add(&mut made, stmt, &subs);
                    }
                }
            }
            if made.len() != subs[id].len() {
                subs[id] = made;
                changed = true;
            }
        }
    }
    for (id, body) in mir.bodies.iter_enumerated() {
        if body.kind == BodyKind::State {
            check_state(mir, facts, id, body, &subs, interner, diagnostics);
        }
    }
}

fn add(made: &mut Made, stmt: &Stmt, subs: &IndexVec<BodyId, Made>) {
    match stmt {
        Stmt::Request {
            request,
            job: Operand::Const(Const::Job(job)),
            span,
        } => {
            made.entry((*request, *job)).or_insert(*span);
        }
        Stmt::Call { callee, span, .. } => {
            for &key in subs[*callee].keys() {
                made.entry(key).or_insert(*span);
            }
        }
        _ => {}
    }
}

fn check_state(
    mir: &Mir,
    facts: &Facts,
    id: BodyId,
    body: &Body,
    subs: &IndexVec<BodyId, Made>,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) {
    // What may have been requested by the start of each block, since the state's entry.
    let mut entry: IndexVec<BlockId, Option<Made>> = body.blocks.iter().map(|_| None).collect();
    entry[BlockId::new(0)] = Some(Made::new());
    let mut work = vec![BlockId::new(0)];
    let mut reported = BTreeSet::new();
    while let Some(block) = work.pop() {
        let mut made = entry[block].clone().expect("a block on the list has an entry");
        let b = &body.blocks[block];
        for stmt in &b.stmts {
            add(&mut made, stmt, subs);
        }
        if matches!(b.term, Terminator::GotoState { .. } | Terminator::Done { .. }) {
            for (&(request, job), &stop) in &made {
                if request == Request::Stop
                    && let Some(&start) = made.get(&(Request::Start, job))
                    && reported.insert(job)
                {
                    diagnostics.emit(start_and_stop(mir, interner, job, start, stop, b.term.span()));
                }
            }
        }
        let next = match facts.decided(id, block) {
            Some(only) => vec![only],
            None => b.term.successors(),
        };
        for to in next {
            let first = entry[to].is_none();
            let known = entry[to].get_or_insert_with(Made::new);
            let before = known.len();
            for (&key, &span) in &made {
                known.entry(key).or_insert(span);
            }
            if first || known.len() != before {
                work.push(to);
            }
        }
    }
}

fn start_and_stop(mir: &Mir, interner: &Interner, job: JobId, start: Span, stop: Span, save: Span) -> Diagnostic {
    let name = interner.get(mir.jobs[job].name);
    Diagnostic::error(
        Code::StartAndStop,
        format!("`{name}` may be both started and stopped before one save"),
        stop,
        "stopped here",
    )
    .with_secondary(start, "and started here")
    .with_secondary(save, "before this save, which would apply both")
    .with_note("a save applies its stops before its starts, so the job would only start")
    .with_help("start it in one state and stop it in another, so that each save does one")
}
