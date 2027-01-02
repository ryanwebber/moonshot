//! Emit: prints LIR, placed by the layout, as yaYUL assembly inside the program template, which
//! includes the runtime.

use std::{collections::HashMap, fmt::Write};

use agc::{Op, arith::Words};
use syntax::{SourceMap, Span, index::Idx};

use crate::{
    analysis::wcet::{At, MarkId, Timing},
    banks::{Bank, Placement, Unit},
    hir::{Downlisted, GlobalId},
    interface::{Fill, interface},
    layout::{FRAMES, Layout, TASK_WORDS, pool_label, pool_label_of},
    lir::{
        self, Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, Requested, Row, SlotUse, Staging, TaskRow, Writer,
        words_text,
    },
    mir::BodyKind,
    symbol::Interner,
};

/// Each of `timing`'s marks is an `EQUALS` of its instruction's place, which takes no words.
#[must_use]
pub fn emit(
    lir: &Lir,
    layout: &Layout,
    placement: &Placement,
    sources: &SourceMap,
    interner: &Interner,
    timing: Option<&Timing>,
) -> String {
    let marks: HashMap<At, MarkId> = timing
        .iter()
        .flat_map(|t| t.marks.iter_enumerated())
        .map(|(id, m)| (m.at, id))
        .collect();
    let e = Emitter {
        lir,
        layout,
        sources,
        marks: &marks,
        bank: 0o03,
    };
    // Every workspace's words are in one pool: each part's comment says where.
    let mut data = String::new();
    let words = layout.frames.words as usize;
    data.push('\n');
    if words == 0 {
        line(&mut data, Some(FRAMES), "EQUALS\t\t# EVERY WORKSPACE: NONE");
    } else {
        line(
            &mut data,
            Some(FRAMES),
            &format!("{}\t\t# EVERY WORKSPACE: {words} WORDS", erase(words)),
        );
    }
    for (id, body) in lir.instances.iter_enumerated() {
        let what = match body.kind {
            BodyKind::State => "STATE",
            BodyKind::Sub => "SUB",
            BodyKind::Run => "RUN",
        };
        let place = sources.location(body.span);

        data.push('\n');
        let start = data.len();
        let _ = write!(data, "# WORKSPACE :: {what} {} ({place})", interner.get(body.name));
        end_line(&mut data, start);
        let ws = &layout.frames.workspaces[id];
        for &(slot, at, words) in &ws.parts {
            let what = match slot {
                FrameSlot::ReturnAddress if body.frame.header.is_some_and(|h| h.far) => "RETURN BANK AND ADDRESS".to_string(),
                FrameSlot::ReturnAddress => "RETURN ADDRESS".to_string(),
                FrameSlot::ReturnValue => "RETURN VALUE".to_string(),
                FrameSlot::Mir(s) => slot_text(body.frame.slots[s].what, interner),
                FrameSlot::Scratch => "SCRATCH".to_string(),
            };
            // A part of no words is an arm's parameter, read in place from its caller's workspace, or a
            // sub's read by reference.
            let text = match words {
                0 => format!("# {what}, READ IN PLACE"),
                1 => format!("# {what}: {}", address(&ws.pool(), at as usize)),
                n => format!("# {what}: {}, {n} WORDS", address(&ws.pool(), at as usize)),
            };
            line(&mut data, None, &text);
        }
    }

    // The switched banks' pools (proposal memory, 4.6): code reaches each at 01400 with EBANK set.
    for (&bank, &words) in &layout.frames.switched {
        let &(_, at, _) = agc::runtime::SWITCHED_ERASABLE
            .iter()
            .find(|&&(b, _, _)| b == bank)
            .expect("a switched bank");
        data.push('\n');
        line(&mut data, None, &format!("SETLOC\t{at:o}"));
        let pool = pool_label_of(Some(bank));
        if words == 0 {
            line(&mut data, Some(&pool), &format!("EQUALS\t\t# E{bank}'S WORKSPACES: NONE"));
        } else {
            line(
                &mut data,
                Some(&pool),
                &format!("{}\t\t# E{bank}'S WORKSPACES: {words} WORDS", erase(words as usize)),
            );
        }
    }

    // Each job's words, in its row's place, and its rows in the tables.
    let mut job_words = String::new();
    let mut job_tables = String::new();
    let n = lir.jobs.len();
    line(&mut job_words, Some("JWORD"), &erase(n));
    for job in &lir.jobs {
        let offset = match job.row.number() - 1 {
            0 => String::new(),
            k => format!(" +{k}D"),
        };
        line(&mut job_words, Some(&resume_word(job.row)), &format!("EQUALS\tJWORD{offset}"));
    }
    line(&mut job_words, Some("JSAVE"), &erase(n + 1));
    line(&mut job_words, Some("JCOUNT"), &erase(n));
    for job in &lir.jobs {
        let row = job.row.number();
        line(
            &mut job_words,
            Some(&format!("SLOT{row:04}")),
            &format!(
                "{}\t\t# {}'S SLOT",
                erase(lir.slot_words(job.row) as usize),
                interner.get(job.name)
            ),
        );
    }
    for task in &lir.tasks {
        line(
            &mut job_words,
            Some(&task_entry(task.row)),
            &format!(
                "{}\t\t# {}'S TIMER ENTRY",
                erase(TASK_WORDS as usize),
                interner.get(task.name)
            ),
        );
    }
    // The select's row masks (runtime/sched/select.agc).
    let nselw = lir.select_words();
    line(
        &mut job_words,
        Some("SELTODO"),
        &format!("{}\t\t# ROWS A SELECT HAS STILL TO STEP", erase(nselw)),
    );
    line(
        &mut job_words,
        Some("SELSTOP"),
        &format!("{}\t\t# ROWS TO STOP FIRST", erase(nselw)),
    );
    line(
        &mut job_words,
        Some("RDYW"),
        "ERASE\t\t# THE READY JOB ROWS, A BIT EACH BY RANK",
    );
    // What each context stages for its saves.
    let contexts = lir
        .jobs
        .iter()
        .map(|job| (Context::Job(job.row), &job.staging, format!("{}'S", interner.get(job.name))))
        .chain((!lir.tasks.is_empty()).then(|| (Context::Interrupt, &lir.interrupt, "THE TASKS'".to_owned())));
    for (context, staging, whose) in contexts {
        staging_words(&mut job_words, lir, context, staging, &whose);
    }
    // Each module-level `var`, and its writer's working copy. The pad vars are first in the
    // program's erasable, where `Lir::pad_address` says.
    let mut pad_words = String::new();
    for (g, global) in lir.globals.iter_enumerated().filter(|(_, g)| g.words > 0) {
        let name = interner.get(global.name);
        let words = usize::from(global.words);
        let (out, what) = if global.pad.is_some() {
            (&mut pad_words, "PAD")
        } else {
            (&mut job_words, "VAR")
        };
        line(out, Some(&global_words(g)), &format!("{}\t\t# {what} {name}", erase(words)));
        if global.copy {
            let name_of = |writer: &Writer| {
                match *writer {
                    Writer::Job(row) => lir.jobs.iter().find(|job| job.row == row).map(|job| job.name),
                    Writer::Task(row) => lir.tasks.iter().find(|task| task.row == row).map(|task| task.name),
                }
                .map_or("ITS WRITER", |name| interner.get(name))
            };
            let writer = global.writers.iter().map(name_of).collect::<Vec<_>>().join(" AND ");
            line(
                &mut job_words,
                Some(&working_copy(g)),
                &format!("{}\t\t# {writer}'S COPY OF {name}", erase(words)),
            );
        }
    }
    // The row KEYRUPT1 and T4RUPT start for pinball's work (runtime/pinball/pinball.agc).
    line(
        &mut job_tables,
        Some("DSKYROW"),
        &format!("DEC\t{}\t\t# DSKY'S ROW", Row::DSKY.number()),
    );
    line(&mut job_tables, Some("JOBTAB"), "EQUALS");
    for job in &lir.jobs {
        let row = job.row.number();
        let name = interner.get(job.name);
        line(&mut job_tables, None, &format!("ADRES\tSLOT{row:04}\t# ROW {row}: {name}"));
        line(&mut job_tables, None, &format!("DEC\t{}", job.resume.count()));
        line(&mut job_tables, None, &format!("CADR\tR{row:04}"));
        line(&mut job_tables, None, &format!("DEC\t{}", lir.slot_words(job.row)));
    }
    // Each row's ready bit, by its rank (Lir::ranks), and the dispatch's table of the row for each
    // bit (ready_table).
    let ranks = lir.ranks();
    let rank_of = |row: Row| ranks.iter().position(|&r| r == row).expect("every row has a rank");
    for job in &lir.jobs {
        let first = (job.row == Row::MAIN).then_some("RDYMASK");
        let rank = rank_of(job.row);
        line(
            &mut job_tables,
            first,
            &format!(
                "OCT\t{:05o}\t\t# ROW {}: PRIORITY {}, RANK {rank}",
                1 << rank,
                job.row.number(),
                job.priority
            ),
        );
    }
    // Each row's `on_error`, for CHKFAIL: 0 abort, 1 continue, 2 restart.
    for job in &lir.jobs {
        let first = (job.row == Row::MAIN).then_some("JOBPOL");
        line(
            &mut job_tables,
            first,
            &format!(
                "DEC\t{}\t\t# ROW {}: {}",
                job.on_error.policy(),
                job.row.number(),
                job.on_error.name().to_uppercase()
            ),
        );
    }
    // Each task's row: where T3RUPT enters it, and its timer entry. Then its `on_error`, for
    // CHKFAIL: 0 abort, 1 continue.
    let mut task_tables = String::new();
    for task in &lir.tasks {
        let first = (task.row.number() == 1).then_some("TASKTAB");
        line(
            &mut task_tables,
            first,
            &format!(
                "2CADR\t{}\t# TASK ROW {}: {}",
                e.label(&Label::Entry(task.run)),
                task.row.number(),
                interner.get(task.name)
            ),
        );
        line(&mut task_tables, None, &format!("ADRES\t{}", task_entry(task.row)));
    }
    for task in &lir.tasks {
        let first = (task.row.number() == 1).then_some("TASKPOL");
        line(
            &mut task_tables,
            first,
            &format!(
                "DEC\t{}\t\t# TASK ROW {}: {}",
                task.on_error.policy(),
                task.row.number(),
                task.on_error.name().to_uppercase()
            ),
        );
    }
    if lir.tasks.is_empty() {
        line(&mut task_tables, Some("TASKTAB"), "EQUALS");
        line(&mut task_tables, Some("TASKPOL"), "EQUALS");
    }
    // T5RUPT's round (runtime/adapted/t5disp.agc): the first T5 task's row, past every row with
    // none; the slots less one, -1 with none; and by slot, from the last run's, what T5DISP sets
    // TIME5 to, the wait to the next slot before TIME5 overflows, or 100 ms with none.
    let t5 = lir.t5_tasks();
    let round = lir.t5_round();
    let first = t5
        .first()
        .map_or(lir.tasks.len() + 1, |&t| usize::from(lir.tasks[t].row.number()));
    line(&mut task_tables, Some("T5ROW"), &format!("DEC\t{first}"));
    line(
        &mut task_tables,
        Some("T5LAST"),
        &format!("DEC\t{}", i64::try_from(round.len()).expect("few tasks") - 1),
    );
    let sets = if round.is_empty() {
        vec![10]
    } else {
        round.iter().rev().copied().collect()
    };
    for (k, cs) in sets.iter().enumerate() {
        line(
            &mut task_tables,
            (k == 0).then_some("T5SET"),
            &format!("OCT\t{:05o}\t\t# {cs} CS", 0o40000 - cs),
        );
    }
    job_tables.push_str(&task_tables);
    program_tables(&mut job_tables, lir, interner);
    downlist_stubs(&mut job_tables, &lir.downlist);
    let mut code = String::new();
    for bank in &placement.banks {
        let e = Emitter { bank: bank.bank, ..e };
        code.push('\n');
        line(&mut code, None, &format!("BANK\t{:02o}", bank.bank));
        line(&mut code, None, "COUNT*\t$$/PROG");
        for unit in &bank.units {
            e.unit(&mut code, *unit, interner);
        }
        e.bank_pools(&mut code, bank);
    }

    format!(
        include_str!("program.agc.in"),
        njobs = n,
        ntasks = lir.tasks.len(),
        nprogs = lir.programs.len(),
        nselw = lir.select_words(),
        ready_table = ready_table(&ranks.iter().map(|r| r.number()).collect::<Vec<_>>()),
        downlist = downlist(&lir.downlist),
        pad_words = pad_words,
        test_words = test_words(lir.test_words()),
        job_words = job_words,
        data = data,
        job_tables = job_tables,
        code = code,
        vagree = if lir.calls_vagree() { VAGREE } else { "" },
        spsin = if lir.calls_spsin() { SPSIN } else { "" },
        spsin_erasable = if lir.calls_spsin() { SPSIN_ERASABLE } else { "" },
    )
}

/// `WINROW`, the dispatch's table in bank 42 (runtime/sched/sched.agc): 16 words, the row of the
/// ready bit whose window of `CHJMULT` is the word's place, 0 for none. `ranks` holds the rows'
/// numbers, highest priority first: at most [`READY_BITS`], the bits of a word besides its sign
/// (E0920 refuses a 15th job).
#[must_use]
pub fn ready_table(ranks: &[u16]) -> String {
    assert!(ranks.len() <= READY_BITS, "E0920 keeps a program to {READY_BITS} jobs");
    let mut rows = [0; READY_TABLE_WORDS as usize];
    for (bit, row) in ranks.iter().enumerate() {
        rows[usize::from(ready_window(bit))] = *row;
    }
    let mut table = String::new();
    for (window, row) in rows.iter().enumerate() {
        let first = (window == 0).then_some("WINROW");
        line(&mut table, first, &format!("DEC\t{row}\t\t# WINDOW {window}"));
    }
    table
}

/// The ready word's bits, a job row each.
pub const READY_BITS: usize = 14;

/// The words of bank 42 [`ready_table`] takes.
pub const READY_TABLE_WORDS: u32 = 16;

/// The dispatch's `CHJMULT`: for each bit `j` of the ready word, 0 to 13, bits 14 to 17 of
/// `2^j × READY_MULT` differ.
pub const READY_MULT: u32 = 9912;

/// The window of `READY_MULT` the dispatch finds for ready bit `bit`: bits 14 to 17 of
/// `2^bit × READY_MULT`.
#[must_use]
pub fn ready_window(bit: usize) -> u8 {
    u8::try_from(((READY_MULT << bit) >> 14) & 0o17).expect("four bits")
}

/// The test words `used` says the program's code names, each by the label the harness reads.
pub fn test_words(used: crate::lir::TestWords) -> String {
    let mut out = String::new();
    if used.assrtval {
        line(
            &mut out,
            Some(agc::runtime::ASSRTVAL),
            "ERASE\t\t# $TESTS::EXIT_WITH'S VALUE.",
        );
    }
    for n in 0..used.slots {
        let what = if n == 0 {
            "\t\t# WHAT $TESTS::SET_RAW WRITES, A LABEL A WORD."
        } else {
            ""
        };
        line(&mut out, Some(&format!("TESTW{n}")), &format!("ERASE{what}"));
    }
    if used.end {
        let [end, code] = agc::runtime::TEST_END_WORDS;
        line(&mut out, Some(end), "ERASE\t\t# HOW $TESTS::PASS OR $TESTS::FAIL ENDED IT,");
        line(&mut out, Some(code), "ERASE\t\t# AND FAIL'S CODE.");
    }
    out
}

/// The program table, which `SELECTP` and the abort read (runtime/sched/select.agc), a word a
/// program row from `P00`'s: `PROGNUM` what PROG shows, `PROGBIT` its bit of the membership masks,
/// `PROGABT` the row an abort selects plus one, or 0 to keep the selection. Then a membership mask
/// a job row, `JOBPRGS`, and a task row, `TASKPRGS`, 0 for one in no program; and whether each task
/// is periodic, `TASKPER`, which a select arms.
fn program_tables(out: &mut String, lir: &Lir, interner: &Interner) {
    let mut jobs = vec![0u16; lir.jobs.len()];
    let mut tasks = vec![0u16; lir.tasks.len()];
    for program in &lir.programs {
        for row in &program.jobs {
            jobs[row.number() as usize - 1] |= program.row.bit();
        }
        for row in &program.tasks {
            tasks[row.number() as usize - 1] |= program.row.bit();
        }
    }
    type Column = fn(&lir::Program) -> String;
    let columns: [(&str, Column); 3] = [
        ("PROGNUM", |p| format!("DEC\t{}", p.number)),
        ("PROGBIT", |p| format!("OCT\t{:05o}", p.row.bit())),
        ("PROGABT", |p| {
            if p.is_abort {
                "DEC\t0".to_string()
            } else {
                format!("DEC\t{}", p.abort.index() + 1)
            }
        }),
    ];
    for (label, word) in columns {
        for program in &lir.programs {
            let first = (program.row == lir::ProgramRow::IDLE).then_some(label);
            let name = interner.get(program.name);
            line(
                out,
                first,
                &format!("{}\t\t# {}: {name}", word(program), program.row.to_string().to_uppercase()),
            );
        }
    }
    for (label, masks) in [("JOBPRGS", &jobs), ("TASKPRGS", &tasks)] {
        if masks.is_empty() {
            line(out, Some(label), "EQUALS");
        }
        for (i, mask) in masks.iter().enumerate() {
            line(out, (i == 0).then_some(label), &format!("OCT\t{mask:05o}\t\t# ROW {}", i + 1));
        }
    }
    // The select's masks, a bit a row: job row N is R = N - 1, task row M is R = NJOBS + M - 1, in
    // word R / 14 at BIT(14 - R MOD 14). SELALL holds the rows some program lists, less the T5
    // tasks', which the select steps at once (runtime/adapted/t5disp.agc, T5SEL); LISTED, a block
    // of NSELW words a program, those each lists.
    let nselw = lir.select_words();
    let mask = |jobs: &[lir::Row], tasks: &[lir::TaskRow]| {
        let mut words = vec![0u16; nselw];
        let rows = jobs.iter().map(|row| row.number() as usize - 1);
        let rows = rows.chain(tasks.iter().map(|row| lir.jobs.len() + row.number() as usize - 1));
        for r in rows {
            words[r / 14] |= 1 << (13 - r % 14);
        }
        words
    };
    let all = lir.programs.iter().fold(vec![0u16; nselw], |all, p| {
        let tasks: Vec<_> = p.tasks.iter().copied().filter(|&row| !lir.is_t5(row)).collect();
        all.iter().zip(mask(&p.jobs, &tasks)).map(|(a, b)| a | b).collect()
    });
    for (i, word) in all.iter().enumerate() {
        line(out, (i == 0).then_some("SELALL"), &format!("OCT\t{word:05o}"));
    }
    for program in &lir.programs {
        for (i, word) in mask(&program.jobs, &program.tasks).iter().enumerate() {
            let first = (program.row == lir::ProgramRow::IDLE && i == 0).then_some("LISTED");
            let row = program.row.to_string().to_uppercase();
            line(out, first, &format!("OCT\t{word:05o}\t\t# {row}, WORD {i}"));
        }
    }
    if lir.tasks.is_empty() {
        line(out, Some("TASKPER"), "EQUALS");
    }
    for task in &lir.tasks {
        let first = (task.row.number() == 1).then_some("TASKPER");
        let periodic = u16::from(task.every.is_some());
        line(out, first, &format!("DEC\t{periodic}\t\t# TASK ROW {}", task.row.number()));
    }
}

/// `ERASE` for `words` words: `ERASE +N` reserves N + 1.
fn erase(words: usize) -> String {
    match words {
        1 => "ERASE".to_string(),
        n => format!("ERASE\t+{}D", n - 1),
    }
}

/// The name of a job's resume word: `Jnnnn` for row nnnn.
fn resume_word(row: Row) -> String {
    format!("J{:04}", row.number())
}

/// `DNSnnn` for each downlist slot `extern downlist` names, which DNTAB (downlink.agc) has as
/// `GENADR DNSnnn`: the address of the slot's pair plus one, in a `var` that `filled` puts there,
/// the address of its [`WordSlot::Stub`] plus one, or 0, which sends zeros. A `var`'s words are
/// committed ones, so DOWNRUPT never reads a pair half written: only a save, under `INHINT`,
/// writes them, or a task, which nothing interrupts.
///
/// DNDATA reads the pair with no E bank, so it must lie below `01400`: every `var` is in the
/// program's unswitched erasable, which E0818 keeps it to. It tells a stub from a pair by bit 12
/// of the address, which no erasable address has and every bank 03 one does.
#[must_use]
pub fn downlist(filled: &[Downlisted]) -> String {
    const _: () = assert!(agc::runtime::PROGRAM_ERASABLE.end <= 0o1400, "DNDATA reads below 01400 only");
    let mut lines = Vec::new();
    for slot in interface().downlist() {
        let Fill::Pairs(pairs) = slot.fill else { continue };
        for pair in 0..pairs {
            let what = if pair == 0 {
                slot.name.clone()
            } else {
                format!("{} +{}", slot.name, 2 * pair)
            };
            let value = match filled.iter().find(|d| d.slot == slot.slot) {
                Some(d) => address(&global_words(d.global), (d.offset + 2 * pair + 1) as usize),
                None => "0".to_string(),
            };
            lines.push((slot.slot + pair, value, what));
        }
    }
    for (slot, names, read) in word_slots(filled) {
        let value = match read {
            WordSlot::Zeros => "0".to_string(),
            WordSlot::Pair(pair) => pair,
            WordSlot::Stub(..) => format!("{} +1", stub_label(slot)),
        };
        lines.push((slot, value, names));
    }
    lines.sort_by_key(|&(slot, ..)| slot);
    let mut out = String::new();
    for (slot, value, what) in lines {
        line(
            &mut out,
            Some(&format!("DNS{slot:03}")),
            &format!("EQUALS\t{value}\t\t# {what}"),
        );
    }
    out
}

/// How DOWNRUPT reads a slot that packs two single words (`extern downlist`'s `word: 1` and
/// `word: 2`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WordSlot {
    /// Neither word is filled: zeros.
    Zeros,
    /// A pair, at this address plus one: the two words are one `var`'s, one after the other, or
    /// the second is one Luminary sends as garbage, and so is the word after the first.
    Pair(String),
    /// Anything else: `DNWnnn`, a stub in bank 03 that writes each word to its channel, from these
    /// addresses, `ZERO` for a word the program leaves empty ([`downlist_stubs`]).
    Stub(String, String),
}

/// The words of bank 03 a program's downlist stubs take ([`downlist_stubs`]).
pub const STUB_WORDS: u32 = 5;

/// Each slot that packs two single words, in slot order, with its words' names and how
/// DOWNRUPT reads it.
#[must_use]
pub fn word_slots(filled: &[Downlisted]) -> Vec<(u32, String, WordSlot)> {
    let slots = interface().downlist();
    let mut numbers: Vec<u32> = slots
        .iter()
        .filter(|s| matches!(s.fill, Fill::Word(_)))
        .map(|s| s.slot)
        .collect();
    numbers.dedup();
    numbers
        .into_iter()
        .map(|number| {
            let named = |word| slots.iter().find(|s| s.slot == number && s.fill == Fill::Word(word));
            let place = |word| {
                filled
                    .iter()
                    .find(|d| d.slot == number && d.fill == Fill::Word(word))
                    .map(|d| (d.global, d.offset))
            };
            let names = [1, 2]
                .iter()
                .filter_map(|&w| named(w).map(|s| s.name.clone()))
                .collect::<Vec<_>>()
                .join(", ");
            let read = match (place(1), place(2)) {
                (None, None) => WordSlot::Zeros,
                (Some((g, o)), second) if second == Some((g, o + 1)) || (second.is_none() && named(2).is_none()) => {
                    WordSlot::Pair(address(&global_words(g), (o + 1) as usize))
                }
                (first, second) => {
                    let word = |p: Option<(GlobalId, u32)>| {
                        p.map_or_else(|| "ZERO".to_string(), |(g, o)| address(&global_words(g), o as usize))
                    };
                    WordSlot::Stub(word(first), word(second))
                }
            };
            (number, names, read)
        })
        .collect()
}

/// `DNWnnn`, slot nnn's stub.
fn stub_label(slot: u32) -> String {
    format!("DNW{slot:03}")
}

/// The stubs in bank 03 for the slots whose two words DOWNRUPT reads apart ([`WordSlot::Stub`]).
/// DNDATA jumps to one with `INDEX L` / `TCF 0`, in bank 01, and it writes the first word to
/// channel 34 itself, then goes on at DNSEND2 to write the second to 35: as long as the channels'
/// pairs take, so DOWNRUPT's longest run is as before.
fn downlist_stubs(out: &mut String, filled: &[Downlisted]) {
    for (slot, names, read) in word_slots(filled) {
        let WordSlot::Stub(first, second) = read else { continue };
        line(out, Some(&stub_label(slot)), &format!("CA\t{first}\t\t# {names}"));
        line(out, None, "EXTEND");
        line(out, None, "WRITE\tDNTM1");
        line(out, None, &format!("CA\t{second}"));
        line(out, None, "TCF\tDNSEND2");
    }
}

/// What runtime/downlist-none.agc has before [`downlist`]'s lines for no `downlist` block.
#[cfg(test)]
const DOWNLIST_NONE_HEADER: &str = "# Filename:\tdownlist-none.agc\n\
# Purpose:\tThe DNSNNN symbols of a program that fills none of the downlist's\n\
#\t\tslots (emit's downlist), for the hand-written runtime tests. The\n\
#\t\tcompiler's test the_runtime_tests_downlist_is_an_empty_one keeps\n\
#\t\tit in step.\n\n";

/// The name of a module-level `var`'s words: `GVnnnn` for the nnnn-th.
pub(crate) fn global_words(g: GlobalId) -> String {
    format!("GV{:04}", g.index() + 1)
}

/// The name of the writer's working copy of a `var`: `GWnnnn`.
fn working_copy(g: GlobalId) -> String {
    format!("GW{:04}", g.index() + 1)
}

/// The words `context` stages, each kind of request it makes, then a due time for each task
/// it may arm, each comment opening with `whose`, its owner's possessive.
fn staging_words(out: &mut String, lir: &Lir, context: Context, staging: &Staging, whose: &str) {
    for (request, what) in [
        (Requested::Select, "SELECT"),
        (Requested::Start, "STARTS"),
        (Requested::Stop, "STOPS"),
        (Requested::Arm, "ARMS"),
        (Requested::Disarm, "DISARMS"),
    ] {
        if request.made(staging.requests) {
            let words = usize::from(lir.request_words(request));
            line(
                out,
                Some(&request_words(context, request)),
                &format!("{}\t\t# {whose} {what}", erase(words)),
            );
        }
    }
    if !staging.arms.is_empty() {
        line(
            out,
            Some(&arm_dues(context)),
            &format!("{}\t\t# {whose} DUE TIMES TO ARM", erase(2 * staging.arms.len())),
        );
    }
}

/// The name of a context's own words: `nnnn` for job row nnnn, `INT` for the tasks'.
fn context_name(context: Context) -> String {
    match context {
        Context::Job(row) => format!("{:04}", row.number()),
        Context::Interrupt => "INT".to_string(),
        Context::Shared => unreachable!("shared code has no requests"),
    }
}

/// The name of a context's request words of a kind: `RQS` for its starts, `RQT` its stops,
/// `RQA` its arms, `RQD` its disarms, `RQP` its select, then the context.
fn request_words(context: Context, request: Requested) -> String {
    let kind = match request {
        Requested::Select => 'P',
        Requested::Start => 'S',
        Requested::Stop => 'T',
        Requested::Arm => 'A',
        Requested::Disarm => 'D',
    };
    format!("RQ{kind}{}", context_name(context))
}

/// The name of the due times a context stages for its arms: `ADnnnn`, two words for each task
/// it may arm, each comment opening with `whose`, its owner's possessive.
fn arm_dues(context: Context) -> String {
    format!("AD{}", context_name(context))
}

/// The name of a task's timer entry: `TSKmmmm` for task row mmmm.
fn task_entry(row: TaskRow) -> String {
    format!("TSK{:04}", row.number())
}

/// What a frame slot holds, for the comment beside it.
fn slot_text(what: SlotUse, interner: &Interner) -> String {
    match what {
        SlotUse::Param(name) => format!("PARAMETER '{}'", interner.get(name)),
        SlotUse::Local(name) => format!("LOCAL '{}'", interner.get(name)),
        SlotUse::Temp => "TEMPORARY".to_string(),
    }
}

#[derive(Clone, Copy)]
struct Emitter<'a> {
    lir: &'a Lir,
    layout: &'a Layout,
    sources: &'a SourceMap,
    marks: &'a HashMap<At, MarkId>,
    /// The bank the code is in, whose pools its operands name.
    bank: Bank,
}

/// One line of assembly: the label column, then the rest.
fn line(out: &mut String, label: Option<&str>, text: &str) {
    let start = out.len();
    match label {
        Some(label) if label.len() < 8 => out.push_str(&format!("{label}\t\t")),
        Some(label) => out.push_str(&format!("{label}\t")),
        None => out.push_str("\t\t"),
    }
    out.push_str(text);
    end_line(out, start);
}

/// The longest line yaYUL reads whole, in bytes and without its newline. It reads a line with
/// `fgets(s, sizeof s - 1, …)` into a buffer of `MAX_LINE_LENGTH + 1` = 257 bytes (yaYUL.h,
/// Pass.c, SymbolPass.c): 255 bytes, newline included. The rest of a longer line comes back as
/// the next line, parsed as code from column 1, so its first word is a label.
const MAX_LINE: usize = 254;

/// The program template [`emit`] fills: `{njobs}`, `{ntasks}`, `{nprogs}`, `{nselw}`, `{downlist}`, `{test_words}`,
/// `{job_words}`, `{data}`,
/// `{job_tables}`, `{code}`, and `{vagree}`, `{spsin}` and `{spsin_erasable}` for a program that calls them. The harness fills it by hand to measure the runtime's costs in the
/// erasable and tables a compiled program has.
pub const TEMPLATE: &str = include_str!("program.agc.in");

/// `VAGREE`, which the template has in bank 02 only for a program that calls it
/// ([`Lir::calls_vagree`]): [`crate::banks::VAGREE_WORDS`] words.
pub const VAGREE: &str = include_str!("vagree.agc");

/// `SPSIN` and `SPCOS`, which the template has in bank 03 after the tables only for a program that
/// calls them ([`Lir::calls_spsin`]): [`crate::banks::SPSIN_WORDS`] words.
pub const SPSIN: &str = include_str!("spsin.agc");

/// Their two temporaries, in the program's erasable: [`crate::layout::Erasable::spsin`].
pub const SPSIN_ERASABLE: &str = "TEMK\t\tERASE\t\t\t# THE ANGLE, DOUBLED, THEN THE RESULT.\nSQ\t\tERASE\t\t\t# ITS SQUARE.\n";

/// Ends the line that starts at `out[start..]`, cutting it to [`MAX_LINE`] bytes. Only a comment
/// may be cut: yaYUL ignores everything from the first `#`. Every line with a name or source text
/// in it ends here.
fn end_line(out: &mut String, start: usize) {
    let text = &out[start..];
    debug_assert!(!text.contains('\n'), "one line at a time: {text:?}");
    if text.len() > MAX_LINE {
        let mut end = MAX_LINE;
        while !text.is_char_boundary(end) {
            end -= 1;
        }
        assert!(text[..end].contains('#'), "a line of code longer than yaYUL reads: {text:?}");
        out.truncate(start + end);
    }
    out.push('\n');
}

impl Emitter<'_> {
    /// A unit's code, or a resume table's 2CADRs.
    fn unit(&self, out: &mut String, unit: Unit, interner: &Interner) {
        let lir = self.lir;
        match unit {
            Unit::Init => {
                // The fresh start gives each `var` its first value, under `INHINT`, before `MAIN`
                // starts.
                out.push_str("\n# THE FRESH START: EACH MODULE-LEVEL VAR TAKES ITS FIRST VALUE. THE RUNTIME STARTS MAIN AFTER\n");
                out.push_str("# THIS.\n");
                let mut first = Some("PROGINIT");
                for (g, global) in lir.globals.iter_enumerated() {
                    let mut word = 0;
                    for &k in &global.init {
                        let value = self.operand(&Operand::Const(k));
                        let to = match word {
                            0 => global_words(g),
                            word => address(&global_words(g), word),
                        };
                        if let Some(Words::Double(_)) = lir.consts.get(k) {
                            line(out, first.take(), "EXTEND");
                            line(out, None, &format!("DCA\t{value}"));
                            line(out, None, &format!("DXCH\t{to}"));
                            word += 2;
                        } else {
                            line(out, first.take(), &format!("CAF\t{value}"));
                            line(out, None, &format!("TS\t{to}"));
                            word += 1;
                        }
                    }
                }
                line(out, first, "TCF\tSWRETURN");
            }
            Unit::Instance(id) => {
                let body = &lir.instances[id];
                let what = match body.kind {
                    BodyKind::State => "STATE",
                    BodyKind::Sub => "SUB",
                    BodyKind::Run => "RUN",
                };
                out.push('\n');
                let start = out.len();
                let _ = write!(
                    out,
                    "# {what} {} ({})",
                    interner.get(body.name),
                    self.sources.location(body.span)
                );
                end_line(out, start);
                self.items(out, id, &body.items);
            }
            Unit::Resume(job) => {
                let job = &lir.jobs[job];
                let row = job.row.number();
                out.push('\n');
                let start = out.len();
                let _ = write!(
                    out,
                    "# {}'S RESUME TABLE: WHERE EACH RESTART POINT RESUMES IT",
                    interner.get(job.name)
                );
                end_line(out, start);
                // Each point's `2CADR` carries the bank its job's workspaces are in, which dispatch
                // sets: yaYUL's `EBANK=` holds for the next `2CADR` only.
                let ebank = match self.layout.frames.ebanks.get(&job.row) {
                    Some(&bank) => pool_label_of(Some(bank)),
                    None => "LST1".to_string(),
                };
                for (point, label) in job.resume.iter() {
                    let first = (point == lir::Point::START).then(|| format!("R{row:04}"));
                    line(out, None, &format!("EBANK=\t{ebank}"));
                    line(
                        out,
                        first.as_deref(),
                        &format!("2CADR\t{}\t# POINT {}", self.label(&label), point.number()),
                    );
                }
            }
        }
    }

    /// A bank's pools: its constants, its save routines' CADRs, its far pairs.
    fn bank_pools(&self, out: &mut String, bank: &crate::banks::BankCode) {
        let lir = self.lir;
        if !bank.consts.is_empty() {
            out.push_str("\n# CONSTANT POOL\n");
            let label = pool_label("CONSTS", bank.bank);
            for (i, &k) in bank.consts.iter().enumerate() {
                let words = lir.consts[k];
                let label = (i == 0).then_some(label.as_str());
                match words {
                    Words::Single(w) => line(out, label, &format!("OCT\t{:05o}\t\t# {}", w.bits(), words_text(words))),
                    Words::Double(d) => {
                        line(out, label, &format!("OCT\t{:05o}\t\t# {}", d.hi.bits(), words_text(words)));
                        line(out, None, &format!("OCT\t{:05o}", d.lo.bits()));
                    }
                }
            }
        }
        if !bank.cadrs.is_empty() {
            out.push_str("\n# THE SAVE ROUTINES, FOR SAVE\n");
            let label = pool_label("CADRS", bank.bank);
            for (i, l) in bank.cadrs.iter().enumerate() {
                line(out, (i == 0).then_some(label.as_str()), &format!("CADR\t{}", self.label(l)));
            }
        }
        if !bank.fars.is_empty() {
            out.push_str("\n# THE BANK AND ADDRESS OF EACH BODY ITS CODE TRANSFERS TO FAR, FOR DXCH FBANK\n");
            let label = pool_label("FARS", bank.bank);
            for (i, &t) in bank.fars.iter().enumerate() {
                line(
                    out,
                    (i == 0).then_some(label.as_str()),
                    &format!("2FCADR\t{}", self.label(&Label::Entry(t))),
                );
            }
        }
    }

    fn items(&self, out: &mut String, instance: InstanceId, items: &[Item]) {
        let mut label = None;
        let mut last_line: Option<(syntax::FileId, usize)> = None;
        for (item, at) in items.iter().zip(0..) {
            match item {
                Item::Label(l) => label = Some(self.label(l)),
                Item::Fits => {}
                Item::Insn { op, operand, span } => {
                    self.source_comment(out, *span, &mut last_line);
                    // Before an `EXTEND`, the mark is the instruction's: one between them would part it.
                    if let Some(mark) = self.marks.get(&At { instance, item: at }) {
                        line(out, Some(&mark.label()), "EQUALS");
                    }
                    let operand = self.operand(operand);
                    let text = if operand.is_empty() {
                        op.mnemonic().to_string()
                    } else {
                        format!("{}\t{operand}", op.mnemonic())
                    };
                    if op.is_extended() {
                        line(out, label.take().as_deref(), "EXTEND");
                    }
                    line(out, label.take().as_deref(), &text);
                }
                Item::Interp(region) => self.region(out, region),
                Item::Data(word) => {
                    self.data_mark(out, instance, at);
                    line(out, label.take().as_deref(), &format!("OCT\t{:05o}", word.bits()));
                }
                Item::Cadr(routine) => {
                    self.data_mark(out, instance, at);
                    let text = format!("CADR\t{}", self.label(routine));
                    line(out, label.take().as_deref(), &text);
                }
            }
        }
        if let Some(label) = label {
            // A label with nothing after it still has to mark the place.
            line(out, Some(&label), Op::Noop.mnemonic());
        }
    }

    /// A region's interpretive code, after its `TC INTPRET`: each two ops that aren't stores in a
    /// pair word with their addresses after it, a store's address in its own word, and `EXIT`
    /// (yaYUL encodes the words; [`Region::words`](crate::lir::Region::words) counts them).
    fn region(&self, out: &mut String, region: &crate::lir::Region) {
        use crate::lir::Interpretive;
        let name = Interpretive::mnemonic;
        let mut pending: Vec<&Interpretive> = Vec::new();
        let flush = |out: &mut String, pending: &mut Vec<&Interpretive>| {
            if pending.is_empty() {
                return;
            }
            let ops: Vec<&str> = pending.iter().map(|op| name(op)).collect();
            line(out, None, &ops.join("\t"));
            for x in pending.drain(..).filter_map(Interpretive::operand) {
                line(out, None, &format!("\t{}", self.operand(x)));
            }
        };
        for op in &region.ops {
            if op.stores() {
                flush(out, &mut pending);
                let x = op.operand().expect("a store has an address");
                line(out, None, &format!("{}\t{}", name(op), self.operand(x)));
            } else {
                pending.push(op);
                if pending.len() == 2 {
                    flush(out, &mut pending);
                }
            }
        }
        flush(out, &mut pending);
        line(out, None, "EXIT");
    }

    /// A mark on a data word, which only [`Mutation::EarlyReturnMark`](crate::analysis::wcet::Mutation)
    /// puts there: nothing runs it, so yaAGC never logs it.
    fn data_mark(&self, out: &mut String, instance: InstanceId, item: usize) {
        if let Some(mark) = self.marks.get(&At { instance, item }) {
            line(out, Some(&mark.label()), "EQUALS");
        }
    }

    /// Before the first instruction from each source line, the line itself as a comment.
    fn source_comment(&self, out: &mut String, span: Span, last: &mut Option<(syntax::FileId, usize)>) {
        let file = self.sources.file(span.file);
        let line_index = file.line_index(span.lo);
        if *last == Some((span.file, line_index)) {
            return;
        }
        *last = Some((span.file, line_index));
        let start = out.len();
        let _ = write!(out, "\t\t# {}", file.line(line_index).trim());
        end_line(out, start);
    }

    fn pools(&self) -> &crate::layout::Pools {
        &self.layout.pools[&self.bank]
    }

    fn label(&self, label: &Label) -> String {
        self.layout.name(label)
    }

    fn operand(&self, operand: &Operand) -> String {
        match operand {
            Operand::None => String::new(),
            Operand::Slot(slot) => address(
                &self.layout.frames.workspaces[slot.instance].pool(),
                self.layout.place(*slot) as usize,
            ),
            Operand::Label(label) => self.label(label),
            Operand::Const(k) => match crate::banks::runtime_constant(self.lir, *k) {
                Some(name) => name.to_string(),
                None => address(&pool_label("CONSTS", self.bank), self.pools().consts[k] as usize),
            },
            Operand::L => "L".to_string(),
            Operand::TestWord(n) => format!("TESTW{n}"),
            Operand::Runtime(symbol) => symbol.name().to_string(),
            Operand::Cadr(label) => address(&pool_label("CADRS", self.bank), self.pools().cadrs[label] as usize),
            Operand::Far(t) => address(&pool_label("FARS", self.bank), self.pools().fars[t] as usize),
            Operand::ResumeWord(row) => resume_word(*row),
            Operand::Request { context, request, word } => address(&request_words(*context, *request), usize::from(*word)),
            Operand::ArmDue { context, task, word } => {
                let staging = self.lir.staging(*context).expect("the verifier checked the context stages");
                let at = staging
                    .arms
                    .iter()
                    .position(|t| t == task)
                    .expect("the verifier checked it arms the task");
                address(&arm_dues(*context), 2 * at + usize::from(*word))
            }
            Operand::Global { global, word } => address(&global_words(*global), usize::from(*word)),
            Operand::WorkingCopy { global, word } => address(&working_copy(*global), usize::from(*word)),
        }
    }
}

/// `base +offset`. yaYUL reads a bare number in an address as octal when its digits allow, so
/// `+10` would be eight: past 7, the offset says it's decimal. The sign hugs the number: yaYUL
/// drops a spaced `+ 3` on INDEX (it indexes `base` itself) though other opcodes take it.
fn address(base: &str, offset: usize) -> String {
    if offset < 8 {
        format!("{base} +{offset}")
    } else {
        format!("{base} +{offset}D")
    }
}

#[cfg(test)]
mod tests {
    use agc::runtime::{Symbol, SymbolKind};

    use super::{SPSIN, SPSIN_ERASABLE, TEMPLATE, VAGREE};

    /// The labels a line of yaYUL defines: the first field, when the line doesn't start blank.
    fn defined_labels(text: &str) -> Vec<&str> {
        text.lines()
            .filter(|l| !l.starts_with([' ', '\t', '#', '$']))
            .filter_map(|l| l.split_whitespace().next())
            .collect()
    }

    /// Each ready bit has its own window of `CHJMULT`, and each window is a word of the table.
    #[test]
    fn each_ready_bit_has_its_own_window() {
        let windows: Vec<u8> = (0..super::READY_BITS).map(super::ready_window).collect();
        let mut distinct = windows.clone();
        distinct.sort_unstable();
        distinct.dedup();
        assert_eq!(distinct.len(), super::READY_BITS, "{windows:?}");
        assert!(windows.iter().all(|&w| u32::from(w) < super::READY_TABLE_WORDS));
    }

    /// A program that uses no `$tests` has no test words, and one that does has only those its
    /// code names: the harness finds them by label in the listing.
    #[test]
    fn the_runtime_tests_downlist_is_an_empty_one() {
        // runtime/downlist-none.agc is what a program with no `downlist` block has, for the
        // hand-written runtime tests: `MOONSHOT_BLESS=1` writes it again.
        let path = concat!(env!("CARGO_MANIFEST_DIR"), "/../../runtime/downlist-none.agc");
        let want = format!("{}{}", super::DOWNLIST_NONE_HEADER, super::downlist(&[]));
        if std::env::var_os("MOONSHOT_BLESS").is_some() {
            std::fs::write(path, &want).expect("write runtime/downlist-none.agc");
        }
        let have = std::fs::read_to_string(path).unwrap_or_default();
        assert_eq!(have, want, "runtime/downlist-none.agc is stale: rerun with MOONSHOT_BLESS=1");
    }

    #[test]
    fn only_a_program_that_tests_has_test_words() {
        let assembly = |body: &str| {
            let mut sources = syntax::SourceMap::new();
            let entry = sources.add("main.moon", format!("state main () {{ {body} }}\n"));
            let c = crate::compile(sources, entry, crate::Options::default());
            let text = c
                .assembly()
                .unwrap_or_else(|| panic!("{}", c.render_diagnostics()))
                .to_string();
            let labels: Vec<String> = defined_labels(&text).into_iter().map(str::to_string).collect();
            labels
        };
        let names = |labels: &[String]| -> Vec<String> {
            labels
                .iter()
                .filter(|l| l.starts_with("TEST") || *l == "ASSRTVAL")
                .cloned()
                .collect()
        };
        assert_eq!(names(&assembly("done;")), Vec::<String>::new());
        assert_eq!(names(&assembly("$tests::exit_with(value: 1); done;")), ["ASSRTVAL"]);
        let dp = assembly("let x: dp<B20> = 3; $tests::set_raw(slot: 2, value: x); goto $tests::pass;");
        assert_eq!(names(&dp), ["TESTW0", "TESTW1", "TESTW2", "TESTW3", "TESTEND", "TESTFAIL"]);
    }

    /// A job's `on_error` changes its word of `JOBPOL` and nothing else: the code is the same
    /// under every policy.
    #[test]
    fn the_policies_differ_only_in_jobpol() {
        let assembly = |on_error: &str| {
            let program = format!(
                "job W (priority: 10, on_error: OnError::{on_error}) {{\n\
                 \x20   state start () {{\n\
                 \x20       var n: int = 0;\n\
                 \x20       while n < 10 bound 4 {{ n = n + 1; }}\n\
                 \x20       let q: sp<B3> = (n as sp<B4>) / 3.0;\n\
                 \x20       let r: sp<B1> = q as sp<B1>;\n\
                 \x20       done;\n\
                 \x20   }}\n\
                 }}\n\
                 state main () {{ $core::start(W); done; }}\n"
            );
            let mut sources = syntax::SourceMap::new();
            let entry = sources.add("main.moon", &program);
            let c = crate::compile(sources, entry, crate::Options::default());
            c.assembly()
                .unwrap_or_else(|| panic!("{}", c.render_diagnostics()))
                .to_string()
        };
        let abort = assembly("Abort");
        for (other, word) in [("Continue", 1), ("Restart", 2)] {
            let other_text = assembly(other);
            assert_eq!(abort.lines().count(), other_text.lines().count());
            let differ: Vec<(&str, &str)> = abort.lines().zip(other_text.lines()).filter(|(a, b)| a != b).collect();
            let [(a, b)] = differ[..] else {
                panic!("{} lines differ: {differ:#?}", differ.len())
            };
            assert!(a.starts_with("\t\tDEC\t0\t\t# ROW 3: ABORT"), "{a}");
            assert!(b.starts_with(&format!("\t\tDEC\t{word}\t\t# ROW 3: ")), "{b}");
        }
    }
    /// A long comment is cut to what yaYUL reads, between characters; a short line is kept.
    #[test]
    fn a_long_comment_is_cut_to_maxline() {
        let mut out = String::from("before\n");
        let start = out.len();
        out.push_str("\t# ");
        out.push_str(&"é".repeat(200));
        super::end_line(&mut out, start);
        let cut = out.lines().nth(1).unwrap();
        assert_eq!(cut.len(), super::MAX_LINE - 1, "the cut falls before the é it would split");
        assert!(out.ends_with("é\n"));

        let mut out = String::new();
        super::line(&mut out, Some("LABEL"), "TC\tL");
        assert_eq!(out, "LABEL\t\tTC\tL\n");
    }

    #[test]
    #[should_panic(expected = "a line of code longer than yaYUL reads")]
    fn a_long_line_of_code_is_a_bug() {
        super::line(&mut String::new(), None, &"X".repeat(super::MAX_LINE));
    }

    /// The template's lines don't go through `end_line`, so they're checked here.
    #[test]
    fn the_templates_lines_fit() {
        for line in TEMPLATE
            .lines()
            .chain(VAGREE.lines())
            .chain(SPSIN.lines())
            .chain(SPSIN_ERASABLE.lines())
        {
            assert!(line.len() <= super::MAX_LINE, "{line}");
        }
    }

    #[test]
    fn an_offset_past_seven_is_decimal() {
        assert_eq!(super::address("CONSTS", 7), "CONSTS +7");
        assert_eq!(super::address("CONSTS", 10), "CONSTS +10D");
    }

    /// The `ERASE` words of `source`, `ERASE +N` being N + 1 words (octal, or decimal with a `D`).
    fn erased(source: &str) -> u32 {
        source
            .lines()
            .filter_map(|l| {
                let mut fields = l.split('#').next()?.split_whitespace().skip_while(|f| *f != "ERASE");
                fields.next()?;
                Some(match fields.next().and_then(|n| n.strip_prefix('+')) {
                    None => 1,
                    Some(n) => match n.strip_suffix('D') {
                        Some(decimal) => decimal.parse::<u32>().unwrap() + 1,
                        None => u32::from_str_radix(n, 8).unwrap() + 1,
                    },
                })
            })
            .sum()
    }

    /// The template reserves no erasable itself: what a program has is what `Erasable` counts.
    #[test]
    fn the_template_reserves_no_erasable() {
        assert_eq!(erased(TEMPLATE), 0);
    }

    /// The test words emitted are the ones `TestWords::words` counts, a label a word in order.
    #[test]
    fn the_test_words_are_counted() {
        for (assrtval, slots, end) in [(false, 0, false), (true, 0, false), (false, 3, true), (true, 16, true)] {
            let used = crate::lir::TestWords { assrtval, slots, end };
            let text = super::test_words(used);
            assert_eq!(erased(&text), used.words(), "{text}");
            assert_eq!(text.contains("TESTW2\t"), slots > 2, "{text}");
            assert_eq!(text.contains("TESTW3\t"), slots > 3, "{text}");
        }
    }

    /// The harness reads FAILREG a word at a time, by name.
    #[test]
    fn failreg_has_a_label_a_word() {
        let template = defined_labels(TEMPLATE);
        for word in &agc::runtime::FAILREG_WORDS[1..] {
            assert!(template.contains(word), "the template doesn't define {word}");
        }
    }

    /// The template defines the program's symbols; the runtime defines the rest, which the
    /// harness checks against the assembled runtime.
    #[test]
    fn the_template_defines_the_programs_symbols() {
        let all = crate::lir::TestWords {
            assrtval: true,
            slots: crate::TEST_WORDS,
            end: true,
        };
        let source = format!("{TEMPLATE}{VAGREE}{SPSIN}{SPSIN_ERASABLE}{}", super::test_words(all));
        let template = defined_labels(&source);
        let erasable: Vec<&str> = source
            .lines()
            .filter(|l| l.contains("ERASE"))
            .filter_map(|l| l.split_whitespace().next())
            .collect();
        for symbol in Symbol::ALL {
            let defined = template.contains(&symbol.name());
            assert_eq!(defined, symbol.is_the_programs(), "{symbol} in the template");
            if defined {
                assert_eq!(
                    erasable.contains(&symbol.name()),
                    symbol.kind() == SymbolKind::Erasable,
                    "{symbol}'s kind doesn't match the template"
                );
            }
        }
    }
}
