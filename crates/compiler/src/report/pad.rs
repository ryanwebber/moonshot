//! The report's pad load (proposal pad-load, 3): each number of each `pad var`, with the address,
//! E-bank, scale and unit the ground's load (a scenario's `EMEM` lines, a test's `pad:` lines)
//! needs. One line a number, so nothing that reads it has to know how records are laid out.

use std::fmt::Write;

use super::string;
use crate::{
    lir::{Lir, Writer},
    symbol::Interner,
};

/// One number of a pad var.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PadLine {
    /// The var's name and the path to the number: `nav.position[0]`.
    pub name: String,
    /// Its first word's flat address, as the scenario's `EMEM` lines give it: bank × 0400 +
    /// the offset in the bank.
    pub address: u16,
    pub words: u32,
    /// Its type, as the programmer writes it: `dp<B24, m>`.
    pub ty: String,
    /// Its scale's exponent: the number is its words' fraction times 2^scale.
    pub scale: i16,
    /// Its unit, empty for none.
    pub unit: String,
    /// The jobs or tasks that store to its var, empty if none does.
    pub writers: Vec<String>,
    /// Whether they keep a working copy of it.
    pub copy: bool,
}

impl PadLine {
    /// Its E-bank: 0 to 2, since pad vars are unswitched.
    #[must_use]
    pub fn ebank(&self) -> u16 {
        self.address / 0o400
    }

    /// Its offset in its E-bank.
    #[must_use]
    pub fn offset(&self) -> u16 {
        self.address % 0o400
    }
}

/// Each number of each pad var, in address order.
#[must_use]
pub fn lines(lir: &Lir, interner: &Interner) -> Vec<PadLine> {
    let name_of = |writer: &Writer| {
        let name = match *writer {
            Writer::Job(row) => lir.jobs.iter().find(|job| job.row == row).map(|job| job.name),
            Writer::Task(row) => lir.tasks.iter().find(|task| task.row == row).map(|task| task.name),
        };
        name.map_or_else(|| "?".to_string(), |name| interner.get(name).to_string())
    };
    let mut lines = Vec::new();
    for (g, global) in lir.globals.iter_enumerated() {
        let (Some(numbers), Some(at)) = (&global.pad, lir.pad_address(g)) else {
            continue;
        };
        let writers: Vec<String> = global.writers.iter().map(name_of).collect();
        for n in numbers {
            lines.push(PadLine {
                name: n.name.clone(),
                address: at + u16::try_from(n.offset).expect("a var is at most 255 words"),
                words: n.num.words(),
                ty: n.num.to_string(),
                scale: n.num.repr.scale.exponent(),
                unit: if n.num.unit.is_none() {
                    String::new()
                } else {
                    n.num.unit.to_string()
                },
                writers: writers.clone(),
                copy: global.copy,
            });
        }
    }
    lines
}

pub(super) fn text(lines: &[PadLine], out: &mut String) {
    if lines.is_empty() {
        return;
    }
    let words: u32 = lines.iter().map(|line| line.words).sum();
    let _ = writeln!(
        out,
        "Pad load: {words} word{}, unswitched; PROGINIT, fresh starts and restarts leave them",
        if words == 1 { "" } else { "s" }
    );
    let name = lines.iter().map(|line| line.name.len()).max().unwrap_or(0);
    let ty = lines.iter().map(|line| line.ty.len()).max().unwrap_or(0);
    for line in lines {
        let writer = match (line.writers.is_empty(), line.copy) {
            (true, _) => "read only".to_string(),
            (false, true) => format!("{}, working copy", line.writers.join(", ")),
            (false, false) => format!("{}, no working copy", line.writers.join(", ")),
        };
        let _ = writeln!(
            out,
            "  {:name$}  E{},{:04o} (EMEM {:04o})  {} {}  {:ty$}  {writer}",
            line.name,
            line.ebank(),
            0o1400 + line.offset(),
            line.address,
            line.words,
            if line.words == 1 { "word " } else { "words" },
            line.ty,
        );
    }
}

pub(super) fn json(lines: &[PadLine]) -> String {
    let entries: Vec<String> = lines
        .iter()
        .map(|line| {
            let writers: Vec<String> = line.writers.iter().map(|w| string(w)).collect();
            format!(
                "{{\"name\": {}, \"address\": {}, \"ebank\": {}, \"offset\": {}, \"words\": {}, \"type\": {}, \"scale\": {}, \"unit\": {}, \"writers\": [{}], \"copy\": {}}}",
                string(&line.name),
                line.address,
                line.ebank(),
                line.offset(),
                line.words,
                string(&line.ty),
                line.scale,
                string(&line.unit),
                writers.join(", "),
                line.copy
            )
        })
        .collect();
    if entries.is_empty() {
        "[]".to_string()
    } else {
        format!("[\n    {}\n  ]", entries.join(",\n    "))
    }
}
