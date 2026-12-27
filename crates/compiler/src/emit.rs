//! Emit: prints LIR, placed by the layout, as yaYUL assembly inside the program template, which
//! includes the runtime.

use std::fmt::Write;

use agc::{Op, arith::Words};
use syntax::{SourceMap, Span, index::Idx};

use crate::{
    layout::{CONSTS, Layout},
    lir::{FrameSlot, Item, Label, Lir, Operand, SlotUse, words_text},
    mir::BodyKind,
    symbol::Interner,
};

#[must_use]
pub fn emit(lir: &Lir, layout: &Layout, sources: &SourceMap, interner: &Interner) -> String {
    let e = Emitter { layout, sources };
    let mut data = String::new();
    let mut code = String::new();

    for (id, body) in lir.instances.iter_enumerated() {
        let what = match body.kind {
            BodyKind::State => "STATE",
            BodyKind::Sub => "SUB",
        };
        let place = sources.location(body.span);

        let _ = writeln!(data, "\n# WORKSPACE :: {what} {} ({place})", interner.get(body.name));
        let ws = &layout.workspaces[id];
        // Each part of the frame, with how many words it takes.
        let mut parts = Vec::new();
        if let Some(header) = body.frame.header {
            parts.push((FrameSlot::ReturnAddress, 1, "RETURN ADDRESS".to_string()));
            if header.ret_words > 0 {
                parts.push((FrameSlot::ReturnValue, header.ret_words, "RETURN VALUE".to_string()));
            }
        }
        for (slot, info) in body.frame.slots.iter_enumerated() {
            let what = match info.what {
                SlotUse::Param(name) => format!("PARAMETER '{}'", interner.get(name)),
                SlotUse::Local(name) => format!("LOCAL '{}'", interner.get(name)),
                SlotUse::Temp => "TEMPORARY".to_string(),
            };
            parts.push((FrameSlot::Mir(slot), info.words, what));
        }
        if body.frame.scratch > 0 {
            parts.push((FrameSlot::Scratch, body.frame.scratch, "SCRATCH".to_string()));
        }
        for (i, (slot, words, what)) in parts.iter().enumerate() {
            let label = (i == 0).then_some(ws.label.as_str());
            // `ERASE +N` reserves N + 1 words.
            let erase = match words {
                1 => "ERASE".to_string(),
                n => format!("ERASE\t+{}", n - 1),
            };
            line(&mut data, label, &format!("{erase}\t\t# {what} (+{})", ws.offset(*slot)));
        }

        let _ = writeln!(code, "\n# {what} {} ({place})", interner.get(body.name));
        e.items(&mut code, &body.items);
    }

    code.push('\n');
    e.items(&mut code, &lir.start);

    if !lir.consts.is_empty() {
        code.push_str("\n# CONSTANT POOL\n");
        for (k, words) in lir.consts.iter_enumerated() {
            let label = (k.index() == 0).then_some(CONSTS);
            match *words {
                Words::Single(w) => line(
                    &mut code,
                    label,
                    &format!("OCT\t{:05o}\t\t# {}", w.bits(), words_text(*words)),
                ),
                Words::Double(d) => {
                    line(
                        &mut code,
                        label,
                        &format!("OCT\t{:05o}\t\t# {}", d.hi.bits(), words_text(*words)),
                    );
                    line(&mut code, None, &format!("OCT\t{:05o}", d.lo.bits()));
                }
            }
        }
    }

    format!(include_str!("program.agc.in"), data = data, code = code)
}

struct Emitter<'a> {
    layout: &'a Layout,
    sources: &'a SourceMap,
}

/// One line of assembly: the label column, then the rest.
fn line(out: &mut String, label: Option<&str>, text: &str) {
    match label {
        Some(label) if label.len() < 8 => out.push_str(&format!("{label}\t\t")),
        Some(label) => out.push_str(&format!("{label}\t")),
        None => out.push_str("\t\t"),
    }
    out.push_str(text);
    out.push('\n');
}

impl Emitter<'_> {
    fn items(&self, out: &mut String, items: &[Item]) {
        let mut label = None;
        let mut last_line: Option<(syntax::FileId, usize)> = None;
        for item in items {
            match item {
                Item::Label(l) => label = Some(self.label(l)),
                Item::Insn { op, operand, span } => {
                    if let Some(span) = span {
                        self.source_comment(out, *span, &mut last_line);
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
                Item::Data(word) => {
                    line(out, label.take().as_deref(), &format!("OCT\t{:05o}", word.bits()));
                }
            }
        }
        if let Some(label) = label {
            // A label with nothing after it still has to mark the place.
            line(out, Some(&label), Op::Noop.mnemonic());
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
        let _ = writeln!(out, "\t\t# {}", file.line(line_index).trim());
    }

    fn label(&self, label: &Label) -> String {
        match label {
            Label::Entry(f) => self.layout.entries[*f].clone(),
            Label::Block(..) | Label::Local(..) => self.layout.labels[label].clone(),
            Label::Start(start) => start.name().to_string(),
        }
    }

    fn operand(&self, operand: &Operand) -> String {
        match operand {
            Operand::None => String::new(),
            Operand::Slot(slot) => {
                let (label, offset) = self.layout.place(*slot);
                address(label, offset as usize)
            }
            Operand::Label(label) => self.label(label),
            Operand::Const(k) => address(CONSTS, self.layout.consts[*k] as usize),
            Operand::L => "L".to_string(),
            Operand::TestWord(n) => format!("TESTW{n}"),
            Operand::Runtime(symbol) => symbol.name().to_string(),
        }
    }
}

/// `base + offset`. yaYUL reads a bare number in an address as octal when its digits allow, so
/// `+ 10` would be eight: past 7, the offset says it's decimal.
fn address(base: &str, offset: usize) -> String {
    if offset < 8 {
        format!("{base} + {offset}")
    } else {
        format!("{base} + {offset}D")
    }
}

#[cfg(test)]
mod tests {
    use agc::runtime::{Symbol, SymbolKind};

    const TEMPLATE: &str = include_str!("program.agc.in");

    /// The labels a line of yaYUL defines: the first field, when the line doesn't start blank.
    fn defined_labels(text: &str) -> Vec<&str> {
        text.lines()
            .filter(|l| !l.starts_with([' ', '\t', '#', '$']))
            .filter_map(|l| l.split_whitespace().next())
            .collect()
    }

    #[test]
    fn an_offset_past_seven_is_decimal() {
        assert_eq!(super::address("CONSTS", 7), "CONSTS + 7");
        assert_eq!(super::address("CONSTS", 10), "CONSTS + 10D");
    }

    /// The harness reads FAILREG a word at a time, by name.
    #[test]
    fn failreg_has_a_label_a_word() {
        let template = defined_labels(TEMPLATE);
        for word in &agc::runtime::FAILREG_WORDS[1..] {
            assert!(template.contains(word), "the template doesn't define {word}");
        }
    }

    /// The template defines the program's symbols, except the start code's; the runtime defines the
    /// rest, which the harness checks against the assembled runtime.
    #[test]
    fn the_template_defines_the_programs_symbols() {
        let template = defined_labels(TEMPLATE);
        let erasable: Vec<&str> = TEMPLATE
            .lines()
            .filter(|l| l.contains("ERASE"))
            .filter_map(|l| l.split_whitespace().next())
            .collect();
        for symbol in Symbol::ALL {
            let start_code = matches!(symbol, Symbol::Sysmain | Symbol::Sysexit);
            let defined = template.contains(&symbol.name());
            assert_eq!(defined, symbol.is_the_programs() && !start_code, "{symbol} in the template");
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
