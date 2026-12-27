//! Emit: prints LIR, placed by the layout, as yaYUL assembly inside the runtime template.

use std::fmt::Write;

use agc::Op;
use syntax::{SourceMap, Span, index::Idx};

use crate::{
    hir::FnKind,
    layout::{CONSTS, Layout},
    lir::{FrameSlot, Item, Label, Lir, Operand},
    mir::{Mir, SlotKind},
    symbol::Interner,
};

pub fn emit(lir: &Lir, mir: &Mir, layout: &Layout, sources: &SourceMap, interner: &Interner) -> String {
    let e = Emitter { layout, sources };
    let mut data = String::new();
    let mut code = String::new();

    for (id, body) in lir.instances.iter_enumerated() {
        let what = match body.kind {
            FnKind::State => "STATE",
            FnKind::Sub => "SUB",
        };
        let place = sources.location(body.span);

        let _ = writeln!(data, "\n# WORKSPACE :: {what} {} ({place})", body.name);
        let ws = &layout.workspaces[id];
        let mut words = Vec::new();
        if body.kind == FnKind::Sub {
            words.push((FrameSlot::ReturnAddress, "RETURN ADDRESS".to_string()));
            words.push((FrameSlot::ReturnValue, "RETURN VALUE".to_string()));
        }
        for (slot, decl) in mir.bodies[body.body].slots.iter_enumerated() {
            let what = match decl.kind {
                SlotKind::Param(name) => format!("PARAMETER '{}'", interner.get(name)),
                SlotKind::Local(name) => format!("LOCAL '{}'", interner.get(name)),
                SlotKind::Temp => "TEMPORARY".to_string(),
            };
            words.push((FrameSlot::Mir(slot), what));
        }
        for (i, (slot, what)) in words.iter().enumerate() {
            let label = (i == 0).then_some(ws.label.as_str());
            line(
                &mut data,
                label,
                &format!("ERASE\t\t# {what} (+{})", Layout::offset(body.kind, *slot)),
            );
        }

        let _ = writeln!(code, "\n# {what} {} ({place})", body.name);
        e.items(&mut code, &body.items);
    }

    code.push('\n');
    e.items(&mut code, &lir.start);

    if !lir.consts.is_empty() {
        code.push_str("\n# CONSTANT POOL\n");
        for (k, value) in lir.consts.iter_enumerated() {
            line(&mut code, (k.index() == 0).then_some(CONSTS), &format!("DEC\t{value}"));
        }
    }

    format!(
        include_str!("runtime/embed.agc.in"),
        data = data,
        code = code,
        entrypoint = "SYSMAIN"
    )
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
            Label::Start(name) => name.to_string(),
        }
    }

    fn operand(&self, operand: &Operand) -> String {
        match operand {
            Operand::None => String::new(),
            Operand::Slot(slot) => {
                let ws = &self.layout.workspaces[slot.instance];
                format!("{} + {}", ws.label, Layout::offset(ws.kind, slot.slot))
            }
            Operand::Label(label) => self.label(label),
            Operand::Const(k) => format!("{CONSTS} + {}", k.index()),
            Operand::Extern(name) => name.clone(),
        }
    }
}
