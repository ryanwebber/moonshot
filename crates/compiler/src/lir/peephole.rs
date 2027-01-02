//! Cuts the copies lowering leaves between statements: a value each MIR statement stores in a
//! frame word and the next loads back (`XCH t` `CAE t`), and a load stored back where it came
//! from (`CAE x` `XCH x`). It runs right after lowering, before anything counts words or lays out
//! frames, so what it removes costs no words and no time.
//!
//! A frame word is dead past an instruction when no code anywhere reads it but to load it back
//! right after storing it, or when the straight-line code after the instruction writes the word
//! before anything reads it. That scan stops, calling it live, at anything that leaves the line:
//! a jump, a branch, a call, a `CCS` or a `TS` that may skip, an `INDEX`, data.
//!
//! It never changes where a skip lands: it leaves alone the code a `TS` or `CCS` could skip into
//! or over (the four words past either), and the instruction an `INDEX` changes.

use std::collections::{HashMap, HashSet};

use agc::Op;
use syntax::{Span, index::Idx};

use super::{FrameSlot, InstanceId, Item, Lir, Operand, SlotRef, SlotUse, flow::may_overflow};

/// Rewrites every body of `lir`, where `t` is a frame word and `x` any operand:
/// - `XCH t` `CAE t`: nothing, if `t` is dead after, as A already holds the value; `TS t` after
///   code that can't overflow, so it never skips.
/// - `DXCH t` `CAE t`, the high word of a product: likewise, if `t+1` is dead after. L then
///   holds the product's low word rather than what `t+1` held, which no code reads.
/// - `DXCH t` `DCA t`: nothing, if `t` and `t+1` are dead after.
/// - `CAE x` `XCH t` `CS t`: `CS x`, and `DCA x` `DXCH t` `DCS t`: `DCS x`, if `t` is dead after.
/// - `CAE t` `XCH t`, `CAE t` `TS t` and `DCA t` `DXCH t`: the store goes.
/// - A load whose A (and L) the next load replaces goes.
///
/// First it [`forward`]s each temporary copied once into where the copy goes.
///
/// It leaves a body with `@asm` in it (an instruction whose span is in `asm`) as it is: its
/// instructions are the programmer's, to the word and the cycle.
pub fn run(lir: &mut Lir, asm: &HashSet<Span>) {
    let hand: HashSet<InstanceId> = lir
        .instances
        .iter_enumerated()
        .filter(|(_, body)| {
            body.items
                .iter()
                .any(|item| matches!(item, Item::Insn { span, .. } if asm.contains(span)))
        })
        .map(|(id, _)| id)
        .collect();
    // What one round leaves, the next may cut: a store's load the next load replaces.
    for _ in 0..4 {
        let mut read = read_words(lir);
        let mut changed = forward(lir, &mut read, &hand);
        for (id, body) in lir.instances.iter_mut().enumerate() {
            if hand.contains(&InstanceId::new(id)) {
                continue;
            }
            let items = std::mem::take(&mut body.items);
            let mut out: Vec<Item> = Vec::with_capacity(items.len());
            let mut i = 0;
            while i < items.len() {
                match movable(&out).then(|| rewrite(&items, i, &out, &read)).flatten() {
                    Some((keep, n)) => {
                        out.extend(keep);
                        i += n;
                        changed = true;
                    }
                    None => {
                        out.push(items[i].clone());
                        i += 1;
                    }
                }
            }
            body.items = out;
        }
        if !changed {
            break;
        }
    }
}

/// Computes each temporary copied once straight into where the copy goes: where `CAE a` `XCH b`
/// (or `TS b`), or `DCA a` `DXCH b`, copies a word (or pair) of this body's local or temporary
/// `a`, and the straight-line code before it writes `a` and touches `b` nowhere, that code
/// writes `b` instead, and the copy is `CAE b` `XCH b`, which [`rewrite`] cuts. Every read of
/// `a` anywhere must be in that code. `b` is this body's local, temporary or return value, or a
/// parameter of a sub it calls, which only its caller writes. Whether it returns a change.
fn forward(lir: &mut Lir, read: &mut HashMap<SlotRef, usize>, hand: &HashSet<InstanceId>) -> bool {
    let mut changed = false;
    for id in lir.instances.ids().filter(|id| !hand.contains(id)) {
        let mut items = std::mem::take(&mut lir.instances[id].items);
        for j in 0..items.len() {
            let Some((a, b, n, start)) = forwardable(lir, id, &items, j, read) else {
                continue;
            };
            let around = start.saturating_sub(1)..(j + 3).min(items.len());
            count_reads(&items, around.clone(), read, false);
            for item in &mut items[start..=j] {
                if let Item::Insn {
                    operand: Operand::Slot(w),
                    ..
                } = item
                    && w.instance == a.instance
                    && w.slot == a.slot
                    && (a.word..a.word + n).contains(&w.word)
                {
                    *w = SlotRef {
                        word: b.word + (w.word - a.word),
                        ..b
                    };
                }
            }
            count_reads(&items, around, read, true);
            changed = true;
        }
        lir.instances[id].items = items;
    }
    changed
}

/// Adds (or takes away) the reads the instructions at `range` count for.
fn count_reads(items: &[Item], range: std::ops::Range<usize>, read: &mut HashMap<SlotRef, usize>, add: bool) {
    for k in range {
        if let Some((w, n)) = counted_read(items, k) {
            for word in w.word..w.word + n {
                let count = read.entry(SlotRef { word, ..w }).or_insert(0);
                *count = if add { *count + 1 } else { count.saturating_sub(1) };
            }
        }
    }
}

/// `a`, `b`, their words and where the code that writes `a` starts, if `items[j]` is a copy
/// [`forward`] can cut.
fn forwardable(
    lir: &Lir,
    id: InstanceId,
    items: &[Item],
    j: usize,
    read: &HashMap<SlotRef, usize>,
) -> Option<(SlotRef, SlotRef, u8, usize)> {
    let (op0, x0) = insn(items, j)?;
    let (op1, x1) = insn(items, j + 1)?;
    let n = match (op0, op1) {
        (Op::Cae, Op::Xch | Op::Ts) => 1,
        (Op::Dca, Op::Dxch) => 2,
        _ => return None,
    };
    let (&Operand::Slot(a), &Operand::Slot(b)) = (x0, x1) else {
        return None;
    };
    // What the exchange leaves in A (and L), the next instruction replaces.
    if op1 != Op::Ts
        && !insn(items, j + 2).is_some_and(|(op, _)| if n == 2 { matches!(op, Op::Dca | Op::Dcs) } else { loads(op) })
    {
        return None;
    }
    let what = |s: SlotRef| match s.slot {
        FrameSlot::Mir(m) => lir.instances[s.instance].frame.slots.get(m).map(|info| info.what),
        _ => None,
    };
    let own = |s: SlotRef| s.instance == id && matches!(what(s), Some(SlotUse::Local(_) | SlotUse::Temp));
    let into = own(b)
        || b.instance == id && b.slot == FrameSlot::ReturnValue
        || b.instance != id && matches!(what(b), Some(SlotUse::Param(_)));
    if !own(a) || !into || a.slot == b.slot && a.instance == b.instance {
        return None;
    }
    let mut needed: Vec<u8> = (a.word..a.word + n).collect();
    let mut k = j;
    let start = loop {
        k = k.checked_sub(1)?;
        let (op, x) = match &items[k] {
            Item::Fits => continue,
            Item::Insn { op, operand, .. } => (*op, operand),
            Item::Label(_) | Item::Data(_) | Item::Cadr(_) | Item::Interp(_) => return None,
        };
        let indexed = items[..k].iter().rev().find(|item| matches!(item, Item::Insn { .. }));
        if matches!(indexed, Some(Item::Insn { op: Op::Index, .. })) {
            return None;
        }
        match op {
            Op::Tc | Op::Tcf | Op::Bzf | Op::Bzmf | Op::Return | Op::Ccs | Op::Index => return None,
            Op::Dxch if matches!(x, Operand::Runtime(_)) => return None,
            _ => {}
        }
        let Operand::Slot(w) = *x else { continue };
        let len = if op.is_double() { 2 } else { 1 };
        let touches = |s: SlotRef| w.instance == s.instance && w.slot == s.slot && w.word < s.word + n && s.word < w.word + len;
        if touches(b) {
            return None;
        }
        if !touches(a) {
            continue;
        }
        // Exactly a word of `a`, or its pair, and none it has found written already.
        if len > n || !(w.word..w.word + len).all(|word| needed.contains(&word)) {
            return None;
        }
        let then = insn(items, k + 1).map(|(op, _)| op);
        let writes = match op {
            Op::Ts => true,
            Op::Xch => then.is_some_and(loads),
            Op::Dxch => matches!(then, Some(Op::Dca | Op::Dcs)),
            _ => false,
        };
        if writes {
            needed.retain(|word| !(w.word..w.word + len).contains(word));
            if needed.is_empty() {
                break k;
            }
        }
    };
    // Every read of `a` is in it.
    let mut reads: HashMap<u8, usize> = HashMap::new();
    for k in start..=j {
        if let Some((w, len)) = counted_read(items, k)
            && w.instance == a.instance
            && w.slot == a.slot
        {
            for word in w.word..w.word + len {
                *reads.entry(word).or_insert(0) += 1;
            }
        }
    }
    (a.word..a.word + n)
        .all(|word| read.get(&SlotRef { word, ..a }).copied().unwrap_or(0) == reads.get(&word).copied().unwrap_or(0))
        .then_some((a, b, n, start))
}

/// What replaces the instructions at `items[i..]`, and how many it replaces, if something does.
/// `before` is the code before them, rewritten.
fn rewrite(items: &[Item], i: usize, before: &[Item], read: &HashMap<SlotRef, usize>) -> Option<(Option<Item>, usize)> {
    // Dead past `from` with `reads` of its reads at or before it: no code reads it elsewhere.
    let reads = |t: SlotRef| read.get(&t).copied().unwrap_or(0);
    let dead = |from: usize, t: SlotRef| reads(t) == 0 || dead(items, from, t);
    let (op0, x0, span) = match items.get(i)? {
        Item::Insn { op, operand, span } => (*op, operand, *span),
        _ => return None,
    };
    let (op1, x1) = insn(items, i + 1)?;
    let with = |op: Op, operand: &Operand| {
        Some(Item::Insn {
            op,
            operand: operand.clone(),
            span,
        })
    };
    if plain(x0)
        && (matches!(op0, Op::Ca | Op::Cae | Op::Caf | Op::Cs) && loads(op1)
            || op0 == Op::Dca && matches!(op1, Op::Dca | Op::Dcs))
    {
        return Some((None, 1));
    }
    let Operand::Slot(t) = *x1 else { return None };
    let same = x0 == x1;
    let next = SlotRef { word: t.word + 1, ..t };
    match (op0, op1) {
        (Op::Xch, Op::Cae) if same => {
            if dead(i + 2, t) {
                return Some((None, 2));
            }
            if !may_overflow(before) {
                return Some((with(Op::Ts, x0), 2));
            }
        }
        (Op::Dxch, Op::Cae) if same && dead(i + 2, next) => {
            if dead(i + 2, t) {
                return Some((None, 2));
            }
            if !may_overflow(before) {
                return Some((with(Op::Ts, x0), 2));
            }
        }
        (Op::Dxch, Op::Dca) if same && dead(i + 2, t) && dead(i + 2, next) => return Some((None, 2)),
        (Op::Cae, Op::Xch | Op::Ts) | (Op::Dca, Op::Dxch) if same => return Some((Some(items[i].clone()), 2)),
        (Op::Cae | Op::Caf | Op::Ca, Op::Xch) | (Op::Dca, Op::Dxch) => {
            let (op2, x2) = insn(items, i + 2)?;
            let double = op0 == Op::Dca;
            let negates = if double { op2 == Op::Dcs } else { op2 == Op::Cs };
            if negates
                && x2 == x1
                && (reads(t) == 1 || dead(i + 3, t))
                && (!double || reads(next) == 1 || dead(i + 3, next))
                && !overlaps(x0, t, if double { 2 } else { 1 })
            {
                return Some((with(op2, x0), 3));
            }
        }
        _ => {}
    }
    None
}

/// Whether `op` replaces A, and leaves no skip.
fn loads(op: Op) -> bool {
    matches!(op, Op::Ca | Op::Cae | Op::Caf | Op::Cs | Op::Dca | Op::Dcs)
}

/// Whether reading `x` does nothing but read it: a frame word, a constant, a `var`'s word.
fn plain(x: &Operand) -> bool {
    matches!(
        x,
        Operand::Slot(_) | Operand::Const(_) | Operand::Global { .. } | Operand::WorkingCopy { .. }
    )
}

/// The instruction at `items[i]`, if it is one.
fn insn(items: &[Item], i: usize) -> Option<(Op, &Operand)> {
    match items.get(i)? {
        Item::Insn { op, operand, .. } => Some((*op, operand)),
        _ => None,
    }
}

/// Whether `x`'s `n` words and the `n` from `t` share one.
fn overlaps(x: &Operand, t: SlotRef, n: u8) -> bool {
    matches!(x, Operand::Slot(y) if y.instance == t.instance && y.slot == t.slot && y.word < t.word + n && t.word < y.word + n)
}

/// Whether frame word `t` is dead from `items[from]`: the straight-line code there writes it
/// before anything reads it.
fn dead(items: &[Item], from: usize, t: SlotRef) -> bool {
    for k in from..items.len() {
        let (op, x) = match &items[k] {
            Item::Label(_) | Item::Fits => continue,
            Item::Data(_) | Item::Cadr(_) | Item::Interp(_) => return false,
            Item::Insn { op, operand, .. } => (*op, operand),
        };
        let words = if op.is_double() { 2 } else { 1 };
        if matches!(x, Operand::Slot(y) if y.instance == t.instance && y.slot == t.slot && y.word <= t.word && t.word < y.word + words)
        {
            let then = insn(items, k + 1).map(|(op, _)| op);
            return match op {
                Op::Ts => true,
                // What it leaves in A the next instruction replaces; a `DXCH` leaves L too.
                Op::Xch => matches!(then, Some(Op::Ca | Op::Cae | Op::Caf | Op::Cs | Op::Dca | Op::Dcs)),
                Op::Dxch => matches!(then, Some(Op::Dca | Op::Dcs)),
                _ => false,
            };
        }
        match op {
            Op::Tc | Op::Tcf | Op::Bzf | Op::Bzmf | Op::Return | Op::Ccs | Op::Index => return false,
            Op::Dxch if matches!(x, Operand::Runtime(_)) => return false,
            Op::Ts if !matches!(items[..k].last(), Some(Item::Fits)) && may_overflow(&items[..k]) => return false,
            _ => {}
        }
    }
    false
}

/// Whether code past `before` can shrink: no `TS` that may overflow or `CCS` among its last
/// four instructions could skip to a word of it, and no `INDEX` moves its address.
fn movable(before: &[Item]) -> bool {
    let insns: Vec<(usize, Op)> = before
        .iter()
        .enumerate()
        .rev()
        .filter_map(|(i, item)| match item {
            Item::Insn { op, .. } => Some((i, *op)),
            _ => None,
        })
        .take(4)
        .collect();
    if insns.first().is_some_and(|&(_, op)| op == Op::Index) {
        return false;
    }
    !insns.iter().any(|&(i, op)| match op {
        Op::Ccs => true,
        Op::Ts => !matches!(before[..i].last(), Some(Item::Fits)) && may_overflow(&before[..i]),
        _ => false,
    })
}

/// How many instructions may read each frame word that some code reads: an operand of anything but a `TS`, an `XCH` whose A the
/// next instruction replaces, a `DXCH t` before a `CAE t`, and the `CAE t` after an `XCH t` or
/// that `DXCH t`. An indexed operand reads every word of its slot, and an interpretive op every
/// word of its operand's.
fn read_words(lir: &Lir) -> HashMap<SlotRef, usize> {
    let mut read = HashMap::new();
    let mut whole = HashSet::new();
    for body in lir.instances.iter() {
        let items = &body.items;
        for (i, item) in items.iter().enumerate() {
            match item {
                Item::Insn {
                    operand: Operand::Slot(w),
                    ..
                } => {
                    let indexed = items[..i]
                        .iter()
                        .rev()
                        .find(|item| matches!(item, Item::Insn { .. }))
                        .is_some_and(|item| matches!(item, Item::Insn { op: Op::Index, .. }));
                    if indexed {
                        whole.insert((w.instance, w.slot));
                        continue;
                    }
                    if let Some((w, n)) = counted_read(items, i) {
                        for word in w.word..w.word + n {
                            *read.entry(SlotRef { word, ..w }).or_insert(0) += 1;
                        }
                    }
                }
                Item::Interp(region) => {
                    for op in &region.ops {
                        if let Some(Operand::Slot(w)) = op.operand() {
                            whole.insert((w.instance, w.slot));
                        }
                    }
                }
                _ => {}
            }
        }
    }
    for body in lir.instances.iter() {
        for item in &body.items {
            if let Item::Insn {
                operand: Operand::Slot(w),
                ..
            } = item
                && whole.contains(&(w.instance, w.slot))
            {
                // Read, and more than once: nothing may fold it.
                *read.entry(*w).or_insert(0) += 2;
            }
        }
    }
    read
}

/// The frame words `items[i]` reads, as [`read_words`] counts them: its first and how many.
fn counted_read(items: &[Item], i: usize) -> Option<(SlotRef, u8)> {
    let (op, Operand::Slot(w)) = insn(items, i)? else {
        return None;
    };
    let then = insn(items, i + 1);
    let back = |op| i > 0 && insn(items, i - 1) == Some((op, &Operand::Slot(*w)));
    let stores_only = match op {
        Op::Ts => true,
        Op::Xch => then.is_some_and(|(op, _)| loads(op)),
        Op::Dxch => then == Some((Op::Cae, &Operand::Slot(*w))),
        Op::Cae => back(Op::Xch) || back(Op::Dxch),
        _ => false,
    };
    (!stores_only).then_some((*w, if op.is_double() { 2 } else { 1 }))
}
