// The RCS jets, by axis, with Luminary's fixed selection (docs/proposals/hardware.md 5.1). A set
// bit fires a jet (docs/nassp.md 2). Channel 5 holds the up/down jets, which give pitch (Q, about
// body Y) and roll (R, about Z): bits 1-8 B4U, A4D, A3U, B3D, B2U, A2D, A1U, B1D. Channel 6 the
// forward/aft/side jets, which give yaw (P, about X): bits 1-8 B3A, B4F, A1F, A2A, B2L, A3R, A4R,
// B1L. The runtime's SETJETS writes both words whole, so every jet a call doesn't name is off.
//
// An output (semantics 13) with one writer a program, the DAP's task (E0905). Repeatable: the words
// are absolute. A restart turns the jets off (GOJAM clears channels 5 and 6) and nothing fires them
// again but the program's next call: a jet left on across a restart is a torque nothing controls.
// No INHINT: nothing else writes the channels, so a task may fire them.

enum Torque { Minus, None, Plus }

// Yaw, channel 6: Luminary's four-jet P policies (P-AXIS_RCS_AUTOPILOT.agc:1002-1003): +P B3A,
// A1F, B2L, A4R; -P B4F, A2A, A3R, B1L.
sub ch6(yaw: Torque) -> int {
    match yaw {
        Torque::Plus => { return 0o125; }
        Torque::Minus => { return 0o252; }
        Torque::None => { return 0; }
    }
}

// -1, 0 or +1.
sub sign(t: Torque) -> int in -1 .. 1 {
    match t {
        Torque::Plus => { return 1; }
        Torque::Minus => { return -1; }
        Torque::None => { return 0; }
    }
}

// Pitch and roll, channel 5, through Luminary's U and V axes, in which one jet pair turns about one
// axis only: U = Q + R, V = R - Q (ROT-TOUV, Q,R-AXES_RCS_AUTOPILOT.agc:783-805, its two
// coefficients taken as equal). +U fires A3U and B1D, -U B3D and A1U, +V B4U and A2D, -V A4D and
// B2U (QR:833-836). So pitch alone is four jets, roll alone four, and pitch with roll two.
sub ch5(pitch: Torque, roll: Torque) -> int {
    let q = sign(t: pitch);
    let r = sign(t: roll);
    let u = q + r;
    let v = r - q;
    var word: int = 0;
    if u > 0 {
        word = 0o204;
    } else if u < 0 {
        word = 0o110;
    }
    if v > 0 {
        word = word + 0o041;
    } else if v < 0 {
        word = word + 0o022;
    }
    return word;
}

// Fires the jets that give these torques, and turns every other jet off.
sub fire(yaw: Torque, pitch: Torque, roll: Torque) {
    set(ch5: ch5(pitch: pitch, roll: roll), ch6: ch6(yaw: yaw));
}

// The jets a program may fire, as channel 5 and 6 words: a set bit is a jet it may.
type Jets = { ch5: int, ch6: int };

// Fires jets about Luminary's P, U and V axes, asking only the jets in `jets`, as `open` gives
// them, and turns every other jet off. A DAP that works in U and V, as Luminary's does, saves
// `fire`'s pitch and roll conversion. A U or V pair with a jet left out fires the other, at half
// the torque and with a push, and P fires the couples left, half the torque for one. An axis with
// no jet left fires nothing; an alarm for it is the program's to raise.
sub fire_axes(jets: Jets, p: Torque, u: Torque, v: Torque) {
    var uw: int in 0 .. 0o204 = 0;
    var vw: int in 0 .. 0o041 = 0;
    match u {
        Torque::Plus => { uw = 0o204; }
        Torque::Minus => { uw = 0o110; }
        Torque::None => {}
    }
    match v {
        Torque::Plus => { vw = 0o041; }
        Torque::Minus => { vw = 0o022; }
        Torque::None => {}
    }
    var c5: int = uw + vw;
    var c6: int = ch6(yaw: p);
    let m5 = jets.ch5;
    let m6 = jets.ch6;
    @asm(effect: repeatable) CA (m5);
    @asm(effect: repeatable) MASK (c5);
    @asm(effect: repeatable) TS (c5);
    @asm(effect: repeatable) CA (m6);
    @asm(effect: repeatable) MASK (c6);
    @asm(effect: repeatable) TS (c6);
    set(ch5: c5, ch6: c6);
}

// The jets whose isolation valves are open, channel 32 bits 1-8 (docs/nassp.md 2), for
// `fire_axes`. Each valve bit closes a jet in channel 5 and one in channel 6, as Luminary's RCSMON
// reads them (5FAILTAB, 6FAILTAB): bit 1 A4D and A4R, 2 A3U and A3R, 3 B4U and B4F, 4 B3D and B3A,
// 5 B1D and B1L, 6 A1U and A1F, 7 B2U and B2L, 8 A2D and A2A. Channel 5 loses each closed jet;
// channel 6 each couple with a closed jet (+P is B3A with A1F, and B2L with A4R; -P B4F with A2A,
// and A3R with B1L), so that yaw never pushes. Luminary's RCSMON reads them every 480 ms, not
// every DAP cycle, and a program can call it as seldom: it costs a few hundred MCTs.
sub open() -> Jets {
    var closed: int = 0;
    @asm(effect: repeatable) TC READ32;
    @asm(effect: repeatable) TS (closed);
    @asm(effect: repeatable) CS (closed);  // complemented: a closed pair's bit set
    @asm(effect: repeatable) TS (closed);
    // Channel 5's closed jets are the valve bits moved to the jets' places: bits 1, 2 and 6 one
    // up, 4 where it is, 5 three up, and 3, 7 and 8 two down.
    var jets: int = 0;
    var moved: int = 0;
    var bits: int = 0o043;
    var by: int = 2;
    @asm(effect: repeatable) CA (closed);
    @asm(effect: repeatable) MASK (bits);
    @asm(effect: repeatable) MP (by);
    @asm(effect: repeatable) LXCH (jets);
    bits = 0o020;
    by = 8;
    @asm(effect: repeatable) CA (closed);
    @asm(effect: repeatable) MASK (bits);
    @asm(effect: repeatable) MP (by);
    @asm(effect: repeatable) LXCH (moved);
    @asm(effect: repeatable) CA (moved);
    @asm(effect: repeatable) AD (jets);
    @asm(effect: repeatable) TS (jets);
    bits = 0o304;
    by = 0o10000;           // x · 2^12 / 2^14, in A: two down
    @asm(effect: repeatable) CA (closed);
    @asm(effect: repeatable) MASK (bits);
    @asm(effect: repeatable) MP (by);
    @asm(effect: repeatable) AD (jets);
    @asm(effect: repeatable) TS (jets);
    bits = 0o010;
    @asm(effect: repeatable) CA (closed);
    @asm(effect: repeatable) MASK (bits);
    @asm(effect: repeatable) AD (jets);
    @asm(effect: repeatable) TS (jets);
    bits = 0o377;
    @asm(effect: repeatable) CS (jets);
    @asm(effect: repeatable) MASK (bits);
    @asm(effect: repeatable) TS (jets);
    var a: int in 0 .. 0o005 = 0;
    var b: int in 0 .. 0o120 = 0;
    var c: int in 0 .. 0o012 = 0;
    var d: int in 0 .. 0o240 = 0;
    if shut(closed: closed, valves: 0o050) == 0 {
        a = 0o005;
    }
    if shut(closed: closed, valves: 0o101) == 0 {
        b = 0o120;
    }
    if shut(closed: closed, valves: 0o204) == 0 {
        c = 0o012;
    }
    if shut(closed: closed, valves: 0o022) == 0 {
        d = 0o240;
    }
    return Jets { ch5: jets, ch6: a + b + c + d };
}

// The valves of `valves` that are `closed`.
sub shut(closed: int, valves: int) -> int {
    var v: int = 0;
    @asm(effect: repeatable) CA (closed);
    @asm(effect: repeatable) MASK (valves);
    @asm(effect: repeatable) TS (v);
    return v;
}

// Turns every jet off.
sub off() {
    set(ch5: 0, ch6: 0);
}

sub set(ch5: int, ch6: int) {
    var l: int = ch6;    // LXCH swaps: a copy, since a parameter may be the caller's word.
    @asm(effect: repeatable) CA (ch5);
    @asm(effect: repeatable) LXCH (l);
    @asm(effect: repeatable) TC SETJETS;
}
