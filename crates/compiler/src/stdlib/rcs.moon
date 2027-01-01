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
