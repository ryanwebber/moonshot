// The landing radar (docs/proposals/hardware.md 5.2, docs/nassp.md 2), read by request as
// Luminary's RADSTALL does: `request` selects a beam in channel 13 bits 1-3 and sets the activity
// bit 4, and about 90 ms later the radar's RADARUPT has the reading in RNRAD (046). The runtime's
// RADAREAD keeps it, with the clock, the CDUs and the discretes of channel 33, whose bits are
// inverted (clear means yes): bit 5 LR data good, 6 antenna at position 1, 7 at position 2,
// 8 LR velocity good, 9 range at low scale. A job asks, waits 12 cs (the clock counts whole cs,
// so 10 cs can end before the 9th TIME5 tick), then reads:
//
//     state measure () {
//         $lr::request(beam: $lr::Beam::Range);   // false: one in flight, which read takes
//         goto wait(for: 12cs) then goto read();
//     }
//     state read () {
//         match $lr::range() { Some(r) => { ... } None => { goto measure(); } }
//     }
//
// A restart loses a reading in flight, and nothing is journalled for one: `range` is None after
// it, and the job asks again. `request` and `move_antenna` are outputs, each with one writer a
// program, and need INHINT, so only jobs call them.

// The beams, by their select codes in channel 13 bits 1-3 (Luminary's LRVELX-LRALT, OCT 14-17 with
// the activity bit): 4 velocity X, 5 Y, 6 Z, 7 range.
enum Beam { VelX, VelY, VelZ, Range }

// The antenna's positions: 1, tilted for the descent, and 2, vertical for the landing.
enum Antenna { One, Two }

// A range reading, the slant range along the range beam: RNRAD's count × 1.079 ft at low scale,
// × 5.395 ft at high (Luminary's HSCAL; NASSP's lm_lr.cpp), with the clock, the CDUs and the
// antenna's position when it came in. dp<B18, ft> holds 32767 × 5.395 ft.
type Range = { ft: dp<B18, ft>, at: time, cdus: $imu::Cdus, antenna: Antenna };

// A velocity reading along its beam's antenna axis: (count − 12288) × −0.643966 ft/s for X,
// × 1.211975 for Y and × 0.866807 for Z (LVELBIAS, VXSCAL-VZSCAL). dp<B15, ft/s> holds 12288 ×
// 1.212 ft/s either way.
type Velocity = { beam: Beam, fps: dp<B15, ft/s>, at: time, cdus: $imu::Cdus, antenna: Antenna };

const LOW_SCALE:  sp<B1, ft>   = ~1.079ft;
const HIGH_SCALE: sp<B3, ft>   = ~5.395ft;
const VX_SCALE:   sp<B0, ft/s> = ~-0.643966ft/s;
const VY_SCALE:   sp<B1, ft/s> = ~1.211975ft/s;
const VZ_SCALE:   sp<B0, ft/s> = ~0.866807ft/s;
const BIAS: int = 12288;   // a velocity count's zero

// Asks for a reading of `beam`: false, asking nothing, while one is still in flight (channel 13
// bit 4 set). It clears the last reading, so `range` and `velocity` are None until this one.
sub request(beam: Beam) -> bool {
    var select: int = 0o17;
    match beam {
        Beam::VelX => { select = 0o14; }
        Beam::VelY => { select = 0o15; }
        Beam::VelZ => { select = 0o16; }
        Beam::Range => {}
    }
    var asked: int = 0;
    @asm(effect: repeatable) CA (select);
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) TC LRREQ;
    @asm(effect: repeatable) RELINT;
    @asm(effect: repeatable) TS (asked);
    return asked != 0;
}

// The last reading RADAREAD kept, as raw words, under INHINT: whether one is in (+0 not, else 1),
// its count and select code, channel 33 at the reading and at the request, the clock and the CDUs.
type Raw = { status: int, count: int, select: int, now: int, asked: int, at: time, cdus: $imu::Cdus };

sub last() -> Raw {
    var status: int = 0;
    var count: int = 0;
    var select: int = 0;
    var now: int = 0;
    var asked: int = 0;
    var at: time = 0cs;
    var x: $imu::Angle = 0.0rev;
    var y: $imu::Angle = 0.0rev;
    var z: $imu::Angle = 0.0rev;
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) CA LRSTAT;
    @asm(effect: repeatable) TS (status);
    @asm(effect: repeatable) CA LRCOUNT;
    @asm(effect: repeatable) TS (count);
    @asm(effect: repeatable) CA LRSEL;
    @asm(effect: repeatable) TS (select);
    @asm(effect: repeatable) CA LR33;
    @asm(effect: repeatable) TS (now);
    @asm(effect: repeatable) CA LRREQ33;
    @asm(effect: repeatable) TS (asked);
    @asm(effect: repeatable) DCA LRTIME;
    @asm(effect: repeatable) DXCH (at);
    @asm(effect: repeatable) CA LRCDUX;
    @asm(effect: repeatable) TS (x);
    @asm(effect: repeatable) CA LRCDUY;
    @asm(effect: repeatable) TS (y);
    @asm(effect: repeatable) CA LRCDUZ;
    @asm(effect: repeatable) TS (z);
    @asm(effect: repeatable) RELINT;
    let cdus = $imu::from_counts(x: x, y: y, z: z);
    return Raw { status: status, count: count, select: select, now: now, asked: asked, at: at, cdus: cdus };
}

// Whether `bit` is clear in `word`: channel 33's bits are inverted, so clear means yes.
sub clear(word: int, bit: int) -> bool {
    var v: int = 0;
    @asm(effect: repeatable) CA (word);
    @asm(effect: repeatable) MASK (bit);
    @asm(effect: repeatable) TS (v);
    return v == 0;
}

// Where the antenna was for a reading that is in and good, or None: `good`, the data good bit,
// clear at the request and at the reading, the scale (bit 9) the same at both (Luminary's
// SCALCHNG), and the antenna at a position (LRPOSCHK).
sub judge(r: Raw, good: int) -> Option<Antenna> {
    if r.status == 0 or not clear(word: r.now, bit: good) or not clear(word: r.asked, bit: good) {
        return None;
    }
    let low = clear(word: r.now, bit: 0o400);
    if low != clear(word: r.asked, bit: 0o400) {
        return None;
    }
    return position(word: r.now);
}

// The antenna's position in channel 33 `word` (bits 6 and 7, clear at their position; Luminary's
// LRPOSCHK), or None while it moves between the two.
sub position(word: int) -> Option<Antenna> {
    if clear(word: word, bit: 0o40) {
        return Some(Antenna::One);
    }
    if clear(word: word, bit: 0o100) {
        return Some(Antenna::Two);
    }
    return None;
}

// The range the last request asked for, if it's in and good (channel 33 bit 5).
sub range() -> Option<Range> {
    let r = last();
    if r.select != 7 {
        return None;
    }
    match judge(r: r, good: 0o20) {
        Some(antenna) => {
            var ft: dp<B18, ft> = HIGH_SCALE * r.count;
            if clear(word: r.now, bit: 0o400) {
                ft = LOW_SCALE * r.count;
            }
            return Some(Range { ft: ft, at: r.at, cdus: r.cdus, antenna: antenna });
        }
        None => {
            return None;
        }
    }
}

// The velocity the last request asked for, if it's in and good (channel 33 bit 8).
sub velocity() -> Option<Velocity> {
    let r = last();
    if r.select < 4 or r.select > 6 {
        return None;
    }
    match judge(r: r, good: 0o200) {
        Some(antenna) => {
            let counts = wrap(r.count - BIAS);   // RNRAD is 15 bits: wrap reads one past 16383 right
            var beam: Beam = Beam::VelX;
            var fps: dp<B15, ft/s> = VX_SCALE * counts;
            if r.select == 5 {
                beam = Beam::VelY;
                fps = VY_SCALE * counts;
            } else if r.select == 6 {
                beam = Beam::VelZ;
                fps = VZ_SCALE * counts;
            }
            return Some(Velocity { beam: beam, fps: fps, at: r.at, cdus: r.cdus, antenna: antenna });
        }
        None => {
            return None;
        }
    }
}

// Where the antenna is now: None while it moves between the two.
sub antenna() -> Option<Antenna> {
    var now: int = 0;
    @asm(effect: repeatable) TC LRANT;
    @asm(effect: repeatable) TS (now);
    return position(word: now);
}

// Commands the antenna to `to`: channel 12 bit 13 set for position 2, clear for 1. The runtime
// journals it (LRPOSJ) and writes it again on every restart, which clears channel 12.
sub move_antenna(to: Antenna) {
    var bits: int = 0;
    if to == Antenna::Two {
        bits = 0o10000;
    }
    @asm(effect: repeatable) CA (bits);
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) TC LRMOVE;
    @asm(effect: repeatable) RELINT;
}
