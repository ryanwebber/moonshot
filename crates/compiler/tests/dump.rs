//! The text form of each layer for one small program. These are the few snapshot tests: when a
//! change to a pass changes its output on purpose, update the expected text here.

use compiler::{Options, Stage, compile};
use indoc::indoc;
use syntax::SourceMap;

const PROGRAM: &str = indoc! {"
    state main () {
        let a: int = 1;
        $tests::exit_with(value: twice(n: a + 2));
        done;
    }

    sub twice(n: int) -> int {
        return n + n;
    }
"};

fn dump(stage: Stage) -> String {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c.dump(stage).expect("every layer is built")
}

#[test]
fn hir() {
    assert_eq!(
        dump(Stage::Hir),
        indoc! {"
            const0: const BITPERF: sp<B-3> = 0.07979583740234375 sp<B-3>
            const1: const TICK: sp<B0, cs> = 0.03125 sp<B0>
            const2: const LSB: sp<B-1, rev> = 0.000030517578125 sp<B-1>
            const3: const PER_REV: sp<B12> = 3276.75 sp<B12>
            const4: const LOW_SCALE: sp<B1, ft> = 1.0789794921875 sp<B1>
            const5: const HIGH_SCALE: sp<B3, ft> = 5.39501953125 sp<B3>
            const6: const VX_SCALE: sp<B0, ft/s> = -0.64398193359375 sp<B0>
            const7: const VY_SCALE: sp<B1, ft/s> = 1.2119140625 sp<B1>
            const8: const VZ_SCALE: sp<B0, ft/s> = 0.8668212890625 sp<B0>
            const9: const BIAS: int = 12288
            global0: var step: int in 0..2 = 0
            global1: var shown_x: int = 0
            global2: var shown_y: int = 0
            global3: var shown_z: int = 0
            job0: job MAIN(priority: 20) start fn53  // a fresh start starts it
            job1: job DSKY(priority: 24, on_error: OnError::Continue) start fn54
            fn0: state main()
                let l0 a: int = 1
                fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
                done
            fn1: sub twice(l0 n: int) -> int
                return (l0 + l0)
            fn2: sub $tests::exit_with(l0 value: int)
                @asm(effect: repeatable) CAE (l0)
                @asm(effect: repeatable) XCH ASSRTVAL
                @asm(effect: repeatable) TC EXIT
            fn3: sub $task::schedule_at(l0 which: Task, l1 time: dp<B28, cs>)
                $core::disarm(l0)
                $core::arm(l0, at: l1)
            fn4: state $program::select(l0 next: Program)
                $core::select(l0)
                done
            fn5: sub $dps::engine_on()
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC ENGINEON
                @asm(effect: repeatable) RELINT
            fn6: sub $dps::engine_off()
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC ENGINOFF
                @asm(effect: repeatable) RELINT
            fn7: sub $dps::set_thrust(l0 value: sp<B16, m*kg/s2> in 0..43400)
                var l1 pulses: int = widen<int>(as<sp<B12, m*kg/s2>>((l0 * 0.07979583740234375 sp<B-3>)))
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC SETTHRST
                @asm(effect: repeatable) RELINT
            fn8: sub $dps::trim(l0 pitch: Drive, l1 roll: Drive)
                var l2 bits: int = 0
                match l0 {
                    Drive::Plus => {
                        l2 = 256
                    }
                    Drive::Minus => {
                        l2 = 512
                    }
                    Drive::Hold => {
                    }
                }
                match l1 {
                    Drive::Plus => {
                        l2 = (l2 + 1024)
                    }
                    Drive::Minus => {
                        l2 = (l2 + 2048)
                    }
                    Drive::Hold => {
                    }
                }
                let l3 keep: int = (l2 - 3840)
                @asm(effect: repeatable) CA (l3)
                @asm(effect: repeatable) LXCH (l2)
                @asm(effect: repeatable) TC SETTRIM
            fn9: sub $pipa::read() -> Reading
                var l0 x: int = 0
                var l1 y: int = 0
                var l2 z: int = 0
                var l3 at: dp<B28, cs> = 0.0 dp<B28>
                var l4 again: dp<B28, cs> = 0.0 dp<B28>
                var l5 scaler: int = 0
                var l6 low: int = 31
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) CA PIPAX
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA PIPAY
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA PIPAZ
                @asm(effect: repeatable) TS (l2)
                @asm(effect: repeatable) DCA TIME2
                @asm(effect: repeatable) DXCH (l3)
                @asm(effect: repeatable) TC READSCAL
                @asm(effect: repeatable) MASK (l6)
                @asm(effect: repeatable) XCH (l5)
                @asm(effect: repeatable) DCA TIME2
                @asm(effect: repeatable) DXCH (l4)
                @asm(effect: repeatable) RELINT
                if (l4 != l3) {
                    return Reading { x: l0, y: l1, z: l2, at: l3, past: 0.96875 sp<B0> }
                }
                var l7 ticks: int = (l5 - 16)
                if (l7 < 0) {
                    l7 = (l7 + 32)
                }
                return Reading { x: l0, y: l1, z: l2, at: l3, past: as<sp<B0, cs>>((0.03125 sp<B0> * l7)) }
            fn10: sub $imu::ones(l0 raw: sp<B-1, rev>) -> sp<B-1, rev>
                if (l0 < 0.0 sp<B-1>) {
                    return wrap(l0 - 0.000030517578125 sp<B-1>)
                }
                return l0
            fn11: sub $imu::from_counts(l0 x: sp<B-1, rev>, l1 y: sp<B-1, rev>, l2 z: sp<B-1, rev>) -> Cdus
                return Cdus { x: fn10 $imu::ones(raw: l0), y: fn10 $imu::ones(raw: l1), z: fn10 $imu::ones(raw: l2) }
            fn12: sub $imu::cdus() -> Cdus
                var l0 x: sp<B-1, rev> = 0.0 sp<B-1>
                var l1 y: sp<B-1, rev> = 0.0 sp<B-1>
                var l2 z: sp<B-1, rev> = 0.0 sp<B-1>
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) CA CDUX
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA CDUY
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA CDUZ
                @asm(effect: repeatable) TS (l2)
                @asm(effect: repeatable) RELINT
                return fn11 $imu::from_counts(x: l0, y: l1, z: l2)
            fn13: sub $imu::task_cdus() -> Cdus
                var l0 x: sp<B-1, rev> = 0.0 sp<B-1>
                var l1 y: sp<B-1, rev> = 0.0 sp<B-1>
                var l2 z: sp<B-1, rev> = 0.0 sp<B-1>
                @asm(effect: repeatable) CA CDUX
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA CDUY
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA CDUZ
                @asm(effect: repeatable) TS (l2)
                return Cdus { x: fn10 $imu::ones(raw: l0), y: fn10 $imu::ones(raw: l1), z: fn10 $imu::ones(raw: l2) }
            fn14: sub $lm::rod_clicks() -> int
                var l0 n: int = 0
                @asm(effect: repeatable) CA RODCOUNT
                @asm(effect: repeatable) TS (l0)
                return l0
            fn15: sub $lm::att_hold() -> bool
                var l0 bits: int = 0
                var l1 b13: int = 4096
                @asm(effect: repeatable) TC READ31
                @asm(effect: repeatable) MASK (l1)
                @asm(effect: repeatable) TS (l0)
                return (l0 == 0)
            fn16: sub $lm::rhc_out() -> bool
                var l0 bits: int = 0
                @asm(effect: repeatable) TC READ31
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CS (l0)
                @asm(effect: repeatable) TS (l0)
                return (l0 < 0)
            fn17: sub $lm::rhc() -> Rhc
                var l0 bits: int = 0
                var l1 six: int = 63
                @asm(effect: repeatable) TC READ31
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CS (l0)
                @asm(effect: repeatable) MASK (l1)
                @asm(effect: repeatable) TS (l0)
                return Rhc { pitch: fn18 $lm::way(bits: l0, plus: 1, minus: 2), yaw: fn18 $lm::way(bits: l0, plus: 4, minus: 8), roll: fn18 $lm::way(bits: l0, plus: 16, minus: 32) }
            fn18: sub $lm::way(l0 bits: int, l1 plus: int, l2 minus: int) -> int in -1..1
                var l3 p: int = 0
                var l4 m: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l1)
                @asm(effect: repeatable) TS (l3)
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l2)
                @asm(effect: repeatable) TS (l4)
                if ((l3 != 0) and (l4 == 0)) {
                    return 1
                }
                if ((l4 != 0) and (l3 == 0)) {
                    return -1
                }
                return 0
            fn19: sub $rcs::ch6(l0 yaw: Torque) -> int
                match l0 {
                    Torque::Plus => {
                        return 85
                    }
                    Torque::Minus => {
                        return 170
                    }
                    Torque::None => {
                        return 0
                    }
                }
            fn20: sub $rcs::sign(l0 t: Torque) -> int in -1..1
                match l0 {
                    Torque::Plus => {
                        return 1
                    }
                    Torque::Minus => {
                        return -1
                    }
                    Torque::None => {
                        return 0
                    }
                }
            fn21: sub $rcs::ch5(l0 pitch: Torque, l1 roll: Torque) -> int
                let l2 q: int in -1..1 = fn20 $rcs::sign(t: l0)
                let l3 r: int in -1..1 = fn20 $rcs::sign(t: l1)
                let l4 u: int = (widen<int>(l2) + widen<int>(l3))
                let l5 v: int = (widen<int>(l3) - widen<int>(l2))
                var l6 word: int = 0
                if (l4 > 0) {
                    l6 = 132
                } else {
                    if (l4 < 0) {
                        l6 = 72
                    }
                }
                if (l5 > 0) {
                    l6 = (l6 + 33)
                } else {
                    if (l5 < 0) {
                        l6 = (l6 + 18)
                    }
                }
                return l6
            fn22: sub $rcs::fire(l0 yaw: Torque, l1 pitch: Torque, l2 roll: Torque)
                fn27 $rcs::set(ch5: fn21 $rcs::ch5(pitch: l1, roll: l2), ch6: fn19 $rcs::ch6(yaw: l0))
            fn23: sub $rcs::fire_axes(l0 jets: Jets, l1 p: Torque, l2 u: Torque, l3 v: Torque)
                var l4 uw: int in 0..132 = 0
                var l5 vw: int in 0..33 = 0
                match l2 {
                    Torque::Plus => {
                        l4 = 132
                    }
                    Torque::Minus => {
                        l4 = 72
                    }
                    Torque::None => {
                    }
                }
                match l3 {
                    Torque::Plus => {
                        l5 = 33
                    }
                    Torque::Minus => {
                        l5 = 18
                    }
                    Torque::None => {
                    }
                }
                var l6 c5: int = (widen<int>(l4) + widen<int>(l5))
                var l7 c6: int = fn19 $rcs::ch6(yaw: l1)
                let l8 m5: int = l0.ch5
                let l9 m6: int = l0.ch6
                @asm(effect: repeatable) CA (l8)
                @asm(effect: repeatable) MASK (l6)
                @asm(effect: repeatable) TS (l6)
                @asm(effect: repeatable) CA (l9)
                @asm(effect: repeatable) MASK (l7)
                @asm(effect: repeatable) TS (l7)
                fn27 $rcs::set(ch5: l6, ch6: l7)
            fn24: sub $rcs::open() -> Jets
                var l0 closed: int = 0
                @asm(effect: repeatable) TC READ32
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CS (l0)
                @asm(effect: repeatable) TS (l0)
                var l1 jets: int = 0
                var l2 moved: int = 0
                var l3 bits: int = 35
                var l4 by: int = 2
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l3)
                @asm(effect: repeatable) MP (l4)
                @asm(effect: repeatable) LXCH (l1)
                l3 = 16
                l4 = 8
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l3)
                @asm(effect: repeatable) MP (l4)
                @asm(effect: repeatable) LXCH (l2)
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) AD (l1)
                @asm(effect: repeatable) TS (l1)
                l3 = 196
                l4 = 4096
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l3)
                @asm(effect: repeatable) MP (l4)
                @asm(effect: repeatable) AD (l1)
                @asm(effect: repeatable) TS (l1)
                l3 = 8
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l3)
                @asm(effect: repeatable) AD (l1)
                @asm(effect: repeatable) TS (l1)
                l3 = 255
                @asm(effect: repeatable) CS (l1)
                @asm(effect: repeatable) MASK (l3)
                @asm(effect: repeatable) TS (l1)
                var l5 a: int in 0..5 = 0
                var l6 b: int in 0..80 = 0
                var l7 c: int in 0..10 = 0
                var l8 d: int in 0..160 = 0
                if (fn25 $rcs::shut(closed: l0, valves: 40) == 0) {
                    l5 = 5
                }
                if (fn25 $rcs::shut(closed: l0, valves: 65) == 0) {
                    l6 = 80
                }
                if (fn25 $rcs::shut(closed: l0, valves: 132) == 0) {
                    l7 = 10
                }
                if (fn25 $rcs::shut(closed: l0, valves: 18) == 0) {
                    l8 = 160
                }
                return Jets { ch5: l1, ch6: (((widen<int>(l5) + widen<int>(l6)) + widen<int>(l7)) + widen<int>(l8)) }
            fn25: sub $rcs::shut(l0 closed: int, l1 valves: int) -> int
                var l2 v: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l1)
                @asm(effect: repeatable) TS (l2)
                return l2
            fn26: sub $rcs::off()
                fn27 $rcs::set(ch5: 0, ch6: 0)
            fn27: sub $rcs::set(l0 ch5: int, l1 ch6: int)
                var l2 l: int = l1
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) LXCH (l2)
                @asm(effect: repeatable) TC SETJETS
            fn28: sub $att::gimbal_to_body(l0 cdus: Cdus) -> Gp
                let l1 sx: sp<B0> = sin(l0.x)
                let l2 cx: sp<B0> = cos(l0.x)
                let l3 cz: sp<B0> = cos(l0.z)
                return Gp { m11: sin(l0.z), m21: as<sp<B0>>((l3 * l2)), m31: -as<sp<B0>>((l3 * l1)), m22: l1, m32: l2 }
            fn29: sub $att::to_body(l0 m: Gp, l1 d: Cdus) -> Body
                return Body { p: as<sp<B-1, rev>>(saturate(widen<dp<B-1, rev>>(l1.x) + (l0.m11 * l1.y))), q: as<sp<B-1, rev>>(saturate((l0.m21 * l1.y) + (l0.m22 * l1.z))), r: as<sp<B-1, rev>>(saturate((l0.m31 * l1.y) + (l0.m32 * l1.z))) }
            fn30: sub $att::smnb(l0 cdus: Cdus) -> mat<dp<B1>>
                let l1 sx: sp<B0> = sin(l0.x)
                let l2 cx: sp<B0> = cos(l0.x)
                let l3 sy: sp<B0> = sin(l0.y)
                let l4 cy: sp<B0> = cos(l0.y)
                let l5 sz: sp<B0> = sin(l0.z)
                let l6 cz: sp<B0> = cos(l0.z)
                return [[fn31 $att::times(a: l4, b: l6), widen<dp<B1>>(l5), -fn31 $att::times(a: l3, b: l6)], [saturate(fn31 $att::times(a: l1, b: l3) - fn32 $att::times3(a: l2, b: l5, c: l4)), fn31 $att::times(a: l2, b: l6), saturate(fn32 $att::times3(a: l2, b: l5, c: l3) + fn31 $att::times(a: l1, b: l4))], [saturate(fn32 $att::times3(a: l1, b: l5, c: l4) + fn31 $att::times(a: l2, b: l3)), -fn31 $att::times(a: l1, b: l6), saturate(fn31 $att::times(a: l2, b: l4) - fn32 $att::times3(a: l1, b: l5, c: l3))]]
            fn31: sub $att::times(l0 a: sp<B0>, l1 b: sp<B0>) -> dp<B1>
                return widen<dp<B1>>((l0 * l1))
            fn32: sub $att::times3(l0 a: sp<B0>, l1 b: sp<B0>, l2 c: sp<B0>) -> dp<B1>
                return fn31 $att::times(a: as<sp<B0>>((l0 * l1)), b: l2)
            fn33: sub $fdai::steps(l0 e: sp<B-1, rev>) -> int
                let l1 n: int = as<int>((l0 * 3276.75 sp<B12>))
                if (l1 > 384) {
                    return 384
                }
                if (l1 < -384) {
                    return -384
                }
                return l1
            fn34: sub $fdai::show(l0 e: Body)
                if (widen<int>(global0) == 1) {
                    let l1 keep: int = -32
                    var l2 bits: int = 32
                    @asm(effect: repeatable) CA (l1)
                    @asm(effect: repeatable) LXCH (l2)
                    @asm(effect: repeatable) TC NEEDSET
                    global0 = 2
                    return
                }
                var l3 on: int = 0
                if (widen<int>(global0) == 2) {
                    @asm(effect: repeatable) TC NEEDBIT
                    @asm(effect: repeatable) TS (l3)
                }
                if (l3 == 0) {
                    @asm(effect: repeatable) CA (l3)
                    @asm(effect: repeatable) TS CDUXCMD
                    @asm(effect: repeatable) TS CDUYCMD
                    @asm(effect: repeatable) TS CDUZCMD
                    let l4 keep: int = -32
                    @asm(effect: repeatable) CA (l4)
                    @asm(effect: repeatable) LXCH (l3)
                    @asm(effect: repeatable) TC NEEDSET
                    global0 = 1
                    global1 = 0
                    global2 = 0
                    global3 = 0
                    return
                }
                let l5 x: int = fn33 $fdai::steps(e: l0.p)
                let l6 y: int = fn33 $fdai::steps(e: l0.q)
                let l7 z: int = fn33 $fdai::steps(e: l0.r)
                let l8 dx: int = wrap(l5 - global1)
                let l9 dy: int = wrap(l6 - global2)
                let l10 dz: int = wrap(l7 - global3)
                @asm(effect: repeatable) CA (l8)
                @asm(effect: repeatable) ADS CDUXCMD
                @asm(effect: repeatable) CA (l9)
                @asm(effect: repeatable) ADS CDUYCMD
                @asm(effect: repeatable) CA (l10)
                @asm(effect: repeatable) ADS CDUZCMD
                @asm(effect: repeatable) TC NEEDGO
                global1 = l5
                global2 = l6
                global3 = l7
            fn35: sub $lr::request(l0 beam: Beam) -> bool
                var l1 select: int = 15
                match l0 {
                    Beam::VelX => {
                        l1 = 12
                    }
                    Beam::VelY => {
                        l1 = 13
                    }
                    Beam::VelZ => {
                        l1 = 14
                    }
                    Beam::Range => {
                    }
                }
                var l2 asked: int = 0
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC LRREQ
                @asm(effect: repeatable) RELINT
                @asm(effect: repeatable) TS (l2)
                return (l2 != 0)
            fn36: sub $lr::last() -> Raw
                var l0 status: int = 0
                var l1 count: int = 0
                var l2 select: int = 0
                var l3 now: int = 0
                var l4 asked: int = 0
                var l5 at: dp<B28, cs> = 0.0 dp<B28>
                var l6 x: sp<B-1, rev> = 0.0 sp<B-1>
                var l7 y: sp<B-1, rev> = 0.0 sp<B-1>
                var l8 z: sp<B-1, rev> = 0.0 sp<B-1>
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) CA LRSTAT
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA LRCOUNT
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA LRSEL
                @asm(effect: repeatable) TS (l2)
                @asm(effect: repeatable) CA LR33
                @asm(effect: repeatable) TS (l3)
                @asm(effect: repeatable) CA LRREQ33
                @asm(effect: repeatable) TS (l4)
                @asm(effect: repeatable) DCA LRTIME
                @asm(effect: repeatable) DXCH (l5)
                @asm(effect: repeatable) CA LRCDUX
                @asm(effect: repeatable) TS (l6)
                @asm(effect: repeatable) CA LRCDUY
                @asm(effect: repeatable) TS (l7)
                @asm(effect: repeatable) CA LRCDUZ
                @asm(effect: repeatable) TS (l8)
                @asm(effect: repeatable) RELINT
                let l9 cdus: Cdus = fn11 $imu::from_counts(x: l6, y: l7, z: l8)
                return Raw { status: l0, count: l1, select: l2, now: l3, asked: l4, at: l5, cdus: l9 }
            fn37: sub $lr::clear(l0 word: int, l1 bit: int) -> bool
                var l2 v: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) MASK (l1)
                @asm(effect: repeatable) TS (l2)
                return (l2 == 0)
            fn38: sub $lr::judge(l0 r: Raw, l1 good: int) -> Option<Antenna>
                if (((l0.status == 0) or not fn37 $lr::clear(word: l0.now, bit: l1)) or not fn37 $lr::clear(word: l0.asked, bit: l1)) {
                    return None
                }
                let l2 low: bool = fn37 $lr::clear(word: l0.now, bit: 256)
                if (l2 != fn37 $lr::clear(word: l0.asked, bit: 256)) {
                    return None
                }
                return fn39 $lr::position(word: l0.now)
            fn39: sub $lr::position(l0 word: int) -> Option<Antenna>
                if fn37 $lr::clear(word: l0, bit: 32) {
                    return Some(Antenna::One)
                }
                if fn37 $lr::clear(word: l0, bit: 64) {
                    return Some(Antenna::Two)
                }
                return None
            fn40: sub $lr::range() -> Option<Range>
                let l0 r: Raw = fn36 $lr::last()
                if (l0.select != 7) {
                    return None
                }
                match fn38 $lr::judge(r: l0, good: 16) {
                    Some(l1) => {
                        var l2 ft: dp<B18, ft> = widen<dp<B18, ft>>((5.39501953125 sp<B3> * l0.count))
                        if fn37 $lr::clear(word: l0.now, bit: 256) {
                            l2 = widen<dp<B18, ft>>((1.0789794921875 sp<B1> * l0.count))
                        }
                        return Some(Range { ft: l2, at: l0.at, cdus: l0.cdus, antenna: l1 })
                    }
                    None => {
                        return None
                    }
                }
            fn41: sub $lr::velocity() -> Option<Velocity>
                let l0 r: Raw = fn36 $lr::last()
                if ((l0.select < 4) or (l0.select > 6)) {
                    return None
                }
                match fn38 $lr::judge(r: l0, good: 128) {
                    Some(l1) => {
                        let l2 counts: int = wrap(l0.count - 12288)
                        var l3 beam: Beam = Beam::VelX
                        var l4 fps: dp<B15, ft/s> = widen<dp<B15, ft/s>>((-0.64398193359375 sp<B0> * l2))
                        if (l0.select == 5) {
                            l3 = Beam::VelY
                            l4 = (1.2119140625 sp<B1> * l2)
                        } else {
                            if (l0.select == 6) {
                                l3 = Beam::VelZ
                                l4 = widen<dp<B15, ft/s>>((0.8668212890625 sp<B0> * l2))
                            }
                        }
                        return Some(Velocity { beam: l3, fps: l4, at: l0.at, cdus: l0.cdus, antenna: l1 })
                    }
                    None => {
                        return None
                    }
                }
            fn42: sub $lr::antenna() -> Option<Antenna>
                var l0 now: int = 0
                @asm(effect: repeatable) TC LRANT
                @asm(effect: repeatable) TS (l0)
                return fn39 $lr::position(word: l0)
            fn43: sub $lr::move_antenna(l0 to: Antenna)
                var l1 bits: int = 0
                if (l0 == Antenna::Two) {
                    l1 = 4096
                }
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC LRMOVE
                @asm(effect: repeatable) RELINT
            fn44: sub $dsky::set(l0 register: int in 1..3, l1 value: Option<dp<B28> in -99999..99999>)
                var l2 zero: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                match l1 {
                    Some(l3) => {
                        @asm(effect: repeatable) DCA (l3)
                        @asm(effect: repeatable) DXCH PINVAL
                        @asm(effect: repeatable) CA (l2)
                        @asm(effect: repeatable) TC PINSETD
                    }
                    None => {
                        @asm(effect: repeatable) CA (l2)
                        @asm(effect: repeatable) TC PINBLANK
                    }
                }
            fn45: sub $dsky::set_octal(l0 register: int in 1..3, l1 value: int)
                var l2 zero: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) TS PINVAL
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) TC PINSETO
            fn46: sub $dsky::keyed(l0 register: int in 1..3) -> Option<dp<B28> in -99999..99999>
                var l1 value: dp<B28> in -99999..99999 = 0.0 dp<B28>
                var l2 asked: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) TC PINKEYED
                @asm(effect: repeatable) DXCH (l1)
                @asm(effect: repeatable) CA PINARG
                @asm(effect: repeatable) TS (l2)
                if (l2 == 0) {
                    return None
                }
                return Some(l1)
            fn47: sub $dsky::standard(l0 number: int in 0..99) -> bool
                var l1 found: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) TC PINSTD
                @asm(effect: repeatable) TS (l1)
                return (l1 != 0)
            fn48: sub $dsky::oper_err()
                var l0 zero: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TC OPERERR
            fn49: sub $dsky::display(l0 verb: int in 0..99, l1 noun: int in 0..99)
                var l2 zero: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) TS PINVAL
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) TC PINDISP
            fn50: state $dsky::flash(l0 verb: int in 0..99, l1 noun: int in 0..99) exits { exit0 proceeded(), exit1 terminated(), exit2 entered(r1: Option<dp<B28> in -99999..99999>, r2: Option<dp<B28> in -99999..99999>, r3: Option<dp<B28> in -99999..99999>) }
                var l2 zero: int = 0
                var l3 answer: int = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TS PINARG
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) TS PINVAL
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) TC PINFLASH
                @asm(effect: repeatable) TS (l3)
                if (l3 == 0) {
                    goto abort(alarm: 01502)
                }
                @asm(effect: repeatable) TC JOBSLEEP
                @asm(effect: repeatable) CA (l2)
                @asm(effect: repeatable) TC PINANSR
                @asm(effect: repeatable) TS (l3)
                if (l3 == 1) {
                    exit exit0 proceeded()
                }
                if (l3 == 2) {
                    exit exit1 terminated()
                }
                exit exit2 entered(r1: fn46 $dsky::keyed(register: 1), r2: fn46 $dsky::keyed(register: 2), r3: fn46 $dsky::keyed(register: 3))
            fn51: sub $pinball::next() -> Request
                var l0 key: Key = Key::Idle
                var l1 number: int in 0..99 = 0
                @asm(effect: repeatable) CA (l0)
                @asm(effect: repeatable) TC PINJKEY
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA PINARG
                @asm(effect: repeatable) TS (l1)
                return Request { key: l0, number: l1 }
            fn52: sub $pinball::show(l0 found: bool)
                var l1 zero: int = 0
                if l0 {
                    @asm(effect: repeatable) CA (l1)
                    @asm(effect: repeatable) TC PINSHOW
                } else {
                    @asm(effect: repeatable) CA (l1)
                    @asm(effect: repeatable) TC PINNOSHW
                }
            fn53: state MAIN.start()
                goto fn0 main()
            fn54: state DSKY.start()
                let l0 request: Request = fn51 $pinball::next()
                match l0.key {
                    Key::Idle => {
                    }
                    Key::Display => {
                        goto fn55 DSKY.show(number: l0.number)
                    }
                    _ => {
                        goto fn56 DSKY.answer(request: l0)
                    }
                }
                goto fn54 DSKY.start()
            fn55: state DSKY.show(l0 number: int in 0..99)
                fn52 $pinball::show(found: fn57 noun(number: l0))
                goto fn54 DSKY.start()
            fn56: state DSKY.answer(l0 request: Request)
                match l0.key {
                    Key::Load => {
                        if not fn58 load(number: l0.number) {
                            fn48 $dsky::oper_err()
                        }
                    }
                    Key::Extended => {
                        if not fn59 verb(number: l0.number) {
                            fn48 $dsky::oper_err()
                        }
                    }
                    Key::Program => {
                        goto fn60 change_program(number: l0.number)
                    }
                    _ => {
                    }
                }
                goto fn54 DSKY.start()
            fn57: sub noun(l0 number: int in 0..99) -> bool
                return fn47 $dsky::standard(number: l0)
            fn58: sub load(l0 number: int in 0..99) -> bool
                return false
            fn59: sub verb(l0 number: int in 0..99) -> bool
                return false
            fn60: state change_program(l0 number: int in 0..99)
                fn48 $dsky::oper_err()
                done
        "}
    );
}

#[test]
fn mir() {
    assert_eq!(
        dump(Stage::Mir),
        indoc! {"
            global0: var step: int in 0..2 = 0
            global1: var shown_x: int = 0
            global2: var shown_y: int = 0
            global3: var shown_z: int = 0
            body0: state main()
                s0: int  // local a
                s1: int  // temp
                s2: int  // temp
              bb0:
                s0 = 1
                s2 = add.checked s0, 2
                s1 = call body1 twice(s2)
                call body2 $tests::exit_with(s1)
                done
              bb1:
                unreachable
            body1: sub twice(s0) -> int
                s0: int  // param n
                s1: int  // temp
              bb0:
                s1 = add.checked s0, s0
                return s1
              bb1:
                unreachable
            body2: sub $tests::exit_with(s0)
                s0: int  // param value
              bb0:
                asm(repeatable) CAE (s0)
                asm(repeatable) XCH ASSRTVAL
                asm(repeatable) TC EXIT
                return
            body3: sub $task::schedule_at(s0, s1)
                s0: Task  // param which
                s1: dp<B28, cs>  // param time
              bb0:
                $core::disarm(s0)
                $core::arm(s0, at: s1)
                return
            body4: state $program::select(s0)
                s0: Program  // param next
              bb0:
                $core::select(s0)
                done
              bb1:
                unreachable
            body5: sub $dps::engine_on()
              bb0:
                asm(repeatable) INHINT
                asm(repeatable) TC ENGINEON
                asm(repeatable) RELINT
                return
            body6: sub $dps::engine_off()
              bb0:
                asm(repeatable) INHINT
                asm(repeatable) TC ENGINOFF
                asm(repeatable) RELINT
                return
            body7: sub $dps::set_thrust(s0)
                s0: sp<B16, m*kg/s2> in 0..43400  // param value
                s1: int  // var pulses
                s2: sp<B12, m*kg/s2>  // temp
                s3: dp<B13, m*kg/s2>  // temp
              bb0:
                s3 = mul s0, 0.07979583740234375 sp<B-3>
                s2 = convert.checked s3
                s1 = convert s2
                asm(repeatable) CA (s1)
                asm(repeatable) INHINT
                asm(repeatable) TC SETTHRST
                asm(repeatable) RELINT
                return
            body8: sub $dps::trim(s0, s1)
                s0: Drive  // param pitch
                s1: Drive  // param roll
                s2: int  // var bits
                s3: int  // local keep
              bb0:
                s2 = 0
                if s0 == Drive::Plus goto bb2 else bb3
              bb1:
                if s1 == Drive::Plus goto bb7 else bb8
              bb2:
                s2 = 256
                goto bb1
              bb3:
                if s0 == Drive::Minus goto bb4 else bb5
              bb4:
                s2 = 512
                goto bb1
              bb5:
                goto bb1
              bb6:
                s3 = sub.checked s2, 3840
                asm(repeatable) CA (s3)
                asm(repeatable) LXCH (s2)
                asm(repeatable) TC SETTRIM
                return
              bb7:
                s2 = add.checked s2, 1024
                goto bb6
              bb8:
                if s1 == Drive::Minus goto bb9 else bb10
              bb9:
                s2 = add.checked s2, 2048
                goto bb6
              bb10:
                goto bb6
            body9: sub $pipa::read() -> Reading
                s0: int  // var x
                s1: int  // var y
                s2: int  // var z
                s3: dp<B28, cs>  // var at
                s4: dp<B28, cs>  // var again
                s5: int  // var scaler
                s6: int  // var low
                s7: Reading  // temp
                s8: int  // var ticks
                s9: Reading  // temp
                s10: sp<B0, cs>  // temp
                s11: dp<B14, cs>  // temp
              bb0:
                s0 = 0
                s1 = 0
                s2 = 0
                s3 = 0.0 dp<B28>
                s4 = 0.0 dp<B28>
                s5 = 0
                s6 = 31
                asm(repeatable) INHINT
                asm(repeatable) CA PIPAX
                asm(repeatable) TS (s0)
                asm(repeatable) CA PIPAY
                asm(repeatable) TS (s1)
                asm(repeatable) CA PIPAZ
                asm(repeatable) TS (s2)
                asm(repeatable) DCA TIME2
                asm(repeatable) DXCH (s3)
                asm(repeatable) TC READSCAL
                asm(repeatable) MASK (s6)
                asm(repeatable) XCH (s5)
                asm(repeatable) DCA TIME2
                asm(repeatable) DXCH (s4)
                asm(repeatable) RELINT
                if s4 != s3 goto bb1 else bb2
              bb1:
                s7[0] = s0
                s7[1] = s1
                s7[2] = s2
                s7[3] = s3
                s7[5] = 0.96875 sp<B0>
                return s7
              bb2:
                s8 = sub.checked s5, 16
                if s8 < 0 goto bb4 else bb5
              bb3:
                goto bb2
              bb4:
                s8 = add.checked s8, 32
                goto bb5
              bb5:
                s11 = mul 0.03125 sp<B0>, s8
                s9[5] = convert.checked s11
                s9[0] = s0
                s9[1] = s1
                s9[2] = s2
                s9[3] = s3
                return s9
              bb6:
                unreachable
            body10: sub $imu::ones(s0) -> sp<B-1, rev>
                s0: sp<B-1, rev>  // param raw
                s1: sp<B-1, rev>  // temp
              bb0:
                if s0 < 0.0 sp<B-1> goto bb1 else bb2
              bb1:
                s1 = sub.wrap s0, 0.000030517578125 sp<B-1>
                return s1
              bb2:
                return s0
              bb3:
                goto bb2
              bb4:
                unreachable
            body11: sub $imu::from_counts(s0, s1, s2) -> Cdus
                s0: sp<B-1, rev>  // param x
                s1: sp<B-1, rev>  // param y
                s2: sp<B-1, rev>  // param z
                s3: Cdus  // temp
                s4: sp<B-1, rev>  // temp
                s5: sp<B-1, rev>  // temp
                s6: sp<B-1, rev>  // temp
              bb0:
                s4 = call body10 $imu::ones(s0)
                s5 = call body10 $imu::ones(s1)
                s6 = call body10 $imu::ones(s2)
                s3[0] = s4
                s3[1] = s5
                s3[2] = s6
                return s3
              bb1:
                unreachable
            body12: sub $imu::cdus() -> Cdus
                s0: sp<B-1, rev>  // var x
                s1: sp<B-1, rev>  // var y
                s2: sp<B-1, rev>  // var z
                s3: Cdus  // temp
              bb0:
                s0 = 0.0 sp<B-1>
                s1 = 0.0 sp<B-1>
                s2 = 0.0 sp<B-1>
                asm(repeatable) INHINT
                asm(repeatable) CA CDUX
                asm(repeatable) TS (s0)
                asm(repeatable) CA CDUY
                asm(repeatable) TS (s1)
                asm(repeatable) CA CDUZ
                asm(repeatable) TS (s2)
                asm(repeatable) RELINT
                s3 = call body11 $imu::from_counts(s0, s1, s2)
                return s3
              bb1:
                unreachable
            body13: sub $imu::task_cdus() -> Cdus
                s0: sp<B-1, rev>  // var x
                s1: sp<B-1, rev>  // var y
                s2: sp<B-1, rev>  // var z
                s3: Cdus  // temp
                s4: sp<B-1, rev>  // temp
                s5: sp<B-1, rev>  // temp
                s6: sp<B-1, rev>  // temp
              bb0:
                s0 = 0.0 sp<B-1>
                s1 = 0.0 sp<B-1>
                s2 = 0.0 sp<B-1>
                asm(repeatable) CA CDUX
                asm(repeatable) TS (s0)
                asm(repeatable) CA CDUY
                asm(repeatable) TS (s1)
                asm(repeatable) CA CDUZ
                asm(repeatable) TS (s2)
                s4 = call body10 $imu::ones(s0)
                s5 = call body10 $imu::ones(s1)
                s6 = call body10 $imu::ones(s2)
                s3[0] = s4
                s3[1] = s5
                s3[2] = s6
                return s3
              bb1:
                unreachable
            body14: sub $lm::rod_clicks() -> int
                s0: int  // var n
              bb0:
                s0 = 0
                asm(repeatable) CA RODCOUNT
                asm(repeatable) TS (s0)
                return s0
              bb1:
                unreachable
            body15: sub $lm::att_hold() -> bool
                s0: int  // var bits
                s1: int  // var b13
                s2: bool  // temp
              bb0:
                s0 = 0
                s1 = 4096
                asm(repeatable) TC READ31
                asm(repeatable) MASK (s1)
                asm(repeatable) TS (s0)
                if s0 == 0 goto bb1 else bb2
              bb1:
                s2 = true
                goto bb3
              bb2:
                s2 = false
                goto bb3
              bb3:
                return s2
              bb4:
                unreachable
            body16: sub $lm::rhc_out() -> bool
                s0: int  // var bits
                s1: bool  // temp
              bb0:
                s0 = 0
                asm(repeatable) TC READ31
                asm(repeatable) TS (s0)
                asm(repeatable) CS (s0)
                asm(repeatable) TS (s0)
                if s0 < 0 goto bb1 else bb2
              bb1:
                s1 = true
                goto bb3
              bb2:
                s1 = false
                goto bb3
              bb3:
                return s1
              bb4:
                unreachable
            body17: sub $lm::rhc() -> Rhc
                s0: int  // var bits
                s1: int  // var six
                s2: Rhc  // temp
                s3: int in -1..1  // temp
                s4: int in -1..1  // temp
                s5: int in -1..1  // temp
              bb0:
                s0 = 0
                s1 = 63
                asm(repeatable) TC READ31
                asm(repeatable) TS (s0)
                asm(repeatable) CS (s0)
                asm(repeatable) MASK (s1)
                asm(repeatable) TS (s0)
                s3 = call body18 $lm::way(s0, 1, 2)
                s4 = call body18 $lm::way(s0, 4, 8)
                s5 = call body18 $lm::way(s0, 16, 32)
                s2[0] = s3
                s2[1] = s4
                s2[2] = s5
                return s2
              bb1:
                unreachable
            body18: sub $lm::way(s0, s1, s2) -> int in -1..1
                s0: int  // param bits
                s1: int  // param plus
                s2: int  // param minus
                s3: int  // var p
                s4: int  // var m
              bb0:
                s3 = 0
                s4 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s1)
                asm(repeatable) TS (s3)
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s2)
                asm(repeatable) TS (s4)
                if s3 != 0 goto bb3 else bb2
              bb1:
                return 1
              bb2:
                if s4 != 0 goto bb7 else bb6
              bb3:
                if s4 == 0 goto bb1 else bb2
              bb4:
                goto bb2
              bb5:
                return -1
              bb6:
                return 0
              bb7:
                if s3 == 0 goto bb5 else bb6
              bb8:
                goto bb6
              bb9:
                unreachable
            body19: sub $rcs::ch6(s0) -> int
                s0: Torque  // param yaw
              bb0:
                if s0 == Torque::Plus goto bb2 else bb3
              bb1:
                unreachable
              bb2:
                return 85
              bb3:
                if s0 == Torque::Minus goto bb5 else bb6
              bb4:
                goto bb1
              bb5:
                return 170
              bb6:
                return 0
              bb7:
                goto bb1
              bb8:
                goto bb1
            body20: sub $rcs::sign(s0) -> int in -1..1
                s0: Torque  // param t
              bb0:
                if s0 == Torque::Plus goto bb2 else bb3
              bb1:
                unreachable
              bb2:
                return 1
              bb3:
                if s0 == Torque::Minus goto bb5 else bb6
              bb4:
                goto bb1
              bb5:
                return -1
              bb6:
                return 0
              bb7:
                goto bb1
              bb8:
                goto bb1
            body21: sub $rcs::ch5(s0, s1) -> int
                s0: Torque  // param pitch
                s1: Torque  // param roll
                s2: int in -1..1  // local q
                s3: int in -1..1  // local r
                s4: int  // local u
                s5: int  // local v
                s6: int  // var word
              bb0:
                s2 = call body20 $rcs::sign(s0)
                s3 = call body20 $rcs::sign(s1)
                s4 = add.checked s2, s3
                s5 = sub.checked s3, s2
                s6 = 0
                if s4 > 0 goto bb1 else bb3
              bb1:
                s6 = 132
                goto bb2
              bb2:
                if s5 > 0 goto bb6 else bb8
              bb3:
                if s4 < 0 goto bb4 else bb5
              bb4:
                s6 = 72
                goto bb5
              bb5:
                goto bb2
              bb6:
                s6 = add.checked s6, 33
                goto bb7
              bb7:
                return s6
              bb8:
                if s5 < 0 goto bb9 else bb10
              bb9:
                s6 = add.checked s6, 18
                goto bb10
              bb10:
                goto bb7
              bb11:
                unreachable
            body22: sub $rcs::fire(s0, s1, s2)
                s0: Torque  // param yaw
                s1: Torque  // param pitch
                s2: Torque  // param roll
                s3: int  // temp
                s4: int  // temp
              bb0:
                s3 = call body21 $rcs::ch5(s1, s2)
                s4 = call body19 $rcs::ch6(s0)
                call body27 $rcs::set(s3, s4)
                return
            body23: sub $rcs::fire_axes(s0, s1, s2, s3)
                s0: Jets  // param jets
                s1: Torque  // param p
                s2: Torque  // param u
                s3: Torque  // param v
                s4: int in 0..132  // var uw
                s5: int in 0..33  // var vw
                s6: int  // var c5
                s7: int  // var c6
                s8: int  // local m5
                s9: int  // local m6
              bb0:
                s4 = 0
                s5 = 0
                if s2 == Torque::Plus goto bb2 else bb3
              bb1:
                if s3 == Torque::Plus goto bb7 else bb8
              bb2:
                s4 = 132
                goto bb1
              bb3:
                if s2 == Torque::Minus goto bb4 else bb5
              bb4:
                s4 = 72
                goto bb1
              bb5:
                goto bb1
              bb6:
                s6 = add.checked s4, s5
                s7 = call body19 $rcs::ch6(s1)
                s8 = s0[0]
                s9 = s0[1]
                asm(repeatable) CA (s8)
                asm(repeatable) MASK (s6)
                asm(repeatable) TS (s6)
                asm(repeatable) CA (s9)
                asm(repeatable) MASK (s7)
                asm(repeatable) TS (s7)
                call body27 $rcs::set(s6, s7)
                return
              bb7:
                s5 = 33
                goto bb6
              bb8:
                if s3 == Torque::Minus goto bb9 else bb10
              bb9:
                s5 = 18
                goto bb6
              bb10:
                goto bb6
            body24: sub $rcs::open() -> Jets
                s0: int  // var closed
                s1: int  // var jets
                s2: int  // var moved
                s3: int  // var bits
                s4: int  // var by
                s5: int in 0..5  // var a
                s6: int in 0..80  // var b
                s7: int in 0..10  // var c
                s8: int in 0..160  // var d
                s9: int  // temp
                s10: int  // temp
                s11: int  // temp
                s12: int  // temp
                s13: Jets  // temp
                s14: int  // temp
                s15: int  // temp
                s16: int  // temp
              bb0:
                s0 = 0
                asm(repeatable) TC READ32
                asm(repeatable) TS (s0)
                asm(repeatable) CS (s0)
                asm(repeatable) TS (s0)
                s1 = 0
                s2 = 0
                s3 = 35
                s4 = 2
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s3)
                asm(repeatable) MP (s4)
                asm(repeatable) LXCH (s1)
                s3 = 16
                s4 = 8
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s3)
                asm(repeatable) MP (s4)
                asm(repeatable) LXCH (s2)
                asm(repeatable) CA (s2)
                asm(repeatable) AD (s1)
                asm(repeatable) TS (s1)
                s3 = 196
                s4 = 4096
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s3)
                asm(repeatable) MP (s4)
                asm(repeatable) AD (s1)
                asm(repeatable) TS (s1)
                s3 = 8
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s3)
                asm(repeatable) AD (s1)
                asm(repeatable) TS (s1)
                s3 = 255
                asm(repeatable) CS (s1)
                asm(repeatable) MASK (s3)
                asm(repeatable) TS (s1)
                s5 = 0
                s6 = 0
                s7 = 0
                s8 = 0
                s9 = call body25 $rcs::shut(s0, 40)
                if s9 == 0 goto bb1 else bb2
              bb1:
                s5 = 5
                goto bb2
              bb2:
                s10 = call body25 $rcs::shut(s0, 65)
                if s10 == 0 goto bb3 else bb4
              bb3:
                s6 = 80
                goto bb4
              bb4:
                s11 = call body25 $rcs::shut(s0, 132)
                if s11 == 0 goto bb5 else bb6
              bb5:
                s7 = 10
                goto bb6
              bb6:
                s12 = call body25 $rcs::shut(s0, 18)
                if s12 == 0 goto bb7 else bb8
              bb7:
                s8 = 160
                goto bb8
              bb8:
                s16 = add.checked s5, s6
                s15 = add.checked s16, s7
                s13[1] = add.checked s15, s8
                s13[0] = s1
                return s13
              bb9:
                unreachable
            body25: sub $rcs::shut(s0, s1) -> int
                s0: int  // param closed
                s1: int  // param valves
                s2: int  // var v
              bb0:
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s1)
                asm(repeatable) TS (s2)
                return s2
              bb1:
                unreachable
            body26: sub $rcs::off()
              bb0:
                call body27 $rcs::set(0, 0)
                return
            body27: sub $rcs::set(s0, s1)
                s0: int  // param ch5
                s1: int  // param ch6
                s2: int  // var l
              bb0:
                s2 = s1
                asm(repeatable) CA (s0)
                asm(repeatable) LXCH (s2)
                asm(repeatable) TC SETJETS
                return
            body28: sub $att::gimbal_to_body(s0) -> Gp
                s0: Cdus  // param cdus
                s1: sp<B0>  // local sx
                s2: sp<B0>  // local cx
                s3: sp<B0>  // local cz
                s4: Gp  // temp
                s5: sp<B0>  // temp
                s6: sp<B0>  // temp
                s7: dp<B0>  // temp
                s8: sp<B0>  // temp
                s9: sp<B0>  // temp
                s10: dp<B0>  // temp
              bb0:
                s1 = sin s0[0]
                s2 = cos s0[0]
                s3 = cos s0[2]
                s4[0] = sin s0[2]
                s7 = mul s3, s2
                s4[1] = convert.checked s7
                s10 = mul s3, s1
                s9 = convert.checked s10
                s4[2] = neg s9
                s4[3] = s1
                s4[4] = s2
                return s4
              bb1:
                unreachable
            body29: sub $att::to_body(s0, s1) -> Body
                s0: Gp  // param m
                s1: Cdus  // param d
                s2: Body  // temp
                s3: sp<B-1, rev>  // temp
                s4: dp<B-1, rev>  // temp
                s5: dp<B-1, rev>  // temp
                s6: dp<B-1, rev>  // temp
                s7: sp<B-1, rev>  // temp
                s8: dp<B-1, rev>  // temp
                s9: dp<B-1, rev>  // temp
                s10: dp<B-1, rev>  // temp
                s11: sp<B-1, rev>  // temp
                s12: dp<B-1, rev>  // temp
                s13: dp<B-1, rev>  // temp
                s14: dp<B-1, rev>  // temp
              bb0:
                s5 = convert s1[0]
                s6 = mul s0[0], s1[1]
                s4 = add.saturate s5, s6
                s2[0] = convert.checked s4
                s9 = mul s0[1], s1[1]
                s10 = mul s0[3], s1[2]
                s8 = add.saturate s9, s10
                s2[1] = convert.checked s8
                s13 = mul s0[2], s1[1]
                s14 = mul s0[4], s1[2]
                s12 = add.saturate s13, s14
                s2[2] = convert.checked s12
                return s2
              bb1:
                unreachable
            body30: sub $att::smnb(s0) -> mat<dp<B1>>
                s0: Cdus  // param cdus
                s1: sp<B0>  // local sx
                s2: sp<B0>  // local cx
                s3: sp<B0>  // local sy
                s4: sp<B0>  // local cy
                s5: sp<B0>  // local sz
                s6: sp<B0>  // local cz
                s7: mat<dp<B1>>  // temp
                s8: vec<dp<B1>>  // temp
                s9: dp<B1>  // temp
                s10: dp<B1>  // temp
                s11: dp<B1>  // temp
                s12: dp<B1>  // temp
                s13: vec<dp<B1>>  // temp
                s14: dp<B1>  // temp
                s15: dp<B1>  // temp
                s16: dp<B1>  // temp
                s17: dp<B1>  // temp
                s18: dp<B1>  // temp
                s19: dp<B1>  // temp
                s20: dp<B1>  // temp
                s21: vec<dp<B1>>  // temp
                s22: dp<B1>  // temp
                s23: dp<B1>  // temp
                s24: dp<B1>  // temp
                s25: dp<B1>  // temp
                s26: dp<B1>  // temp
                s27: dp<B1>  // temp
                s28: dp<B1>  // temp
                s29: dp<B1>  // temp
              bb0:
                s1 = sin s0[0]
                s2 = cos s0[0]
                s3 = sin s0[1]
                s4 = cos s0[1]
                s5 = sin s0[2]
                s6 = cos s0[2]
                s9 = call body31 $att::times(s4, s6)
                s8[2] = convert s5
                s12 = call body31 $att::times(s3, s6)
                s8[4] = neg s12
                s8[0] = s9
                s15 = call body31 $att::times(s1, s3)
                s16 = call body32 $att::times3(s2, s5, s4)
                s13[0] = sub.saturate s15, s16
                s17 = call body31 $att::times(s2, s6)
                s19 = call body32 $att::times3(s2, s5, s3)
                s20 = call body31 $att::times(s1, s4)
                s13[4] = add.saturate s19, s20
                s13[2] = s17
                s23 = call body32 $att::times3(s1, s5, s4)
                s24 = call body31 $att::times(s2, s3)
                s21[0] = add.saturate s23, s24
                s26 = call body31 $att::times(s1, s6)
                s21[2] = neg s26
                s28 = call body31 $att::times(s2, s4)
                s29 = call body32 $att::times3(s1, s5, s3)
                s21[4] = sub.saturate s28, s29
                s7[0] = s8
                s7[6] = s13
                s7[12] = s21
                return s7
              bb1:
                unreachable
            body31: sub $att::times(s0, s1) -> dp<B1>
                s0: sp<B0>  // param a
                s1: sp<B0>  // param b
                s2: dp<B1>  // temp
                s3: dp<B0>  // temp
              bb0:
                s3 = mul s0, s1
                s2 = convert s3
                return s2
              bb1:
                unreachable
            body32: sub $att::times3(s0, s1, s2) -> dp<B1>
                s0: sp<B0>  // param a
                s1: sp<B0>  // param b
                s2: sp<B0>  // param c
                s3: dp<B1>  // temp
                s4: sp<B0>  // temp
                s5: dp<B0>  // temp
              bb0:
                s5 = mul s0, s1
                s4 = convert.checked s5
                s3 = call body31 $att::times(s4, s2)
                return s3
              bb1:
                unreachable
            body33: sub $fdai::steps(s0) -> int
                s0: sp<B-1, rev>  // param e
                s1: int  // local n
                s2: dp<B11, rev>  // temp
              bb0:
                s2 = mul s0, 3276.75 sp<B12>
                s1 = convert.checked s2
                if s1 > 384 goto bb1 else bb2
              bb1:
                return 384
              bb2:
                if s1 < -384 goto bb4 else bb5
              bb3:
                goto bb2
              bb4:
                return -384
              bb5:
                return s1
              bb6:
                goto bb5
              bb7:
                unreachable
            body34: sub $fdai::show(s0)
                s0: Body  // param e
                s1: int in 0..2  // temp
                s2: int  // local keep
                s3: int  // var bits
                s4: int  // var on
                s5: int in 0..2  // temp
                s6: int  // local keep
                s7: int  // local x
                s8: int  // local y
                s9: int  // local z
                s10: int  // local dx
                s11: int  // temp
                s12: int  // local dy
                s13: int  // temp
                s14: int  // local dz
                s15: int  // temp
              bb0:
                s1 = step
                if s1 == 1 goto bb1 else bb2
              bb1:
                s2 = -32
                s3 = 32
                asm(repeatable) CA (s2)
                asm(repeatable) LXCH (s3)
                asm(repeatable) TC NEEDSET
                step = 2
                return
              bb2:
                s4 = 0
                s5 = step
                if s5 == 2 goto bb4 else bb5
              bb3:
                goto bb2
              bb4:
                asm(repeatable) TC NEEDBIT
                asm(repeatable) TS (s4)
                goto bb5
              bb5:
                if s4 == 0 goto bb6 else bb7
              bb6:
                asm(repeatable) CA (s4)
                asm(repeatable) TS CDUXCMD
                asm(repeatable) TS CDUYCMD
                asm(repeatable) TS CDUZCMD
                s6 = -32
                asm(repeatable) CA (s6)
                asm(repeatable) LXCH (s4)
                asm(repeatable) TC NEEDSET
                step = 1
                shown_x = 0
                shown_y = 0
                shown_z = 0
                return
              bb7:
                s7 = call body33 $fdai::steps(s0[0])
                s8 = call body33 $fdai::steps(s0[1])
                s9 = call body33 $fdai::steps(s0[2])
                s11 = shown_x
                s10 = sub.wrap s7, s11
                s13 = shown_y
                s12 = sub.wrap s8, s13
                s15 = shown_z
                s14 = sub.wrap s9, s15
                asm(repeatable) CA (s10)
                asm(repeatable) ADS CDUXCMD
                asm(repeatable) CA (s12)
                asm(repeatable) ADS CDUYCMD
                asm(repeatable) CA (s14)
                asm(repeatable) ADS CDUZCMD
                asm(repeatable) TC NEEDGO
                shown_x = s7
                shown_y = s8
                shown_z = s9
                return
              bb8:
                goto bb7
            body35: sub $lr::request(s0) -> bool
                s0: Beam  // param beam
                s1: int  // var select
                s2: int  // var asked
                s3: bool  // temp
              bb0:
                s1 = 15
                if s0 == Beam::VelX goto bb2 else bb3
              bb1:
                s2 = 0
                asm(repeatable) CA (s1)
                asm(repeatable) INHINT
                asm(repeatable) TC LRREQ
                asm(repeatable) RELINT
                asm(repeatable) TS (s2)
                if s2 != 0 goto bb8 else bb9
              bb2:
                s1 = 12
                goto bb1
              bb3:
                if s0 == Beam::VelY goto bb4 else bb5
              bb4:
                s1 = 13
                goto bb1
              bb5:
                if s0 == Beam::VelZ goto bb6 else bb7
              bb6:
                s1 = 14
                goto bb1
              bb7:
                goto bb1
              bb8:
                s3 = true
                goto bb10
              bb9:
                s3 = false
                goto bb10
              bb10:
                return s3
              bb11:
                unreachable
            body36: sub $lr::last() -> Raw
                s0: int  // var status
                s1: int  // var count
                s2: int  // var select
                s3: int  // var now
                s4: int  // var asked
                s5: dp<B28, cs>  // var at
                s6: sp<B-1, rev>  // var x
                s7: sp<B-1, rev>  // var y
                s8: sp<B-1, rev>  // var z
                s9: Cdus  // local cdus
                s10: Raw  // temp
              bb0:
                s0 = 0
                s1 = 0
                s2 = 0
                s3 = 0
                s4 = 0
                s5 = 0.0 dp<B28>
                s6 = 0.0 sp<B-1>
                s7 = 0.0 sp<B-1>
                s8 = 0.0 sp<B-1>
                asm(repeatable) INHINT
                asm(repeatable) CA LRSTAT
                asm(repeatable) TS (s0)
                asm(repeatable) CA LRCOUNT
                asm(repeatable) TS (s1)
                asm(repeatable) CA LRSEL
                asm(repeatable) TS (s2)
                asm(repeatable) CA LR33
                asm(repeatable) TS (s3)
                asm(repeatable) CA LRREQ33
                asm(repeatable) TS (s4)
                asm(repeatable) DCA LRTIME
                asm(repeatable) DXCH (s5)
                asm(repeatable) CA LRCDUX
                asm(repeatable) TS (s6)
                asm(repeatable) CA LRCDUY
                asm(repeatable) TS (s7)
                asm(repeatable) CA LRCDUZ
                asm(repeatable) TS (s8)
                asm(repeatable) RELINT
                s9 = call body11 $imu::from_counts(s6, s7, s8)
                s10[0] = s0
                s10[1] = s1
                s10[2] = s2
                s10[3] = s3
                s10[4] = s4
                s10[5] = s5
                s10[7] = s9
                return s10
              bb1:
                unreachable
            body37: sub $lr::clear(s0, s1) -> bool
                s0: int  // param word
                s1: int  // param bit
                s2: int  // var v
                s3: bool  // temp
              bb0:
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) MASK (s1)
                asm(repeatable) TS (s2)
                if s2 == 0 goto bb1 else bb2
              bb1:
                s3 = true
                goto bb3
              bb2:
                s3 = false
                goto bb3
              bb3:
                return s3
              bb4:
                unreachable
            body38: sub $lr::judge(s0, s1) -> Option<Antenna>
                s0: Raw  // param r
                s1: int  // param good
                s2: bool  // temp
                s3: bool  // temp
                s4: bool  // local low
                s5: bool  // temp
                s6: Option<Antenna>  // temp
              bb0:
                if s0[0] == 0 goto bb1 else bb4
              bb1:
                return None
              bb2:
                s4 = call body37 $lr::clear(s0[3], 256)
                s5 = call body37 $lr::clear(s0[4], 256)
                if s4 != s5 goto bb6 else bb7
              bb3:
                s3 = call body37 $lr::clear(s0[4], s1)
                if s3 goto bb2 else bb1
              bb4:
                s2 = call body37 $lr::clear(s0[3], s1)
                if s2 goto bb3 else bb1
              bb5:
                goto bb2
              bb6:
                return None
              bb7:
                s6 = call body39 $lr::position(s0[3])
                return s6
              bb8:
                goto bb7
              bb9:
                unreachable
            body39: sub $lr::position(s0) -> Option<Antenna>
                s0: int  // param word
                s1: bool  // temp
                s2: Option<Antenna>  // temp
                s3: bool  // temp
                s4: Option<Antenna>  // temp
              bb0:
                s1 = call body37 $lr::clear(s0, 32)
                if s1 goto bb1 else bb2
              bb1:
                s2[0] = Antenna::One
                return s2
              bb2:
                s3 = call body37 $lr::clear(s0, 64)
                if s3 goto bb4 else bb5
              bb3:
                goto bb2
              bb4:
                s4[0] = Antenna::Two
                return s4
              bb5:
                return None
              bb6:
                goto bb5
              bb7:
                unreachable
            body40: sub $lr::range() -> Option<Range>
                s0: Raw  // local r
                s1: Option<Range>  // temp
                s2: Option<Antenna>  // temp
                s3: Antenna  // local antenna
                s4: dp<B18, ft>  // var ft
                s5: dp<B17, ft>  // temp
                s6: bool  // temp
                s7: dp<B15, ft>  // temp
                s8: Option<Range>  // temp
                s9: Range  // temp
                s10: Option<Range>  // temp
              bb0:
                s0 = call body36 $lr::last()
                if s0[2] != 7 goto bb1 else bb2
              bb1:
                s1[0] = 0.0 dp<B18>
                s1[2] = 0.0 dp<B28>
                s1[4] = 0.0 sp<B-1>
                s1[5] = 0.0 sp<B-1>
                s1[6] = 0.0 sp<B-1>
                s1[7] = Antenna::One
                s1[8] = false
                return s1
              bb2:
                s2 = call body38 $lr::judge(s0, 16)
                if s2 == None goto bb6 else bb5
              bb3:
                goto bb2
              bb4:
                unreachable
              bb5:
                s3 = s2[0]
                s5 = mul 5.39501953125 sp<B3>, s0[1]
                s4 = convert s5
                s6 = call body37 $lr::clear(s0[3], 256)
                if s6 goto bb7 else bb8
              bb6:
                s10[0] = 0.0 dp<B18>
                s10[2] = 0.0 dp<B28>
                s10[4] = 0.0 sp<B-1>
                s10[5] = 0.0 sp<B-1>
                s10[6] = 0.0 sp<B-1>
                s10[7] = Antenna::One
                s10[8] = false
                return s10
              bb7:
                s7 = mul 1.0789794921875 sp<B1>, s0[1]
                s4 = convert s7
                goto bb8
              bb8:
                s9[0] = s4
                s9[2] = s0[5]
                s9[4] = s0[7]
                s9[7] = s3
                s8[0] = s9
                s8[8] = true
                return s8
              bb9:
                goto bb4
              bb10:
                goto bb4
            body41: sub $lr::velocity() -> Option<Velocity>
                s0: Raw  // local r
                s1: Option<Velocity>  // temp
                s2: Option<Antenna>  // temp
                s3: Antenna  // local antenna
                s4: int  // local counts
                s5: Beam  // var beam
                s6: dp<B15, ft/s>  // var fps
                s7: dp<B14, ft/s>  // temp
                s8: dp<B14, ft/s>  // temp
                s9: Option<Velocity>  // temp
                s10: Velocity  // temp
                s11: Option<Velocity>  // temp
              bb0:
                s0 = call body36 $lr::last()
                if s0[2] < 4 goto bb1 else bb3
              bb1:
                s1[0] = Beam::VelX
                s1[1] = 0.0 dp<B15>
                s1[3] = 0.0 dp<B28>
                s1[5] = 0.0 sp<B-1>
                s1[6] = 0.0 sp<B-1>
                s1[7] = 0.0 sp<B-1>
                s1[8] = Antenna::One
                s1[9] = false
                return s1
              bb2:
                s2 = call body38 $lr::judge(s0, 128)
                if s2 == None goto bb7 else bb6
              bb3:
                if s0[2] > 6 goto bb1 else bb2
              bb4:
                goto bb2
              bb5:
                unreachable
              bb6:
                s3 = s2[0]
                s4 = sub.wrap s0[1], 12288
                s5 = Beam::VelX
                s7 = mul -0.64398193359375 sp<B0>, s4
                s6 = convert s7
                if s0[2] == 5 goto bb8 else bb10
              bb7:
                s11[0] = Beam::VelX
                s11[1] = 0.0 dp<B15>
                s11[3] = 0.0 dp<B28>
                s11[5] = 0.0 sp<B-1>
                s11[6] = 0.0 sp<B-1>
                s11[7] = 0.0 sp<B-1>
                s11[8] = Antenna::One
                s11[9] = false
                return s11
              bb8:
                s5 = Beam::VelY
                s6 = mul 1.2119140625 sp<B1>, s4
                goto bb9
              bb9:
                s10[0] = s5
                s10[1] = s6
                s10[3] = s0[5]
                s10[5] = s0[7]
                s10[8] = s3
                s9[0] = s10
                s9[9] = true
                return s9
              bb10:
                if s0[2] == 6 goto bb11 else bb12
              bb11:
                s5 = Beam::VelZ
                s8 = mul 0.8668212890625 sp<B0>, s4
                s6 = convert s8
                goto bb12
              bb12:
                goto bb9
              bb13:
                goto bb5
              bb14:
                goto bb5
            body42: sub $lr::antenna() -> Option<Antenna>
                s0: int  // var now
                s1: Option<Antenna>  // temp
              bb0:
                s0 = 0
                asm(repeatable) TC LRANT
                asm(repeatable) TS (s0)
                s1 = call body39 $lr::position(s0)
                return s1
              bb1:
                unreachable
            body43: sub $lr::move_antenna(s0)
                s0: Antenna  // param to
                s1: int  // var bits
              bb0:
                s1 = 0
                if s0 == Antenna::Two goto bb1 else bb2
              bb1:
                s1 = 4096
                goto bb2
              bb2:
                asm(repeatable) CA (s1)
                asm(repeatable) INHINT
                asm(repeatable) TC LRMOVE
                asm(repeatable) RELINT
                return
            body44: sub $dsky::set(s0, s1)
                s0: int in 1..3  // param register
                s1: Option<dp<B28> in -99999..99999>  // param value
                s2: int  // var zero
                s3: dp<B28> in -99999..99999  // local v
              bb0:
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                if s1[2] goto bb2 else bb3
              bb1:
                return
              bb2:
                s3 = s1[0]
                asm(repeatable) DCA (s3)
                asm(repeatable) DXCH PINVAL
                asm(repeatable) CA (s2)
                asm(repeatable) TC PINSETD
                goto bb1
              bb3:
                asm(repeatable) CA (s2)
                asm(repeatable) TC PINBLANK
                goto bb1
            body45: sub $dsky::set_octal(s0, s1)
                s0: int in 1..3  // param register
                s1: int  // param value
                s2: int  // var zero
              bb0:
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                asm(repeatable) CA (s1)
                asm(repeatable) TS PINVAL
                asm(repeatable) CA (s2)
                asm(repeatable) TC PINSETO
                return
            body46: sub $dsky::keyed(s0) -> Option<dp<B28> in -99999..99999>
                s0: int in 1..3  // param register
                s1: dp<B28> in -99999..99999  // var value
                s2: int  // var asked
                s3: Option<dp<B28> in -99999..99999>  // temp
                s4: Option<dp<B28> in -99999..99999>  // temp
              bb0:
                s1 = 0.0 dp<B28>
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                asm(repeatable) CA (s2)
                asm(repeatable) TC PINKEYED
                asm(repeatable) DXCH (s1)
                asm(repeatable) CA PINARG
                asm(repeatable) TS (s2)
                if s2 == 0 goto bb1 else bb2
              bb1:
                s3[0] = 0.0 dp<B28>
                s3[2] = false
                return s3
              bb2:
                s4[0] = s1
                s4[2] = true
                return s4
              bb3:
                goto bb2
              bb4:
                unreachable
            body47: sub $dsky::standard(s0) -> bool
                s0: int in 0..99  // param number
                s1: int  // var found
                s2: bool  // temp
              bb0:
                s1 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                asm(repeatable) CA (s1)
                asm(repeatable) TC PINSTD
                asm(repeatable) TS (s1)
                if s1 != 0 goto bb1 else bb2
              bb1:
                s2 = true
                goto bb3
              bb2:
                s2 = false
                goto bb3
              bb3:
                return s2
              bb4:
                unreachable
            body48: sub $dsky::oper_err()
                s0: int  // var zero
              bb0:
                s0 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TC OPERERR
                return
            body49: sub $dsky::display(s0, s1)
                s0: int in 0..99  // param verb
                s1: int in 0..99  // param noun
                s2: int  // var zero
              bb0:
                s2 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                asm(repeatable) CA (s1)
                asm(repeatable) TS PINVAL
                asm(repeatable) CA (s2)
                asm(repeatable) TC PINDISP
                return
            body50: state $dsky::flash(s0, s1, s2)
                s0: int in 0..99  // param verb
                s1: int in 0..99  // param noun
                s2: int  // param $site
                s3: int  // var zero
                s4: int  // var answer
                s5: Option<dp<B28> in -99999..99999>  // temp
                s6: Option<dp<B28> in -99999..99999>  // temp
                s7: Option<dp<B28> in -99999..99999>  // temp
              bb0:
                s3 = 0
                s4 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TS PINARG
                asm(repeatable) CA (s1)
                asm(repeatable) TS PINVAL
                asm(repeatable) CA (s3)
                asm(repeatable) TC PINFLASH
                asm(repeatable) TS (s4)
                if s4 == 0 goto bb1 else bb2
              bb1:
                goto abort(alarm: 01502)
              bb2:
                asm(repeatable) TC JOBSLEEP
                asm(repeatable) CA (s3)
                asm(repeatable) TC PINANSR
                asm(repeatable) TS (s4)
                if s4 == 1 goto bb4 else bb5
              bb3:
                goto bb2
              bb4:
                done
              bb5:
                if s4 == 2 goto bb7 else bb8
              bb6:
                goto bb5
              bb7:
                done
              bb8:
                s5 = call body46 $dsky::keyed(1)
                s6 = call body46 $dsky::keyed(2)
                s7 = call body46 $dsky::keyed(3)
                done
              bb9:
                goto bb8
              bb10:
                unreachable
            body51: sub $pinball::next() -> Request
                s0: Key  // var key
                s1: int in 0..99  // var number
                s2: Request  // temp
              bb0:
                s0 = Key::Idle
                s1 = 0
                asm(repeatable) CA (s0)
                asm(repeatable) TC PINJKEY
                asm(repeatable) TS (s0)
                asm(repeatable) CA PINARG
                asm(repeatable) TS (s1)
                s2[0] = s0
                s2[1] = s1
                return s2
              bb1:
                unreachable
            body52: sub $pinball::show(s0)
                s0: bool  // param found
                s1: int  // var zero
              bb0:
                s1 = 0
                if s0 goto bb1 else bb3
              bb1:
                asm(repeatable) CA (s1)
                asm(repeatable) TC PINSHOW
                goto bb2
              bb2:
                return
              bb3:
                asm(repeatable) CA (s1)
                asm(repeatable) TC PINNOSHW
                goto bb2
            body53: state MAIN.start()  // start of job MAIN
              bb0:
                goto state body0()
              bb1:
                unreachable
            body54: state DSKY.start()  // start of job DSKY
                s0: Request  // local request
              bb0:
                s0 = call body51 $pinball::next()
                if s0[0] == Key::Idle goto bb2 else bb3
              bb1:
                goto state body54()
              bb2:
                goto bb1
              bb3:
                if s0[0] == Key::Display goto bb4 else bb5
              bb4:
                goto state body55(s0[1])
              bb5:
                goto state body56(s0)
              bb6:
                goto bb1
              bb7:
                goto bb1
              bb8:
                unreachable
            body55: state DSKY.show(s0)
                s0: int in 0..99  // param number
                s1: bool  // temp
              bb0:
                s1 = call body57 noun(s0)
                call body52 $pinball::show(s1)
                goto state body54()
              bb1:
                unreachable
            body56: state DSKY.answer(s0)
                s0: Request  // param request
                s1: bool  // temp
                s2: bool  // temp
              bb0:
                if s0[0] == Key::Load goto bb2 else bb3
              bb1:
                goto state body54()
              bb2:
                s1 = call body58 load(s0[1])
                if s1 goto bb5 else bb4
              bb3:
                if s0[0] == Key::Extended goto bb6 else bb7
              bb4:
                call body48 $dsky::oper_err()
                goto bb5
              bb5:
                goto bb1
              bb6:
                s2 = call body59 verb(s0[1])
                if s2 goto bb9 else bb8
              bb7:
                if s0[0] == Key::Program goto bb10 else bb11
              bb8:
                call body48 $dsky::oper_err()
                goto bb9
              bb9:
                goto bb1
              bb10:
                goto state body60(s0[1])
              bb11:
                goto bb1
              bb12:
                goto bb1
              bb13:
                unreachable
            body57: sub noun(s0) -> bool
                s0: int in 0..99  // param number
                s1: bool  // temp
              bb0:
                s1 = call body47 $dsky::standard(s0)
                return s1
              bb1:
                unreachable
            body58: sub load(s0) -> bool
                s0: int in 0..99  // param number
              bb0:
                return false
              bb1:
                unreachable
            body59: sub verb(s0) -> bool
                s0: int in 0..99  // param number
              bb0:
                return false
              bb1:
                unreachable
            body60: state change_program(s0)
                s0: int in 0..99  // param number
              bb0:
                call body48 $dsky::oper_err()
                done
              bb1:
                unreachable
        "}
    );
}

#[test]
fn lir() {
    assert_eq!(
        dump(Stage::Lir),
        indoc! {"
            i0: state main  // body0, frame: 3 words, every instruction once: 20 MCT
              i0:
                CCS NEWJOB
                TC CHANG1
                CAF k0
                XCH i0.s0
                CAE i0.s0
                AD k1
                ; fits
                TS i0.s2
                TC i1
                CAE i1.rv
                XCH i0.s1
                TC i2
              i0.bb0.checkpoint:
                TCF ENDOFJOB
            i1: sub twice  // body1, frame: 3 words, every instruction once: 23 MCT
              i1:
                EXTEND QXCH i1.ra
                CAE i0.s2
                AD i0.s2
                TS i1.s1
                TCF i1.l0
                TC LIMIT
                XCH i1.s1
                TC CHKFAIL
                OCT 03001
              i1.l0:
                CAE i1.s1
                XCH i1.rv
                EXTEND QXCH i1.ra
                RETURN
            i2: sub $tests::exit_with  // body2, frame: 1 words, every instruction once: 13 MCT
              i2:
                EXTEND QXCH i2.ra
                CAE i0.s1
                XCH ASSRTVAL
                TC EXIT
                EXTEND QXCH i2.ra
                RETURN
            i3: state MAIN.start  // body53, frame: 0 words, every instruction once: 16 MCT
              i3:
                CCS NEWJOB
                TC CHANG1
              i3.bb0.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00001
                CAF CADR(i3.bb0.save)
                TC SAVE
                OCT 00001
                TC OWNWORD
                OCT 00001
                RELINT
                TCF i0
              i3.bb0.save:
                CAF k1
                TS JWORD(1)
                TCF SWRETURN
            i4: sub $dsky::standard  // body47, row 2, frame: 4 words, every instruction once: 38 MCT
              i4:
                EXTEND QXCH i4.ra
                CAF k2
                XCH i4.s1
                CA i9.s0
                TS PINARG
                CA i4.s1
                TC PINSTD
                TS i4.s1
                CAE i4.s1
                EXTEND BZF i4.bb2
                CAF k0
                XCH i4.s2
                TCF i4.bb3
              i4.bb2:
                CAF k2
                XCH i4.s2
              i4.bb3:
                CAE i4.s2
                XCH i4.rv
                EXTEND QXCH i4.ra
                RETURN
            i5: sub $dsky::oper_err  // body48, row 2, frame: 2 words, every instruction once: 15 MCT
              i5:
                EXTEND QXCH i5.ra
                CAF k2
                XCH i5.s0
                CA i5.s0
                TC OPERERR
                EXTEND QXCH i5.ra
                RETURN
            i6: sub $pinball::next  // body51, row 2, frame: 7 words, every instruction once: 40 MCT
              i6:
                EXTEND QXCH i6.ra
                CAF k2
                XCH i6.s0
                CAF k2
                XCH i6.s1
                CA i6.s0
                TC PINJKEY
                TS i6.s0
                CA PINARG
                TS i6.s1
                CAE i6.s0
                XCH i6.s2
                CAE i6.s1
                XCH i6.s2+1
                EXTEND DCA i6.s2
                DXCH i6.rv
                EXTEND QXCH i6.ra
                RETURN
            i7: sub $pinball::show  // body52, row 2, frame: 2 words, every instruction once: 23 MCT
              i7:
                EXTEND QXCH i7.ra
                CAF k2
                XCH i7.s1
                CAE i9.s1
                EXTEND BZF i7.bb3
                CA i7.s1
                TC PINSHOW
                TCF i7.bb2
              i7.bb3:
                CA i7.s1
                TC PINNOSHW
              i7.bb2:
                EXTEND QXCH i7.ra
                RETURN
            i8: state DSKY.start  // body54, row 2, frame: 2 words, every instruction once: 74 MCT
              i8:
                CCS NEWJOB
                TC CHANG1
                TC i6
                EXTEND DCA i6.rv
                DXCH i8.s0
                CAE i8.s0
                EXTEND BZF i8.bb2
                TCF i8.bb3
              i8.bb1:
              i8.bb1.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i8.bb1.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i8
              i8.bb2:
                TCF i8.bb1
              i8.bb3:
                CAE i8.s0
                AD k3
                EXTEND BZF i8.bb4
                TCF i8.bb5
              i8.bb4:
              i8.bb4.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i8.bb4.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i9
              i8.bb5:
              i8.bb5.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i8.bb5.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i10
              i8.bb1.save:
                CAF k0
                TS JWORD(2)
                TCF SWRETURN
              i8.bb4.save:
                CAE i8.s0+1
                XCH i9.s0
                CAF k1
                TS JWORD(2)
                TCF SWRETURN
              i8.bb5.save:
                EXTEND DCA i8.s0
                DXCH i10.s0
                CAF k4
                TS JWORD(2)
                TCF SWRETURN
            i9: state DSKY.show  // body55, row 2, frame: 2 words, every instruction once: 22 MCT
              i9:
                CCS NEWJOB
                TC CHANG1
                TC i11
                CAE i11.rv
                XCH i9.s1
                TC i7
              i9.bb0.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i9.bb0.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i8
              i9.bb0.save:
                CAF k0
                TS JWORD(2)
                TCF SWRETURN
            i10: state DSKY.answer  // body56, row 2, frame: 4 words, every instruction once: 79 MCT
              i10:
                CCS NEWJOB
                TC CHANG1
                CAE i10.s0
                AD k5
                EXTEND BZF i10.bb2
                TCF i10.bb3
              i10.bb1:
              i10.bb1.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i10.bb1.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i8
              i10.bb2:
                TC i12
                CAE i12.rv
                XCH i10.s1
                CAE i10.s1
                EXTEND BZF i10.bb4
                TCF i10.bb5
              i10.bb3:
                CAE i10.s0
                AD k6
                EXTEND BZF i10.bb6
                TCF i10.bb7
              i10.bb4:
                TC i5
              i10.bb5:
                TCF i10.bb1
              i10.bb6:
                TC i13
                CAE i13.rv
                XCH i10.s2
                CAE i10.s2
                EXTEND BZF i10.bb8
                TCF i10.bb9
              i10.bb7:
                CAE i10.s0
                AD k8
                EXTEND BZF i10.bb10
                TCF i10.bb11
              i10.bb8:
                TC i5
              i10.bb9:
                TCF i10.bb1
              i10.bb10:
              i10.bb10.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i10.bb10.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i14
              i10.bb11:
                TCF i10.bb1
              i10.bb1.save:
                CAF k0
                TS JWORD(2)
                TCF SWRETURN
              i10.bb10.save:
                CAE i10.s0+1
                XCH i14.s0
                CAF k7
                TS JWORD(2)
                TCF SWRETURN
            i11: sub noun  // body57, row 2, frame: 3 words, every instruction once: 17 MCT
              i11:
                EXTEND QXCH i11.ra
                TC i4
                CAE i4.rv
                XCH i11.s1
                CAE i11.s1
                XCH i11.rv
                EXTEND QXCH i11.ra
                RETURN
            i12: sub load  // body58, row 2, frame: 2 words, every instruction once: 12 MCT
              i12:
                EXTEND QXCH i12.ra
                CAF k2
                XCH i12.rv
                EXTEND QXCH i12.ra
                RETURN
            i13: sub verb  // body59, row 2, frame: 2 words, every instruction once: 12 MCT
              i13:
                EXTEND QXCH i13.ra
                CAF k2
                XCH i13.rv
                EXTEND QXCH i13.ra
                RETURN
            i14: state change_program  // body60, row 2, frame: 1 words, every instruction once: 5 MCT
              i14:
                CCS NEWJOB
                TC CHANG1
                TC i5
              i14.bb0.checkpoint:
                TCF ENDOFJOB
            jobs:
              row 1 MAIN, priority 20:
                1 -> i3
                2 -> i0
              row 2 DSKY, priority 24, on_error Continue:
                1 -> i8
                2 -> i9
                3 -> i10
                4 -> i14
            globals:
              global0 step: 0 words = 
              global1 shown_x: 0 words = 
              global2 shown_y: 0 words = 
              global3 shown_z: 0 words = 
            consts:
              k0 = 1
              k1 = 2
              k2 = 0
              k3 = -1
              k4 = 3
              k5 = -2
              k6 = -3
              k7 = 4
              k8 = -4
        "}
    );
}

/// The code the compiler generates: the four `CODE GENERATION` sections of the output, which hold
/// the workspace (erasable) and the code, start code and constants (fixed). The runtime around
/// them is `crates/compiler/src/program.agc.in`, copied as it is.
#[test]
fn assembly() {
    const BEGIN: &str = "# ***************** BEGIN CODE GENERATION *****************";
    const END: &str = "# ****************** END CODE GENERATION ******************";
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    let assembly = c.assembly().expect("it compiles");
    let sections: Vec<&str> = assembly
        .split(BEGIN)
        .skip(1)
        .map(|section| section.split(END).next().unwrap().trim_matches('\n'))
        .collect();
    assert_eq!(sections.len(), 4, "{assembly}");
    assert_eq!(
        sections.join("\n\n# ...\n\n") + "\n",
        indoc! {"
            JWORD		ERASE	+1D
            J0001		EQUALS	JWORD
            J0002		EQUALS	JWORD +1D
            JSAVE		ERASE	+2D
            JCOUNT		ERASE	+1D
            SLOT0001	ERASE	+5D		# MAIN'S SLOT
            SLOT0002	ERASE	+5D		# DSKY'S SLOT
            SELTODO		ERASE		# ROWS A SELECT HAS STILL TO STEP
            SELSTOP		ERASE		# ROWS TO STOP FIRST
            RDYW		ERASE		# THE READY JOB ROWS, A BIT EACH BY RANK

            FRAMES		ERASE	+10D		# EVERY WORKSPACE: 11 WORDS

            # WORKSPACE :: STATE main (main.moon:1:7)
            		# LOCAL 'a': FRAMES +4
            		# TEMPORARY: FRAMES +5
            		# TEMPORARY: FRAMES +6

            # WORKSPACE :: SUB twice (main.moon:7:5)
            		# RETURN ADDRESS: FRAMES +8D
            		# RETURN VALUE: FRAMES +9D
            		# PARAMETER 'n', READ IN PLACE
            		# TEMPORARY: FRAMES +10D

            # WORKSPACE :: SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            		# RETURN ADDRESS: FRAMES +8D
            		# PARAMETER 'value', READ IN PLACE

            # WORKSPACE :: STATE MAIN.start (<stdlib>/job.moon:8:11)

            # WORKSPACE :: SUB $dsky::standard (<stdlib>/dsky.moon:63:5)
            		# RETURN ADDRESS: FRAMES +1
            		# RETURN VALUE: FRAMES +3
            		# PARAMETER 'number', READ IN PLACE
            		# LOCAL 'found': FRAMES +7
            		# TEMPORARY: FRAMES +7

            # WORKSPACE :: SUB $dsky::oper_err (<stdlib>/dsky.moon:74:5)
            		# RETURN ADDRESS: FRAMES +8D
            		# LOCAL 'zero': FRAMES +9D

            # WORKSPACE :: SUB $pinball::next (<stdlib>/pinball.moon:14:5)
            		# RETURN ADDRESS: FRAMES +9D
            		# RETURN VALUE: FRAMES +2, 2 WORDS
            		# LOCAL 'key': FRAMES +7
            		# LOCAL 'number': FRAMES +10D
            		# TEMPORARY: FRAMES +7, 2 WORDS

            # WORKSPACE :: SUB $pinball::show (<stdlib>/pinball.moon:28:5)
            		# RETURN ADDRESS: FRAMES +1
            		# PARAMETER 'found', READ IN PLACE
            		# LOCAL 'zero': FRAMES +3

            # WORKSPACE :: STATE DSKY.start (<stdlib>/job.moon:24:11)
            		# LOCAL 'request': FRAMES +0, 2 WORDS

            # WORKSPACE :: STATE DSKY.show (<stdlib>/job.moon:33:11)
            		# PARAMETER 'number': FRAMES +2
            		# TEMPORARY: FRAMES +0

            # WORKSPACE :: STATE DSKY.answer (<stdlib>/job.moon:37:11)
            		# PARAMETER 'request': FRAMES +2, 2 WORDS
            		# TEMPORARY: FRAMES +0
            		# TEMPORARY: FRAMES +1

            # WORKSPACE :: SUB noun (<stdlib>/dsky_hooks.moon:4:5)
            		# RETURN ADDRESS: FRAMES +8D
            		# RETURN VALUE: FRAMES +9D
            		# PARAMETER 'number', READ IN PLACE
            		# TEMPORARY: FRAMES +10D

            # WORKSPACE :: SUB load (<stdlib>/dsky_hooks.moon:8:5)
            		# RETURN ADDRESS: FRAMES +7
            		# RETURN VALUE: FRAMES +8D
            		# PARAMETER 'number', READ IN PLACE

            # WORKSPACE :: SUB verb (<stdlib>/dsky_hooks.moon:12:5)
            		# RETURN ADDRESS: FRAMES +7
            		# RETURN VALUE: FRAMES +8D
            		# PARAMETER 'number', READ IN PLACE

            # WORKSPACE :: STATE change_program (<stdlib>/dsky_hooks.moon:16:7)
            		# PARAMETER 'number': FRAMES +7

            # ...

            DSKYROW		DEC	2		# DSKY'S ROW
            JOBTAB		EQUALS
            		ADRES	SLOT0001	# ROW 1: MAIN
            		DEC	2
            		CADR	R0001
            		DEC	6
            		ADRES	SLOT0002	# ROW 2: DSKY
            		DEC	4
            		CADR	R0002
            		DEC	6
            RDYMASK		OCT	00002		# ROW 1: PRIORITY 20, RANK 1
            		OCT	00001		# ROW 2: PRIORITY 24, RANK 0
            JOBPOL		DEC	0		# ROW 1: ABORT
            		DEC	1		# ROW 2: CONTINUE
            TASKTAB		EQUALS
            TASKPOL		EQUALS
            T5ROW		DEC	1
            T5LAST		DEC	-1
            T5SET		OCT	37766		# 10 CS
            PROGNUM		DEC	0		# PROGRAM ROW 0: P00
            PROGBIT		OCT	00000		# PROGRAM ROW 0: P00
            PROGABT		DEC	0		# PROGRAM ROW 0: P00
            JOBPRGS		OCT	00000		# ROW 1
            		OCT	00000		# ROW 2
            TASKPRGS	EQUALS
            SELALL		OCT	00000
            LISTED		OCT	00000		# PROGRAM ROW 0, WORD 0
            TASKPER		EQUALS

            # ...

            WINROW		DEC	2		# WINDOW 0
            		DEC	1		# WINDOW 1
            		DEC	0		# WINDOW 2
            		DEC	0		# WINDOW 3
            		DEC	0		# WINDOW 4
            		DEC	0		# WINDOW 5
            		DEC	0		# WINDOW 6
            		DEC	0		# WINDOW 7
            		DEC	0		# WINDOW 8
            		DEC	0		# WINDOW 9
            		DEC	0		# WINDOW 10
            		DEC	0		# WINDOW 11
            		DEC	0		# WINDOW 12
            		DEC	0		# WINDOW 13
            		DEC	0		# WINDOW 14
            		DEC	0		# WINDOW 15

            # ...

            		BANK	05
            		COUNT*	$$/PROG

            # THE FRESH START: EACH MODULE-LEVEL VAR TAKES ITS FIRST VALUE. THE RUNTIME STARTS MAIN AFTER
            # THIS.
            PROGINIT	TCF	SWRETURN

            # STATE main (main.moon:1:7)
            		# state main () {
            M0000000	EQUALS
            S0000000	CCS	NEWJOB
            M0000001	EQUALS
            		TC	CHANG1
            		# let a: int = 1;
            M0000002	EQUALS
            		CAF	BIT1
            		XCH	FRAMES +4
            		# $tests::exit_with(value: twice(n: a + 2));
            		CAE	FRAMES +4
            		AD	BIT2
            		TS	FRAMES +6
            		TC	F0000001
            		CAE	FRAMES +9D
            		XCH	FRAMES +5
            		TC	F0000002
            		# done;
            M0000003	EQUALS
            P0000000	TCF	ENDOFJOB

            # STATE MAIN.start (<stdlib>/job.moon:8:11)
            		# state start () {
            M0000009	EQUALS
            S0000003	CCS	NEWJOB
            M000000A	EQUALS
            		TC	CHANG1
            		# goto main;
            M000000B	EQUALS
            P0000001	INHINT
            M000000C	EQUALS
            		TC	OWNWORD
            		OCT	00001
            M000000D	EQUALS
            		CAF	CADRS05 +0
            M000000E	EQUALS
            		TC	SAVE
            		OCT	00001
            M000000F	EQUALS
            		TC	OWNWORD
            		OCT	00001
            M0000010	EQUALS
            		RELINT
            		TCF	S0000000
            V0000000	CAF	BIT2
            		TS	J0001
            M0000011	EQUALS
            		TCF	SWRETURN

            # MAIN'S RESUME TABLE: WHERE EACH RESTART POINT RESUMES IT
            		EBANK=	LST1
            R0001		2CADR	S0000003	# POINT 1
            		EBANK=	LST1
            		2CADR	S0000000	# POINT 2

            # SUB twice (main.moon:7:5)
            		# sub twice(n: int) -> int {
            F0000001	EXTEND
            		QXCH	FRAMES +8D
            		# return n + n;
            		CAE	FRAMES +6
            		AD	FRAMES +6
            		TS	FRAMES +10D
            		TCF	L0000000
            M0000004	EQUALS
            		TC	LIMIT
            M0000005	EQUALS
            		XCH	FRAMES +10D
            M0000006	EQUALS
            		TC	CHKFAIL
            		OCT	03001
            M0000007	EQUALS
            L0000000	CAE	FRAMES +10D
            		XCH	FRAMES +9D
            		EXTEND
            		QXCH	FRAMES +8D
            		RETURN

            # SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            		# sub exit_with (value: int) {
            F0000002	EXTEND
            		QXCH	FRAMES +8D
            		# @asm(effect: repeatable) CAE (value);
            		CAE	FRAMES +5
            		# @asm(effect: repeatable) XCH ASSRTVAL;
            		XCH	ASSRTVAL
            		# @asm(effect: repeatable) TC EXIT;
            M0000008	EQUALS
            		TC	EXIT
            		# }
            		EXTEND
            		QXCH	FRAMES +8D
            		RETURN

            # STATE DSKY.start (<stdlib>/job.moon:24:11)
            		# state start () {
            M000001C	EQUALS
            S0000008	CCS	NEWJOB
            M000001D	EQUALS
            		TC	CHANG1
            		# let request = $pinball::next();
            M000001E	EQUALS
            		TC	F0000006
            		EXTEND
            		DCA	FRAMES +2
            		DXCH	FRAMES +0
            		# $pinball::Key::Idle => {}
            		CAE	FRAMES +0
            		EXTEND
            		BZF	L0000006
            		TCF	L0000007
            		# goto start;
            M000001F	EQUALS
            L0000005	INHINT
            M0000020	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000021	EQUALS
            		CAF	CADRS05 +1
            M0000022	EQUALS
            		TC	SAVE
            		OCT	00002
            M0000023	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000024	EQUALS
            		RELINT
            		TCF	S0000008
            		# $pinball::Key::Idle => {}
            L0000006	TCF	L0000005
            		# $pinball::Key::Display => { goto show(number: request.number); }
            L0000007	CAE	FRAMES +0
            		AD	NEGONE
            		EXTEND
            		BZF	L0000008
            		TCF	L0000009
            M0000025	EQUALS
            L0000008	INHINT
            M0000026	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000027	EQUALS
            		CAF	CADRS05 +2
            M0000028	EQUALS
            		TC	SAVE
            		OCT	00002
            M0000029	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M000002A	EQUALS
            		RELINT
            		TCF	S0000009
            		# _ => { goto answer(request: request); }
            M000002B	EQUALS
            L0000009	INHINT
            M000002C	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M000002D	EQUALS
            		CAF	CADRS05 +3
            M000002E	EQUALS
            		TC	SAVE
            		OCT	00002
            M000002F	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000030	EQUALS
            		RELINT
            		TCF	S000000A
            		# goto start;
            V0000001	CAF	BIT1
            		TS	J0002
            M0000031	EQUALS
            		TCF	SWRETURN
            		# $pinball::Key::Display => { goto show(number: request.number); }
            V0000002	CAE	FRAMES +1
            		XCH	FRAMES +2
            		CAF	BIT2
            		TS	J0002
            M0000032	EQUALS
            		TCF	SWRETURN
            		# _ => { goto answer(request: request); }
            V0000003	EXTEND
            		DCA	FRAMES +0
            		DXCH	FRAMES +2
            		CAF	CONSTS05 +0
            		TS	J0002
            M0000033	EQUALS
            		TCF	SWRETURN

            # STATE DSKY.show (<stdlib>/job.moon:33:11)
            		# state show (number: $dsky::NounNumber) {
            M0000034	EQUALS
            S0000009	CCS	NEWJOB
            M0000035	EQUALS
            		TC	CHANG1
            		# $pinball::show(found: noun(number: number));
            M0000036	EQUALS
            		TC	F000000B
            		CAE	FRAMES +9D
            		XCH	FRAMES +0
            		TC	F0000007
            		# goto start;
            M0000037	EQUALS
            P0000002	INHINT
            M0000038	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000039	EQUALS
            		CAF	CADRS05 +4
            M000003A	EQUALS
            		TC	SAVE
            		OCT	00002
            M000003B	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M000003C	EQUALS
            		RELINT
            		TCF	S0000008
            V0000004	CAF	BIT1
            		TS	J0002
            M000003D	EQUALS
            		TCF	SWRETURN

            # STATE DSKY.answer (<stdlib>/job.moon:37:11)
            		# state answer (request: $pinball::Request) {
            M000003E	EQUALS
            S000000A	CCS	NEWJOB
            M000003F	EQUALS
            		TC	CHANG1
            		# $pinball::Key::Load => { if not load(number: request.number) { $dsky::oper_err(); } }
            M0000040	EQUALS
            		CAE	FRAMES +2
            		AD	NEG2
            		EXTEND
            		BZF	L000000B
            		TCF	L000000C
            		# goto start;
            M0000041	EQUALS
            L000000A	INHINT
            M0000042	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000043	EQUALS
            		CAF	CADRS05 +5
            M0000044	EQUALS
            		TC	SAVE
            		OCT	00002
            M0000045	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000046	EQUALS
            		RELINT
            		TCF	S0000008
            		# $pinball::Key::Load => { if not load(number: request.number) { $dsky::oper_err(); } }
            L000000B	TC	F000000C
            		CAE	FRAMES +8D
            		XCH	FRAMES +0
            		CAE	FRAMES +0
            		EXTEND
            		BZF	L000000D
            		TCF	L000000E
            		# $pinball::Key::Extended => { if not verb(number: request.number) { $dsky::oper_err(); } }
            L000000C	CAE	FRAMES +2
            		AD	NEG3
            		EXTEND
            		BZF	L000000F
            		TCF	L0000010
            		# $pinball::Key::Load => { if not load(number: request.number) { $dsky::oper_err(); } }
            L000000D	TC	F0000005
            L000000E	TCF	L000000A
            		# $pinball::Key::Extended => { if not verb(number: request.number) { $dsky::oper_err(); } }
            L000000F	TC	F000000D
            		CAE	FRAMES +8D
            		XCH	FRAMES +1
            		CAE	FRAMES +1
            		EXTEND
            		BZF	L0000011
            		TCF	L0000012
            		# $pinball::Key::Program => { goto change_program(number: request.number); }
            L0000010	CAE	FRAMES +2
            		AD	CONSTS05 +1
            		EXTEND
            		BZF	L0000013
            		TCF	L0000014
            		# $pinball::Key::Extended => { if not verb(number: request.number) { $dsky::oper_err(); } }
            L0000011	TC	F0000005
            L0000012	TCF	L000000A
            		# $pinball::Key::Program => { goto change_program(number: request.number); }
            M0000047	EQUALS
            L0000013	INHINT
            M0000048	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000049	EQUALS
            		CAF	CADRS05 +6
            M000004A	EQUALS
            		TC	SAVE
            		OCT	00002
            M000004B	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M000004C	EQUALS
            		RELINT
            		TCF	S000000E
            		# _ => {}
            L0000014	TCF	L000000A
            		# goto start;
            V0000005	CAF	BIT1
            		TS	J0002
            M000004D	EQUALS
            		TCF	SWRETURN
            		# $pinball::Key::Program => { goto change_program(number: request.number); }
            V0000006	CAE	FRAMES +3
            		XCH	FRAMES +7
            		CAF	BIT3
            		TS	J0002
            M000004E	EQUALS
            		TCF	SWRETURN

            # STATE change_program (<stdlib>/dsky_hooks.moon:16:7)
            		# state change_program (number: $dsky::ProgramNumber) {
            M000004F	EQUALS
            S000000E	CCS	NEWJOB
            M0000050	EQUALS
            		TC	CHANG1
            		# $dsky::oper_err();
            M0000051	EQUALS
            		TC	F0000005
            		# done;
            M0000052	EQUALS
            P0000003	TCF	ENDOFJOB

            # DSKY'S RESUME TABLE: WHERE EACH RESTART POINT RESUMES IT
            		EBANK=	LST1
            R0002		2CADR	S0000008	# POINT 1
            		EBANK=	LST1
            		2CADR	S0000009	# POINT 2
            		EBANK=	LST1
            		2CADR	S000000A	# POINT 3
            		EBANK=	LST1
            		2CADR	S000000E	# POINT 4

            # SUB $pinball::next (<stdlib>/pinball.moon:14:5)
            		# sub next() -> Request {
            F0000006	EXTEND
            		QXCH	FRAMES +9D
            		# var key = Key::Idle;
            		CAF	ZERO
            		XCH	FRAMES +7
            		# var number: int in 0 .. 99 = 0;
            		CAF	ZERO
            		XCH	FRAMES +10D
            		# @asm(effect: repeatable) CA (key);
            		CA	FRAMES +7
            		# @asm(effect: repeatable) TC PINJKEY;
            M0000016	EQUALS
            		TC	PINJKEY
            		# @asm(effect: repeatable) TS (key);
            M0000017	EQUALS
            		TS	FRAMES +7
            		# @asm(effect: repeatable) CA PINARG;
            		CA	PINARG
            		# @asm(effect: repeatable) TS (number);
            		TS	FRAMES +10D
            		# return Request { key: key, number: number };
            		CAE	FRAMES +7
            		XCH	FRAMES +7
            		CAE	FRAMES +10D
            		XCH	FRAMES +8D
            		EXTEND
            		DCA	FRAMES +7
            		DXCH	FRAMES +2
            		EXTEND
            		QXCH	FRAMES +9D
            		RETURN

            # SUB noun (<stdlib>/dsky_hooks.moon:4:5)
            		# sub noun(number: $dsky::NounNumber) -> bool {
            F000000B	EXTEND
            		QXCH	FRAMES +8D
            		# return $dsky::standard(number: number);
            		TC	F0000004
            		CAE	FRAMES +3
            		XCH	FRAMES +10D
            		CAE	FRAMES +10D
            		XCH	FRAMES +9D
            		EXTEND
            		QXCH	FRAMES +8D
            		RETURN

            # SUB $dsky::standard (<stdlib>/dsky.moon:63:5)
            		# sub standard(number: NounNumber) -> bool {
            F0000004	EXTEND
            		QXCH	FRAMES +1
            		# var found: int = 0;
            		CAF	ZERO
            		XCH	FRAMES +7
            		# @asm(effect: repeatable) CA (number);
            		CA	FRAMES +2
            		# @asm(effect: repeatable) TS PINARG;
            		TS	PINARG
            		# @asm(effect: repeatable) CA (found);
            		CA	FRAMES +7
            		# @asm(effect: repeatable) TC PINSTD;
            M0000012	EQUALS
            		TC	PINSTD
            		# @asm(effect: repeatable) TS (found);
            M0000013	EQUALS
            		TS	FRAMES +7
            		# return found != 0;
            		CAE	FRAMES +7
            		EXTEND
            		BZF	L0000001
            		CAF	BIT1
            		XCH	FRAMES +7
            		TCF	L0000002
            L0000001	CAF	ZERO
            		XCH	FRAMES +7
            L0000002	CAE	FRAMES +7
            		XCH	FRAMES +3
            		EXTEND
            		QXCH	FRAMES +1
            		RETURN

            # SUB $pinball::show (<stdlib>/pinball.moon:28:5)
            		# sub show(found: bool) {
            F0000007	EXTEND
            		QXCH	FRAMES +1
            		# var zero: int = 0;
            		CAF	ZERO
            		XCH	FRAMES +3
            		# if found {
            		CAE	FRAMES +0
            		EXTEND
            		BZF	L0000003
            		# @asm(effect: repeatable) CA (zero);
            		CA	FRAMES +3
            		# @asm(effect: repeatable) TC PINSHOW;
            M0000018	EQUALS
            		TC	PINSHOW
            		# } else {
            M0000019	EQUALS
            		TCF	L0000004
            		# @asm(effect: repeatable) CA (zero);
            L0000003	CA	FRAMES +3
            		# @asm(effect: repeatable) TC PINNOSHW;
            M000001A	EQUALS
            		TC	PINNOSHW
            		# }
            M000001B	EQUALS
            L0000004	EXTEND
            		QXCH	FRAMES +1
            		RETURN

            # SUB load (<stdlib>/dsky_hooks.moon:8:5)
            		# sub load(number: $dsky::NounNumber) -> bool {
            F000000C	EXTEND
            		QXCH	FRAMES +7
            		# return false;
            		CAF	ZERO
            		XCH	FRAMES +8D
            		EXTEND
            		QXCH	FRAMES +7
            		RETURN

            # SUB $dsky::oper_err (<stdlib>/dsky.moon:74:5)
            		# sub oper_err() {
            F0000005	EXTEND
            		QXCH	FRAMES +8D
            		# var zero: int = 0;
            		CAF	ZERO
            		XCH	FRAMES +9D
            		# @asm(effect: repeatable) CA (zero);
            		CA	FRAMES +9D
            		# @asm(effect: repeatable) TC OPERERR;
            M0000014	EQUALS
            		TC	OPERERR
            		# }
            M0000015	EQUALS
            		EXTEND
            		QXCH	FRAMES +8D
            		RETURN

            # SUB verb (<stdlib>/dsky_hooks.moon:12:5)
            		# sub verb(number: $dsky::VerbNumber) -> bool {
            F000000D	EXTEND
            		QXCH	FRAMES +7
            		# return false;
            		CAF	ZERO
            		XCH	FRAMES +8D
            		EXTEND
            		QXCH	FRAMES +7
            		RETURN

            # CONSTANT POOL
            CONSTS05	OCT	00003		# 3
            		OCT	77773		# -4

            # THE SAVE ROUTINES, FOR SAVE
            CADRS05		CADR	V0000000
            		CADR	V0000001
            		CADR	V0000002
            		CADR	V0000003
            		CADR	V0000004
            		CADR	V0000005
            		CADR	V0000006
        "}
    );
}

#[test]
fn errors_stop_the_pipeline_at_their_phase() {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", "state main () { f(); }\nsub f() { f(); }\n");
    let c = compile(sources, entry, Options::default());
    // Recursion is found in the analyses over MIR, so MIR is built but LIR isn't.
    assert!(c.has_errors());
    assert!(c.dump(Stage::Mir).is_some());
    assert!(c.dump(Stage::Lir).is_none());
    assert!(c.assembly().is_none());
}

/// Semantics 8.2: a task never yields. Jobs yield at each state's entry and each loop's head when
/// there's another job to give way to, but a task runs in T3RUPT, which a yield can't leave, so
/// its `run` has no `CHANG1`, loop or not, while the job beside it has one at its loop. A sub
/// both call has an instance for each context, and only the job's yields at its loop.
#[test]
fn a_task_never_yields() {
    const PROGRAM: &str = indoc! {"
        var n: int = 0;

        sub sum(from: int) -> int {
            var m: int = from;
            for i in 1..3 {
                m = wrap(m + i);
            }
            return m;
        }

        task TICK (every: 10cs) {
            sub run() {
                for i in 1..3 {
                    n = wrap(n + i);
                }
                n = sum(from: n);
            }
        }

        job OTHER (priority: 5) {
            state start () {
                var m: int = 0;
                for i in 1..3 {
                    m = wrap(m + i);
                }
                m = sum(from: m);
                done;
            }
        }

        state main () {
            $core::start(OTHER);
            $core::arm(TICK, at: $clock::now());
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let lir = c.dump(Stage::Lir).expect("every layer is built");
    // Each instance's code, from its `iN:` line to the next, for the first whose line has `name`
    // and `context`.
    let instance = |name: &str, context: &str| -> String {
        let start = lir
            .match_indices("\ni")
            .map(|(at, _)| at + 1)
            .find(|&at| {
                lir[at..]
                    .lines()
                    .next()
                    .is_some_and(|line| line.contains(name) && line.contains(context))
            })
            .unwrap_or_else(|| panic!("no `{name}` in {context} in\n{lir}"));
        let rest = &lir[start..];
        let end = rest[1..].find("\ni").map_or(rest.len(), |at| at + 1);
        rest[..end].to_string()
    };
    let run = instance("run TICK.run", "interrupt");
    assert!(!run.contains("CHANG1"), "a task's run yields:\n{run}");
    assert_eq!(
        instance("state OTHER.start", "row 3").matches("TC CHANG1").count(),
        2,
        "{lir}"
    );
    let sum = instance("sub sum", "interrupt");
    assert!(!sum.contains("CHANG1"), "a task's sub yields:\n{sum}");
    assert_eq!(instance("sub sum", "row 3").matches("TC CHANG1").count(), 1, "{lir}");
}

/// Each loop's bound (proposal timing, 2.3): MIR building records it, innermost first, and
/// lowering carries it to the loop's head label.
#[test]
fn loops() {
    let source = indoc! {"
        state main () {
            var total: int = 0;
            for i in 0..3 {
                var n: int = 0;
                while n < i bound 4 {
                    n = n + 1;
                }
                total = total + n;
            }
            $tests::exit_with(value: total);
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let loops = |stage| {
        let dump = c.dump(stage).expect("every layer is built");
        dump.lines()
            .filter(|line| line.starts_with("  loop "))
            .collect::<Vec<_>>()
            .join("\n")
    };
    assert_eq!(
        loops(Stage::Mir),
        "  loop bb5: while, s3 from 4, 4 back edges from bb7\n  loop bb1: for s1 in 0..3, 3 back edges from bb3"
    );
    assert_eq!(loops(Stage::Lir), "  loop i0.bb5: 4 back edges\n  loop i0.bb1: 3 back edges");
}

/// A task's end save tests only the request rows its own run reaches (load.md 4, fix 1): tasks
/// share the interrupt context's request words, but each task's run zeroes them at its entry.
#[test]
fn a_task_save_tests_only_its_own_rows() {
    const PROGRAM: &str = indoc! {"
        task BLINK (every: 40cs) {
            sub run() {}
        }

        task KICK (every: 20cs) {
            sub run() {
                $core::arm(BLINK, at: $clock::now());
            }
        }

        task QUIET (every: 30cs) {
            sub run() {}
        }

        state main () {
            $core::arm(KICK, at: $clock::now());
            $core::arm(QUIET, at: $clock::now());
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let lir = c.dump(Stage::Lir).expect("every layer is built");
    let instance = |name: &str| -> String {
        let start = lir
            .match_indices("\ni")
            .map(|(at, _)| at + 1)
            .find(|&at| lir[at..].lines().next().is_some_and(|line| line.contains(name)))
            .unwrap_or_else(|| panic!("no `{name}` in\n{lir}"));
        let rest = &lir[start..];
        let end = rest[1..].find("\ni").map_or(rest.len(), |at| at + 1);
        rest[..end].to_string()
    };
    assert_eq!(instance("run KICK.run").matches("TASKARM").count(), 1, "{lir}");
    let quiet = instance("run QUIET.run");
    assert!(!quiet.contains("TASKARM"), "QUIET tests KICK's arm:\n{quiet}");
}
