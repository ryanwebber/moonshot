// A program's words on the downlist (semantics 9.5). r is the program's only, and no code reads
// it: the downlist does, so the compiler keeps it. FLIP writes t every 5 cs, A then B,
// whose two words both differ, so a pair DOWNRUPT sent between a store's two words would show
// as neither. The DAP's slots pack two single words each: slot 33's CDUXD and CDUYD are one
// var's two words, so DOWNRUPT reads them as a pair, and so is slot 32's OMEGAR, whose second
// word nothing names; slot 31's OMEGAP and OMEGAQ are two vars, and slot 57 has only its
// second word, OMEGAQD, so the compiler writes a stub that sends each. Slot 34 is left empty.
// programs.rs's `the_downlist_sends_a_program_s_words` decodes the lists.
// expect: TESTW0 = 1
// max-time: 21s
type Position = vec<dp<B24, m>>;
type Flip = int in 0 .. 1;
type Word = int in 0 .. 10_000;
type Cdus = { x: Word, y: Word };

const A: dp<B24, m> = 3_072.3125m;         // the words 3, 5
const B: dp<B24, m> = -7_168.5625m;        // the words -7, -9

var r: Position = [0.0m, 0.0m, 0.0m];
var t: dp<B24, m> = 0.0m;
var cdus: Cdus = Cdus { x: 0, y: 0 };
var p: Word = 0;
var q: Word = 0;
var rate: Word = 0;
var qd: Word = 0;

downlist {
    RN: r,
    TTF8: t,
    CDUXD: cdus.x,
    CDUYD: cdus.y,
    OMEGAP: p,
    OMEGAQ: q,
    OMEGAR: rate,
    OMEGAQD: qd,
}

job FLIP (priority: 10) {
    state start () {
        r = [A, B, 1.0m];
        cdus = Cdus { x: 3_301, y: 3_302 };
        p = 3_101;
        q = 3_102;
        rate = 3_201;
        qd = 5_702;
        goto flip(n: 0);
    }

    state flip (n: Flip) {
        if n == 0 {
            t = A;
            goto wait(for: 5cs) then goto flip(n: 1);
        }
        t = B;
        goto wait(for: 5cs) then goto flip(n: 0);
    }
}

job END (priority: 20) {
    state start () {
        goto wait(for: 2_000cs) then goto end;
    }

    state end () {
        $core::stop(FLIP);
        $tests::set_raw(slot: 0, value: 1);
        goto $tests::pass;
    }
}

state main () {
    $core::start(FLIP);
    $core::start(END);
    done;
}
