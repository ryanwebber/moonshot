// A program's words on the downlist (semantics 9.5). r is the program's only, and no code reads
// it: the downlist does, so the compiler keeps it. FLIP writes t every 5 cs, A then B,
// whose two words both differ, so a pair DOWNRUPT sent between a store's two words would show
// as neither. programs.rs's `the_downlist_sends_a_program_s_words` decodes the lists.
// expect: TESTW0 = 1
// max-time: 21s
type Position = vec<dp<B24, m>>;
type Flip = int in 0 .. 1;

const A: dp<B24, m> = 3_072.3125m;         // the words 3, 5
const B: dp<B24, m> = -7_168.5625m;        // the words -7, -9

var r: Position = [0.0m, 0.0m, 0.0m];
var t: dp<B24, m> = 0.0m;

downlist {
    RN: r,
    TTF8: t,
}

job FLIP (priority: 10) {
    state start () {
        r = [A, B, 1.0m];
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
