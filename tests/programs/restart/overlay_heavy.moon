// Heavy overlap: most of the program's workspace words are shared. ALPHA's three states each
// hold five values, and never at once (state unions); `spread` and `fold` are called one after
// the other, so their workspaces share words (call graph); P1's ALPHA and P2's BETA never run
// together, so BETA's states take ALPHA's words (rule 5). Each state checks the values it was
// given, which a GOJAM anywhere, with every overlapped word poisoned on entry, must not change.
// The test `a_restart_program_overlaps_heavily` checks that the overlay saves most of the words.
// expect: TESTW0 = 150
// expect: TESTW1 = 1500
// expect: MODREG = 2
// restart-at: ALPHA.b.entry, hit 1, after 6 cycles
// restart-at: BETA.e.save, hit 1

type Small = int in 0..100;

sub spread(k: Small) -> int {
    let a = k * 2;
    let b = k * 3;
    let c = k * 4;
    return (a + b + c - k * 9) as int;
}

sub fold(k: Small, scale: Small) -> int {
    let p = k * scale;
    let q = p + k;
    return (q - k) as int;
}

job ALPHA(priority: 12) {
    state start () {
        goto a(v: 10, w: 20, x: 30, y: 40, z: 50);
    }

    state a (v: Small, w: Small, x: Small, y: Small, z: Small) {
        if v + w + x + y + z != 150 or spread(k: v) != 0 {
            goto $tests::fail(code: 1);
        }
        goto b(v: z, w: y, x: x, y: w, z: v);
    }

    state b (v: Small, w: Small, x: Small, y: Small, z: Small) {
        if v != 50 or w != 40 or x != 30 or y != 20 or z != 10 {
            goto $tests::fail(code: 2);
        }
        goto c(v: v, w: w, x: x, y: y, z: z);
    }

    state c (v: Small, w: Small, x: Small, y: Small, z: Small) {
        if fold(k: v, scale: 1) + fold(k: w, scale: 1) + x + y + z != 150 {
            goto $tests::fail(code: 3);
        }
        $tests::set_raw(slot: 0, value: v + w + x + y + z);
        goto $program::select(next: P2);
    }
}

job BETA(priority: 12) {
    state start () {
        goto d(v: 100, w: 200, x: 300, y: 400, z: 500);
    }

    state d (v: int, w: int, x: int, y: int, z: int) {
        if v != 100 or w != 200 or x != 300 or y != 400 or z != 500 {
            goto $tests::fail(code: 4);
        }
        goto e(v: z, w: y, x: x, y: w, z: v);
    }

    state e (v: int, w: int, x: int, y: int, z: int) {
        if v != 500 or w != 400 or x != 300 or y != 200 or z != 100 {
            goto $tests::fail(code: 5);
        }
        goto f(sum: wrap(v + w + x + y + z));
    }

    state f (sum: int) {
        $tests::set_raw(slot: 1, value: sum);
        done;
    }
}

program P1(number: 1) { ALPHA }

program P2(number: 2) { BETA }

state main () {
    goto $program::select(next: P1);
}
