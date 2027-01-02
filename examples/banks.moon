// Banks: the program's code goes in fixed memory, in banks of 1023 words, and the compiler places
// it.
//
// Code runs from one switched bank at a time, whichever FBANK selects, besides banks 02 and 03,
// which are always there (fixed-fixed). The runtime has those and most of 04 and 01; the program
// has the rest: banks 05 to 37, then what's left of 04 and 01. Each state, `run` and sub goes whole
// in one bank, with the constants it reads, and the compiler fills the banks in turn. A `goto` or
// a call to code in the same bank is an ordinary jump; to another bank it's a far transfer, a
// `DXCH FBANK` that sets the bank and jumps at once: 3 words a site, and 2 for the target's
// address, once a bank. A sub that anything calls from another bank returns that way too. A
// restart resumes through the job's resume table, a 2CADR (bank and address) a restart point,
// which goes in a bank like the rest.
//
// Nothing in the language says where code goes, and moving it changes nothing it does: `moonshot
// build --spread-banks` puts each part in the next bank in turn, so that nearly every jump is far,
// and the tests run every program that way too. A program too big for the banks, or a state too big
// for one, is an error (E0819) that names the largest parts.
//
// Here eighteen checks before launch, alike on purpose, take one bank and part of the next: the
// first fifteen are in bank 05, and the last three, the resume table and `in_limits` in 06, so the
// goto to the sixteenth check is far, and so are the calls to `in_limits` from 05. `moonshot report examples/banks.moon` shows the words each bank has,
// and bank 03's, which holds the job, task and program tables.
//
// Erasable memory is shared out too. A job runs one state at a time, so its states' workspaces
// overlay, and within one the temporaries whose uses don't meet share words: the eighteen checks'
// 54 words of workspace take 3. Subs overlay along the call graph, each above whatever calls it. The overlay verifier checks every build's
// overlay from its code alone: a word two parts share must never hold both their values at once,
// and a restart, which reruns a state from its entry, must find its parameters as they were. The
// report gives what the overlay saved:
//
//     Checks remaining: 0 (0 removed)
//     Erasable: 39 of 582 words, 116 before overlay (−66%): 15 in workspaces, 22 for the scheduler, 0 for vars and their working copies, 2 for tests
//       MAIN: 19 words: 10 in workspaces (states 3 of 54, subs 7 of 7), 9 for the scheduler, 0 for working copies
//       DSKY: 17 words: 8 in workspaces (states 5 of 9, subs 7 of 22), 9 for the scheduler, 0 for working copies
//     Fixed: 1497 of 27696 words of code, in 2 banks (05 972, 06 525); 23 in bank 03 for the tables (106 left), 43 in bank 02 (24 left)
//       bank 05: 972 of 1023: the fresh start 1, MAIN 887 (16 states), constants 64, CADRs 16, far pairs 4
//       bank 06: 525 of 1023: MAIN 245 (4 states, 1 sub), DSKY 240 (4 states, 7 subs), constants 27, CADRs 9, far pairs 4
//       far transfers: 54 calls, 2 gotos
//
// The examples test checks this report is still what the compiler says.

state main () {
    goto gimbal;
}

// Whether `reading` is in `lo..hi`.
sub in_limits(reading: int, lo: int, hi: int) -> bool {
    return reading >= lo and reading <= hi;
}

state gimbal () {
    if not (in_limits(reading: 35, lo: 10, hi: 60)
        and in_limits(reading: 10, lo: 7, hi: 16)
        and in_limits(reading: 195, lo: 185, hi: 205)) {
        goto abort(alarm: 0o1501);
    }
    goto tanks;
}

state tanks () {
    if not (in_limits(reading: 45, lo: 20, hi: 70)
        and in_limits(reading: 17, lo: 14, hi: 23)
        and in_limits(reading: 190, lo: 180, hi: 200)) {
        goto abort(alarm: 0o1502);
    }
    goto helium;
}

state helium () {
    if not (in_limits(reading: 55, lo: 30, hi: 80)
        and in_limits(reading: 24, lo: 21, hi: 30)
        and in_limits(reading: 185, lo: 175, hi: 195)) {
        goto abort(alarm: 0o1503);
    }
    goto valves;
}

state valves () {
    if not (in_limits(reading: 65, lo: 40, hi: 90)
        and in_limits(reading: 31, lo: 28, hi: 37)
        and in_limits(reading: 180, lo: 170, hi: 190)) {
        goto abort(alarm: 0o1504);
    }
    goto fuel;
}

state fuel () {
    if not (in_limits(reading: 75, lo: 50, hi: 100)
        and in_limits(reading: 38, lo: 35, hi: 44)
        and in_limits(reading: 175, lo: 165, hi: 185)) {
        goto abort(alarm: 0o1505);
    }
    goto oxidiser;
}

state oxidiser () {
    if not (in_limits(reading: 85, lo: 60, hi: 110)
        and in_limits(reading: 45, lo: 42, hi: 51)
        and in_limits(reading: 170, lo: 160, hi: 180)) {
        goto abort(alarm: 0o1506);
    }
    goto igniter;
}

state igniter () {
    if not (in_limits(reading: 95, lo: 70, hi: 120)
        and in_limits(reading: 52, lo: 49, hi: 58)
        and in_limits(reading: 165, lo: 155, hi: 175)) {
        goto abort(alarm: 0o1507);
    }
    goto radar;
}

state radar () {
    if not (in_limits(reading: 105, lo: 80, hi: 130)
        and in_limits(reading: 59, lo: 56, hi: 65)
        and in_limits(reading: 160, lo: 150, hi: 170)) {
        goto abort(alarm: 0o1510);
    }
    goto imu;
}

state imu () {
    if not (in_limits(reading: 115, lo: 90, hi: 140)
        and in_limits(reading: 66, lo: 63, hi: 72)
        and in_limits(reading: 155, lo: 145, hi: 165)) {
        goto abort(alarm: 0o1511);
    }
    goto clock;
}

state clock () {
    if not (in_limits(reading: 125, lo: 100, hi: 150)
        and in_limits(reading: 73, lo: 70, hi: 79)
        and in_limits(reading: 150, lo: 140, hi: 160)) {
        goto abort(alarm: 0o1512);
    }
    goto dsky;
}

state dsky () {
    if not (in_limits(reading: 135, lo: 110, hi: 160)
        and in_limits(reading: 80, lo: 77, hi: 86)
        and in_limits(reading: 145, lo: 135, hi: 155)) {
        goto abort(alarm: 0o1513);
    }
    goto battery;
}

state battery () {
    if not (in_limits(reading: 145, lo: 120, hi: 170)
        and in_limits(reading: 87, lo: 84, hi: 93)
        and in_limits(reading: 140, lo: 130, hi: 150)) {
        goto abort(alarm: 0o1514);
    }
    goto comms;
}

state comms () {
    if not (in_limits(reading: 155, lo: 130, hi: 180)
        and in_limits(reading: 94, lo: 91, hi: 100)
        and in_limits(reading: 135, lo: 125, hi: 145)) {
        goto abort(alarm: 0o1515);
    }
    goto gyro;
}

state gyro () {
    if not (in_limits(reading: 165, lo: 140, hi: 190)
        and in_limits(reading: 101, lo: 98, hi: 107)
        and in_limits(reading: 130, lo: 120, hi: 140)) {
        goto abort(alarm: 0o1516);
    }
    goto thrusters;
}

state thrusters () {
    if not (in_limits(reading: 175, lo: 150, hi: 200)
        and in_limits(reading: 108, lo: 105, hi: 114)
        and in_limits(reading: 125, lo: 115, hi: 135)) {
        goto abort(alarm: 0o1517);
    }
    goto rcs;
}

state rcs () {
    if not (in_limits(reading: 185, lo: 160, hi: 210)
        and in_limits(reading: 115, lo: 112, hi: 121)
        and in_limits(reading: 120, lo: 110, hi: 130)) {
        goto abort(alarm: 0o1520);
    }
    goto radio;
}

state radio () {
    if not (in_limits(reading: 195, lo: 170, hi: 220)
        and in_limits(reading: 122, lo: 119, hi: 128)
        and in_limits(reading: 115, lo: 105, hi: 125)) {
        goto abort(alarm: 0o1521);
    }
    goto cabin;
}

state cabin () {
    if not (in_limits(reading: 205, lo: 180, hi: 230)
        and in_limits(reading: 129, lo: 126, hi: 135)
        and in_limits(reading: 110, lo: 100, hi: 120)) {
        goto abort(alarm: 0o1522);
    }
    goto $tests::pass;
}
