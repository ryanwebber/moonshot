// More restart points than the 63 a phase word could number: MAIN's start, main and 63 more
// states, 65 in all, as many as fit in the bank a program's code goes in. A restart in the last
// state resumes it from the end of the job's resume table, and one after `done` ends the job again.
// expect: TESTW0 = 63
// restart-at: s63.entry, hit 1
// restart-at: ENDOFJOB, hit 1
state main () { goto s1; }
state s1 () { goto s2; }
state s2 () { goto s3; }
state s3 () { goto s4; }
state s4 () { goto s5; }
state s5 () { goto s6; }
state s6 () { goto s7; }
state s7 () { goto s8; }
state s8 () { goto s9; }
state s9 () { goto s10; }
state s10 () { goto s11; }
state s11 () { goto s12; }
state s12 () { goto s13; }
state s13 () { goto s14; }
state s14 () { goto s15; }
state s15 () { goto s16; }
state s16 () { goto s17; }
state s17 () { goto s18; }
state s18 () { goto s19; }
state s19 () { goto s20; }
state s20 () { goto s21; }
state s21 () { goto s22; }
state s22 () { goto s23; }
state s23 () { goto s24; }
state s24 () { goto s25; }
state s25 () { goto s26; }
state s26 () { goto s27; }
state s27 () { goto s28; }
state s28 () { goto s29; }
state s29 () { goto s30; }
state s30 () { goto s31; }
state s31 () { goto s32; }
state s32 () { goto s33; }
state s33 () { goto s34; }
state s34 () { goto s35; }
state s35 () { goto s36; }
state s36 () { goto s37; }
state s37 () { goto s38; }
state s38 () { goto s39; }
state s39 () { goto s40; }
state s40 () { goto s41; }
state s41 () { goto s42; }
state s42 () { goto s43; }
state s43 () { goto s44; }
state s44 () { goto s45; }
state s45 () { goto s46; }
state s46 () { goto s47; }
state s47 () { goto s48; }
state s48 () { goto s49; }
state s49 () { goto s50; }
state s50 () { goto s51; }
state s51 () { goto s52; }
state s52 () { goto s53; }
state s53 () { goto s54; }
state s54 () { goto s55; }
state s55 () { goto s56; }
state s56 () { goto s57; }
state s57 () { goto s58; }
state s58 () { goto s59; }
state s59 () { goto s60; }
state s60 () { goto s61; }
state s61 () { goto s62; }
state s62 () { goto s63; }
state s63 () {
    $tests::set_raw(slot: 0, value: 63);
    done;
}
