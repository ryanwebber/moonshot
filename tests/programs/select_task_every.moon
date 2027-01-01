// err_select_storm.moon's PICK every 12 cs, longer than its select's walk: each select's walk ends
// before the next can come, so SHOW is dispatched, disarms PICK and passes.
task PICK (every: 12cs) {
    sub run () {
        $core::select(P1);
    }
}

job SHOW(priority: 10) {
    state start () {
        $core::disarm(PICK);
        goto $tests::pass;
    }
}

program P1(number: 1) { SHOW }

state main () {
    $core::arm(PICK, at: $clock::now() + 1cs);
    done;
}
