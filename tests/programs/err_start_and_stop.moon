// A save applies its stops before its starts, so a state that both starts and stops one job
// before the same save would read as either order and do only one of them.
// expect-error: error[E0904]
job ROD(priority: 12) {
    state start () {
        done;
    }
}

sub restart_rod () {
    $core::stop(ROD);
}

state main () {
    $core::start(ROD);
    restart_rod();
    done;
}
