// A job's states are private to its block: code outside it can't go to them, and the job itself
// is no value. The entry module's `MAIN` is the standard library's, which a program can't declare.
// expect-error: error[E0101]: `MAIN` is defined more than once
// expect-error: error[E0104]: unknown name `ROD`
// expect-error: error[E0805]: unknown state `hold`
job ROD(priority: 12) {
    state start () {
        goto hold;
    }

    state hold () {
        done;
    }
}

job MAIN(priority: 20) {
    state start () { done; }
}

state main () {
    let r = ROD;
    goto hold;
}
