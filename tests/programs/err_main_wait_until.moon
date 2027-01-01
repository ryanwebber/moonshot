// MAIN comes from the prelude and can't declare `period:`, so its `wait_until` loop has no rate:
// the note says to move the loop into a job that declares one.
// expect-error: error[E1003]: job MAIN sleeps for a time the compiler can't bound, so it needs a `period:`
state main () {
    goto wait_until(time: $clock::now() + 5cs) then goto main;
}
