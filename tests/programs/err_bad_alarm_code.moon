// An alarm code (of `alarm`, `check`, `goto abort` or `goto restart`) is a whole number written
// out that neither the compiler's checks nor the runtime use, in 14 bits and not zero.
// expect-error: 13:11 error[E0602]: an alarm code must be a number written out, such as `0o4001`
// expect-error: 14:11 error[E0602]: `-0o4001` isn't an alarm code: a code is above zero
// expect-error: 15:11 error[E0602]: 0 isn't an alarm code: an empty alarm word means no alarm
// expect-error: 16:11 error[E0602]: `0o40000` is too large for an alarm code, which is at most `0o37777`
// expect-error: 17:11 error[E0602]: `0o3001` is an alarm code the compiler's checks use: theirs are `0o3000` to `0o3077`
// expect-error: 18:25 error[E0602]: `0o1202` is an alarm code the runtime uses: the runtime's are `0o1100` to `0o1277`
// expect-error: 19:11 error[E0602]: `4.5` isn't an alarm code: a code is a whole number
// expect-error: 21:29 error[E0602]: `0o1110` is an alarm code the runtime uses: the runtime's are `0o1100` to `0o1277`
state main () {
    let n: int = 0o4001;
    alarm(n);
    alarm(-0o4001);
    alarm(0);
    alarm(0o40000);
    alarm(0o3001);
    check(n > 0, alarm: 0o1202);
    alarm(4.5);
    if n > 1 {
        goto restart(alarm: 0o1110);
    }
    done;
}
