// An octal number is `0o` and the digits 0 to 7.
// expect-error: 4:11 error[E0006]: `0o4081` isn't an octal number
state main () [] {
    alarm(0o4081);
    done;
}
