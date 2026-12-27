// A state's initialisers may call only `repeatable` functions: a restart while a `goto` stages
// the values runs them again.
// expect-error: error[E0404]: a state's initialisers may call only `repeatable` functions
// expect-error: error[E0404]: a state's initialisers may call only `repeatable` functions
state main () [
    a: int = torque(n: 1),              // once: torque's @asm declares nothing
    b: int = torque_twice(n: 2),        // once through the chain
    c: int = absolute(n: 3),            // fine: repeatable
] {
    torque(n: a + b + c);
    done;
}

sub torque(n: int) -> int {
    var x: int = n;
    @asm CA (x);
    return x;
}

sub torque_twice(n: int) -> int {
    return torque(n: n);
}

sub absolute(n: int) -> int {
    var x: int = n;
    @asm(effect: repeatable) CA (x);
    return x;
}
