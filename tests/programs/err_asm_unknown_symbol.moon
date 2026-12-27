// expect-error: error[E0303]: the runtime defines no `NOWHERE`
state main () [] {
    @asm TC NOWHERE;
}
