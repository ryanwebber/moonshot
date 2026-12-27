// expect-error: error[E0803]: value `left` is declared twice
state main () [] {
    done;
}

state count (left: int) [left, left: int = 2] {
    done;
}
