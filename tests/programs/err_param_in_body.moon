// expect-error: error[E0801]: `limit` is a parameter of `count`, which only its initialisers can read
state main () [] {
    done;
}

state count (limit: int) [left: int = limit] {
    if left > limit {
        left = 0;
    }
    done;
}
