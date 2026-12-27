// expect-error: error[E0802]: `limit` has no type or initialiser, and `count` has no parameter `limit` to keep
state main () [] {
    done;
}

state count (left: int) [left, limit] {
    done;
}
