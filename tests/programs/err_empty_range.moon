// expect-error: 3:14 error[E0505]: the range 3..2 is empty
state main () [] {
    for i in 3..2 {
    }
    done;
}
