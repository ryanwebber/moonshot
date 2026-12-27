// expect-error: error[E0106]: unknown module `$maths`
state main () [] {
    $maths::sqrt(x: 4);
}
