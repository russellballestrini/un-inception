function fib(n) {
    if (n <= 1) return n
    return fib(n - 1) + fib(n - 2)
}

BEGIN {
    for (i = 0; i <= 10; i++) {
        printf "fib(%d) = %d\n", i, fib(i)
    }
}
