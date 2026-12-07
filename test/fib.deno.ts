// Deno Fibonacci test. Runs under `deno run` (dispatched with -s deno so it
// is not auto-detected as Node/TypeScript, which keeps using test/fib.ts).
function fib(n: number): number {
    if (n <= 1) return n;
    return fib(n - 1) + fib(n - 2);
}

for (let i = 0; i <= 10; i++) {
    console.log(`fib(${i}) = ${fib(i)}`);
}
