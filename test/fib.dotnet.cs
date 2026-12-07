// .NET Fibonacci test. Builds under a plain `dotnet new console` project
// (dispatched with -s dotnet so it is not auto-detected as Mono csharp,
// which keeps using test/fib.cs).
using System;

class Program {
    static int Fib(int n) {
        if (n <= 1) return n;
        return Fib(n - 1) + Fib(n - 2);
    }

    static void Main() {
        for (int i = 0; i <= 10; i++) {
            Console.WriteLine($"fib({i}) = {Fib(i)}");
        }
    }
}
