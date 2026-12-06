// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// Fibonacci example - real API call via our un-sync crate
//
// Runs a recursive Fibonacci program on unsandbox.com and checks results.
// Credentials resolve through our SDK's 4-tier lookup. Keys are never printed.
//
// To run:
//     cargo run --example fibonacci
//
// Expected output:
//     Executing Fibonacci code...
//     Result status: completed
//     Output:
//     fib(0) = 0
//     ...
//     fib(10) = 55
//     Execution time: <N>ms

use std::process::exit;

const CODE: &str = r#"
def fib(n):
    return n if n <= 1 else fib(n - 1) + fib(n - 2)

for i in range(11):
    print(f"fib({i}) = {fib(i)}")
"#;

fn main() {
    let creds = match un::resolve_credentials(None, None, None) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Executing Fibonacci code...");
    let result = match un::execute_code("python", CODE, &creds) {
        Ok(r) => r,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Result status: {}", result.status);
    println!("Output:");
    print!("{}", result.output);
    println!("Execution time: {}ms", result.execution_time_ms);

    if result.status != "completed" || result.exit_code != 0 {
        eprintln!("Error: execution did not complete (exit code {})", result.exit_code);
        exit(1);
    }
    if !result.output.contains("fib(10) = 55") {
        eprintln!("Error: expected 'fib(10) = 55' in output");
        exit(1);
    }
}
