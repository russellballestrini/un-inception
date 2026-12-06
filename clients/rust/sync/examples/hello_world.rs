// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// Hello World example - real API call via our un-sync crate
//
// Executes a Python one-liner on unsandbox.com and verifies its output.
// Credentials resolve through our SDK's 4-tier lookup (env vars,
// ~/.unsandbox/accounts.csv, ./accounts.csv). Keys are never printed.
//
// To run:
//     cargo run --example hello_world
//
// Expected output:
//     Executing code synchronously...
//     Result status: completed
//     Output: Hello from unsandbox!

use std::process::exit;

fn main() {
    let creds = match un::resolve_credentials(None, None, None) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Executing code synchronously...");
    let result = match un::execute_code("python", "print('Hello from unsandbox!')", &creds) {
        Ok(r) => r,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Result status: {}", result.status);
    println!("Output: {}", result.output.trim_end());

    if result.status != "completed" || result.exit_code != 0 {
        eprintln!("Error: execution did not complete (exit code {})", result.exit_code);
        exit(1);
    }
    if !result.output.contains("Hello from unsandbox!") {
        eprintln!("Error: expected output not found");
        exit(1);
    }
}
