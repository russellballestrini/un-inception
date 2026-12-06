// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// Async polling example - real API calls via our un-sync crate
//
// Submits a job with execute_async, inspects it with get_job, then waits
// for completion with wait_for_job (which retries HTTP 429 using
// Retry-After). Credentials resolve through our SDK's 4-tier lookup.
// Keys are never printed.
//
// To run:
//     cargo run --example async_polling
//
// Expected output:
//     Submitting async job...
//     Job ID: <job id>
//     Initial status: <pending|running|completed>
//     Waiting for completion...
//     Job completed!
//     Status: completed
//     Output: Task completed after 2 seconds
//     Execution time: <N>ms

use std::process::exit;

const CODE: &str = "import time\ntime.sleep(2)\nprint('Task completed after 2 seconds')\n";

fn main() {
    let creds = match un::resolve_credentials(None, None, None) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Submitting async job...");
    let job_id = match un::execute_async("python", CODE, &creds) {
        Ok(id) => id,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };
    println!("Job ID: {}", job_id);

    match un::get_job(&job_id, &creds) {
        Ok(s) => println!("Initial status: {}", s.status),
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    }

    println!("Waiting for completion...");
    let result = match un::wait_for_job(&job_id, &creds, Some(120)) {
        Ok(r) => r,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    println!("Job completed!");
    println!("Status: {}", result.status);
    println!("Output: {}", result.output.trim_end());
    println!("Execution time: {}ms", result.execution_time_ms);

    if result.status != "completed" || result.exit_code != 0 {
        eprintln!("Error: job did not complete (exit code {})", result.exit_code);
        exit(1);
    }
    if !result.output.contains("Task completed after 2 seconds") {
        eprintln!("Error: expected output not found");
        exit(1);
    }
}
