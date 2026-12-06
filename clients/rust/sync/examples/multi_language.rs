// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// Multi-language example - real API calls via our un-sync crate
//
// Executes a hello program in several languages on unsandbox.com.
// Credentials resolve through our SDK's 4-tier lookup. Keys are never printed.
// Exits 1 if any language fails to produce its expected output.
//
// To run:
//     cargo run --example multi_language
//
// Expected output:
//     === PYTHON ===
//     Status: completed
//     Output: Hello from Python!
//     ...
//     All 4 languages executed successfully!

use std::process::exit;

fn main() {
    let creds = match un::resolve_credentials(None, None, None) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            exit(1);
        }
    };

    let programs: [(&str, &str, &str); 4] = [
        ("python", "print('Hello from Python!')", "Hello from Python!"),
        ("javascript", "console.log('Hello from JavaScript!');", "Hello from JavaScript!"),
        ("ruby", "puts 'Hello from Ruby!'", "Hello from Ruby!"),
        (
            "go",
            "package main\nimport \"fmt\"\nfunc main() { fmt.Println(\"Hello from Go!\") }\n",
            "Hello from Go!",
        ),
    ];

    let mut failures = 0;
    for (lang, code, expected) in programs.iter() {
        println!("=== {} ===", lang.to_uppercase());
        match un::execute_code(lang, code, &creds) {
            Ok(r) => {
                println!("Status: {}", r.status);
                println!("Output: {}", r.output.trim_end());
                if r.status != "completed" || r.exit_code != 0 || !r.output.contains(expected) {
                    eprintln!("Error: {} did not produce expected output", lang);
                    failures += 1;
                }
            }
            Err(e) => {
                eprintln!("Error: {}: {}", lang, e);
                failures += 1;
            }
        }
        println!();
    }

    if failures > 0 {
        eprintln!("{} of {} languages failed", failures, programs.len());
        exit(1);
    }
    println!("All {} languages executed successfully!", programs.len());
}
