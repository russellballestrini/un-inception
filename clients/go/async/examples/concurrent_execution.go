// This is free software for the public good of a permacomputer hosted at
// permacomputer.com, an always-on computer by the people, for the people.
// One which is durable, easy to repair, & distributed like tap water
// for machine learning intelligence.
//
// The permacomputer is community-owned infrastructure optimized around
// four values:
//
//   TRUTH      First principles, math & science, open source code freely distributed
//   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
//   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
//   LOVE       Be yourself without hurting others, cooperation through natural law
//
// This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
// Code is seeds to sprout on any abandoned technology.

/*
Concurrent Execution example - async Go SDK

Runs several executions against our API at once. Each ExecuteCode call
returns a channel immediately, so all requests are in flight together;
we then collect results in order.

Credentials resolve from UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY or
~/.unsandbox/accounts.csv. Exits 1 if any execution fails.

To run (from clients/go/async/examples):

	go run concurrent_execution.go

Expected output:

	Starting 3 concurrent executions...
	[Python] Output: Python says hello!
	[JavaScript] Output: JavaScript says hello!
	[Ruby] Output: Ruby says hello!
	All 3 executions completed successfully!
*/
package main

import (
	"fmt"
	"os"

	un_async "github.com/unsandbox/un-go-async/src"
)

type execution struct {
	name     string
	language string
	code     string
}

func main() {
	creds, err := un_async.ResolveCredentials("", "")
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		os.Exit(1)
	}

	executions := []execution{
		{"Python", "python", `print("Python says hello!")`},
		{"JavaScript", "javascript", `console.log("JavaScript says hello!")`},
		{"Ruby", "ruby", `puts "Ruby says hello!"`},
	}

	fmt.Printf("Starting %d concurrent executions...\n", len(executions))

	// Launch all requests first; each runs in its own goroutine inside our SDK
	chans := make([]<-chan un_async.ExecuteResult, len(executions))
	for i, e := range executions {
		chans[i] = un_async.ExecuteCode(creds, e.language, e.code)
	}

	failures := 0
	for i, e := range executions {
		result := <-chans[i]
		if result.Err != nil {
			fmt.Fprintf(os.Stderr, "[%s] Error: %v\n", e.name, result.Err)
			failures++
			continue
		}
		stdout, _ := result.Data["stdout"].(string)
		if exitCode, ok := result.Data["exit_code"].(float64); ok && exitCode != 0 {
			stderr, _ := result.Data["stderr"].(string)
			fmt.Fprintf(os.Stderr, "[%s] Error: exit code %d: %s\n", e.name, int(exitCode), stderr)
			failures++
			continue
		}
		fmt.Printf("[%s] Output: %s", e.name, stdout)
	}

	if failures > 0 {
		fmt.Fprintf(os.Stderr, "%d of %d executions failed\n", failures, len(executions))
		os.Exit(1)
	}
	fmt.Printf("All %d executions completed successfully!\n", len(executions))
}
