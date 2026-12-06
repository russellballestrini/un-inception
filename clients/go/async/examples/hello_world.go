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
Hello World example - async Go SDK

Executes Python code through our async SDK: ExecuteCode returns a channel
immediately and our result arrives once our API responds.

Credentials resolve from UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY or
~/.unsandbox/accounts.csv. Exits 1 on any error.

To run (from clients/go/async/examples):

	go run hello_world.go

Expected output:

	Executing code asynchronously...
	Waiting for result on channel...
	Output: Hello from async unsandbox!
*/
package main

import (
	"fmt"
	"os"

	un_async "github.com/unsandbox/un-go-async/src"
)

func main() {
	creds, err := un_async.ResolveCredentials("", "")
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		os.Exit(1)
	}

	code := `print("Hello from async unsandbox!")`

	fmt.Println("Executing code asynchronously...")
	resultChan := un_async.ExecuteCode(creds, "python", code)

	fmt.Println("Waiting for result on channel...")
	result := <-resultChan
	if result.Err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", result.Err)
		os.Exit(1)
	}

	stdout, _ := result.Data["stdout"].(string)
	stderr, _ := result.Data["stderr"].(string)
	fmt.Printf("Output: %s", stdout)
	if stderr != "" {
		fmt.Fprintf(os.Stderr, "Stderr: %s", stderr)
	}
	if exitCode, ok := result.Data["exit_code"].(float64); ok && exitCode != 0 {
		fmt.Fprintf(os.Stderr, "Error: exit code %d\n", int(exitCode))
		os.Exit(1)
	}
}
