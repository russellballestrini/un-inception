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
Async Job Polling example - async Go SDK

Demonstrates our async job pattern against our real API:
1. Submit a job with ExecuteAsync (returns a job ID)
2. Poll with GetJob until a terminal status
3. Print our result

WaitForJob does steps 2-3 for you (with backoff and bounded 429 retry);
this example polls by hand to show each status transition.

Credentials resolve from UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY or
~/.unsandbox/accounts.csv. Exits 1 on any error.

To run (from clients/go/async/examples):

	go run async_job_polling.go

Expected output (job ID and poll count vary):

	Submitting async job...
	Job submitted with ID: <job id>
	Polling for completion...
	Poll 1: status=running
	Poll 2: status=completed
	Job completed!
	Status: completed
	Output: Calculation result: 55
*/
package main

import (
	"fmt"
	"os"
	"time"

	un_async "github.com/unsandbox/un-go-async/src"
)

const code = `
def fib(n):
    return n if n < 2 else fib(n - 1) + fib(n - 2)
print(f"Calculation result: {fib(10)}")
`

func fail(format string, args ...interface{}) {
	fmt.Fprintf(os.Stderr, "Error: "+format+"\n", args...)
	os.Exit(1)
}

func main() {
	creds, err := un_async.ResolveCredentials("", "")
	if err != nil {
		fail("%v", err)
	}

	fmt.Println("Submitting async job...")
	submitted := <-un_async.ExecuteAsync(creds, "python", code)
	if submitted.Err != nil {
		fail("%v", submitted.Err)
	}
	fmt.Printf("Job submitted with ID: %s\n", submitted.JobID)

	fmt.Println("Polling for completion...")
	deadline := time.Now().Add(5 * time.Minute)
	var job map[string]interface{}
	for poll := 1; ; poll++ {
		if time.Now().After(deadline) {
			fail("timed out waiting for job %s", submitted.JobID)
		}
		time.Sleep(500 * time.Millisecond)

		res := <-un_async.GetJob(creds, submitted.JobID)
		if res.Err != nil {
			fail("%v", res.Err)
		}
		status, _ := res.Data["status"].(string)
		fmt.Printf("Poll %d: status=%s\n", poll, status)
		if status == "completed" || status == "failed" || status == "timeout" || status == "cancelled" {
			job = res.Data
			break
		}
	}

	status, _ := job["status"].(string)
	fmt.Println("Job completed!")
	fmt.Printf("Status: %s\n", status)
	stdout, _ := job["stdout"].(string)
	if stdout == "" {
		// Some job payloads nest output under "result"
		if r, ok := job["result"].(map[string]interface{}); ok {
			stdout, _ = r["stdout"].(string)
		}
	}
	fmt.Printf("Output: %s", stdout)
	if status != "completed" {
		fail("job finished with status %s", status)
	}
}
