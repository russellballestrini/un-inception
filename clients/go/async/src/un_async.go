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

package un_async

import (
	"bufio"
	"bytes"
	"crypto/hmac"
	"crypto/rand"
	"crypto/sha256"
	"encoding/base64"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net"
	"net/http"
	"net/url"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"strconv"
	"strings"
	"sync"
	"time"
	"unicode"
)

const (
	LanguagesCacheTTL = 3600 // 1 hour in seconds
)

// APIBase is the API endpoint, overridable via UNSANDBOX_API_URL (trailing slash stripped)
var APIBase = func() string {
	if v := os.Getenv("UNSANDBOX_API_URL"); v != "" {
		return strings.TrimRight(v, "/")
	}
	return "https://api.unsandbox.com"
}()

var (
	// PollDelaysMs defines exponential backoff delays for job polling
	PollDelaysMs = []int{300, 450, 700, 900, 650, 1600, 2000}

	// LanguageMap maps file extensions to programming languages
	LanguageMap = map[string]string{
		"py": "python",
		"js": "javascript", "mjs": "javascript", "cjs": "javascript",
		"ts":  "typescript",
		"rb":  "ruby",
		"php": "php",
		"pl":  "perl", "pm": "perl",
		"raku": "raku", "rakumod": "raku", "p6": "raku", "pl6": "raku",
		"sh": "bash", "bash": "bash",
		"r": "r", "R": "r",
		"lua": "lua",
		"go":  "go",
		"rs":  "rust",
		"c":   "c",
		"cpp": "cpp", "cc": "cpp", "cxx": "cpp",
		"java": "java",
		"kt":   "kotlin", "kts": "kotlin",
		"m":  "objc",
		"cs": "csharp",
		"fs": "fsharp", "fsx": "fsharp",
		"hs":  "haskell",
		"ml":  "ocaml",
		"clj": "clojure",
		"scm": "scheme", "ss": "scheme",
		"erl": "erlang",
		"ex":  "elixir", "exs": "elixir",
		"jl":     "julia",
		"d":      "d",
		"nim":    "nim",
		"zig":    "zig",
		"v":      "v",
		"cr":     "crystal",
		"dart":   "dart",
		"groovy": "groovy",
		"f":      "fortran", "f90": "fortran", "f95": "fortran", "f03": "fortran", "f08": "fortran",
		"lisp": "commonlisp", "cl": "commonlisp",
		"lsp": "lumbda",
		"cob": "cobol", "cbl": "cobol",
		"tcl": "tcl",
		"awk": "awk",
		"pro": "prolog", "p": "prolog",
		"4th": "forth", "forth": "forth", "fth": "forth",
		"ps1": "powershell",
	}
)

// CredentialsError is returned when credentials cannot be found or are invalid
type CredentialsError struct {
	Message string
}

func (e *CredentialsError) Error() string {
	return e.Message
}

// MaxRateLimitRetries bounds consecutive HTTP 429 responses tolerated by
// poll loops (WaitForJob) before giving up with an error.
const MaxRateLimitRetries = 10

// APIError carries details from a non-2xx API response so callers can
// react to payment (402/403) and rate-limit (429) conditions.
type APIError struct {
	StatusCode     int    // HTTP status code
	Message        string // API "message" (fallback "error", then status text)
	Body           []byte // raw response body
	UpgradeURL     string // first of buy_credit_url, fund.card_url, topup_url
	RetryAfter     int    // seconds from Retry-After header or retry_after_s (0 = unknown)
	CreditRequired bool   // 402, or 403 indicating credit/payment is needed
}

func (e *APIError) Error() string {
	return fmt.Sprintf("HTTP %d: %s", e.StatusCode, e.Message)
}

// noRedirectClient returns an http.Client that never follows redirects,
// so our HMAC auth headers are never replayed to another host.
func noRedirectClient(timeout time.Duration) *http.Client {
	return &http.Client{
		Timeout: timeout,
		CheckRedirect: func(*http.Request, []*http.Request) error {
			return http.ErrUseLastResponse
		},
	}
}

// newAPIError builds an APIError from status, headers and body.
func newAPIError(status int, header http.Header, body []byte) *APIError {
	e := &APIError{StatusCode: status, Body: body}
	var data map[string]interface{}
	_ = json.Unmarshal(body, &data)
	str := func(m map[string]interface{}, k string) string {
		if m == nil {
			return ""
		}
		if v, ok := m[k].(string); ok {
			return strings.TrimSpace(v)
		}
		return ""
	}
	e.Message = str(data, "message")
	if e.Message == "" {
		e.Message = str(data, "error")
	}
	if e.Message == "" && data == nil {
		if raw := strings.TrimSpace(string(body)); raw != "" && len(raw) <= 500 {
			e.Message = raw
		}
	}
	if e.Message == "" {
		e.Message = http.StatusText(status)
	}
	if e.Message == "" {
		e.Message = "request failed"
	}

	e.UpgradeURL = str(data, "buy_credit_url")
	if e.UpgradeURL == "" {
		if fund, ok := data["fund"].(map[string]interface{}); ok {
			e.UpgradeURL = str(fund, "card_url")
		}
	}
	if e.UpgradeURL == "" {
		e.UpgradeURL = str(data, "topup_url")
	}

	if header != nil {
		if ra := strings.TrimSpace(header.Get("Retry-After")); ra != "" {
			if n, err := strconv.Atoi(ra); err == nil && n > 0 {
				e.RetryAfter = n
			} else if t, err := http.ParseTime(ra); err == nil {
				if d := int(time.Until(t).Seconds()); d > 0 {
					e.RetryAfter = d
				}
			}
		}
	}
	if e.RetryAfter == 0 && data != nil {
		if v, ok := data["retry_after_s"].(float64); ok && v > 0 {
			e.RetryAfter = int(v + 0.999)
		} else if v, ok := data["retry_after"].(float64); ok && v > 0 {
			e.RetryAfter = int(v + 0.999)
		}
	}

	switch status {
	case 402:
		e.CreditRequired = true
	case 403:
		hint := strings.ToLower(str(data, "error") + " " + str(data, "code"))
		if e.UpgradeURL != "" || strings.Contains(hint, "credit") ||
			strings.Contains(hint, "payment") || strings.Contains(hint, "insufficient") {
			e.CreditRequired = true
		}
	}
	return e
}

// rateLimitWait returns how long to sleep after our Nth consecutive 429:
// Retry-After when known, else exponential backoff from 2s, capped at 60s.
func rateLimitWait(e *APIError, attempt int) time.Duration {
	secs := 0
	if e != nil && e.RetryAfter > 0 {
		secs = e.RetryAfter
	} else {
		secs = 2
		for i := 1; i < attempt && secs < 60; i++ {
			secs *= 2
		}
	}
	if secs > 60 {
		secs = 60
	}
	return time.Duration(secs) * time.Second
}

// apiErrorHint formats a user-facing hint for payment / rate-limit errors.
// Returns "" when err carries no such condition.
func apiErrorHint(err error) string {
	var ae *APIError
	if !errors.As(err, &ae) || (!ae.CreditRequired && ae.StatusCode != 429) {
		return ""
	}
	var b strings.Builder
	fmt.Fprintf(&b, "Error: %s\n", ae.Message)
	if ae.UpgradeURL != "" {
		fmt.Fprintf(&b, "Top up credit: %s\n", ae.UpgradeURL)
	}
	if ae.StatusCode == 429 && ae.RetryAfter > 0 {
		fmt.Fprintf(&b, "Retry after %ds\n", ae.RetryAfter)
	}
	return b.String()
}

// cliErrorFrom prints err to stderr (with top-up / retry hints for
// 402/403/429 responses) and returns our exit code.
func cliErrorFrom(err error, code int) int {
	if hint := apiErrorHint(err); hint != "" {
		fmt.Fprint(os.Stderr, hint)
		return code
	}
	return cliError(err.Error(), code)
}

// Credentials holds the public and secret API keys
type Credentials struct {
	PublicKey string
	SecretKey string
}

// Result types for channel-based async responses

// ExecuteResult contains the result of an execution request
type ExecuteResult struct {
	Data map[string]interface{}
	Err  error
}

// JobIDResult contains the result of an async execution request
type JobIDResult struct {
	JobID string
	Err   error
}

// JobResult contains the result of a job query
type JobResult struct {
	Data map[string]interface{}
	Err  error
}

// JobListResult contains the result of listing jobs
type JobListResult struct {
	Jobs []map[string]interface{}
	Err  error
}

// LanguagesResult contains the result of a languages query
type LanguagesResult struct {
	Languages []string
	Err       error
}

// SnapshotResult contains the result of a snapshot operation
type SnapshotResult struct {
	SnapshotID string
	Err        error
}

// SnapshotListResult contains the result of listing snapshots
type SnapshotListResult struct {
	Snapshots []map[string]interface{}
	Err       error
}

// RestoreResult contains the result of restoring a snapshot
type RestoreResult struct {
	Data map[string]interface{}
	Err  error
}

// DeleteResult contains the result of a delete operation
type DeleteResult struct {
	Data map[string]interface{}
	Err  error
}

// CancelResult contains the result of cancelling a job
type CancelResult struct {
	Data map[string]interface{}
	Err  error
}

// getUnsandboxDir returns ~/.unsandbox directory path, creating if necessary
func getUnsandboxDir() (string, error) {
	// os.UserHomeDir honours $HOME (user.Current ignores it), so a test or a
	// user can point the CLI at another accounts.csv.
	home, err := os.UserHomeDir()
	if err != nil {
		return "", err
	}

	dir := filepath.Join(home, ".unsandbox")
	if err := os.MkdirAll(dir, 0700); err != nil {
		return "", err
	}
	return dir, nil
}

// loadCredentialsFromCsv loads credentials from CSV file (public_key,secret_key per line)
func loadCredentialsFromCsv(csvPath string, accountIndex int) *Credentials {
	data, err := readPrivateNoFollow(csvPath)
	if err != nil {
		return nil
	}

	lines := strings.Split(string(data), "\n")
	currentIndex := 0

	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" || strings.HasPrefix(line, "#") {
			continue
		}

		if currentIndex == accountIndex {
			parts := strings.Split(line, ",")
			if len(parts) >= 2 {
				return &Credentials{
					PublicKey: strings.TrimSpace(parts[0]),
					SecretKey: strings.TrimSpace(parts[1]),
				}
			}
		}
		currentIndex++
	}

	return nil
}

// ResolveCredentials resolves credentials from 4-tier priority system.
//
// Priority:
//  1. Credentials struct fields (PublicKey, SecretKey non-empty)
//  2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
//  3. ~/.unsandbox/accounts.csv
//  4. ./accounts.csv
func ResolveCredentials(publicKey, secretKey string) (*Credentials, error) {
	// Tier 1: Function arguments
	if publicKey != "" && secretKey != "" {
		return &Credentials{
			PublicKey: publicKey,
			SecretKey: secretKey,
		}, nil
	}

	// Tier 2: Environment variables
	envPk := os.Getenv("UNSANDBOX_PUBLIC_KEY")
	envSk := os.Getenv("UNSANDBOX_SECRET_KEY")
	if envPk != "" && envSk != "" {
		return &Credentials{
			PublicKey: envPk,
			SecretKey: envSk,
		}, nil
	}

	// Determine account index
	accountIndex := 0
	if envAccount := os.Getenv("UNSANDBOX_ACCOUNT"); envAccount != "" {
		var err error
		accountIndex, err = strconv.Atoi(envAccount)
		if err != nil {
			accountIndex = 0
		}
	}

	// Tier 3: ~/.unsandbox/accounts.csv
	unsandboxDir, err := getUnsandboxDir()
	if err == nil {
		if creds := loadCredentialsFromCsv(filepath.Join(unsandboxDir, "accounts.csv"), accountIndex); creds != nil {
			return creds, nil
		}
	}

	// Tier 4: ./accounts.csv
	if creds := loadCredentialsFromCsv("accounts.csv", accountIndex); creds != nil {
		return creds, nil
	}

	return nil, &CredentialsError{
		Message: "No credentials found. Please provide via:\n" +
			"  1. Function arguments (publicKey, secretKey)\n" +
			"  2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n" +
			"  3. ~/.unsandbox/accounts.csv\n" +
			"  4. ./accounts.csv",
	}
}

// signRequest signs a request using HMAC-SHA256
//
// Message format: "timestamp:METHOD:path:body"
// Returns: 64-character hex string
func signRequest(secretKey string, timestamp int64, method, path string, body []byte) string {
	bodyStr := ""
	if body != nil {
		bodyStr = string(body)
	}
	// Server verifies against the request path without its query string (conn.request_path)
	if i := strings.IndexByte(path, '?'); i >= 0 {
		path = path[:i]
	}
	message := fmt.Sprintf("%d:%s:%s:%s", timestamp, method, path, bodyStr)

	h := hmac.New(sha256.New, []byte(secretKey))
	h.Write([]byte(message))
	return hex.EncodeToString(h.Sum(nil))
}

// validatePathSegment validates a single URL path segment and returns its escaped form.
func validatePathSegment(value, label string) (string, error) {
	if value == "" || value == "." || value == ".." {
		return "", fmt.Errorf("invalid %s: %q", label, value)
	}
	for _, r := range value {
		if r == '/' || r == '\\' || r == '?' || r == '#' || r < 0x20 || r == 0x7f || unicode.IsSpace(r) {
			return "", fmt.Errorf("invalid %s: %q", label, value)
		}
	}
	return url.PathEscape(value), nil
}

// makeRequestRaw makes an authenticated HTTP request to the API (synchronous, internal use)
// and returns the raw response body
func makeRequestRaw(method, path string, creds *Credentials, data interface{}) ([]byte, error) {
	if creds == nil {
		return nil, fmt.Errorf("credentials are required")
	}
	url := APIBase + path
	timestamp := time.Now().Unix()

	var body []byte
	var err error
	if data != nil {
		body, err = json.Marshal(data)
		if err != nil {
			return nil, err
		}
	}

	signature := signRequest(creds.SecretKey, timestamp, method, path, body)

	req, err := http.NewRequest(method, url, bytes.NewReader(body))
	if err != nil {
		return nil, err
	}

	req.Header.Set("Authorization", fmt.Sprintf("Bearer %s", creds.PublicKey))
	req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
	req.Header.Set("X-Signature", signature)
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("User-Agent", "un-go-async/2.0")

	client := noRedirectClient(120 * time.Second)
	resp, err := client.Do(req)
	if err != nil {
		return nil, err
	}
	defer resp.Body.Close()

	respBody, err := io.ReadAll(resp.Body)
	if err != nil {
		return nil, err
	}

	if resp.StatusCode < 200 || resp.StatusCode >= 300 {
		return nil, newAPIError(resp.StatusCode, resp.Header, respBody)
	}

	return respBody, nil
}

// makeRequest makes an authenticated HTTP request and decodes a JSON object response
func makeRequest(method, path string, creds *Credentials, data interface{}) (map[string]interface{}, error) {
	respBody, err := makeRequestRaw(method, path, creds, data)
	if err != nil {
		return nil, err
	}

	var result map[string]interface{}
	if err := json.Unmarshal(respBody, &result); err != nil {
		return nil, fmt.Errorf("failed to parse response: %w", err)
	}
	return result, nil
}

// SudoChallengeError is returned when our API answers 428 (sudo OTP
// required) and we cannot prompt for a code (stdin is not a terminal).
type SudoChallengeError struct {
	ChallengeID string
	Message     string
	StatusCode  int
	Body        []byte
}

func (e *SudoChallengeError) Error() string {
	return fmt.Sprintf("HTTP 428: sudo challenge required (challenge_id: %s)", e.ChallengeID)
}

// makeRequestWithSudo makes an authenticated HTTP request with optional sudo
// headers. It returns our decoded body, HTTP status and raw body.
func makeRequestWithSudo(method, path string, creds *Credentials, data interface{}, sudoOTP, sudoChallengeID string) (map[string]interface{}, int, []byte, error) {
	if creds == nil {
		return nil, 0, nil, fmt.Errorf("credentials are required")
	}
	timestamp := time.Now().Unix()

	var body []byte
	var err error
	if data != nil {
		body, err = json.Marshal(data)
		if err != nil {
			return nil, 0, nil, err
		}
	}

	signature := signRequest(creds.SecretKey, timestamp, method, path, body)

	req, err := http.NewRequest(method, APIBase+path, bytes.NewReader(body))
	if err != nil {
		return nil, 0, nil, err
	}

	req.Header.Set("Authorization", fmt.Sprintf("Bearer %s", creds.PublicKey))
	req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
	req.Header.Set("X-Signature", signature)
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("User-Agent", "un-go-async/2.0")
	if sudoOTP != "" {
		req.Header.Set("X-Sudo-OTP", sudoOTP)
	}
	if sudoChallengeID != "" {
		req.Header.Set("X-Sudo-Challenge", sudoChallengeID)
	}

	client := noRedirectClient(120 * time.Second)
	resp, err := client.Do(req)
	if err != nil {
		return nil, 0, nil, err
	}
	defer resp.Body.Close()

	respBody, err := io.ReadAll(resp.Body)
	if err != nil {
		return nil, resp.StatusCode, nil, err
	}

	if resp.StatusCode < 200 || resp.StatusCode >= 300 {
		return nil, resp.StatusCode, respBody, newAPIError(resp.StatusCode, resp.Header, respBody)
	}

	var result map[string]interface{}
	if len(bytes.TrimSpace(respBody)) == 0 {
		return map[string]interface{}{}, resp.StatusCode, respBody, nil
	}
	if err := json.Unmarshal(respBody, &result); err != nil {
		return nil, resp.StatusCode, respBody, fmt.Errorf("failed to parse response: %w", err)
	}
	return result, resp.StatusCode, respBody, nil
}

// handleSudoChallenge handles a 428 sudo OTP challenge: prompts for our
// one-time code on an interactive terminal and retries with sudo headers.
// Without a terminal it returns a *SudoChallengeError instead of blocking.
func handleSudoChallenge(method, path string, creds *Credentials, data interface{}, responseBody []byte) (map[string]interface{}, error) {
	var challenge map[string]interface{}
	_ = json.Unmarshal(responseBody, &challenge)
	challengeID, _ := challenge["challenge_id"].(string)
	message, _ := challenge["message"].(string)

	if !stdinIsTerminal() {
		return nil, &SudoChallengeError{
			ChallengeID: challengeID,
			Message:     message,
			StatusCode:  428,
			Body:        responseBody,
		}
	}

	fmt.Fprintf(os.Stderr, "\033[33mConfirmation required. Check your email for a one-time code.\033[0m\n")
	fmt.Fprintf(os.Stderr, "Enter OTP: ")

	line, err := bufio.NewReader(os.Stdin).ReadString('\n')
	if err != nil && line == "" {
		return nil, fmt.Errorf("failed to read OTP: %w", err)
	}
	otp := strings.TrimSpace(line)
	if otp == "" {
		return nil, fmt.Errorf("operation cancelled")
	}

	result, statusCode, retryBody, err := makeRequestWithSudo(method, path, creds, data, otp, challengeID)
	if err != nil {
		if statusCode >= 200 && statusCode < 300 && result != nil {
			return result, nil
		}
		// Keep structured payment / rate-limit errors intact for our CLI hint
		if apiErrorHint(err) != "" {
			return nil, err
		}
		if retryBody != nil {
			var errResp map[string]interface{}
			if json.Unmarshal(retryBody, &errResp) == nil {
				if errMsg, ok := errResp["error"].(string); ok && errMsg != "" {
					return nil, fmt.Errorf("HTTP %d: %s", statusCode, errMsg)
				}
			}
		}
		return nil, err
	}

	fmt.Fprintf(os.Stderr, "\033[32mOperation completed successfully\033[0m\n")
	return result, nil
}

// makeDestructiveRequest makes a request that may require sudo OTP
// confirmation (HTTP 428) - used for delete and unlock routes.
func makeDestructiveRequest(method, path string, creds *Credentials, data interface{}) (map[string]interface{}, error) {
	result, statusCode, respBody, err := makeRequestWithSudo(method, path, creds, data, "", "")
	if statusCode == 428 {
		return handleSudoChallenge(method, path, creds, data, respBody)
	}
	if err != nil {
		return nil, err
	}
	return result, nil
}

// decodeJobsList decodes a GET /jobs body. Our API returns a bare JSON
// array; an object of the form {"jobs": [...]} is also accepted.
func decodeJobsList(body []byte) ([]map[string]interface{}, error) {
	var bare []map[string]interface{}
	if err := json.Unmarshal(body, &bare); err == nil {
		if bare == nil {
			bare = []map[string]interface{}{}
		}
		return bare, nil
	}
	var wrapped struct {
		Jobs []map[string]interface{} `json:"jobs"`
	}
	if err := json.Unmarshal(body, &wrapped); err != nil {
		return nil, fmt.Errorf("failed to parse response: %w", err)
	}
	if wrapped.Jobs == nil {
		wrapped.Jobs = []map[string]interface{}{}
	}
	return wrapped.Jobs, nil
}

// getLanguagesCachePath returns path to languages cache file
func getLanguagesCachePath() (string, error) {
	unsandboxDir, err := getUnsandboxDir()
	if err != nil {
		return "", err
	}
	return filepath.Join(unsandboxDir, "languages.json"), nil
}

// loadLanguagesCache loads languages from cache if valid (< 1 hour old)
func loadLanguagesCache() ([]string, bool) {
	cachePath, err := getLanguagesCachePath()
	if err != nil {
		return nil, false
	}

	data, err := readPrivateNoFollow(cachePath)
	if err != nil {
		return nil, false
	}

	stat, err := os.Lstat(cachePath)
	if err != nil {
		return nil, false
	}

	ageSeconds := int(time.Since(stat.ModTime()).Seconds())
	if ageSeconds >= LanguagesCacheTTL {
		return nil, false
	}

	var cacheData map[string]interface{}
	if err := json.Unmarshal(data, &cacheData); err != nil {
		return nil, false
	}

	if langs, ok := cacheData["languages"].([]interface{}); ok {
		result := make([]string, len(langs))
		for i, lang := range langs {
			if s, ok := lang.(string); ok {
				result[i] = s
			}
		}
		return result, true
	}

	return nil, false
}

// saveLanguagesCache saves languages to cache
func saveLanguagesCache(languages []string) {
	cachePath, err := getLanguagesCachePath()
	if err != nil {
		return
	}

	cacheData := map[string]interface{}{
		"languages": languages,
		"timestamp": time.Now().Unix(),
	}

	data, err := json.MarshalIndent(cacheData, "", "  ")
	if err != nil {
		return
	}

	_ = writePrivateAtomic(cachePath, data)
}

// ExecuteCode executes code and returns a channel that receives the result.
// The channel receives exactly one ExecuteResult then closes.
// This function blocks until completion (polls until job finishes).
func ExecuteCode(creds *Credentials, language, code string) <-chan ExecuteResult {
	return ExecuteCodeWithOptions(creds, language, code, nil)
}

// ExecuteOptions contains optional parameters for code execution.
type ExecuteOptions struct {
	OS string // Target OS: "linux" or "freebsd" (empty = omitted, API default linux)
}

// executeData builds a POST /execute body, adding "os" only when opts.OS is set.
func executeData(language, code string, opts *ExecuteOptions) (map[string]interface{}, error) {
	data := map[string]interface{}{
		"language": language,
		"code":     code,
	}
	if opts != nil {
		osName, err := NormalizeOS(opts.OS)
		if err != nil {
			return nil, err
		}
		if osName != "" {
			data["os"] = osName
		}
	}
	return data, nil
}

// ExecuteCodeWithOptions is ExecuteCode with optional parameters (e.g. target OS).
// An invalid OS is reported on the channel without making a request.
func ExecuteCodeWithOptions(creds *Credentials, language, code string, opts *ExecuteOptions) <-chan ExecuteResult {
	data, err := executeData(language, code, opts)
	if err != nil {
		resultChan := make(chan ExecuteResult, 1)
		resultChan <- ExecuteResult{Err: err}
		close(resultChan)
		return resultChan
	}
	return executeRequest(creds, data)
}

// executeRequest POSTs a prepared /execute body and polls until the job finishes.
func executeRequest(creds *Credentials, data map[string]interface{}) <-chan ExecuteResult {
	resultChan := make(chan ExecuteResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("POST", "/execute", creds, data)
		if err != nil {
			resultChan <- ExecuteResult{Err: err}
			return
		}

		// If we got a job_id with pending/running status, poll until completion
		if jobID, ok := response["job_id"].(string); ok && jobID != "" {
			status, _ := response["status"].(string)
			_, hasStdout := response["stdout"]
			isTerminal := status == "completed" || status == "failed" || status == "timeout" || status == "cancelled"
			if (!hasStdout && !isTerminal) || status == "pending" || status == "running" || status == "queued" {
				waitChan := WaitForJob(creds, jobID, 0)
				waitResult := <-waitChan
				resultChan <- ExecuteResult{Data: waitResult.Data, Err: waitResult.Err}
				return
			}
		}

		resultChan <- ExecuteResult{Data: response}
	}()

	return resultChan
}

// ExecuteAsync executes code asynchronously and returns a channel that receives the job ID.
// The channel receives exactly one JobIDResult then closes.
// This returns immediately with a job_id without waiting for completion.
func ExecuteAsync(creds *Credentials, language, code string) <-chan JobIDResult {
	return ExecuteAsyncWithOptions(creds, language, code, nil)
}

// ExecuteAsyncWithOptions is ExecuteAsync with optional parameters (e.g. target OS).
// An invalid OS is reported on the channel without making a request.
func ExecuteAsyncWithOptions(creds *Credentials, language, code string, opts *ExecuteOptions) <-chan JobIDResult {
	resultChan := make(chan JobIDResult, 1)

	data, err := executeData(language, code, opts)
	if err != nil {
		resultChan <- JobIDResult{Err: err}
		close(resultChan)
		return resultChan
	}

	go func() {
		defer close(resultChan)

		response, err := makeRequest("POST", "/execute/async", creds, data)
		if err != nil {
			resultChan <- JobIDResult{Err: err}
			return
		}

		if jobID, ok := response["job_id"].(string); ok {
			resultChan <- JobIDResult{JobID: jobID}
			return
		}

		resultChan <- JobIDResult{Err: fmt.Errorf("no job_id in response")}
	}()

	return resultChan
}

// GetJob gets current status/result of a job (single poll, no waiting).
// Returns a channel that receives exactly one JobResult then closes.
func GetJob(creds *Credentials, jobID string) <-chan JobResult {
	resultChan := make(chan JobResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(jobID, "jobID")
		if err != nil {
			resultChan <- JobResult{Err: err}
			return
		}
		response, err := makeRequest("GET", fmt.Sprintf("/jobs/%s", id), creds, nil)
		resultChan <- JobResult{Data: response, Err: err}
	}()

	return resultChan
}

// WaitForJob waits for job completion with exponential backoff polling.
// Returns a channel that receives exactly one JobResult then closes.
//
// Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
// Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+
// timeout: Maximum time to wait (<= 0 = default 600s; polling is always bounded)
// timeout: Maximum time to wait (0 = no timeout, wait indefinitely)
func WaitForJob(creds *Credentials, jobID string, timeout time.Duration) <-chan JobResult {
	resultChan := make(chan JobResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(jobID, "jobID")
		if err != nil {
			resultChan <- JobResult{Err: err}
			return
		}

		pollCount := 0
		rateLimited := 0
		var extraWait time.Duration
		// timeout <= 0 means "use our default": polling is always bounded
		if timeout <= 0 {
			timeout = 600 * time.Second
		}
		deadline := time.Now().Add(timeout)

		for {
			// Check timeout
			if time.Now().After(deadline) {
				resultChan <- JobResult{Err: fmt.Errorf("timeout waiting for job %s", jobID)}
				return
			}

			// Sleep before polling
			delayIdx := pollCount
			if delayIdx >= len(PollDelaysMs) {
				delayIdx = len(PollDelaysMs) - 1
			}
			wait := time.Duration(PollDelaysMs[delayIdx]) * time.Millisecond
			if extraWait > 0 {
				wait = extraWait
				extraWait = 0
			}
			time.Sleep(wait)
			pollCount++

			response, err := makeRequest("GET", fmt.Sprintf("/jobs/%s", id), creds, nil)
			if err != nil {
				// Bounded retry on 429: honor Retry-After, give up after
				// MaxRateLimitRetries consecutive rate-limit responses.
				var ae *APIError
				if errors.As(err, &ae) && ae.StatusCode == 429 {
					rateLimited++
					if rateLimited >= MaxRateLimitRetries {
						resultChan <- JobResult{Err: fmt.Errorf("job %s: giving up after %d consecutive 429 responses: %w", id, rateLimited, err)}
						return
					}
					extraWait = rateLimitWait(ae, rateLimited)
					continue
				}
				resultChan <- JobResult{Err: err}
				return
			}
			rateLimited = 0

			if status, ok := response["status"].(string); ok {
				if status == "completed" || status == "failed" || status == "timeout" || status == "cancelled" {
					// Terminal jobs may nest stdout/stderr/exit_code under
					// "result": flatten it, keeping top-level status/job_id.
					if _, hasStdout := response["stdout"]; !hasStdout {
						if nested, ok := response["result"].(map[string]interface{}); ok {
							flat := make(map[string]interface{}, len(response)+len(nested))
							for k, v := range response {
								flat[k] = v
							}
							for k, v := range nested {
								if k == "status" || k == "job_id" {
									continue
								}
								flat[k] = v
							}
							response = flat
						}
					}
					resultChan <- JobResult{Data: response}
					return
				}
			}

			// Still running, continue polling
		}
	}()

	return resultChan
}

// CancelJob cancels a running job.
// Returns a channel that receives exactly one CancelResult then closes.
func CancelJob(creds *Credentials, jobID string) <-chan CancelResult {
	resultChan := make(chan CancelResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(jobID, "jobID")
		if err != nil {
			resultChan <- CancelResult{Err: err}
			return
		}
		response, err := makeRequest("DELETE", fmt.Sprintf("/jobs/%s", id), creds, nil)
		resultChan <- CancelResult{Data: response, Err: err}
	}()

	return resultChan
}

// ListJobs lists all jobs for the authenticated account.
// Returns a channel that receives exactly one JobListResult then closes.
func ListJobs(creds *Credentials) <-chan JobListResult {
	resultChan := make(chan JobListResult, 1)

	go func() {
		defer close(resultChan)

		body, err := makeRequestRaw("GET", "/jobs", creds, nil)
		if err != nil {
			resultChan <- JobListResult{Err: err}
			return
		}

		jobs, err := decodeJobsList(body)
		resultChan <- JobListResult{Jobs: jobs, Err: err}
	}()

	return resultChan
}

// GetLanguages gets list of supported programming languages.
// Results are cached for 1 hour in ~/.unsandbox/languages.json
// Returns a channel that receives exactly one LanguagesResult then closes.
func GetLanguages(creds *Credentials) <-chan LanguagesResult {
	resultChan := make(chan LanguagesResult, 1)

	go func() {
		defer close(resultChan)

		// Try cache first
		if cached, ok := loadLanguagesCache(); ok {
			resultChan <- LanguagesResult{Languages: cached}
			return
		}

		response, err := makeRequest("GET", "/languages", creds, nil)
		if err != nil {
			resultChan <- LanguagesResult{Err: err}
			return
		}

		var languages []string
		if langs, ok := response["languages"].([]interface{}); ok {
			for _, lang := range langs {
				if s, ok := lang.(string); ok {
					languages = append(languages, s)
				}
			}
		}

		// Cache the result
		saveLanguagesCache(languages)
		resultChan <- LanguagesResult{Languages: languages}
	}()

	return resultChan
}

// DetectLanguage detects programming language from filename extension.
// This is a synchronous function (no I/O, no goroutines).
//
// Args:
//
//	filename: Filename to detect language from (e.g., "script.py")
//
// Returns:
//
//	Language identifier (e.g., "python") or empty string if unknown
//
// Examples:
//
//	DetectLanguage("hello.py")   // -> "python"
//	DetectLanguage("script.js")  // -> "javascript"
//	DetectLanguage("main.go")    // -> "go"
//	DetectLanguage("unknown")    // -> ""
func DetectLanguage(filename string) string {
	// Compound extensions first (case-insensitive): ".deno.ts" and
	// ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
	lower := strings.ToLower(filename)
	if strings.HasSuffix(lower, ".deno.ts") {
		return "deno"
	}
	if strings.HasSuffix(lower, ".dotnet.cs") {
		return "dotnet"
	}

	if !strings.Contains(filename, ".") {
		return ""
	}

	ext := filename[strings.LastIndex(filename, ".")+1:]
	// A dot in a directory name ("pkg.d/run") is not an extension
	if strings.Contains(ext, "/") {
		return ""
	}

	// Exact, case-sensitive match (mirrors un.c detect_language_from_extension)
	return LanguageMap[ext]
}

// SessionSnapshot creates a snapshot of a session.
// Returns a channel that receives exactly one SnapshotResult then closes.
//
// Args:
//
//	creds: API credentials
//	sessionID: Session ID to snapshot
//	name: Optional snapshot name (empty string for no name)
//	hot: If true, creates a hot snapshot of running session
func SessionSnapshot(creds *Credentials, sessionID, name string, hot bool) <-chan SnapshotResult {
	resultChan := make(chan SnapshotResult, 1)

	go func() {
		defer close(resultChan)

		sid, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SnapshotResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"hot": hot,
		}
		if name != "" {
			data["name"] = name
		}

		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/snapshot", sid), creds, data)
		if err != nil {
			resultChan <- SnapshotResult{Err: err}
			return
		}

		if snapshotID, ok := snapshotIDFromResponse(response); ok {
			resultChan <- SnapshotResult{SnapshotID: snapshotID}
			return
		}

		resultChan <- SnapshotResult{Err: fmt.Errorf("no snapshot_id in response")}
	}()

	return resultChan
}

// ServiceSnapshot creates a snapshot of a service.
// Returns a channel that receives exactly one SnapshotResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID to snapshot
//	name: Optional snapshot name (empty string for no name)
//	hot: If true, creates a live snapshot without freezing our service
func ServiceSnapshot(creds *Credentials, serviceID, name string, hot bool) <-chan SnapshotResult {
	resultChan := make(chan SnapshotResult, 1)

	go func() {
		defer close(resultChan)

		sid, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- SnapshotResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"hot": hot,
		}
		if name != "" {
			data["name"] = name
		}

		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/snapshot", sid), creds, data)
		if err != nil {
			resultChan <- SnapshotResult{Err: err}
			return
		}

		if snapshotID, ok := snapshotIDFromResponse(response); ok {
			resultChan <- SnapshotResult{SnapshotID: snapshotID}
			return
		}

		resultChan <- SnapshotResult{Err: fmt.Errorf("no snapshot_id in response")}
	}()

	return resultChan
}

// ListSnapshots lists all snapshots.
// Returns a channel that receives exactly one SnapshotListResult then closes.
func ListSnapshots(creds *Credentials) <-chan SnapshotListResult {
	resultChan := make(chan SnapshotListResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("GET", "/snapshots", creds, nil)
		if err != nil {
			resultChan <- SnapshotListResult{Err: err}
			return
		}

		var snapshots []map[string]interface{}
		if snapshotsInterface, ok := response["snapshots"].([]interface{}); ok {
			snapshots = make([]map[string]interface{}, len(snapshotsInterface))
			for i, snapshot := range snapshotsInterface {
				if m, ok := snapshot.(map[string]interface{}); ok {
					snapshots[i] = m
				}
			}
		}

		resultChan <- SnapshotListResult{Snapshots: snapshots}
	}()

	return resultChan
}

// RestoreSnapshot restores a snapshot.
// Returns a channel that receives exactly one RestoreResult then closes.
func RestoreSnapshot(creds *Credentials, snapshotID string) <-chan RestoreResult {
	resultChan := make(chan RestoreResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- RestoreResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/snapshots/%s/restore", id), creds, map[string]interface{}{})
		resultChan <- RestoreResult{Data: response, Err: err}
	}()

	return resultChan
}

// DeleteSnapshot deletes a snapshot.
// Returns a channel that receives exactly one DeleteResult then closes.
func DeleteSnapshot(creds *Credentials, snapshotID string) <-chan DeleteResult {
	resultChan := make(chan DeleteResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- DeleteResult{Err: err}
			return
		}
		response, err := makeDestructiveRequest("DELETE", fmt.Sprintf("/snapshots/%s", id), creds, nil)
		resultChan <- DeleteResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// Session Operations
// ============================================================================

// SessionOptions contains optional parameters for session creation.
type SessionOptions struct {
	NetworkMode string // "zerotrust" (default) or "semitrusted"
	Shell       string // Shell to use (e.g., "bash", "python3")
	TTL         int    // Time-to-live in seconds (default: 3600)
	VCPU        int    // Number of virtual CPUs (default: 1)
	Multiplexer string // Multiplexer to use (e.g., "tmux")
	Audit       bool   // Whether to enable audit logging
	OS          string // Target OS: "linux" or "freebsd" (empty = omitted, API default linux)
}

// SessionListResult contains the result of listing sessions.
type SessionListResult struct {
	Sessions []map[string]interface{}
	Err      error
}

// SessionResult contains the result of a session operation.
type SessionResult struct {
	Data map[string]interface{}
	Err  error
}

// ListSessions lists all active sessions for the authenticated account.
// Returns a channel that receives exactly one SessionListResult then closes.
func ListSessions(creds *Credentials) <-chan SessionListResult {
	resultChan := make(chan SessionListResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("GET", "/sessions", creds, nil)
		if err != nil {
			resultChan <- SessionListResult{Err: err}
			return
		}

		var sessions []map[string]interface{}
		if sessionsInterface, ok := response["sessions"].([]interface{}); ok {
			sessions = make([]map[string]interface{}, len(sessionsInterface))
			for i, session := range sessionsInterface {
				if m, ok := session.(map[string]interface{}); ok {
					sessions[i] = m
				}
			}
		}

		resultChan <- SessionListResult{Sessions: sessions}
	}()

	return resultChan
}

// GetSession gets details of a specific session.
// Returns a channel that receives exactly one SessionResult then closes.
func GetSession(creds *Credentials, sessionID string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		response, err := makeRequest("GET", fmt.Sprintf("/sessions/%s", id), creds, nil)
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// CreateSession creates a new interactive session.
// Returns a channel that receives exactly one SessionResult then closes.
//
// Args:
//
//	creds: API credentials
//	opts: Optional session configuration (can be nil for defaults)
func CreateSession(creds *Credentials, opts *SessionOptions) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		data := make(map[string]interface{})

		if opts != nil {
			if opts.NetworkMode != "" {
				data["network_mode"] = opts.NetworkMode
			}
			if opts.Shell != "" {
				data["shell"] = opts.Shell
			}
			if opts.TTL > 0 {
				data["ttl"] = opts.TTL
			}
			if opts.VCPU > 0 {
				data["vcpu"] = opts.VCPU
			}
			if opts.Multiplexer != "" {
				data["multiplexer"] = opts.Multiplexer
			}
			if opts.Audit {
				data["audit"] = true
			}
			osName, err := NormalizeOS(opts.OS)
			if err != nil {
				resultChan <- SessionResult{Err: err}
				return
			}
			if osName != "" {
				data["os"] = osName
			}
		}

		response, err := makeRequest("POST", "/sessions", creds, data)
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// DeleteSession terminates a session.
// Returns a channel that receives exactly one SessionResult then closes.
func DeleteSession(creds *Credentials, sessionID string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		response, err := makeRequest("DELETE", fmt.Sprintf("/sessions/%s", id), creds, nil)
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// FreezeSession freezes a session (pauses execution, preserves state).
// Returns a channel that receives exactly one SessionResult then closes.
func FreezeSession(creds *Credentials, sessionID string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/freeze", id), creds, map[string]interface{}{})
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// UnfreezeSession unfreezes a previously frozen session.
// Returns a channel that receives exactly one SessionResult then closes.
func UnfreezeSession(creds *Credentials, sessionID string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/unfreeze", id), creds, map[string]interface{}{})
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// BoostSession increases the vCPU allocation for a session.
// Returns a channel that receives exactly one SessionResult then closes.
//
// Args:
//
//	creds: API credentials
//	sessionID: Session ID to boost
//	vcpu: Number of vCPUs (2, 4, 8, etc.)
func BoostSession(creds *Credentials, sessionID string, vcpu int) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"vcpu": vcpu,
		}
		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/boost", id), creds, data)
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// UnboostSession resets the vCPU allocation for a session to default.
// Returns a channel that receives exactly one SessionResult then closes.
func UnboostSession(creds *Credentials, sessionID string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/unboost", id), creds, map[string]interface{}{})
		resultChan <- SessionResult{Data: response, Err: err}
	}()

	return resultChan
}

// ShellSession executes a command in a session's shell.
// Returns a channel that receives exactly one SessionResult then closes.
//
// Note: For interactive shell access, use the WebSocket-based shell endpoint.
// This function is for executing single commands.
func ShellSession(creds *Credentials, sessionID, command string) <-chan SessionResult {
	resultChan := make(chan SessionResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(sessionID, "sessionID")
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"language": "bash",
			"code":     command,
		}
		response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/execute", id), creds, data)
		if err != nil {
			resultChan <- SessionResult{Err: err}
			return
		}
		// POST /sessions/:id/execute answers 202 {"job_id", "status": "pending"};
		// poll our job to a terminal status so callers receive real output.
		jobID, _ := response["job_id"].(string)
		status, _ := response["status"].(string)
		hasOutput := response["stdout"] != nil || response["output"] != nil
		if jobID != "" && (!hasOutput || status == "pending" || status == "running" || status == "queued") {
			if _, err := validatePathSegment(jobID, "jobID"); err != nil {
				resultChan <- SessionResult{Err: err}
				return
			}
			job := <-WaitForJob(creds, jobID, 0)
			resultChan <- SessionResult{Data: job.Data, Err: job.Err}
			return
		}
		resultChan <- SessionResult{Data: response}
	}()

	return resultChan
}

// ============================================================================
// Service Operations
// ============================================================================

// InputFile represents a file to upload with an execute or service create request.
type InputFile struct {
	Filename string `json:"filename"`
	Content  string `json:"content"` // base64-encoded
}

// ServiceOptions contains optional parameters for service creation.
type ServiceOptions struct {
	NetworkMode      string      // "zerotrust" (default) or "semitrusted"
	Shell            string      // Shell to use for bootstrap
	VCPU             int         // Number of virtual CPUs
	UnfreezeOnDemand bool        // Enable automatic unfreezing on HTTP request
	InputFiles       []InputFile // Files to include (written to /tmp/ in container)
	OS               string      // Target OS: "linux" or "freebsd" (empty = omitted, API default linux)
	CustomDomains    []string    // Custom domains to route to this service
	ServiceType      string      // Service type for SRV records (e.g. "minecraft")
}

// ServiceUpdateOptions contains optional parameters for service updates.
type ServiceUpdateOptions struct {
	VCPU int // Number of virtual CPUs
}

// ServiceListResult contains the result of listing services.
type ServiceListResult struct {
	Services []map[string]interface{}
	Err      error
}

// ServiceResult contains the result of a service operation.
type ServiceResult struct {
	Data map[string]interface{}
	Err  error
}

// ListServices lists all services for the authenticated account.
// Returns a channel that receives exactly one ServiceListResult then closes.
func ListServices(creds *Credentials) <-chan ServiceListResult {
	resultChan := make(chan ServiceListResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("GET", "/services", creds, nil)
		if err != nil {
			resultChan <- ServiceListResult{Err: err}
			return
		}

		var services []map[string]interface{}
		if servicesInterface, ok := response["services"].([]interface{}); ok {
			services = make([]map[string]interface{}, len(servicesInterface))
			for i, service := range servicesInterface {
				if m, ok := service.(map[string]interface{}); ok {
					services[i] = m
				}
			}
		}

		resultChan <- ServiceListResult{Services: services}
	}()

	return resultChan
}

// CreateService creates a new persistent service.
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	name: Service name
//	ports: Array of port numbers to expose
//	bootstrap: Bootstrap script to run on service start
//	opts: Optional service configuration (can be nil for defaults)
func CreateService(creds *Credentials, name string, ports []int, bootstrap string, opts *ServiceOptions) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		data := map[string]interface{}{
			"name":      name,
			"ports":     ports,
			"bootstrap": bootstrap,
		}

		if opts != nil {
			if opts.NetworkMode != "" {
				data["network_mode"] = opts.NetworkMode
			}
			if opts.Shell != "" {
				data["shell"] = opts.Shell
			}
			if opts.VCPU > 0 {
				data["vcpu"] = opts.VCPU
			}
			if opts.UnfreezeOnDemand {
				data["unfreeze_on_demand"] = true
			}
			if len(opts.InputFiles) > 0 {
				data["input_files"] = opts.InputFiles
			}
			if len(opts.CustomDomains) > 0 {
				data["custom_domains"] = opts.CustomDomains
			}
			if opts.ServiceType != "" {
				data["service_type"] = opts.ServiceType
			}
			osName, err := NormalizeOS(opts.OS)
			if err != nil {
				resultChan <- ServiceResult{Err: err}
				return
			}
			if osName != "" {
				data["os"] = osName
			}
		}

		response, err := makeRequest("POST", "/services", creds, data)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// GetService gets details of a specific service.
// Returns a channel that receives exactly one ServiceResult then closes.
func GetService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("GET", fmt.Sprintf("/services/%s", id), creds, nil)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// UpdateService updates a service's configuration.
// Returns a channel that receives exactly one ServiceResult then closes.
func UpdateService(creds *Credentials, serviceID string, opts *ServiceUpdateOptions) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		data := make(map[string]interface{})
		if opts != nil {
			if opts.VCPU > 0 {
				data["vcpu"] = opts.VCPU
			}
		}
		response, err := makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, data)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// DeleteService destroys a service.
// Returns a channel that receives exactly one ServiceResult then closes.
func DeleteService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeDestructiveRequest("DELETE", fmt.Sprintf("/services/%s", id), creds, nil)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// FreezeService freezes a service (pauses execution, preserves state).
// Returns a channel that receives exactly one ServiceResult then closes.
func FreezeService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/freeze", id), creds, map[string]interface{}{})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// UnfreezeService unfreezes a previously frozen service.
// Returns a channel that receives exactly one ServiceResult then closes.
func UnfreezeService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/unfreeze", id), creds, map[string]interface{}{})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// LockService locks a service to prevent modifications or deletion.
// Returns a channel that receives exactly one ServiceResult then closes.
func LockService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/lock", id), creds, map[string]interface{}{})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// UnlockService unlocks a previously locked service.
// Returns a channel that receives exactly one ServiceResult then closes.
func UnlockService(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeDestructiveRequest("POST", fmt.Sprintf("/services/%s/unlock", id), creds, map[string]interface{}{})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// UpdateServiceDomains updates custom domains for a service.
// action must be "custom_domains", "add", or "remove".
// Returns a channel that receives exactly one ServiceResult then closes.
func UpdateServiceDomains(creds *Credentials, serviceID, action string, domains []string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		if action != "custom_domains" && action != "add" && action != "remove" {
			resultChan <- ServiceResult{Err: fmt.Errorf("invalid domain action %q (allowed: custom_domains, add, remove)", action)}
			return
		}
		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		cleaned := make([]string, 0, len(domains))
		for _, d := range domains {
			trimmed := strings.TrimSpace(d)
			if trimmed != "" {
				cleaned = append(cleaned, trimmed)
			}
		}
		if (action == "add" || action == "remove") && len(cleaned) == 0 {
			resultChan <- ServiceResult{Err: fmt.Errorf("domains must contain at least one domain for %s", action)}
			return
		}
		response, err := makeRequest("PUT", fmt.Sprintf("/services/%s/domains", id), creds, map[string]interface{}{
			action: cleaned,
		})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// SetUnfreezeOnDemand enables or disables automatic unfreezing on HTTP request.
// Returns a channel that receives exactly one ServiceResult then closes.
func SetUnfreezeOnDemand(creds *Credentials, serviceID string, enabled bool) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, map[string]interface{}{
			"unfreeze_on_demand": enabled,
		})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// SetShowFreezePage enables or disables the freeze page display for a service.
// When enabled, frozen services show a branded "waking up" page instead of an error.
// Returns a channel that receives exactly one ServiceResult then closes.
func SetShowFreezePage(creds *Credentials, serviceID string, enabled bool) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, map[string]interface{}{
			"show_freeze_page": enabled,
		})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// GetServiceLogs retrieves logs from a service.
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	all: If true, returns all logs; if false, returns only recent logs
func GetServiceLogs(creds *Credentials, serviceID string, all bool) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		path := fmt.Sprintf("/services/%s/logs", id)
		if all {
			path = fmt.Sprintf("/services/%s/logs?all=true", id)
		}
		response, err := makeRequest("GET", path, creds, nil)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// GetServiceEnv retrieves the environment variable names for a service.
// Returns a channel that receives exactly one ServiceResult then closes.
// Note: Values are not returned for security; use ExportServiceEnv for full export.
func GetServiceEnv(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("GET", fmt.Sprintf("/services/%s/env", id), creds, nil)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// SetServiceEnv sets environment variables for a service.
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	env: Map of environment variable names to values
func SetServiceEnv(creds *Credentials, serviceID string, env map[string]string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("PUT", fmt.Sprintf("/services/%s/env", id), creds, map[string]interface{}{"env": env})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// DeleteServiceEnv deletes environment variables from a service.
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	keys: List of environment variable names to delete (nil deletes all)
func DeleteServiceEnv(creds *Credentials, serviceID string, keys []string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		var data interface{}
		if keys != nil {
			data = map[string]interface{}{"keys": keys}
		}
		response, err := makeRequest("DELETE", fmt.Sprintf("/services/%s/env", id), creds, data)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// ExportServiceEnv exports all environment variables for a service.
// Returns a channel that receives exactly one ServiceResult then closes.
// Returns the full .env format content with values.
func ExportServiceEnv(creds *Credentials, serviceID string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/env/export", id), creds, map[string]interface{}{})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// RedeployService redeploys a service with optional new bootstrap script.
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	bootstrap: New bootstrap script (empty string to keep existing)
//	inputFiles: Optional files to include (written to /tmp/ in container)
func RedeployService(creds *Credentials, serviceID string, bootstrap string, inputFiles ...[]InputFile) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		data := make(map[string]interface{})
		if bootstrap != "" {
			data["bootstrap"] = bootstrap
		}
		if len(inputFiles) > 0 && len(inputFiles[0]) > 0 {
			data["input_files"] = inputFiles[0]
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/redeploy", id), creds, data)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// ResizeService changes the vCPU count for a running service
// (PATCH /services/{id} with {"vcpu": n}; memory = vcpu * 2048MB).
// Returns a channel that receives exactly one ServiceResult then closes.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	vcpu: New vCPU count (1-8)
func ResizeService(creds *Credentials, serviceID string, vcpu int) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		response, err := makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, map[string]interface{}{
			"vcpu": vcpu,
		})
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// ExecuteInService executes a command in a running service.
// Returns a channel that receives exactly one ServiceResult then closes.
func ExecuteInService(creds *Credentials, serviceID, command string) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"command": command,
		}
		response, err := makeRequest("POST", fmt.Sprintf("/services/%s/execute", id), creds, data)
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		// POST /services/:id/execute answers 202 {"job_id", "status": "pending"};
		// poll our job to a terminal status so callers receive real output.
		jobID, _ := response["job_id"].(string)
		if jobID != "" && response["stdout"] == nil {
			if _, err := validatePathSegment(jobID, "jobID"); err != nil {
				resultChan <- ServiceResult{Err: err}
				return
			}
			job := <-WaitForJob(creds, jobID, 0)
			resultChan <- ServiceResult{Data: job.Data, Err: job.Err}
			return
		}
		resultChan <- ServiceResult{Data: response}
	}()

	return resultChan
}

// ============================================================================
// Service Fork & Cron
// ============================================================================

// ServiceForkOptions holds optional fields for ServiceFork. Zero values are
// omitted from the request body (Start nil = omit).
type ServiceForkOptions struct {
	Name    string // Name for the fork
	Ports   []int  // Ports for the fork
	Vcpu    int    // vCPU count (1-8), 0 = omit
	Network string // "zerotrust" or "semitrusted"
	Start   *bool  // nil = server default, false = create without starting
}

// serviceForkBody builds the POST /services/{id}/fork body, omitting empty fields.
func serviceForkBody(opts *ServiceForkOptions) map[string]interface{} {
	data := map[string]interface{}{}
	if opts == nil {
		return data
	}
	if opts.Name != "" {
		data["name"] = opts.Name
	}
	if len(opts.Ports) > 0 {
		data["ports"] = opts.Ports
	}
	if opts.Vcpu > 0 {
		data["vcpu"] = opts.Vcpu
	}
	if opts.Network != "" {
		data["network_mode"] = opts.Network
	}
	if opts.Start != nil {
		data["start"] = *opts.Start
	}
	return data
}

// validateMaxUnattended validates max_unattended (< 0 omits the field; otherwise must be 1-100).
func validateMaxUnattended(maxUnattended int) error {
	if maxUnattended >= 0 && (maxUnattended < 1 || maxUnattended > 100) {
		return fmt.Errorf("max_unattended must be between 1 and 100 (got %d)", maxUnattended)
	}
	return nil
}

// serviceCronSetBody builds the PUT /services/{id}/cron body for one entry.
// maxUnattended < 0 omits the field.
func serviceCronSetBody(schedule, command string, maxUnattended int) map[string]interface{} {
	data := map[string]interface{}{
		"entries": []map[string]interface{}{
			{"schedule": schedule, "command": command},
		},
	}
	if maxUnattended >= 1 {
		data["max_unattended"] = maxUnattended
	}
	return data
}

// serviceCronSyncBody builds the PUT /services/{id}/cron body that re-reads
// /etc/crontabs/root in the service. maxUnattended < 0 omits the field.
func serviceCronSyncBody(maxUnattended int) map[string]interface{} {
	data := map[string]interface{}{"sync_crontab": true}
	if maxUnattended >= 1 {
		data["max_unattended"] = maxUnattended
	}
	return data
}

// validateServiceForkOptions checks optional fields for ServiceFork.
func validateServiceForkOptions(opts *ServiceForkOptions) error {
	if opts == nil {
		return nil
	}
	if opts.Vcpu != 0 && (opts.Vcpu < 1 || opts.Vcpu > 8) {
		return fmt.Errorf("vcpu must be between 1 and 8")
	}
	if opts.Network != "" && opts.Network != "zerotrust" && opts.Network != "semitrusted" {
		return fmt.Errorf("--network must be zerotrust or semitrusted")
	}
	for _, p := range opts.Ports {
		if p < 1 || p > 65535 {
			return fmt.Errorf("invalid port: %d (must be 1-65535)", p)
		}
	}
	return nil
}

// ServiceFork creates a live copy of a running service (POST /services/{id}/fork).
// Returns a channel that receives exactly one ServiceResult then closes.
func ServiceFork(creds *Credentials, serviceID string, opts *ServiceForkOptions) <-chan ServiceResult {
	return serviceRequestAsync(creds, serviceID, "POST", "/fork", func() (map[string]interface{}, error) {
		if err := validateServiceForkOptions(opts); err != nil {
			return nil, err
		}
		return serviceForkBody(opts), nil
	})
}

// ServiceCronGet returns a service's cron entries, next run, unattended runs,
// paused state and recent runs (GET /services/{id}/cron).
// Returns a channel that receives exactly one ServiceResult then closes.
func ServiceCronGet(creds *Credentials, serviceID string) <-chan ServiceResult {
	return serviceRequestAsync(creds, serviceID, "GET", "/cron", nil)
}

// ServiceCronSet replaces a service's cron entries with one schedule + command
// (PUT /services/{id}/cron). maxUnattended < 0 omits max_unattended.
// Returns a channel that receives exactly one ServiceResult then closes.
func ServiceCronSet(creds *Credentials, serviceID, schedule, command string, maxUnattended int) <-chan ServiceResult {
	return serviceRequestAsync(creds, serviceID, "PUT", "/cron", func() (map[string]interface{}, error) {
		if schedule == "" || command == "" {
			return nil, fmt.Errorf("schedule and command are required")
		}
		if err := validateMaxUnattended(maxUnattended); err != nil {
			return nil, err
		}
		return serviceCronSetBody(schedule, command, maxUnattended), nil
	})
}

// ServiceCronSync loads cron entries from /etc/crontabs/root in the service
// (PUT /services/{id}/cron). maxUnattended < 0 omits max_unattended.
// Returns a channel that receives exactly one ServiceResult then closes.
func ServiceCronSync(creds *Credentials, serviceID string, maxUnattended int) <-chan ServiceResult {
	return serviceRequestAsync(creds, serviceID, "PUT", "/cron", func() (map[string]interface{}, error) {
		if err := validateMaxUnattended(maxUnattended); err != nil {
			return nil, err
		}
		return serviceCronSyncBody(maxUnattended), nil
	})
}

// ServiceCronClear removes all cron entries from a service (DELETE /services/{id}/cron).
// Returns a channel that receives exactly one ServiceResult then closes.
func ServiceCronClear(creds *Credentials, serviceID string) <-chan ServiceResult {
	return serviceRequestAsync(creds, serviceID, "DELETE", "/cron", nil)
}

// serviceRequestAsync runs {method} /services/{id}{suffix} in a goroutine.
// body (may be nil) builds the request body or returns a validation error.
func serviceRequestAsync(creds *Credentials, serviceID, method, suffix string, body func() (map[string]interface{}, error)) <-chan ServiceResult {
	resultChan := make(chan ServiceResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(serviceID, "serviceID")
		if err != nil {
			resultChan <- ServiceResult{Err: err}
			return
		}
		var data interface{}
		if body != nil {
			b, err := body()
			if err != nil {
				resultChan <- ServiceResult{Err: err}
				return
			}
			data = b
		}
		response, err := makeRequest(method, fmt.Sprintf("/services/%s%s", id, suffix), creds, data)
		resultChan <- ServiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// Additional Snapshot Operations
// ============================================================================

// LockSnapshot locks a snapshot to prevent deletion.
// Returns a channel that receives exactly one DeleteResult then closes.
func LockSnapshot(creds *Credentials, snapshotID string) <-chan DeleteResult {
	resultChan := make(chan DeleteResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- DeleteResult{Err: err}
			return
		}
		response, err := makeRequest("POST", fmt.Sprintf("/snapshots/%s/lock", id), creds, map[string]interface{}{})
		resultChan <- DeleteResult{Data: response, Err: err}
	}()

	return resultChan
}

// UnlockSnapshot unlocks a previously locked snapshot.
// Returns a channel that receives exactly one DeleteResult then closes.
func UnlockSnapshot(creds *Credentials, snapshotID string) <-chan DeleteResult {
	resultChan := make(chan DeleteResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- DeleteResult{Err: err}
			return
		}
		response, err := makeDestructiveRequest("POST", fmt.Sprintf("/snapshots/%s/unlock", id), creds, map[string]interface{}{})
		resultChan <- DeleteResult{Data: response, Err: err}
	}()

	return resultChan
}

// CloneSnapshotOptions contains optional parameters for snapshot cloning.
type CloneSnapshotOptions struct {
	Name  string // Name for the cloned resource
	Shell string // Shell to use (for session clones)
	Ports []int  // Ports to expose (for service clones)
}

// CloneSnapshotResult contains the result of cloning a snapshot.
type CloneSnapshotResult struct {
	Data map[string]interface{}
	Err  error
}

// CloneSnapshot clones a snapshot into a new session or service.
// Returns a channel that receives exactly one CloneSnapshotResult then closes.
//
// Args:
//
//	creds: API credentials
//	snapshotID: Snapshot ID to clone
//	cloneType: "session" or "service"
//	opts: Optional clone configuration (can be nil)
func CloneSnapshot(creds *Credentials, snapshotID, cloneType string, opts *CloneSnapshotOptions) <-chan CloneSnapshotResult {
	resultChan := make(chan CloneSnapshotResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- CloneSnapshotResult{Err: err}
			return
		}
		data := map[string]interface{}{
			"type": cloneType,
		}

		if opts != nil {
			if opts.Name != "" {
				data["name"] = opts.Name
			}
			if opts.Shell != "" {
				data["shell"] = opts.Shell
			}
			if opts.Ports != nil {
				data["ports"] = opts.Ports
			}
		}

		response, err := makeRequest("POST", fmt.Sprintf("/snapshots/%s/clone", id), creds, data)
		resultChan <- CloneSnapshotResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// Utility Functions
// ============================================================================

// SDKVersion is the version of this SDK (keep in sync with go/sync SDKVersion).
const SDKVersion = "4.4.0"

// HmacSign computes an HMAC-SHA256 signature for the given message using the secret key.
// Returns the signature as a lowercase hex string.
func HmacSign(secretKey, message string) string {
	mac := hmac.New(sha256.New, []byte(secretKey))
	mac.Write([]byte(message))
	return hex.EncodeToString(mac.Sum(nil))
}

// HealthCheck checks if our API is reachable and responding (GET /health == 200).
// Returns a channel that receives exactly one bool (true if healthy) then closes.
func HealthCheck() <-chan bool {
	resultChan := make(chan bool, 1)

	go func() {
		defer close(resultChan)

		client := noRedirectClient(10 * time.Second)
		resp, err := client.Get(APIBase + "/health")
		if err != nil {
			resultChan <- false
			return
		}
		defer resp.Body.Close()
		resultChan <- resp.StatusCode == 200
	}()

	return resultChan
}

// Version returns the SDK version string.
func Version() string {
	return SDKVersion
}

// lastError holds the most recent error message. Async helpers run in
// goroutines, so access is guarded by a RWMutex.
var (
	lastErrorMu sync.RWMutex
	lastError   string
)

// SetLastError sets the last error message (safe for concurrent use).
func SetLastError(msg string) {
	lastErrorMu.Lock()
	lastError = msg
	lastErrorMu.Unlock()
}

// LastError returns the most recent error message from the SDK
// (safe for concurrent use).
func LastError() string {
	lastErrorMu.RLock()
	msg := lastError
	lastErrorMu.RUnlock()
	return msg
}

// ============================================================================
// Key Validation
// ============================================================================

// ValidateKeysResult contains the result of validating API keys.
type ValidateKeysResult struct {
	Data map[string]interface{}
	Err  error
}

// ValidateKeys validates the API credentials with the server.
// Returns a channel that receives exactly one ValidateKeysResult then closes.
// Returns account information if valid, error if invalid.
func ValidateKeys(creds *Credentials) <-chan ValidateKeysResult {
	resultChan := make(chan ValidateKeysResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("POST", "/keys/validate", creds, nil)
		resultChan <- ValidateKeysResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// Billing: key self, buy credit, invoices
// ============================================================================

// invoiceMinimums maps supported payment methods to their minimum amount (USD).
var invoiceMinimums = map[string]float64{
	"CARD": 20,
	"BTC":  20,
	"LTC":  10,
	"XMR":  10,
	"DOGE": 10,
}

// pctEncode percent-encodes s, passing RFC 3986 unreserved characters through.
func pctEncode(s string) string {
	var b strings.Builder
	for i := 0; i < len(s); i++ {
		c := s[i]
		if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
			c == '-' || c == '_' || c == '.' || c == '~' {
			b.WriteByte(c)
		} else {
			fmt.Fprintf(&b, "%%%02X", c)
		}
	}
	return b.String()
}

// BuyCreditURL returns {PortalBase}/buy-credit?key={percent-encoded publicKey},
// or {PortalBase}/buy-credit when publicKey is empty.
func BuyCreditURL(publicKey string) string {
	if publicKey == "" {
		return PortalBase + "/buy-credit"
	}
	return PortalBase + "/buy-credit?key=" + pctEncode(publicKey)
}

// PortalBase is the portal endpoint (/buy-credit, /api/invoices), overridable
// via UNSANDBOX_PORTAL_URL (trailing slash stripped).
var PortalBase = func() string {
	if v := os.Getenv("UNSANDBOX_PORTAL_URL"); v != "" {
		return strings.TrimRight(v, "/")
	}
	return "https://unsandbox.com"
}()

// KeysSelfResult contains the result of GET /keys/self.
type KeysSelfResult struct {
	Data map[string]interface{}
	Err  error
}

// InvoiceResult contains the result of CreateInvoice.
type InvoiceResult struct {
	Data map[string]interface{}
	Err  error
}

// KeysSelf returns the authenticated key's account state (GET /keys/self):
// paid, billing, balance_usd, concurrency_max, features, free_allowance,
// buy_credit_url, fund, ...
// Returns a channel that receives exactly one KeysSelfResult then closes.
func KeysSelf(creds *Credentials) <-chan KeysSelfResult {
	resultChan := make(chan KeysSelfResult, 1)

	go func() {
		defer close(resultChan)

		response, err := makeRequest("GET", "/keys/self", creds, nil)
		resultChan <- KeysSelfResult{Data: response, Err: err}
	}()

	return resultChan
}

// validateInvoice normalizes and checks an invoice request; returns the
// uppercased payment method.
func validateInvoice(amountUSD float64, paymentMethod, publicKey string) (string, error) {
	method := strings.ToUpper(strings.TrimSpace(paymentMethod))
	if method == "" {
		method = "CARD"
	}
	minimum, ok := invoiceMinimums[method]
	if !ok {
		return "", fmt.Errorf("unsupported payment method %q (supported: CARD, BTC, LTC, XMR, DOGE)", paymentMethod)
	}
	if amountUSD < minimum {
		return "", fmt.Errorf("minimum amount for %s is $%g", method, minimum)
	}
	if method == "CARD" && publicKey == "" {
		return "", fmt.Errorf("public key is required for CARD payments")
	}
	return method, nil
}

// createInvoiceSync posts the invoice to our portal and parses the response.
func createInvoiceSync(amountUSD float64, paymentMethod, publicKey string) (map[string]interface{}, error) {
	method, err := validateInvoice(amountUSD, paymentMethod, publicKey)
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"amount_usd":     amountUSD,
		"payment_method": method,
	}
	if publicKey != "" {
		data["public_key"] = publicKey
	}
	body, err := json.Marshal(data)
	if err != nil {
		return nil, err
	}
	req, err := http.NewRequest("POST", PortalBase+"/api/invoices", bytes.NewReader(body))
	if err != nil {
		return nil, err
	}
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("User-Agent", "un-go/2.0")
	resp, err := noRedirectClient(120 * time.Second).Do(req)
	if err != nil {
		return nil, err
	}
	defer resp.Body.Close()
	respBody, err := io.ReadAll(resp.Body)
	if err != nil {
		return nil, err
	}
	if resp.StatusCode < 200 || resp.StatusCode >= 300 {
		return nil, newAPIError(resp.StatusCode, resp.Header, respBody)
	}
	var result map[string]interface{}
	if err := json.Unmarshal(respBody, &result); err != nil {
		return nil, fmt.Errorf("failed to parse response: %w", err)
	}
	return result, nil
}

// CreateInvoice creates a credit invoice on our portal (POST {PortalBase}/api/invoices,
// unauthenticated). paymentMethod defaults to CARD; supported: CARD, BTC, LTC,
// XMR, DOGE. Minimums: CARD/BTC $20, LTC/XMR/DOGE $10. CARD requires publicKey.
// Returns a channel that receives exactly one InvoiceResult then closes.
func CreateInvoice(amountUSD float64, paymentMethod, publicKey string) <-chan InvoiceResult {
	resultChan := make(chan InvoiceResult, 1)

	go func() {
		defer close(resultChan)

		response, err := createInvoiceSync(amountUSD, paymentMethod, publicKey)
		resultChan <- InvoiceResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// Snapshot Info
// ============================================================================

// GetSnapshotResult contains the result of getting a snapshot
type GetSnapshotResult struct {
	Data map[string]interface{}
	Err  error
}

// GetSnapshot gets details of a specific snapshot.
// Returns a channel that receives exactly one GetSnapshotResult then closes.
func GetSnapshot(creds *Credentials, snapshotID string) <-chan GetSnapshotResult {
	resultChan := make(chan GetSnapshotResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(snapshotID, "snapshotID")
		if err != nil {
			resultChan <- GetSnapshotResult{Err: err}
			return
		}
		response, err := makeRequest("GET", fmt.Sprintf("/snapshots/%s", id), creds, nil)
		resultChan <- GetSnapshotResult{Data: response, Err: err}
	}()

	return resultChan
}

// ============================================================================
// PaaS Logs (partner keys with log access)
// ============================================================================

// LogsFetchOptions contains options for fetching logs.
type LogsFetchOptions struct {
	Lines int    // Number of lines (1-10000)
	Since string // Time window ("1m", "5m", "1h", "1d")
	Grep  string // Optional filter pattern
	Level string // Optional minimum level (debug, info, notice, warning, err, crit)
}

// LogsResult contains the result of a batch logs fetch.
type LogsResult struct {
	Data map[string]interface{}
	Err  error
}

// LogCallback is called for each log line received during streaming.
type LogCallback func(source, line string)

// logsStreamReadTimeout bounds silence on an open SSE stream before we
// drop our connection and reconnect.
const logsStreamReadTimeout = 120 * time.Second

// logsPath returns our portal path for a source: /logs/{source}[/stream].
func logsPath(source string, stream bool) (string, error) {
	if source == "" {
		source = "all"
	}
	var normalized string
	switch {
	case source == "all" || source == "api" || source == "portal":
		normalized = source
	case strings.HasPrefix(source, "pool/"):
		node, err := validatePathSegment(strings.TrimPrefix(source, "pool/"), "pool node")
		if err != nil {
			return "", err
		}
		normalized = "pool/" + node
	default:
		return "", fmt.Errorf("invalid log source: %q", source)
	}
	p := "/logs/" + normalized
	if stream {
		p += "/stream"
	}
	return p, nil
}

// logsQuery builds "?k=v&..." from ordered pairs, skipping empty values.
func logsQuery(pairs ...string) string {
	q := []string{}
	for i := 0; i+1 < len(pairs); i += 2 {
		if pairs[i+1] != "" {
			q = append(q, pairs[i]+"="+url.QueryEscape(pairs[i+1]))
		}
	}
	if len(q) == 0 {
		return ""
	}
	return "?" + strings.ReplaceAll(strings.Join(q, "&"), "+", "%20")
}

// portalGet signs path only (our server verifies conn.request_path, no query)
// and sends GET {PortalBase}{path}{query}.
func portalGet(creds *Credentials, path, query string, client *http.Client) (*http.Response, error) {
	if creds == nil {
		return nil, fmt.Errorf("credentials are required")
	}
	timestamp := time.Now().Unix()
	req, err := http.NewRequest("GET", PortalBase+path+query, nil)
	if err != nil {
		return nil, err
	}
	req.Header.Set("Authorization", "Bearer "+creds.PublicKey)
	req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
	req.Header.Set("X-Signature", signRequest(creds.SecretKey, timestamp, "GET", path, nil))
	req.Header.Set("User-Agent", "un-go-async/2.0")
	return client.Do(req)
}

// logsFetchRaw fetches {PortalBase}/logs/{source}; returns status and body.
func logsFetchRaw(creds *Credentials, source string, opts *LogsFetchOptions) (int, []byte, error) {
	if opts == nil {
		opts = &LogsFetchOptions{}
	}
	lines := opts.Lines
	if lines <= 0 {
		lines = 100
	}
	lp, err := logsPath(source, false)
	if err != nil {
		return 0, nil, err
	}
	q := logsQuery("lines", strconv.Itoa(lines), "since", opts.Since, "grep", opts.Grep, "level", opts.Level)
	resp, err := portalGet(creds, lp, q, noRedirectClient(120*time.Second))
	if err != nil {
		return 0, nil, err
	}
	defer resp.Body.Close()
	body, err := io.ReadAll(resp.Body)
	return resp.StatusCode, body, err
}

// LogsFetch fetches batch logs from our portal (GET {portal}/logs/{source}).
// source is "all", "api", "portal" or "pool/NODE"; opts may be nil.
// Returns a channel that receives exactly one LogsResult then closes.
// A non-200 response yields an *APIError.
func LogsFetch(creds *Credentials, source string, opts *LogsFetchOptions) <-chan LogsResult {
	resultChan := make(chan LogsResult, 1)
	go func() {
		defer close(resultChan)
		status, body, err := logsFetchRaw(creds, source, opts)
		if err != nil {
			resultChan <- LogsResult{Err: err}
			return
		}
		if status != 200 {
			resultChan <- LogsResult{Err: newAPIError(status, nil, body)}
			return
		}
		var result map[string]interface{}
		if err := json.Unmarshal(body, &result); err != nil {
			resultChan <- LogsResult{Err: fmt.Errorf("failed to parse response: %w", err)}
			return
		}
		resultChan <- LogsResult{Data: result}
	}()
	return resultChan
}

// logsStreamOnce opens one SSE connection; returns HTTP status (0 on network error).
// On a non-200 status our error is an *APIError carrying our API message.
func logsStreamOnce(creds *Credentials, source, grep, level, since string, callback LogCallback) (int, error) {
	lp, err := logsPath(source, true)
	if err != nil {
		return 0, err
	}
	q := logsQuery("grep", grep, "level", level, "since", since)
	// No overall timeout (stream is long-lived), but bound connect,
	// time-to-first-header and idle reads so a dead portal cannot hang us.
	client := noRedirectClient(0)
	client.Transport = &http.Transport{
		Proxy:                 http.ProxyFromEnvironment,
		DialContext:           (&net.Dialer{Timeout: 30 * time.Second, KeepAlive: 30 * time.Second}).DialContext,
		TLSHandshakeTimeout:   30 * time.Second,
		ResponseHeaderTimeout: 30 * time.Second,
	}
	resp, err := portalGet(creds, lp, q, client)
	if err != nil {
		return 0, err
	}
	defer resp.Body.Close()
	if resp.StatusCode != 200 {
		body, _ := io.ReadAll(io.LimitReader(resp.Body, 64*1024))
		return resp.StatusCode, newAPIError(resp.StatusCode, resp.Header, body)
	}
	// Read timeout: close our body if nothing arrives (keepalives included)
	// for logsStreamReadTimeout; the pending read then fails and we reconnect.
	idle := time.AfterFunc(logsStreamReadTimeout, func() { resp.Body.Close() })
	defer idle.Stop()
	reader := bufio.NewReader(resp.Body)
	for {
		line, err := reader.ReadString('\n')
		idle.Reset(logsStreamReadTimeout)
		line = strings.TrimRight(line, "\r\n")
		if strings.HasPrefix(line, "data:") {
			data := strings.TrimSpace(strings.TrimPrefix(line, "data:"))
			if data != "" && data != ":keepalive" && callback != nil {
				var ev map[string]interface{}
				if json.Unmarshal([]byte(data), &ev) == nil {
					src, _ := ev["source"].(string)
					if l, ok := ev["line"].(string); ok {
						callback(src, l)
					}
				} else {
					callback("", data)
				}
			}
		}
		if err != nil {
			return 200, nil
		}
	}
}

// logsStreamBlocking streams until a non-retryable error. Reconnects on
// drops (2s backoff doubling to 30s, since= overlap); 429 is retried
// (bounded by MaxRateLimitRetries) honoring Retry-After; 401/403 and other
// 4xx responses end our stream with an *APIError.
func logsStreamBlocking(creds *Credentials, source, grep, level string, callback LogCallback) error {
	// An invalid source never becomes valid; fail now instead of retrying.
	if _, err := logsPath(source, true); err != nil {
		return err
	}
	delay := 2
	rateLimited := 0
	var lastRecv time.Time
	since := ""
	for {
		cb := func(src, l string) {
			lastRecv = time.Now()
			if callback != nil {
				callback(src, l)
			}
		}
		start := time.Now()
		status, serr := logsStreamOnce(creds, source, grep, level, since, cb)
		if time.Since(start) > 30*time.Second {
			delay = 2
		}
		if status == 429 {
			rateLimited++
			var ae *APIError
			errors.As(serr, &ae)
			if rateLimited >= MaxRateLimitRetries {
				return serr
			}
			time.Sleep(rateLimitWait(ae, rateLimited))
			continue
		}
		if status != 0 {
			rateLimited = 0
		}
		if status != 0 && status != 200 && status < 500 {
			if serr == nil {
				serr = fmt.Errorf("HTTP %d", status)
			}
			return serr
		}
		time.Sleep(time.Duration(delay) * time.Second)
		delay *= 2
		if delay > 30 {
			delay = 30
		}
		if !lastRecv.IsZero() {
			gap := int(time.Since(lastRecv).Seconds()) + 5
			if gap < 10 {
				gap = 10
			}
			since = fmt.Sprintf("%ds", gap)
		}
	}
}

// LogsStream streams logs via Server-Sent Events from {portal}/logs/{source}/stream,
// invoking callback (from a background goroutine) for each line.
// level may be "" (no minimum). Returns a channel that receives our terminal
// error (an *APIError on 401/403/4xx or exhausted 429 retries) then closes.
func LogsStream(creds *Credentials, source, grep, level string, callback LogCallback) <-chan error {
	errChan := make(chan error, 1)
	go func() {
		defer close(errChan)
		errChan <- logsStreamBlocking(creds, source, grep, level, callback)
	}()
	return errChan
}

// writePrivateAtomic writes content to targetPath via an exclusive 0600 random temp file
// in our same directory, then renames it into place. A symlink at targetPath
// (including a dangling one) is refused, never followed.
func writePrivateAtomic(targetPath string, content []byte) error {
	return writePrivateAtomicMode(targetPath, content, 0600)
}

// writePrivateAtomicMode writes content to targetPath via an exclusive random temp file
// in our same directory with the requested permissions (e.g. 0600 or 0700), then renames
// it into place. A symlink at targetPath (including a dangling one) is refused, never followed.
func writePrivateAtomicMode(targetPath string, content []byte, mode os.FileMode) error {
	if fi, err := os.Lstat(targetPath); err == nil && fi.Mode()&os.ModeSymlink != 0 {
		return fmt.Errorf("refusing to follow symlink at %s", targetPath)
	}
	var randBuf [8]byte
	if _, err := rand.Read(randBuf[:]); err != nil {
		return err
	}
	tmp := filepath.Join(filepath.Dir(targetPath), fmt.Sprintf(".%s.%s.tmp", filepath.Base(targetPath), hex.EncodeToString(randBuf[:])))
	f, err := os.OpenFile(tmp, os.O_WRONLY|os.O_CREATE|os.O_EXCL, mode)
	if err != nil {
		return err
	}
	_, werr := f.Write(content)
	cerr := f.Close()
	if werr != nil || cerr != nil {
		os.Remove(tmp)
		if werr != nil {
			return werr
		}
		return cerr
	}
	if err := os.Chmod(tmp, mode); err != nil {
		os.Remove(tmp)
		return err
	}
	if err := os.Rename(tmp, targetPath); err != nil {
		os.Remove(tmp)
		return err
	}
	return nil
}

// maxPrivateFileSize caps reads of private files (credentials, caches, cursors).
const maxPrivateFileSize = 1 << 20

// readPrivateNoFollow reads a private file without following symlinks.
// Symlinks and non-regular files are refused. Our opened file must be our same
// file Lstat saw (os.SameFile), so a symlink swapped in between is detected.
// Portable (no O_NOFOLLOW) so it builds on Windows too. Reads are capped at 1 MiB.
func readPrivateNoFollow(path string) ([]byte, error) {
	li, err := os.Lstat(path)
	if err != nil {
		return nil, err
	}
	if li.Mode()&os.ModeSymlink != 0 {
		return nil, fmt.Errorf("refusing to follow symlink at %s", path)
	}
	if !li.Mode().IsRegular() {
		return nil, fmt.Errorf("refusing to read non-regular file %s", path)
	}
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	fi, err := f.Stat()
	if err != nil {
		return nil, err
	}
	if !os.SameFile(li, fi) || !fi.Mode().IsRegular() {
		return nil, fmt.Errorf("refusing to read %s: file changed during open", path)
	}
	data, err := io.ReadAll(io.LimitReader(f, maxPrivateFileSize+1))
	if err != nil {
		return nil, err
	}
	if len(data) > maxPrivateFileSize {
		return nil, fmt.Errorf("refusing to read %s: larger than %d bytes", path, maxPrivateFileSize)
	}
	return data, nil
}

// ============================================================================
// LXD Container Images API
// ============================================================================

// ImageResult contains our result of a single-image operation.
type ImageResult struct {
	Data map[string]interface{}
	Err  error
}

// ImageListResult contains our result of an image listing.
type ImageListResult struct {
	Images []map[string]interface{}
	Data   map[string]interface{}
	Err    error
}

// ImagePublishOptions contains optional parameters for publishing an image.
type ImagePublishOptions struct {
	Name        string // Optional name for our image
	Description string // Optional description for our image
}

// SpawnFromImageOptions contains options for spawning a service from an image.
type SpawnFromImageOptions struct {
	Name        string // Service name
	Ports       []int  // Ports to expose
	Bootstrap   string // Bootstrap script
	NetworkMode string // "zerotrust" (default) or "semitrusted"
}

// CloneImageOptions contains options for cloning an image.
type CloneImageOptions struct {
	Name        string // Name for our cloned image
	Description string // Description for our cloned image
}

// imageRequestAsync validates imageID, then runs one request in a goroutine.
// suffix is appended after /images/{id}; destructive selects our 428 sudo path.
func imageRequestAsync(creds *Credentials, imageID, method, suffix string, data interface{}, destructive bool) <-chan ImageResult {
	resultChan := make(chan ImageResult, 1)

	go func() {
		defer close(resultChan)

		id, err := validatePathSegment(imageID, "imageID")
		if err != nil {
			resultChan <- ImageResult{Err: err}
			return
		}
		path := fmt.Sprintf("/images/%s%s", id, suffix)
		var response map[string]interface{}
		if destructive {
			response, err = makeDestructiveRequest(method, path, creds, data)
		} else {
			response, err = makeRequest(method, path, creds, data)
		}
		resultChan <- ImageResult{Data: response, Err: err}
	}()

	return resultChan
}

// ImagePublish publishes a service or snapshot as a portable LXD image.
// sourceType is "service" or "snapshot". POST /images.
// Returns a channel that receives exactly one ImageResult then closes.
func ImagePublish(creds *Credentials, sourceType, sourceID string, opts *ImagePublishOptions) <-chan ImageResult {
	resultChan := make(chan ImageResult, 1)

	go func() {
		defer close(resultChan)

		data := map[string]interface{}{
			"source_type": sourceType,
			"source_id":   sourceID,
		}
		if opts != nil {
			if opts.Name != "" {
				data["name"] = opts.Name
			}
			if opts.Description != "" {
				data["description"] = opts.Description
			}
		}
		response, err := makeRequest("POST", "/images", creds, data)
		resultChan <- ImageResult{Data: response, Err: err}
	}()

	return resultChan
}

// ListOwnedImages lists images owned by this API key (GET /images/owned).
// Returns a channel that receives exactly one ImageListResult then closes.
func ListOwnedImages(creds *Credentials) <-chan ImageListResult {
	return ListImages(creds, "owned")
}

// ListSharedImages lists images shared with this API key (GET /images/shared).
// Returns a channel that receives exactly one ImageListResult then closes.
func ListSharedImages(creds *Credentials) <-chan ImageListResult {
	return ListImages(creds, "shared")
}

// ListPublicImages lists images marked public (GET /images/public).
// Returns a channel that receives exactly one ImageListResult then closes.
func ListPublicImages(creds *Credentials) <-chan ImageListResult {
	return ListImages(creds, "public")
}

// ListImages lists images accessible to this API key. filterType may be
// "" (all accessible), "owned", "shared" or "public".
// Returns a channel that receives exactly one ImageListResult then closes.
func ListImages(creds *Credentials, filterType string) <-chan ImageListResult {
	resultChan := make(chan ImageListResult, 1)

	go func() {
		defer close(resultChan)

		path := "/images"
		if filterType != "" {
			ft, err := validatePathSegment(filterType, "filterType")
			if err != nil {
				resultChan <- ImageListResult{Err: err}
				return
			}
			path = fmt.Sprintf("/images/%s", ft)
		}

		response, err := makeRequest("GET", path, creds, nil)
		if err != nil {
			resultChan <- ImageListResult{Err: err}
			return
		}

		images := []map[string]interface{}{}
		if list, ok := response["images"].([]interface{}); ok {
			for _, item := range list {
				if m, ok := item.(map[string]interface{}); ok {
					images = append(images, m)
				}
			}
		}
		resultChan <- ImageListResult{Images: images, Data: response}
	}()

	return resultChan
}

// GetImage gets details of a specific image. GET /images/{id}.
func GetImage(creds *Credentials, imageID string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "GET", "", nil, false)
}

// DeleteImage deletes an image. Locked images cannot be deleted.
// May require sudo OTP confirmation (HTTP 428).
func DeleteImage(creds *Credentials, imageID string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "DELETE", "", nil, true)
}

// LockImage locks an image to prevent deletion.
func LockImage(creds *Credentials, imageID string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/lock", map[string]interface{}{}, false)
}

// UnlockImage unlocks a previously locked image.
// May require sudo OTP confirmation (HTTP 428).
func UnlockImage(creds *Credentials, imageID string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/unlock", map[string]interface{}{}, true)
}

// SetImageVisibility sets image visibility: "private", "unlisted" or "public".
func SetImageVisibility(creds *Credentials, imageID, visibility string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/visibility", map[string]interface{}{"visibility": visibility}, false)
}

// GrantImageAccess grants another API key access to an image.
func GrantImageAccess(creds *Credentials, imageID, trustedAPIKey string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/grant", map[string]interface{}{"api_key": trustedAPIKey}, false)
}

// RevokeImageAccess revokes another API key's access to an image.
func RevokeImageAccess(creds *Credentials, imageID, trustedAPIKey string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/revoke", map[string]interface{}{"api_key": trustedAPIKey}, false)
}

// ListImageTrusted lists API keys with access to an image (Data["trusted_keys"]).
func ListImageTrusted(creds *Credentials, imageID string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "GET", "/trusted", nil, false)
}

// TransferImage transfers image ownership to another API key.
// May require sudo OTP confirmation (HTTP 428).
func TransferImage(creds *Credentials, imageID, toAPIKey string) <-chan ImageResult {
	return imageRequestAsync(creds, imageID, "POST", "/transfer", map[string]interface{}{"to_api_key": toAPIKey}, true)
}

// SpawnFromImage creates a new service from an image.
// NetworkMode defaults to "zerotrust".
func SpawnFromImage(creds *Credentials, imageID string, opts *SpawnFromImageOptions) <-chan ImageResult {
	data := map[string]interface{}{"network_mode": "zerotrust"}
	if opts != nil {
		if opts.NetworkMode != "" {
			data["network_mode"] = opts.NetworkMode
		}
		if opts.Name != "" {
			data["name"] = opts.Name
		}
		if len(opts.Ports) > 0 {
			data["ports"] = opts.Ports
		}
		if opts.Bootstrap != "" {
			data["bootstrap"] = opts.Bootstrap
		}
	}
	return imageRequestAsync(creds, imageID, "POST", "/spawn", data, false)
}

// CloneImage creates a copy of an image.
func CloneImage(creds *Credentials, imageID string, opts *CloneImageOptions) <-chan ImageResult {
	data := map[string]interface{}{}
	if opts != nil {
		if opts.Name != "" {
			data["name"] = opts.Name
		}
		if opts.Description != "" {
			data["description"] = opts.Description
		}
	}
	return imageRequestAsync(creds, imageID, "POST", "/clone", data, false)
}

// ============================================================================
// CLI Implementation
// ============================================================================

// Exit codes
const (
	ExitSuccess      = 0
	ExitGeneralError = 1
	ExitInvalidArgs  = 2
	ExitAuthError    = 3
	ExitAPIError     = 4
	ExitTimeout      = 5
)

// CLIOptions holds parsed CLI arguments
type CLIOptions struct {
	// Global options
	Shell        string
	Env          []string
	Files        []string
	FilePaths    []string
	Artifacts    bool
	OutputDir    string
	PublicKey    string
	SecretKey    string
	Network      string
	NetworkSet   bool
	OS           string // --os: "linux" or "freebsd"; empty means omit the field
	VCPU         int
	VCPUError    string
	Yes          bool
	Help         bool
	AccountIndex int // -1 means not specified
	AccountError string

	// Command
	Command    string
	SubCommand string
	Args       []string
}

// printUsage prints the main help message
func printUsage() {
	fmt.Fprintf(os.Stderr, `unsandbox - Execute code securely in sandboxed containers (async)

Usage:
  un [options] <source_file>        Execute code file
  un [options] -s LANG 'code'       Execute inline code
  un session [options]              Interactive session
  un service [options]              Manage services
  un snapshot [options]             Manage snapshots
  un image [options]                Manage images
  un key                            Check API key
  un key --rotate [--otp CODE]      Rotate API secret (sudo OTP)
  un key --buy-credit               Open portal to buy credit
  un languages [--json]             List available languages
  un paas logs [options]            Fetch or stream PaaS logs

Global Options:
  -s, --shell LANG       Language for inline code
  -e, --env KEY=VAL      Set environment variable (can repeat)
  -f, --file FILE        Add input file to /tmp/
  -F, --file-path FILE   Add input file with path preserved
  -a, --artifacts        Return compiled artifacts
  -o, --output DIR       Output directory for artifacts
  -p, --public-key KEY   API public key
  -k, --secret-key KEY   API secret key
      --account N        Select account row N from accounts.csv (overrides env vars)
  -n, --network MODE     Network: zerotrust (default) or semitrusted
  --os OS                Target OS: linux (default) or freebsd (execute, session, service)
  -v, --vcpu N           vCPU count (1-8)
  -y, --yes              Skip confirmation prompts
  -h, --help             Show help

Examples:
  un script.py                      Execute Python script
  un -s bash 'echo hello'           Inline bash command
  un -e DEBUG=1 script.py           With environment variable
  un -n semitrusted crawler.py      With network access
  un session --tmux                 Persistent interactive session
  un service --list                 List all services
  un image --list                   List images
`)
}

// printSessionUsage prints session subcommand help
func printSessionUsage() {
	fmt.Fprintf(os.Stderr, `un session - Interactive session management

Usage:
  un session [options]              Start new interactive session
  un session --list                 List active sessions
  un session --attach ID            Reconnect to session
  un session --kill ID              Terminate session

Options:
  --shell SHELL          Shell/REPL to use (default: bash)
  -l, --list             List active sessions
  --attach ID            Reconnect to existing session
  --kill ID              Terminate a session
  --freeze ID            Pause session
  --unfreeze ID          Resume session
  --boost ID             Add vCPUs/RAM
  --unboost ID           Remove boost
  --tmux                 Enable persistence with tmux
  --screen               Enable persistence with screen
  --snapshot ID          Create snapshot
  --snapshot-name NAME   Name for snapshot
  --hot                  Live snapshot (no freeze)
  --audit                Record session
  -n, --network MODE     Network: zerotrust or semitrusted
  -v, --vcpu N           vCPU count (1-8)

Examples:
  un session                        Interactive bash
  un session --shell python3        Python REPL
  un session --tmux                 Persistent session
  un session --list                 List sessions
  un session --attach abc123        Reconnect to session
`)
}

// printServiceUsage prints service subcommand help
func printServiceUsage() {
	fmt.Fprintf(os.Stderr, `un service - Service management

Usage:
  un service --list                 List all services
  un service --name NAME --ports PORTS --bootstrap CMD
  un service --info ID              Get service details
  un service --logs ID              Get bootstrap logs
  un service env [status|set|export|delete] ID

Options:
  --name NAME            Service name (creates new)
  --ports PORTS          Comma-separated ports
  --domains DOMAINS      Custom domains
  --type TYPE            Service type (minecraft, tcp, udp)
  --bootstrap CMD        Bootstrap command
  --bootstrap-file FILE  Bootstrap from file
  --unfreeze-on-demand   Enable auto-unfreeze on HTTP request (create)
  --env-file FILE        Load env from .env file
  -l, --list             List all services
  --info ID              Get service details
  --logs ID              Get all logs
  --tail ID              Get last 9000 lines
  --freeze ID            Pause service
  --unfreeze ID          Resume service
  --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request
  --auto-unfreeze ID     Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID  Disable auto-unfreeze on HTTP request
  --show-freeze-page ID  Show freeze page when frozen
  --no-show-freeze-page ID  Return JSON error when frozen
  --destroy ID           Delete service
  --lock ID              Prevent deletion
  --unlock ID            Allow deletion
  --add-domain ID        Add custom domains (requires --domains)
  --remove-domain ID     Remove custom domains (requires --domains)
  --set-domains ID       Replace all custom domains (requires --domains)
  --resize ID            Resize (with --vcpu)
  --redeploy ID          Re-run bootstrap
  --execute ID CMD       Run command
  --dump-bootstrap ID [FILE]  Dump bootstrap script
  --dump-file FILE       Output file for --dump-bootstrap
  --snapshot ID          Create snapshot
  --fork ID              Fork a running service into a new service
  --no-start             Create the fork without starting it (with --fork)
  --cron ID              Show cron entries and run state for a service
  --cron-set ID SCHED CMD  Set a service's cron entry
  --cron-sync ID         Sync cron entries from /etc/crontabs/root in a service
  --cron-clear ID        Remove all cron entries from a service
  --max-unattended N     Max unattended cron runs before auto-pause (1-100, with --cron-set/--cron-sync)
  --json                 Output raw JSON (with --fork or --cron*)

Service Environment Vault:
  un service env status ID          Show vault status
  un service env set ID             Set from --env-file or stdin
  un service env export ID          Export to stdout
  un service env delete ID          Delete vault

Examples:
  un service --list
  un service --name web --ports 80 --bootstrap "python -m http.server 80"
  un service --info abc123
  un service --execute abc123 'ls -la'
  un service env set abc123 --env-file .env
`)
}

// printSnapshotUsage prints snapshot subcommand help
func printSnapshotUsage() {
	fmt.Fprintf(os.Stderr, `un snapshot - Snapshot management

Usage:
  un snapshot --list                List all snapshots
  un snapshot --info ID             Get details
  un snapshot --delete ID           Delete snapshot
  un snapshot --restore ID          Restore snapshot
  un snapshot --clone ID            Clone to new session/service

Options:
  -l, --list             List all snapshots
  --info ID              Get snapshot details
  --delete ID            Delete snapshot
  --lock ID              Prevent deletion
  --unlock ID            Allow deletion
  --restore ID           Restore snapshot
  --clone ID             Clone snapshot
  --type TYPE            Clone type: session or service
  --name NAME            Name for cloned service
  --shell SHELL          Shell for cloned session
  --ports PORTS          Ports for cloned service

Examples:
  un snapshot --list
  un snapshot --info abc123
  un snapshot --delete abc123
  un snapshot --restore abc123
  un snapshot --clone abc123 --type service --name myapp --ports 80
`)
}

// printImageUsage prints image subcommand help
func printImageUsage() {
	fmt.Fprintf(os.Stderr, `un image - Image management

Usage:
  un image --list                   List all accessible images
  un image --info ID                Get image details
  un image --publish ID --source-type TYPE [--name N] [--description D]
  un image --delete ID              Delete image (may require sudo OTP)
  un image --spawn ID [--name N] [--ports P] [--bootstrap CMD] [--network MODE]

Options:
  -l, --list             List all accessible images
  --owned                List images owned by this key
  --shared               List images shared with this key
  --public               List public images
  --info ID              Get image details
  --publish ID           Publish image from service/snapshot (requires --source-type)
  --source-type TYPE     Source type: service or snapshot
  --description D        Description for published or cloned image
  --delete ID            Delete image (may require sudo OTP)
  --lock ID              Prevent deletion
  --unlock ID            Allow deletion (may require sudo OTP)
  --visibility ID MODE   Set visibility (private, unlisted, public)
  --grant ID KEY         Grant API key access to image
  --revoke ID KEY        Revoke API key access to image
  --trusted ID           List API keys with access
  --transfer ID KEY      Transfer ownership to API key
  --spawn ID             Spawn new service from image
  --clone ID             Clone an image
  --name NAME            Name for published/cloned image or spawned service
  --ports PORTS          Comma-separated ports for spawned service
  --bootstrap CMD        Bootstrap command for spawned service
  -n, --network MODE     Network for spawned service: zerotrust or semitrusted

Examples:
  un image --list
  un image --owned
  un image --info abc123
  un image --publish svc123 --source-type service --name myimage
  un image --spawn img123 --name myservice --ports 80,443
  un image --visibility img123 public
  un image --grant img123 unsb-pk-xxxx-xxxx-xxxx-xxxx
`)
}

// cliError prints error to stderr and returns exit code
func cliError(msg string, code int) int {
	fmt.Fprintf(os.Stderr, "Error: %s\n", msg)
	return code
}

// parsePorts parses comma-separated port numbers
func parsePorts(s string) ([]int, error) {
	if s == "" {
		return nil, nil
	}
	parts := strings.Split(s, ",")
	ports := make([]int, 0, len(parts))
	for _, p := range parts {
		p = strings.TrimSpace(p)
		if p == "" {
			continue
		}
		port, err := strconv.Atoi(p)
		if err != nil || port < 1 || port > 65535 {
			return nil, fmt.Errorf("invalid port: %s (must be 1-65535)", p)
		}
		ports = append(ports, port)
	}
	return ports, nil
}

// formatList formats a list of items for display
func formatList(items []map[string]interface{}, fields []string) {
	if len(items) == 0 {
		fmt.Println("No items found.")
		return
	}

	// Print header
	header := strings.Join(fields, "\t")
	fmt.Println(header)

	// Print items
	for _, item := range items {
		values := make([]string, len(fields))
		for i, field := range fields {
			if val, ok := item[field]; ok {
				values[i] = fmt.Sprintf("%v", val)
			} else {
				values[i] = "-"
			}
		}
		fmt.Println(strings.Join(values, "\t"))
	}
}

// snapshotIDFromResponse extracts the snapshot ID from a create-snapshot
// response. The API returns "id"; "snapshot_id" is accepted as a fallback.
func snapshotIDFromResponse(response map[string]interface{}) (string, bool) {
	if id, ok := response["id"].(string); ok && id != "" {
		return id, true
	}
	if id, ok := response["snapshot_id"].(string); ok && id != "" {
		return id, true
	}
	return "", false
}

// normalizeSnapshotIDs copies "id" into "snapshot_id" for list display when
// the API omits the legacy key.
func normalizeSnapshotIDs(items []map[string]interface{}) {
	for _, item := range items {
		if _, ok := item["snapshot_id"]; !ok {
			if id, ok := item["id"]; ok {
				item["snapshot_id"] = id
			}
		}
	}
}

// validateArtifactFilename enforces strict basename rules on server-supplied
// artifact filenames before anything is written to disk.
func validateArtifactFilename(name string) error {
	if name == "" {
		return fmt.Errorf("empty filename")
	}
	if len(name) > 255 {
		return fmt.Errorf("filename longer than 255 bytes")
	}
	if name == "." || name == ".." || strings.Contains(name, "..") {
		return fmt.Errorf("filename contains '..' or is a dot entry")
	}
	if strings.ContainsAny(name, "/\\") {
		return fmt.Errorf("filename contains a path separator")
	}
	if strings.HasPrefix(name, "-") {
		return fmt.Errorf("filename starts with '-'")
	}
	for i := 0; i < len(name); i++ {
		if c := name[i]; c < 0x20 || c == 0x7f {
			return fmt.Errorf("filename contains control bytes")
		}
	}
	return nil
}

// saveArtifacts writes response artifacts into outDir, refusing unsafe
// filenames and symlinked destinations. Returns the number of files saved.
func saveArtifacts(result map[string]interface{}, outDir string) int {
	raw, ok := result["artifacts"].([]interface{})
	if !ok || len(raw) == 0 {
		return 0
	}
	if outDir == "" {
		outDir = "."
	}
	if err := os.MkdirAll(outDir, 0700); err != nil {
		fmt.Fprintf(os.Stderr, "Warning: cannot create output directory %q: %v\n", outDir, err)
		return 0
	}
	if fi, err := os.Lstat(outDir); err != nil || fi.Mode()&os.ModeSymlink != 0 || !fi.IsDir() {
		fmt.Fprintf(os.Stderr, "Warning: refusing output directory %q (not a real directory)\n", outDir)
		return 0
	}
	saved := 0
	for _, entry := range raw {
		art, ok := entry.(map[string]interface{})
		if !ok {
			fmt.Fprintln(os.Stderr, "Warning: skipping malformed artifact entry")
			continue
		}
		name, _ := art["filename"].(string)
		if err := validateArtifactFilename(name); err != nil {
			fmt.Fprintf(os.Stderr, "Warning: skipping unsafe artifact filename %q: %v\n", name, err)
			continue
		}
		b64, ok := art["content_base64"].(string)
		if !ok {
			b64, ok = art["content"].(string)
		}
		if !ok {
			fmt.Fprintf(os.Stderr, "Warning: skipping artifact %q: no content\n", name)
			continue
		}
		content, err := base64.StdEncoding.DecodeString(b64)
		if err != nil {
			fmt.Fprintf(os.Stderr, "Warning: skipping artifact %q: invalid base64: %v\n", name, err)
			continue
		}
		dest := filepath.Join(outDir, name)
		if fi, err := os.Lstat(dest); err == nil {
			if fi.Mode()&os.ModeSymlink != 0 {
				fmt.Fprintf(os.Stderr, "Warning: skipping artifact %q: destination is a symlink\n", name)
				continue
			}
			if !fi.Mode().IsRegular() {
				fmt.Fprintf(os.Stderr, "Warning: skipping artifact %q: destination is not a regular file\n", name)
				continue
			}
		}
		tmp, err := os.CreateTemp(outDir, ".un-artifact-*")
		if err != nil {
			fmt.Fprintf(os.Stderr, "Warning: skipping artifact %q: %v\n", name, err)
			continue
		}
		tmpName := tmp.Name()
		_, werr := tmp.Write(content)
		cerr := tmp.Close()
		if werr != nil || cerr != nil {
			os.Remove(tmpName)
			fmt.Fprintf(os.Stderr, "Warning: failed writing artifact %q\n", name)
			continue
		}
		if err := os.Rename(tmpName, dest); err != nil {
			os.Remove(tmpName)
			fmt.Fprintf(os.Stderr, "Warning: failed saving artifact %q: %v\n", name, err)
			continue
		}
		fmt.Fprintf(os.Stderr, "Saved artifact: %s\n", dest)
		saved++
	}
	return saved
}

// readFileContents reads file contents for bootstrapping
func readFileContents(path string) (string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return "", err
	}
	return string(data), nil
}

// buildInputFiles reads files from paths and returns InputFile structs with
// base64-encoded content, using each file's basename as its filename (-f).
func buildInputFiles(paths []string) ([]InputFile, error) {
	var files []InputFile
	for _, fpath := range paths {
		data, err := os.ReadFile(fpath)
		if err != nil {
			return nil, fmt.Errorf("cannot read input file %s: %w", fpath, err)
		}
		files = append(files, InputFile{
			Filename: filepath.Base(fpath),
			Content:  base64.StdEncoding.EncodeToString(data),
		})
	}
	return files, nil
}

// buildInputFilesWithPaths is like buildInputFiles but preserves our relative
// path as our filename (-F). Absolute paths fall back to their basename.
func buildInputFilesWithPaths(paths []string) ([]InputFile, error) {
	var files []InputFile
	for _, fpath := range paths {
		data, err := os.ReadFile(fpath)
		if err != nil {
			return nil, fmt.Errorf("cannot read input file %s: %w", fpath, err)
		}
		name := filepath.ToSlash(filepath.Clean(fpath))
		if filepath.IsAbs(fpath) {
			name = filepath.Base(fpath)
		}
		files = append(files, InputFile{
			Filename: name,
			Content:  base64.StdEncoding.EncodeToString(data),
		})
	}
	return files, nil
}

// splitCSV splits a comma-separated list, trimming blanks.
func splitCSV(s string) []string {
	var out []string
	for _, part := range strings.Split(s, ",") {
		part = strings.TrimSpace(part)
		if part != "" {
			out = append(out, part)
		}
	}
	return out
}

// jsonExitCode extracts an integer exit_code from a decoded JSON response.
func jsonExitCode(result map[string]interface{}) int {
	switch v := result["exit_code"].(type) {
	case float64:
		return int(v)
	case int:
		return v
	case int64:
		return int(v)
	case json.Number:
		n, _ := v.Int64()
		return int(n)
	}
	return 0
}

// readEnvFile reads environment variables from a .env file
func readEnvFile(path string) (map[string]string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}

	env := make(map[string]string)
	lines := strings.Split(string(data), "\n")
	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" || strings.HasPrefix(line, "#") {
			continue
		}
		parts := strings.SplitN(line, "=", 2)
		if len(parts) == 2 {
			key := strings.TrimSpace(parts[0])
			value := strings.TrimSpace(parts[1])
			// Remove surrounding quotes if present
			if len(value) >= 2 && (value[0] == '"' && value[len(value)-1] == '"' ||
				value[0] == '\'' && value[len(value)-1] == '\'') {
				value = value[1 : len(value)-1]
			}
			env[key] = value
		}
	}
	return env, nil
}

// runExecute handles the execute command (default)
func runExecute(creds *Credentials, opts *CLIOptions) int {
	var language, code string

	if opts.Shell != "" {
		// Inline code mode: -s LANG 'code'
		language = opts.Shell
		if len(opts.Args) == 0 {
			return cliError("no code provided for inline execution", ExitInvalidArgs)
		}
		code = opts.Args[0]
	} else {
		// File mode
		if len(opts.Args) == 0 {
			return cliError("no source file provided", ExitInvalidArgs)
		}
		filename := opts.Args[0]
		language = DetectLanguage(filename)
		if language == "" {
			return cliError(fmt.Sprintf("cannot detect language for: %s", filename), ExitInvalidArgs)
		}
		fileContent, err := readFileContents(filename)
		if err != nil {
			return cliError(fmt.Sprintf("cannot read file: %s", err), ExitGeneralError)
		}
		code = fileContent
	}

	// Build request data
	data := map[string]interface{}{
		"language": language,
		"code":     code,
	}

	if opts.Network != "" {
		data["network_mode"] = opts.Network
	}
	if opts.OS != "" {
		data["os"] = opts.OS
	}
	if opts.VCPU > 0 {
		data["vcpu"] = opts.VCPU
	}
	if len(opts.Env) > 0 {
		envMap := make(map[string]string)
		for _, e := range opts.Env {
			parts := strings.SplitN(e, "=", 2)
			if len(parts) == 2 {
				envMap[parts[0]] = parts[1]
			}
		}
		data["env"] = envMap
	}
	var execFiles []InputFile
	if len(opts.Files) > 0 {
		files, err := buildInputFiles(opts.Files)
		if err != nil {
			return cliErrorFrom(err, ExitGeneralError)
		}
		execFiles = append(execFiles, files...)
	}
	if len(opts.FilePaths) > 0 {
		files, err := buildInputFilesWithPaths(opts.FilePaths)
		if err != nil {
			return cliErrorFrom(err, ExitGeneralError)
		}
		execFiles = append(execFiles, files...)
	}
	if len(execFiles) > 0 {
		data["input_files"] = execFiles
	}

	// -a/--artifacts or -o/--output DIR requests artifacts back
	if opts.Artifacts || opts.OutputDir != "" {
		data["return_artifact"] = true
	}

	// Execute asynchronously and wait for result
	resultChan := executeRequest(creds, data)
	result := <-resultChan
	if result.Err != nil {
		return cliErrorFrom(result.Err, ExitAPIError)
	}

	// Print output
	if stdout, ok := result.Data["stdout"].(string); ok && stdout != "" {
		fmt.Print(stdout)
	}
	if stderr, ok := result.Data["stderr"].(string); ok && stderr != "" {
		fmt.Fprint(os.Stderr, stderr)
	}

	// Save returned artifacts (strict filename validation, no symlinks)
	if opts.Artifacts || opts.OutputDir != "" {
		saveArtifacts(result.Data, opts.OutputDir)
	}

	// Print summary
	fmt.Println("---")
	if exitCode, ok := result.Data["exit_code"].(float64); ok {
		fmt.Printf("Exit code: %d\n", int(exitCode))
	}
	if execTime, ok := result.Data["execution_time_ms"].(float64); ok {
		fmt.Printf("Execution time: %dms\n", int(execTime))
	}

	rc := 0
	if exitCode, ok := result.Data["exit_code"].(float64); ok {
		rc = int(exitCode)
	}
	// A failed/timed-out/cancelled job never exits 0
	if st, _ := result.Data["status"].(string); rc == 0 && (st == "failed" || st == "timeout" || st == "cancelled") {
		rc = 1
	}
	if rc != 0 && (rc < 1 || rc > 255) {
		rc = 1
	}
	return rc
}

// runSession handles the session command
func runSession(creds *Credentials, args []string, opts *CLIOptions) int {
	fs := &sessionFlags{}
	parseSessionFlags(args, fs)

	if fs.help {
		printSessionUsage()
		return ExitSuccess
	}

	// List sessions
	if fs.list {
		resultChan := ListSessions(creds)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		formatList(result.Sessions, []string{"session_id", "status", "shell", "created_at"})
		return ExitSuccess
	}

	// Attach to session
	if fs.attach != "" {
		resultChan := GetSession(creds, fs.attach)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		// Print connection info
		fmt.Printf("Session: %s\n", fs.attach)
		if wsURL, ok := result.Data["websocket_url"].(string); ok {
			fmt.Printf("Connect via: %s\n", wsURL)
		}
		return ExitSuccess
	}

	// Kill session
	if fs.kill != "" {
		resultChan := DeleteSession(creds, fs.kill)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Session %s terminated\n", fs.kill)
		return ExitSuccess
	}

	// Freeze session
	if fs.freeze != "" {
		resultChan := FreezeSession(creds, fs.freeze)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Session %s frozen\n", fs.freeze)
		return ExitSuccess
	}

	// Unfreeze session
	if fs.unfreeze != "" {
		resultChan := UnfreezeSession(creds, fs.unfreeze)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Session %s unfrozen\n", fs.unfreeze)
		return ExitSuccess
	}

	// Boost session
	if fs.boost != "" {
		vcpu := opts.VCPU
		if vcpu == 0 {
			vcpu = 2
		}
		resultChan := BoostSession(creds, fs.boost, vcpu)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Session %s boosted to %d vCPUs\n", fs.boost, vcpu)
		return ExitSuccess
	}

	// Unboost session
	if fs.unboost != "" {
		resultChan := UnboostSession(creds, fs.unboost)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Session %s unboost\n", fs.unboost)
		return ExitSuccess
	}

	// Snapshot session
	if fs.snapshot != "" {
		resultChan := SessionSnapshot(creds, fs.snapshot, fs.snapshotName, fs.hot)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Snapshot created: %s\n", result.SnapshotID)
		return ExitSuccess
	}

	// Create new session
	sessionOpts := &SessionOptions{}
	if fs.shell != "" {
		sessionOpts.Shell = fs.shell
	}
	if opts.Network != "" {
		sessionOpts.NetworkMode = opts.Network
	}
	sessionOpts.OS = opts.OS
	if opts.VCPU > 0 {
		sessionOpts.VCPU = opts.VCPU
	}
	if fs.tmux {
		sessionOpts.Multiplexer = "tmux"
	} else if fs.screen {
		sessionOpts.Multiplexer = "screen"
	}
	if fs.audit {
		sessionOpts.Audit = true
	}

	resultChan := CreateSession(creds, sessionOpts)
	result := <-resultChan
	if result.Err != nil {
		return cliErrorFrom(result.Err, ExitAPIError)
	}

	fmt.Printf("Session created: %v\n", result.Data["session_id"])
	if wsURL, ok := result.Data["websocket_url"].(string); ok {
		fmt.Printf("Connect via: %s\n", wsURL)
	}
	return ExitSuccess
}

type sessionFlags struct {
	shell        string
	list         bool
	attach       string
	kill         string
	freeze       string
	unfreeze     string
	boost        string
	unboost      string
	tmux         bool
	screen       bool
	snapshot     string
	snapshotName string
	hot          bool
	audit        bool
	help         bool
}

func parseSessionFlags(args []string, fs *sessionFlags) {
	for i := 0; i < len(args); i++ {
		arg := args[i]
		switch arg {
		case "--shell":
			if i+1 < len(args) {
				fs.shell = args[i+1]
				i++
			}
		case "-l", "--list":
			fs.list = true
		case "--attach":
			if i+1 < len(args) {
				fs.attach = args[i+1]
				i++
			}
		case "--kill":
			if i+1 < len(args) {
				fs.kill = args[i+1]
				i++
			}
		case "--freeze":
			if i+1 < len(args) {
				fs.freeze = args[i+1]
				i++
			}
		case "--unfreeze":
			if i+1 < len(args) {
				fs.unfreeze = args[i+1]
				i++
			}
		case "--boost":
			if i+1 < len(args) {
				fs.boost = args[i+1]
				i++
			}
		case "--unboost":
			if i+1 < len(args) {
				fs.unboost = args[i+1]
				i++
			}
		case "--tmux":
			fs.tmux = true
		case "--screen":
			fs.screen = true
		case "--snapshot":
			if i+1 < len(args) {
				fs.snapshot = args[i+1]
				i++
			}
		case "--snapshot-name":
			if i+1 < len(args) {
				fs.snapshotName = args[i+1]
				i++
			}
		case "--hot":
			fs.hot = true
		case "--audit":
			fs.audit = true
		case "-h", "--help":
			fs.help = true
		}
	}
}

// runService handles the service command
func runService(creds *Credentials, args []string, opts *CLIOptions) int {
	fs := &serviceFlags{}
	parseServiceFlags(args, fs)

	if fs.help {
		printServiceUsage()
		return ExitSuccess
	}

	if err := validateServiceForkCronCLI(fs, opts); err != nil {
		return cliError(err.Error(), ExitInvalidArgs)
	}

	// Fork & cron service actions (must dispatch before --name service creation)
	if fs.fork != "" {
		forkOpts, err := buildServiceForkCLIOptions(fs, opts)
		if err != nil {
			return cliError(err.Error(), ExitInvalidArgs)
		}
		resultChan := ServiceFork(creds, fs.fork, forkOpts)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printServiceForkResult(result.Data, fs.fork, fs.jsonOut)
		return ExitSuccess
	}
	if fs.cron != "" {
		result := <-ServiceCronGet(creds, fs.cron)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printServiceCronState(result.Data, fs.cron, fs.jsonOut, false)
		return ExitSuccess
	}
	if fs.cronSet {
		result := <-ServiceCronSet(creds, fs.cronSetID, fs.cronSetSchedule, fs.cronSetCommand, fs.maxUnattended)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printServiceCronState(result.Data, fs.cronSetID, fs.jsonOut, true)
		return ExitSuccess
	}
	if fs.cronSync != "" {
		result := <-ServiceCronSync(creds, fs.cronSync, fs.maxUnattended)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printServiceCronState(result.Data, fs.cronSync, fs.jsonOut, true)
		return ExitSuccess
	}
	if fs.cronClear != "" {
		result := <-ServiceCronClear(creds, fs.cronClear)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printServiceCronClear(result.Data, fs.cronClear, fs.jsonOut)
		return ExitSuccess
	}

	// Handle env subcommand
	if fs.envCmd != "" {
		return runServiceEnv(creds, fs, opts)
	}

	// List services
	if fs.list {
		resultChan := ListServices(creds)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		formatList(result.Services, []string{"service_id", "name", "status", "created_at"})
		return ExitSuccess
	}

	// Get service info
	if fs.info != "" {
		resultChan := GetService(creds, fs.info)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Get service logs
	if fs.logs != "" {
		resultChan := GetServiceLogs(creds, fs.logs, true)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		if content, ok := result.Data["log"].(string); ok {
			fmt.Print(content)
		} else if content, ok := result.Data["logs"].(string); ok {
			fmt.Print(content)
		}
		return ExitSuccess
	}

	// Get service tail logs
	if fs.tail != "" {
		resultChan := GetServiceLogs(creds, fs.tail, false)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		if content, ok := result.Data["log"].(string); ok {
			fmt.Print(content)
		} else if content, ok := result.Data["logs"].(string); ok {
			fmt.Print(content)
		}
		return ExitSuccess
	}

	// Freeze service
	if fs.freeze != "" {
		resultChan := FreezeService(creds, fs.freeze)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s frozen\n", fs.freeze)
		return ExitSuccess
	}

	// Unfreeze service
	if fs.unfreeze != "" {
		resultChan := UnfreezeService(creds, fs.unfreeze)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s unfrozen\n", fs.unfreeze)
		return ExitSuccess
	}

	// Set unfreeze-on-demand
	if fs.setUnfreezeOnDemand != "" {
		resultChan := SetUnfreezeOnDemand(creds, fs.setUnfreezeOnDemand, fs.setUnfreezeOnDemandOn)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s unfreeze_on_demand set to %t\n", fs.setUnfreezeOnDemand, fs.setUnfreezeOnDemandOn)
		return ExitSuccess
	}

	// Enable auto-unfreeze
	if fs.autoUnfreeze != "" {
		resultChan := SetUnfreezeOnDemand(creds, fs.autoUnfreeze, true)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s auto-unfreeze enabled\n", fs.autoUnfreeze)
		return ExitSuccess
	}

	// Disable auto-unfreeze
	if fs.noAutoUnfreeze != "" {
		resultChan := SetUnfreezeOnDemand(creds, fs.noAutoUnfreeze, false)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s auto-unfreeze disabled\n", fs.noAutoUnfreeze)
		return ExitSuccess
	}

	// Enable show-freeze-page
	if fs.showFreezePage != "" {
		resultChan := SetShowFreezePage(creds, fs.showFreezePage, true)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s show_freeze_page enabled\n", fs.showFreezePage)
		return ExitSuccess
	}

	// Disable show-freeze-page
	if fs.noShowFreezePage != "" {
		resultChan := SetShowFreezePage(creds, fs.noShowFreezePage, false)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s show_freeze_page disabled\n", fs.noShowFreezePage)
		return ExitSuccess
	}

	// Destroy service
	if fs.destroy != "" {
		resultChan := DeleteService(creds, fs.destroy)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s destroyed\n", fs.destroy)
		return ExitSuccess
	}

	// Lock service
	if fs.lock != "" {
		resultChan := LockService(creds, fs.lock)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s locked\n", fs.lock)
		return ExitSuccess
	}

	// Unlock service
	if fs.unlock != "" {
		resultChan := UnlockService(creds, fs.unlock)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s unlocked\n", fs.unlock)
		return ExitSuccess
	}

	// Add custom domains
	if fs.addDomain != "" {
		if !fs.domainsSet {
			return cliError("--domains required with --add-domain", ExitInvalidArgs)
		}
		domains := splitCSV(fs.domains)
		if len(domains) == 0 {
			return cliError("--domains must contain at least one domain with --add-domain", ExitInvalidArgs)
		}
		resultChan := UpdateServiceDomains(creds, fs.addDomain, "add", domains)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Remove custom domains
	if fs.removeDomain != "" {
		if !fs.domainsSet {
			return cliError("--domains required with --remove-domain", ExitInvalidArgs)
		}
		domains := splitCSV(fs.domains)
		if len(domains) == 0 {
			return cliError("--domains must contain at least one domain with --remove-domain", ExitInvalidArgs)
		}
		resultChan := UpdateServiceDomains(creds, fs.removeDomain, "remove", domains)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Set custom domains (replaces all; empty string clears all)
	if fs.setDomains != "" {
		if !fs.domainsSet {
			return cliError("--domains required with --set-domains", ExitInvalidArgs)
		}
		domains := splitCSV(fs.domains)
		resultChan := UpdateServiceDomains(creds, fs.setDomains, "custom_domains", domains)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Resize service
	if fs.resize != "" {
		if opts.VCPU == 0 {
			return cliError("--vcpu required for resize", ExitInvalidArgs)
		}
		resultChan := UpdateService(creds, fs.resize, &ServiceUpdateOptions{VCPU: opts.VCPU})
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s resized to %d vCPUs\n", fs.resize, opts.VCPU)
		return ExitSuccess
	}

	// Redeploy service
	if fs.redeploy != "" {
		bootstrap := fs.bootstrap
		if fs.bootstrapFile != "" {
			content, err := readFileContents(fs.bootstrapFile)
			if err != nil {
				return cliError(fmt.Sprintf("cannot read bootstrap file: %s", err), ExitGeneralError)
			}
			bootstrap = content
		}
		var inputFiles []InputFile
		if len(opts.Files) > 0 {
			var err error
			inputFiles, err = buildInputFiles(opts.Files)
			if err != nil {
				return cliErrorFrom(err, ExitGeneralError)
			}
		}
		resultChan := RedeployService(creds, fs.redeploy, bootstrap, inputFiles)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service %s redeployed\n", fs.redeploy)
		return ExitSuccess
	}

	// Execute in service
	if fs.execute != "" && fs.executeCmd != "" {
		resultChan := ExecuteInService(creds, fs.execute, fs.executeCmd)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		if stdout, ok := result.Data["stdout"].(string); ok {
			fmt.Print(stdout)
		}
		if stderr, ok := result.Data["stderr"].(string); ok {
			fmt.Fprint(os.Stderr, stderr)
		}
		if rc := jsonExitCode(result.Data); rc != 0 {
			return rc
		}
		return ExitSuccess
	}

	// Dump bootstrap script from service
	if fs.dumpBootstrap != "" {
		if _, err := validatePathSegment(fs.dumpBootstrap, "serviceID"); err != nil {
			return cliErrorFrom(err, ExitInvalidArgs)
		}
		fmt.Fprintf(os.Stderr, "Fetching bootstrap script from %s...\n", fs.dumpBootstrap)
		execResult := <-ExecuteInService(creds, fs.dumpBootstrap, "cat /tmp/bootstrap.sh")
		if execResult.Err != nil {
			return cliErrorFrom(execResult.Err, ExitAPIError)
		}
		bootstrap, _ := execResult.Data["stdout"].(string)
		exitCode := jsonExitCode(execResult.Data)
		if nested, ok := execResult.Data["result"].(map[string]interface{}); ok {
			if bootstrap == "" {
				bootstrap, _ = nested["stdout"].(string)
			}
			if _, hasTopCode := execResult.Data["exit_code"]; !hasTopCode {
				exitCode = jsonExitCode(nested)
			}
		}
		status, _ := execResult.Data["status"].(string)
		jobFailed := status == "failed" || status == "timeout" || status == "cancelled" || status == "error"
		if !jobFailed && exitCode == 0 && bootstrap != "" {
			if fs.dumpFile != "" {
				if err := writePrivateAtomicMode(fs.dumpFile, []byte(bootstrap), 0700); err != nil {
					fmt.Fprintf(os.Stderr, "Error: Could not write to %s: %v\n", fs.dumpFile, err)
					return ExitGeneralError
				}
				fmt.Printf("Bootstrap saved to %s\n", fs.dumpFile)
			} else {
				fmt.Print(bootstrap)
			}
			return ExitSuccess
		}
		fmt.Fprintln(os.Stderr, "Error: Failed to fetch bootstrap (service not running or no bootstrap file)")
		return ExitGeneralError
	}

	// Snapshot service
	if fs.snapshot != "" {
		resultChan := ServiceSnapshot(creds, fs.snapshot, fs.snapshotName, fs.hot)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Snapshot created: %s\n", result.SnapshotID)
		return ExitSuccess
	}

	// Create new service
	if fs.name != "" {
		if fs.ports == "" {
			return cliError("--ports required for new service", ExitInvalidArgs)
		}
		ports, err := parsePorts(fs.ports)
		if err != nil {
			return cliErrorFrom(err, ExitInvalidArgs)
		}

		bootstrap := fs.bootstrap
		if fs.bootstrapFile != "" {
			content, err := readFileContents(fs.bootstrapFile)
			if err != nil {
				return cliError(fmt.Sprintf("cannot read bootstrap file: %s", err), ExitGeneralError)
			}
			bootstrap = content
		}

		serviceOpts := &ServiceOptions{}
		if opts.Network != "" {
			serviceOpts.NetworkMode = opts.Network
		}
		serviceOpts.OS = opts.OS
		if opts.VCPU > 0 {
			serviceOpts.VCPU = opts.VCPU
		}
		if len(opts.Files) > 0 {
			inputFiles, err := buildInputFiles(opts.Files)
			if err != nil {
				return cliErrorFrom(err, ExitGeneralError)
			}
			serviceOpts.InputFiles = inputFiles
		}
		if fs.domains != "" {
			serviceOpts.CustomDomains = splitCSV(fs.domains)
		}
		serviceOpts.ServiceType = fs.serviceType
		serviceOpts.UnfreezeOnDemand = fs.unfreezeOnDemand

		var vaultEnv map[string]string
		if fs.envFile != "" {
			vaultEnv, err = readEnvFile(fs.envFile)
			if err != nil {
				return cliError(fmt.Sprintf("cannot read env file: %s", err), ExitGeneralError)
			}
		}

		resultChan := CreateService(creds, fs.name, ports, bootstrap, serviceOpts)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}

		serviceID, _ := result.Data["service_id"].(string)
		if serviceID == "" {
			serviceID, _ = result.Data["id"].(string)
		}
		fmt.Printf("Service created: %s\n", serviceID)
		if url, ok := result.Data["url"].(string); ok {
			fmt.Printf("URL: %s\n", url)
		}
		if len(vaultEnv) > 0 {
			if serviceID == "" {
				return cliError("service created but no service id returned; cannot upload env vault", ExitAPIError)
			}
			envResult := <-SetServiceEnv(creds, serviceID, vaultEnv)
			if envResult.Err != nil {
				return cliErrorFrom(envResult.Err, ExitAPIError)
			}
			fmt.Println("Environment vault uploaded")
		}
		return ExitSuccess
	}

	printServiceUsage()
	return ExitInvalidArgs
}

type serviceFlags struct {
	name                  string
	ports                 string
	portsSet              bool
	domains               string
	domainsSet            bool
	serviceType           string
	bootstrap             string
	bootstrapFile         string
	envFile               string
	list                  bool
	info                  string
	logs                  string
	tail                  string
	freeze                string
	unfreeze              string
	setUnfreezeOnDemand   string
	setUnfreezeOnDemandOn bool
	autoUnfreeze          string
	noAutoUnfreeze        string
	showFreezePage        string
	noShowFreezePage      string
	unfreezeOnDemand      bool
	destroy               string
	lock                  string
	unlock                string
	addDomain             string
	removeDomain          string
	setDomains            string
	resize                string
	redeploy              string
	execute               string
	executeCmd            string
	dumpBootstrap         string
	dumpFile              string
	parseErr              string
	snapshot              string
	snapshotName          string
	hot                   bool
	fork                  string
	noStart               bool
	cron                  string
	cronSet               bool
	cronSetID             string
	cronSetSchedule       string
	cronSetCommand        string
	cronSync              string
	cronClear             string
	maxUnattended         int
	maxUnattendedSet      bool
	jsonOut               bool
	envCmd                string
	envID                 string
	help                  bool
}

func parseServiceFlags(args []string, fs *serviceFlags) {
	fs.maxUnattended = -1
	for i := 0; i < len(args); i++ {
		arg := args[i]
		switch arg {
		case "--name":
			if i+1 < len(args) {
				fs.name = args[i+1]
				i++
			}
		case "--ports":
			if i+1 >= len(args) {
				fs.parseErr = "--ports requires a value"
				return
			}
			fs.ports = args[i+1]
			fs.portsSet = true
			i++
		case "--domains":
			if i+1 >= len(args) {
				fs.parseErr = "--domains requires a value"
				return
			}
			fs.domains = args[i+1]
			fs.domainsSet = true
			i++
		case "--type":
			if i+1 < len(args) {
				fs.serviceType = args[i+1]
				i++
			}
		case "--bootstrap":
			if i+1 < len(args) {
				fs.bootstrap = args[i+1]
				i++
			}
		case "--bootstrap-file":
			if i+1 < len(args) {
				fs.bootstrapFile = args[i+1]
				i++
			}
		case "--env-file":
			if i+1 < len(args) {
				fs.envFile = args[i+1]
				i++
			}
		case "-l", "--list":
			fs.list = true
		case "--info":
			if i+1 < len(args) {
				fs.info = args[i+1]
				i++
			}
		case "--logs":
			if i+1 < len(args) {
				fs.logs = args[i+1]
				i++
			}
		case "--tail":
			if i+1 < len(args) {
				fs.tail = args[i+1]
				i++
			}
		case "--freeze":
			if i+1 < len(args) {
				fs.freeze = args[i+1]
				i++
			}
		case "--unfreeze":
			if i+1 < len(args) {
				fs.unfreeze = args[i+1]
				i++
			}
		case "--unfreeze-on-demand":
			fs.unfreezeOnDemand = true
		case "--set-unfreeze-on-demand":
			if i+2 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--set-unfreeze-on-demand requires ID and true|false"
				return
			}
			fs.setUnfreezeOnDemand = args[i+1]
			switch strings.ToLower(args[i+2]) {
			case "true", "1":
				fs.setUnfreezeOnDemandOn = true
			case "false", "0":
				fs.setUnfreezeOnDemandOn = false
			default:
				fs.parseErr = fmt.Sprintf("--set-unfreeze-on-demand requires true or false, got %q", args[i+2])
				return
			}
			i += 2
		case "--auto-unfreeze":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--auto-unfreeze requires a service ID"
				return
			}
			fs.autoUnfreeze = args[i+1]
			i++
		case "--no-auto-unfreeze":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--no-auto-unfreeze requires a service ID"
				return
			}
			fs.noAutoUnfreeze = args[i+1]
			i++
		case "--show-freeze-page":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--show-freeze-page requires a service ID"
				return
			}
			fs.showFreezePage = args[i+1]
			i++
		case "--no-show-freeze-page":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--no-show-freeze-page requires a service ID"
				return
			}
			fs.noShowFreezePage = args[i+1]
			i++
		case "--destroy":
			if i+1 < len(args) {
				fs.destroy = args[i+1]
				i++
			}
		case "--lock":
			if i+1 < len(args) {
				fs.lock = args[i+1]
				i++
			}
		case "--unlock":
			if i+1 < len(args) {
				fs.unlock = args[i+1]
				i++
			}
		case "--add-domain":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--add-domain requires a service ID"
				return
			}
			fs.addDomain = args[i+1]
			i++
		case "--remove-domain":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--remove-domain requires a service ID"
				return
			}
			fs.removeDomain = args[i+1]
			i++
		case "--set-domains":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--set-domains requires a service ID"
				return
			}
			fs.setDomains = args[i+1]
			i++
		case "--resize":
			if i+1 < len(args) {
				fs.resize = args[i+1]
				i++
			}
		case "--redeploy":
			if i+1 < len(args) {
				fs.redeploy = args[i+1]
				i++
			}
		case "--execute":
			if i+1 < len(args) {
				fs.execute = args[i+1]
				i++
				// Next arg is the command
				if i+1 < len(args) && !strings.HasPrefix(args[i+1], "-") {
					fs.executeCmd = args[i+1]
					i++
				}
			}
		case "--dump-bootstrap":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--dump-bootstrap requires a service ID"
				return
			}
			fs.dumpBootstrap = args[i+1]
			i++
			// Optional positional output file
			if i+1 < len(args) && args[i+1] != "" && !strings.HasPrefix(args[i+1], "-") {
				if fs.dumpFile == "" {
					fs.dumpFile = args[i+1]
				}
				i++
			}
		case "--dump-file":
			if i+1 >= len(args) || args[i+1] == "" {
				fs.parseErr = "--dump-file requires a file path"
				return
			}
			fs.dumpFile = args[i+1]
			i++
		case "--snapshot":
			if i+1 < len(args) {
				fs.snapshot = args[i+1]
				i++
			}
		case "--snapshot-name":
			if i+1 < len(args) {
				fs.snapshotName = args[i+1]
				i++
			}
		case "--hot":
			fs.hot = true
		case "--fork":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--fork requires a service ID"
				return
			}
			fs.fork = args[i+1]
			i++
		case "--no-start":
			fs.noStart = true
		case "--cron":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--cron requires a service ID"
				return
			}
			fs.cron = args[i+1]
			i++
		case "--cron-set":
			if i+3 >= len(args) {
				fs.parseErr = `usage: un service --cron-set ID "SCHEDULE" "COMMAND" [--max-unattended N]`
				return
			}
			fs.cronSet = true
			fs.cronSetID = args[i+1]
			fs.cronSetSchedule = args[i+2]
			fs.cronSetCommand = args[i+3]
			i += 3
		case "--cron-sync":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--cron-sync requires a service ID"
				return
			}
			fs.cronSync = args[i+1]
			i++
		case "--cron-clear":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--cron-clear requires a service ID"
				return
			}
			fs.cronClear = args[i+1]
			i++
		case "--max-unattended":
			if i+1 >= len(args) {
				fs.parseErr = "--max-unattended must be an integer between 1 and 100 (got '')"
				return
			}
			n, err := strconv.Atoi(args[i+1])
			if err != nil || n < 1 || n > 100 {
				fs.parseErr = fmt.Sprintf("--max-unattended must be an integer between 1 and 100 (got '%s')", args[i+1])
				return
			}
			fs.maxUnattended = n
			fs.maxUnattendedSet = true
			i++
		case "--json":
			fs.jsonOut = true
		case "env":
			// Handle env subcommand
			if i+1 < len(args) {
				fs.envCmd = args[i+1]
				i++
				if i+1 < len(args) {
					fs.envID = args[i+1]
					i++
				}
			}
		case "-h", "--help":
			fs.help = true
		default:
			if strings.HasPrefix(arg, "--fork=") {
				val := strings.TrimPrefix(arg, "--fork=")
				if val == "" {
					fs.parseErr = "--fork requires a service ID"
					return
				}
				fs.fork = val
			} else if strings.HasPrefix(arg, "--cron=") {
				val := strings.TrimPrefix(arg, "--cron=")
				if val == "" {
					fs.parseErr = "--cron requires a service ID"
					return
				}
				fs.cron = val
			} else if strings.HasPrefix(arg, "--cron-sync=") {
				val := strings.TrimPrefix(arg, "--cron-sync=")
				if val == "" {
					fs.parseErr = "--cron-sync requires a service ID"
					return
				}
				fs.cronSync = val
			} else if strings.HasPrefix(arg, "--cron-clear=") {
				val := strings.TrimPrefix(arg, "--cron-clear=")
				if val == "" {
					fs.parseErr = "--cron-clear requires a service ID"
					return
				}
				fs.cronClear = val
			} else if strings.HasPrefix(arg, "--max-unattended=") {
				val := strings.TrimPrefix(arg, "--max-unattended=")
				n, err := strconv.Atoi(val)
				if err != nil || n < 1 || n > 100 {
					fs.parseErr = fmt.Sprintf("--max-unattended must be an integer between 1 and 100 (got '%s')", val)
					return
				}
				fs.maxUnattended = n
				fs.maxUnattendedSet = true
			} else if strings.HasPrefix(arg, "--ports=") {
				fs.ports = strings.TrimPrefix(arg, "--ports=")
				fs.portsSet = true
			}
		}
	}
}

// parseStrictPorts parses comma-separated port numbers (1-65535) and rejects
// empty/whitespace tokens, trailing/repeated commas, or non-digit values.
func parseStrictPorts(s string) ([]int, error) {
	if strings.TrimSpace(s) == "" {
		return nil, fmt.Errorf("--ports must be comma-separated port numbers 1-65535 (got '%s')", s)
	}
	parts := strings.Split(s, ",")
	ports := make([]int, 0, len(parts))
	for _, raw := range parts {
		p := strings.TrimSpace(raw)
		if !isNonNegDigits(p) {
			return nil, fmt.Errorf("--ports must be comma-separated port numbers 1-65535 (got '%s')", s)
		}
		port, err := strconv.Atoi(p)
		if err != nil || port < 1 || port > 65535 {
			return nil, fmt.Errorf("--ports must be comma-separated port numbers 1-65535 (got '%s')", s)
		}
		ports = append(ports, port)
	}
	return ports, nil
}

// buildServiceForkCLIOptions validates CLI flags for `un service --fork` before auth/network.
func buildServiceForkCLIOptions(fs *serviceFlags, opts *CLIOptions) (*ServiceForkOptions, error) {
	if _, err := validatePathSegment(fs.fork, "serviceID"); err != nil {
		return nil, err
	}
	if opts.NetworkSet || opts.Network != "" {
		if opts.Network != "zerotrust" && opts.Network != "semitrusted" {
			return nil, fmt.Errorf("--network must be zerotrust or semitrusted")
		}
	}
	forkOpts := &ServiceForkOptions{}
	if fs.name != "" {
		forkOpts.Name = fs.name
	}
	if fs.portsSet {
		ports, err := parseStrictPorts(fs.ports)
		if err != nil {
			return nil, err
		}
		forkOpts.Ports = ports
	}
	if opts.VCPU > 0 {
		forkOpts.Vcpu = opts.VCPU
	}
	if opts.Network != "" {
		forkOpts.Network = opts.Network
	}
	if fs.noStart {
		startFalse := false
		forkOpts.Start = &startFalse
	}
	if err := validateServiceForkOptions(forkOpts); err != nil {
		return nil, err
	}
	return forkOpts, nil
}

// printServiceForkResult outputs the result of ServiceFork.
func printServiceForkResult(result map[string]interface{}, sourceID string, jsonOut bool) {
	if jsonOut {
		b, _ := json.Marshal(result)
		fmt.Println(string(b))
		return
	}
	svc := result
	if nested, ok := result["service"].(map[string]interface{}); ok {
		svc = nested
	}
	fmt.Println("Service forked")
	if id, ok := svc["id"].(string); ok && id != "" {
		fmt.Printf("Service ID: %s\n", id)
	} else if id, ok := svc["service_id"].(string); ok && id != "" {
		fmt.Printf("Service ID: %s\n", id)
	}
	if name, ok := svc["name"].(string); ok && name != "" {
		fmt.Printf("Name: %s\n", name)
	}
	forkedFrom := sourceID
	if f, ok := svc["forked_from"].(string); ok && f != "" {
		forkedFrom = f
	} else if f, ok := result["forked_from"].(string); ok && f != "" {
		forkedFrom = f
	}
	fmt.Printf("Forked from: %s\n", forkedFrom)
	if state, ok := svc["state"].(string); ok && state != "" {
		fmt.Printf("State: %s\n", state)
	} else if status, ok := svc["status"].(string); ok && status != "" {
		fmt.Printf("State: %s\n", status)
	}
	if url, ok := svc["url"].(string); ok && url != "" {
		fmt.Printf("URL: %s\n", url)
	}
	if ms, ok := svc["fork_ms"]; ok && ms != nil {
		fmt.Printf("Fork time: %v ms\n", ms)
	} else if ms, ok := result["fork_ms"]; ok && ms != nil {
		fmt.Printf("Fork time: %v ms\n", ms)
	}
}

// validateServiceForkCronCLI validates --fork and --cron* flags before auth/network.
func validateServiceForkCronCLI(fs *serviceFlags, opts *CLIOptions) error {
	if fs.parseErr != "" {
		return fmt.Errorf("%s", fs.parseErr)
	}
	actions := 0
	if fs.fork != "" {
		actions++
	}
	if fs.cron != "" {
		actions++
	}
	if fs.cronSet {
		actions++
	}
	if fs.cronSync != "" {
		actions++
	}
	if fs.cronClear != "" {
		actions++
	}
	if actions > 1 {
		return fmt.Errorf("use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear")
	}
	if fs.maxUnattendedSet && !fs.cronSet && fs.cronSync == "" {
		return fmt.Errorf("--max-unattended applies to --cron-set or --cron-sync")
	}
	if fs.noStart && fs.fork == "" {
		return fmt.Errorf("--no-start applies to --fork")
	}
	if fs.fork != "" {
		if _, err := buildServiceForkCLIOptions(fs, opts); err != nil {
			return err
		}
	}
	if fs.cron != "" {
		if _, err := validatePathSegment(fs.cron, "serviceID"); err != nil {
			return err
		}
	}
	if fs.cronSet {
		if _, err := validatePathSegment(fs.cronSetID, "serviceID"); err != nil {
			return err
		}
		if fs.cronSetSchedule == "" || fs.cronSetCommand == "" {
			return fmt.Errorf("--cron-set needs a non-empty schedule and command")
		}
		if err := validateMaxUnattended(fs.maxUnattended); err != nil {
			return err
		}
	}
	if fs.cronSync != "" {
		if _, err := validatePathSegment(fs.cronSync, "serviceID"); err != nil {
			return err
		}
		if err := validateMaxUnattended(fs.maxUnattended); err != nil {
			return err
		}
	}
	if fs.cronClear != "" {
		if _, err := validatePathSegment(fs.cronClear, "serviceID"); err != nil {
			return err
		}
	}
	return nil
}

// printServiceCronState outputs the result of ServiceCronGet/Set/Sync.
func printServiceCronState(result map[string]interface{}, serviceID string, jsonOut bool, updated bool) {
	if jsonOut {
		if result == nil {
			fmt.Println("{}")
			return
		}
		b, _ := json.Marshal(result)
		fmt.Println(string(b))
		return
	}
	if updated {
		fmt.Println("Cron updated")
	}
	c := result
	hasNestedCron := false
	if nested, ok := result["cron"].(map[string]interface{}); ok {
		c = nested
		hasNestedCron = true
	}
	if updated && !hasNestedCron {
		if _, ok := c["entries"]; !ok {
			return
		}
	}
	fmt.Printf("Cron for %s\n", serviceID)
	if pausedVal, ok := c["paused"]; ok && pausedVal != nil {
		if paused, ok := pausedVal.(bool); ok {
			if paused {
				why, _ := c["pause_reason"].(string)
				if why == "" {
					why, _ = c["paused_reason"].(string)
				}
				if why != "" {
					fmt.Printf("  Paused: yes (%s)\n", why)
				} else {
					fmt.Println("  Paused: yes")
				}
			} else {
				fmt.Println("  Paused: no")
			}
		}
	}
	runs, hasRuns := c["unattended_runs"]
	maxU, hasMaxU := c["max_unattended"]
	if (hasRuns && runs != nil) || (hasMaxU && maxU != nil) {
		rStr := "0"
		if hasRuns && runs != nil {
			rStr = fmt.Sprintf("%v", runs)
		}
		mStr := "N/A"
		if hasMaxU && maxU != nil {
			mStr = fmt.Sprintf("%v", maxU)
		}
		fmt.Printf("  Unattended runs: %s/%s\n", rStr, mStr)
	}
	nextRun, _ := c["next_run_at"].(string)
	if nextRun == "" {
		nextRun, _ = c["next_run"].(string)
	}
	if nextRun == "" {
		nextRun = "N/A"
	}
	fmt.Printf("  Next run: %s\n", nextRun)
	if entries, ok := c["entries"].([]interface{}); ok && len(entries) > 0 {
		fmt.Println("  Entries:")
		for _, item := range entries {
			m, ok := item.(map[string]interface{})
			if !ok {
				continue
			}
			sched, _ := m["schedule"].(string)
			if sched == "" {
				sched = "?"
			}
			cmd, _ := m["command"].(string)
			enext, _ := m["next_run_at"].(string)
			if enext != "" {
				fmt.Printf("    %-16s %s   (next %s)\n", sched, cmd, enext)
			} else {
				fmt.Printf("    %-16s %s\n", sched, cmd)
			}
		}
	} else {
		fmt.Println("  Entries: none")
	}
	recent, _ := c["recent_runs"].([]interface{})
	if len(recent) == 0 {
		recent, _ = c["runs"].([]interface{})
	}
	if len(recent) > 0 {
		fmt.Println("  Recent runs:")
		for _, item := range recent {
			m, ok := item.(map[string]interface{})
			if !ok {
				continue
			}
			at, _ := m["started_at"].(string)
			if at == "" {
				at, _ = m["ran_at"].(string)
			}
			if at == "" {
				at, _ = m["at"].(string)
			}
			if at == "" {
				at = "?"
			}
			line := fmt.Sprintf("    %s", at)
			if st, ok := m["status"]; ok && st != nil {
				line += fmt.Sprintf("  %v", st)
			}
			if ex, ok := m["exit_code"]; ok && ex != nil {
				line += fmt.Sprintf("  exit %v", ex)
			}
			if dur, ok := m["duration_ms"]; ok && dur != nil {
				line += fmt.Sprintf("  %vms", dur)
			} else if dur, ok := m["ms"]; ok && dur != nil {
				line += fmt.Sprintf("  %vms", dur)
			}
			if cmd, ok := m["command"].(string); ok && cmd != "" {
				line += fmt.Sprintf("  %s", cmd)
			}
			fmt.Println(line)
		}
	}
}

// printServiceCronClear outputs the result of ServiceCronClear.
func printServiceCronClear(result map[string]interface{}, serviceID string, jsonOut bool) {
	if jsonOut {
		if result == nil {
			fmt.Println("{}")
			return
		}
		b, _ := json.Marshal(result)
		fmt.Println(string(b))
		return
	}
	fmt.Printf("Cron cleared for %s\n", serviceID)
}

// runServiceEnv handles service env subcommands
func runServiceEnv(creds *Credentials, fs *serviceFlags, opts *CLIOptions) int {
	if fs.envID == "" {
		return cliError("service ID required for env command", ExitInvalidArgs)
	}

	switch fs.envCmd {
	case "status":
		resultChan := GetServiceEnv(creds, fs.envID)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))

	case "set":
		var env map[string]string
		var err error
		if fs.envFile != "" {
			env, err = readEnvFile(fs.envFile)
			if err != nil {
				return cliError(fmt.Sprintf("cannot read env file: %s", err), ExitGeneralError)
			}
		} else {
			// Read from stdin
			data, err := io.ReadAll(os.Stdin)
			if err != nil {
				return cliError(fmt.Sprintf("cannot read stdin: %s", err), ExitGeneralError)
			}
			env = make(map[string]string)
			lines := strings.Split(string(data), "\n")
			for _, line := range lines {
				line = strings.TrimSpace(line)
				if line == "" || strings.HasPrefix(line, "#") {
					continue
				}
				parts := strings.SplitN(line, "=", 2)
				if len(parts) == 2 {
					env[parts[0]] = parts[1]
				}
			}
		}
		resultChan := SetServiceEnv(creds, fs.envID, env)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Println("Environment variables set")

	case "export":
		resultChan := ExportServiceEnv(creds, fs.envID)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		if content, ok := result.Data["env"].(string); ok {
			fmt.Print(content)
		} else if content, ok := result.Data["content"].(string); ok {
			fmt.Print(content)
		}

	case "delete":
		resultChan := DeleteServiceEnv(creds, fs.envID, nil)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Println("Environment vault deleted")

	default:
		return cliError(fmt.Sprintf("unknown env command: %s", fs.envCmd), ExitInvalidArgs)
	}

	return ExitSuccess
}

// runSnapshot handles the snapshot command
func runSnapshot(creds *Credentials, args []string, opts *CLIOptions) int {
	fs := &snapshotFlags{}
	parseSnapshotFlags(args, fs)

	if fs.help {
		printSnapshotUsage()
		return ExitSuccess
	}

	if fs.parseErr != "" {
		return cliError(fs.parseErr, ExitGeneralError)
	}

	// List snapshots
	if fs.list {
		resultChan := ListSnapshots(creds)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		normalizeSnapshotIDs(result.Snapshots)
		formatList(result.Snapshots, []string{"snapshot_id", "name", "type", "created_at"})
		return ExitSuccess
	}

	// Get snapshot info
	if fs.info != "" {
		resultChan := GetSnapshot(creds, fs.info)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Delete snapshot
	if fs.deleteID != "" {
		resultChan := DeleteSnapshot(creds, fs.deleteID)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s deleted\n", fs.deleteID)
		return ExitSuccess
	}

	// Lock snapshot
	if fs.lock != "" {
		resultChan := LockSnapshot(creds, fs.lock)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s locked\n", fs.lock)
		return ExitSuccess
	}

	// Unlock snapshot
	if fs.unlock != "" {
		resultChan := UnlockSnapshot(creds, fs.unlock)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s unlocked\n", fs.unlock)
		return ExitSuccess
	}

	// Restore snapshot
	if fs.restore != "" {
		resultChan := RestoreSnapshot(creds, fs.restore)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Clone snapshot
	if fs.clone != "" {
		cloneOpts := &CloneSnapshotOptions{}
		if fs.name != "" {
			cloneOpts.Name = fs.name
		}
		if fs.shell != "" {
			cloneOpts.Shell = fs.shell
		}
		if fs.ports != "" {
			ports, err := parsePorts(fs.ports)
			if err != nil {
				return cliErrorFrom(err, ExitInvalidArgs)
			}
			cloneOpts.Ports = ports
		}

		cloneType := fs.cloneType
		if cloneType == "" {
			cloneType = "session"
		}

		resultChan := CloneSnapshot(creds, fs.clone, cloneType, cloneOpts)
		result := <-resultChan
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result.Data, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	printSnapshotUsage()
	return ExitInvalidArgs
}

type snapshotFlags struct {
	list      bool
	info      string
	deleteID  string
	lock      string
	unlock    string
	restore   string
	clone     string
	cloneType string
	name      string
	shell     string
	ports     string
	parseErr  string
	help      bool
}

func parseSnapshotFlags(args []string, fs *snapshotFlags) {
	for i := 0; i < len(args); i++ {
		arg := args[i]
		switch arg {
		case "-l", "--list":
			fs.list = true
		case "--info":
			if i+1 < len(args) {
				fs.info = args[i+1]
				i++
			}
		case "--delete":
			if i+1 < len(args) {
				fs.deleteID = args[i+1]
				i++
			}
		case "--lock":
			if i+1 < len(args) {
				fs.lock = args[i+1]
				i++
			}
		case "--unlock":
			if i+1 < len(args) {
				fs.unlock = args[i+1]
				i++
			}
		case "--restore":
			if i+1 >= len(args) || args[i+1] == "" || strings.HasPrefix(args[i+1], "-") {
				fs.parseErr = "--restore requires a snapshot ID"
				return
			}
			fs.restore = args[i+1]
			i++
		case "--clone":
			if i+1 < len(args) {
				fs.clone = args[i+1]
				i++
			}
		case "--type":
			if i+1 < len(args) {
				fs.cloneType = args[i+1]
				i++
			}
		case "--name":
			if i+1 < len(args) {
				fs.name = args[i+1]
				i++
			}
		case "--shell":
			if i+1 < len(args) {
				fs.shell = args[i+1]
				i++
			}
		case "--ports":
			if i+1 < len(args) {
				fs.ports = args[i+1]
				i++
			}
		case "-h", "--help":
			fs.help = true
		default:
			if strings.HasPrefix(arg, "--restore=") {
				val := strings.TrimPrefix(arg, "--restore=")
				if val == "" {
					fs.parseErr = "--restore requires a snapshot ID"
					return
				}
				fs.restore = val
			}
		}
	}
}

type imageFlags struct {
	list        bool
	filter      string
	info        string
	deleteID    string
	lock        string
	unlock      string
	publish     string
	sourceType  string
	description string
	visibility  string
	visMode     string
	grant       string
	revoke      string
	trustKey    string
	trusted     string
	transfer    string
	transferTo  string
	spawn       string
	clone       string
	name        string
	ports       string
	bootstrap   string
	network     string
	help        bool
}

func parseImageFlags(args []string, fs *imageFlags) {
	next := func(i *int) string {
		if *i+1 < len(args) {
			*i++
			return args[*i]
		}
		return ""
	}
	// optional positional second value (MODE / KEY) that is not a flag
	nextPositional := func(i *int) string {
		if *i+1 < len(args) && !strings.HasPrefix(args[*i+1], "-") {
			*i++
			return args[*i]
		}
		return ""
	}
	for i := 0; i < len(args); i++ {
		switch args[i] {
		case "-l", "--list":
			fs.list = true
		case "--owned":
			fs.list, fs.filter = true, "owned"
		case "--shared":
			fs.list, fs.filter = true, "shared"
		case "--public":
			fs.list, fs.filter = true, "public"
		case "--info":
			fs.info = next(&i)
		case "--delete":
			fs.deleteID = next(&i)
		case "--lock":
			fs.lock = next(&i)
		case "--unlock":
			fs.unlock = next(&i)
		case "--publish":
			fs.publish = next(&i)
		case "--source-type":
			fs.sourceType = next(&i)
		case "--description":
			fs.description = next(&i)
		case "--visibility":
			fs.visibility = next(&i)
			fs.visMode = nextPositional(&i)
		case "--grant":
			fs.grant = next(&i)
			fs.trustKey = nextPositional(&i)
		case "--revoke":
			fs.revoke = next(&i)
			fs.trustKey = nextPositional(&i)
		case "--trusted":
			fs.trusted = next(&i)
		case "--transfer":
			fs.transfer = next(&i)
			fs.transferTo = nextPositional(&i)
		case "--spawn":
			fs.spawn = next(&i)
		case "--clone":
			fs.clone = next(&i)
		case "--name":
			fs.name = next(&i)
		case "--ports":
			fs.ports = next(&i)
		case "--bootstrap":
			fs.bootstrap = next(&i)
		case "--network":
			fs.network = next(&i)
		case "-h", "--help":
			fs.help = true
		}
	}
}

// imageIDFrom returns the first non-empty string among keys in an API
// response (image_id, id, or publish's job_id).
func imageIDFrom(data map[string]interface{}, keys ...string) string {
	for _, k := range keys {
		if v, ok := data[k].(string); ok && v != "" {
			return v
		}
	}
	return ""
}

// runImage handles the image command
func runImage(creds *Credentials, args []string, opts *CLIOptions) int {
	fs := &imageFlags{}
	parseImageFlags(args, fs)

	if fs.help {
		printImageUsage()
		return ExitSuccess
	}

	printJSON := func(v interface{}) {
		jsonOut, _ := json.MarshalIndent(v, "", "  ")
		fmt.Println(string(jsonOut))
	}

	switch {
	case fs.list:
		result := <-ListImages(creds, fs.filter)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		formatList(result.Images, []string{"id", "name", "visibility", "source_type", "created_at"})
		return ExitSuccess

	case fs.info != "":
		result := <-GetImage(creds, fs.info)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		printJSON(result.Data)
		return ExitSuccess

	case fs.deleteID != "":
		result := <-DeleteImage(creds, fs.deleteID)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image %s deleted\n", fs.deleteID)
		return ExitSuccess

	case fs.lock != "":
		result := <-LockImage(creds, fs.lock)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image %s locked\n", fs.lock)
		return ExitSuccess

	case fs.unlock != "":
		result := <-UnlockImage(creds, fs.unlock)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image %s unlocked\n", fs.unlock)
		return ExitSuccess

	case fs.publish != "":
		if fs.sourceType == "" {
			return cliError("--source-type required for --publish (service or snapshot)", ExitInvalidArgs)
		}
		result := <-ImagePublish(creds, fs.sourceType, fs.publish, &ImagePublishOptions{
			Name:        fs.name,
			Description: fs.description,
		})
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image published: %s\n", imageIDFrom(result.Data, "job_id", "id", "image_id"))
		return ExitSuccess

	case fs.visibility != "":
		if fs.visMode != "private" && fs.visMode != "unlisted" && fs.visMode != "public" {
			return cliError("--visibility ID MODE: MODE must be private, unlisted, or public", ExitInvalidArgs)
		}
		result := <-SetImageVisibility(creds, fs.visibility, fs.visMode)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image %s visibility set to %s\n", fs.visibility, fs.visMode)
		return ExitSuccess

	case fs.grant != "":
		if fs.trustKey == "" {
			return cliError("--grant ID KEY: KEY required", ExitInvalidArgs)
		}
		result := <-GrantImageAccess(creds, fs.grant, fs.trustKey)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Access granted to %s for image %s\n", fs.trustKey, fs.grant)
		return ExitSuccess

	case fs.revoke != "":
		if fs.trustKey == "" {
			return cliError("--revoke ID KEY: KEY required", ExitInvalidArgs)
		}
		result := <-RevokeImageAccess(creds, fs.revoke, fs.trustKey)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Access revoked from %s for image %s\n", fs.trustKey, fs.revoke)
		return ExitSuccess

	case fs.trusted != "":
		result := <-ListImageTrusted(creds, fs.trusted)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		keys, ok := result.Data["trusted_keys"].([]interface{})
		if !ok {
			keys, _ = result.Data["trusted"].([]interface{})
		}
		if len(keys) == 0 {
			fmt.Println("No trusted keys.")
			return ExitSuccess
		}
		for _, k := range keys {
			if s, ok := k.(string); ok {
				fmt.Println(s)
			} else {
				printJSON(k)
			}
		}
		return ExitSuccess

	case fs.transfer != "":
		if fs.transferTo == "" {
			return cliError("--transfer ID KEY: KEY required", ExitInvalidArgs)
		}
		result := <-TransferImage(creds, fs.transfer, fs.transferTo)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image %s transferred to %s\n", fs.transfer, fs.transferTo)
		return ExitSuccess

	case fs.spawn != "":
		network := fs.network
		if network == "" {
			network = opts.Network
		}
		spawnOpts := &SpawnFromImageOptions{
			Name:        fs.name,
			Bootstrap:   fs.bootstrap,
			NetworkMode: network,
		}
		if fs.ports != "" {
			ports, err := parsePorts(fs.ports)
			if err != nil {
				return cliErrorFrom(err, ExitInvalidArgs)
			}
			spawnOpts.Ports = ports
		}
		result := <-SpawnFromImage(creds, fs.spawn, spawnOpts)
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Service spawned: %s\n", imageIDFrom(result.Data, "service_id", "id"))
		return ExitSuccess

	case fs.clone != "":
		result := <-CloneImage(creds, fs.clone, &CloneImageOptions{
			Name:        fs.name,
			Description: fs.description,
		})
		if result.Err != nil {
			return cliErrorFrom(result.Err, ExitAPIError)
		}
		fmt.Printf("Image cloned: %s\n", imageIDFrom(result.Data, "image_id", "id"))
		return ExitSuccess
	}

	printImageUsage()
	return ExitInvalidArgs
}

// runKey handles the key command
func runKey(creds *Credentials) int {
	result, status, body, err := makeRequestWithSudo("POST", "/keys/validate", creds, nil, "", "")
	if err != nil && status == 0 {
		return cliErrorFrom(err, ExitGeneralError)
	}
	state, reason := "", ""
	switch {
	case status >= 200 && status < 300:
		if result == nil {
			if err != nil {
				return cliErrorFrom(err, ExitAPIError)
			}
			return cliError("empty or null response from /keys/validate", ExitAPIError)
		}
		if st, ok := result["status"].(string); ok {
			state = st
		} else if v, _ := result["valid"].(bool); v {
			state = "active"
		} else {
			state = "invalid"
		}
		reason = "status " + state
	case status == 401:
		var eb map[string]interface{}
		_ = json.Unmarshal(body, &eb)
		reason, _ = eb["error"].(string)
		if reason == "" {
			reason = "unauthorized"
		}
		switch reason {
		case ":expired", "expired":
			state = "expired"
		case ":suspended", "suspended":
			state = "suspended"
		default:
			state = "invalid"
		}
	default:
		if hint := apiErrorHint(err); hint != "" {
			fmt.Fprint(os.Stderr, hint)
			return ExitAPIError
		}
		msg := strings.TrimSpace(string(body))
		var eb map[string]interface{}
		if json.Unmarshal(body, &eb) == nil {
			if m, ok := eb["error"].(string); ok {
				msg = m
			} else if m, ok := eb["message"].(string); ok {
				msg = m
			}
		}
		return cliError(fmt.Sprintf("HTTP %d %s", status, msg), ExitAPIError)
	}

	pk := creds.PublicKey
	switch state {
	case "active":
	case "expired":
		fmt.Println("Expired")
		fmt.Printf("Public Key: %s\n", pk)
		fmt.Println("To buy credit: Visit " + BuyCreditURL(pk))
		return ExitAuthError
	case "suspended":
		fmt.Println("Suspended")
		fmt.Printf("Public Key: %s\n", pk)
		return ExitAuthError
	default:
		fmt.Println("Invalid")
		fmt.Printf("Public Key: %s\n", pk)
		fmt.Printf("Reason: %s\n", reason)
		return ExitAuthError
	}

	// Billing (ticket #155): billing, else derived from deprecated tier
	// (-1 free, 0 demo, other credit). Tier itself is never printed.
	billing, concurrency, statusStr, expires, remaining := "N/A", "N/A", "N/A", "N/A", "N/A"
	if b, ok := result["billing"].(string); ok && b != "" {
		billing = b
	} else if t, ok := result["tier"].(float64); ok {
		switch int64(t) {
		case -1:
			billing = "free"
		case 0:
			billing = "demo"
		default:
			billing = "credit"
		}
	}
	if c, ok := result["concurrency"].(float64); ok {
		concurrency = strconv.FormatInt(int64(c), 10)
	}
	credit, hasCredit := result["credit_balance_usd"].(string)
	if st, ok := result["status"].(string); ok {
		statusStr = st
	}
	if vt, ok := result["valid_through"].(float64); ok {
		secs := int64(vt) / 1000
		expires = time.Unix(secs, 0).UTC().Format("2006-01-02T15:04:05Z")
		left := secs - time.Now().Unix()
		if left <= 0 {
			remaining = "expired"
		} else {
			remaining = fmt.Sprintf("%dd %dh %dm", left/86400, left%86400/3600, left%3600/60)
		}
	}
	fmt.Println("Valid")
	fmt.Printf("Public Key: %s\n", pk)
	fmt.Printf("Billing: %s\n", billing)
	fmt.Printf("Concurrency: %s\n", concurrency)
	if billing == "credit" && hasCredit {
		fmt.Printf("Credit: $%s\n", credit)
	}
	fmt.Printf("Status: %s\n", statusStr)
	fmt.Printf("Expires: %s\n", expires)
	fmt.Printf("Time Remaining: %s\n", remaining)
	return ExitSuccess
}

// ============================================================================
// PaaS CLI (`un paas logs`)
// ============================================================================

// logCursorPath is our default cursor file, ~/.unsandbox/paas_log_cursor
// (last fetch, Unix seconds); --cursor-file PATH overrides it. Returns ""
// when HOME is unset or empty (never resolve to /.unsandbox).
func logCursorPath() string {
	home := os.Getenv("HOME")
	if home == "" {
		return ""
	}
	return filepath.Join(home, ".unsandbox", "paas_log_cursor")
}

// readLogCursor returns a since= window from cursor file p, or "".
// A symlink at p is refused, never followed.
func readLogCursor(p string) string {
	if p == "" {
		return ""
	}
	b, err := readPrivateNoFollow(p)
	if err != nil {
		return ""
	}
	ts, err := strconv.ParseInt(strings.TrimSpace(string(b)), 10, 64)
	if err != nil || ts <= 0 {
		return ""
	}
	ago := time.Now().Unix() - ts
	if ago < 5 {
		ago = 5
	}
	return fmt.Sprintf("%ds", ago)
}

// writeLogCursor records now in cursor file p (atomic 0600, symlinks refused).
// ~/.unsandbox is created 0700 only for our default path; the parent of a
// user-specified --cursor-file is never created or chmodded.
func writeLogCursor(p string, isDefault bool) {
	if p == "" {
		return
	}
	if isDefault {
		_ = os.MkdirAll(filepath.Dir(p), 0700)
	}
	_ = writePrivateAtomic(p, []byte(fmt.Sprintf("%d\n", time.Now().Unix())))
}

// absCursorPath resolves a user-supplied --cursor-file to an absolute path.
func absCursorPath(v string) string {
	if abs, err := filepath.Abs(v); err == nil {
		return abs
	}
	return v
}

func paasLogsUsage() {
	fmt.Fprint(os.Stderr, `Usage: un paas logs [options]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  -p KEY             Public key
  -k KEY             Secret key
  --account N        Use row N of accounts.csv
  -h                 Show this help

Requires a partner API key with log access enabled.
`)
}

// runPaas handles `un paas <command>` (currently: logs).
func runPaas(args []string) int {
	if len(args) == 0 {
		fmt.Fprint(os.Stderr, "Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.\n")
		return 1
	}
	if args[0] != "logs" {
		fmt.Fprintf(os.Stderr, "Error: Unknown paas command '%s'\nRun 'un paas' for available commands.\n", args[0])
		return 1
	}
	return runPaasLogs(args[1:])
}

// resolvePaasCredentials mirrors our sync SDK: flags, then an explicit
// --account row (before env vars), then our default 4-tier resolution.
func resolvePaasCredentials(pk, sk string, account int) (*Credentials, error) {
	if (pk == "" || sk == "") && account >= 0 {
		if dir, err := getUnsandboxDir(); err == nil {
			if creds := loadCredentialsFromCsv(filepath.Join(dir, "accounts.csv"), account); creds != nil {
				return creds, nil
			}
		}
		if creds := loadCredentialsFromCsv("accounts.csv", account); creds != nil {
			return creds, nil
		}
		return nil, &CredentialsError{
			Message: fmt.Sprintf("No credentials found at account index %d in accounts.csv", account),
		}
	}
	return ResolveCredentials(pk, sk)
}

func runPaasLogs(args []string) int {
	source, lines := "all", 100
	since, grep, level, pk, sk := "", "", "", "", ""
	account := -1
	follow, jsonOut := false, false
	cursorPath, cursorDefault := "", true
	clamp := func(v string) int {
		n, _ := strconv.Atoi(v)
		if n < 1 {
			n = 1
		}
		if n > 10000 {
			n = 10000
		}
		return n
	}
	for i := 0; i < len(args); i++ {
		a := args[i]
		next := func() (string, bool) {
			if i+1 < len(args) {
				i++
				return args[i], true
			}
			return "", false
		}
		switch a {
		case "-p":
			pk, _ = next()
		case "-k":
			sk, _ = next()
		case "--account":
			v, ok := next()
			if !ok {
				return cliError("--account requires a non-negative integer", ExitInvalidArgs)
			}
			n, err := strconv.Atoi(v)
			if err != nil || n < 0 {
				return cliError(fmt.Sprintf("invalid --account '%s' (expected non-negative integer)", v), ExitInvalidArgs)
			}
			account = n
		case "--source":
			if v, ok := next(); ok {
				source = v
			}
		case "--all":
			source = "all"
		case "--api":
			source = "api"
		case "--portal":
			source = "portal"
		case "--pool":
			if v, ok := next(); ok {
				source = "pool/" + v
			}
		case "--lines", "-n":
			if v, ok := next(); ok {
				lines = clamp(v)
			}
		case "--since":
			since, _ = next()
		case "--grep":
			grep, _ = next()
		case "--level", "-l":
			level, _ = next()
		case "--follow", "-f":
			follow = true
		case "--json":
			jsonOut = true
		case "--cursor-file":
			if v, ok := next(); ok && v != "" {
				cursorPath, cursorDefault = absCursorPath(v), false
			}
		case "-h", "--help":
			paasLogsUsage()
			return 0
		default:
			if strings.HasPrefix(a, "--account=") {
				v := strings.TrimPrefix(a, "--account=")
				n, err := strconv.Atoi(v)
				if err != nil || n < 0 {
					return cliError(fmt.Sprintf("invalid --account '%s' (expected non-negative integer)", v), ExitInvalidArgs)
				}
				account = n
			} else if strings.HasPrefix(a, "--cursor-file=") {
				if v := strings.TrimPrefix(a, "--cursor-file="); v != "" {
					cursorPath, cursorDefault = absCursorPath(v), false
				}
			}
		}
	}
	if cursorDefault {
		cursorPath = logCursorPath()
	}
	creds, err := resolvePaasCredentials(pk, sk, account)
	if err != nil || creds == nil || creds.PublicKey == "" {
		fmt.Fprint(os.Stderr, "Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n")
		return 1
	}
	if follow {
		fmt.Fprintf(os.Stderr, "Streaming %s logs... (Ctrl+C to stop)\n", source)
		errChan := LogsStream(creds, source, grep, level, func(src, l string) {
			if src != "" {
				fmt.Printf("\033[36m%-12s\033[0m %s\n", src, l)
			} else {
				fmt.Println(l)
			}
		})
		if err := <-errChan; err != nil {
			return cliErrorFrom(err, 1)
		}
		return 0
	}
	if since == "" {
		if since = readLogCursor(cursorPath); since == "" {
			since = "5m"
		}
	}
	status, body, err := logsFetchRaw(creds, source, &LogsFetchOptions{Lines: lines, Since: since, Grep: grep, Level: level})
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: Network error fetching logs: %s\n", err)
		return 1
	}
	if status != 200 {
		if hint := apiErrorHint(newAPIError(status, nil, body)); hint != "" {
			fmt.Fprint(os.Stderr, hint)
			return 1
		}
		var eb map[string]interface{}
		msg := ""
		if json.Unmarshal(body, &eb) == nil {
			msg, _ = eb["message"].(string)
			if msg == "" {
				msg, _ = eb["error"].(string)
			}
		}
		if msg != "" {
			fmt.Fprintf(os.Stderr, "Error: HTTP %d — %s\n", status, msg)
		} else {
			fmt.Fprintf(os.Stderr, "Error: HTTP %d\n", status)
		}
		return 1
	}
	writeLogCursor(cursorPath, cursorDefault)
	if jsonOut {
		fmt.Println(string(body))
		return 0
	}
	var res map[string]interface{}
	if json.Unmarshal(body, &res) != nil {
		fmt.Fprintln(os.Stderr, "Error: Invalid response format")
		return 1
	}
	arr, _ := res["lines"].([]interface{})
	for _, e := range arr {
		switch v := e.(type) {
		case string:
			fmt.Println(v)
		case map[string]interface{}:
			src, _ := v["source"].(string)
			l, _ := v["line"].(string)
			fmt.Printf("\033[36m%-12s\033[0m %s\n", src, l)
		}
	}
	return 0
}

// ============================================================================
// Buy credit (`un key --buy-credit`)
// ============================================================================

// safeBrowserURL reports whether u parses as an absolute http(s) URL with a
// host and contains no whitespace or control characters, so it is safe to
// hand to an OS browser launcher.
func safeBrowserURL(u string) bool {
	if !strings.HasPrefix(u, "https://") && !strings.HasPrefix(u, "http://") {
		return false
	}
	for _, r := range u {
		if unicode.IsSpace(r) || unicode.IsControl(r) {
			return false
		}
	}
	parsed, err := url.Parse(u)
	if err != nil || !parsed.IsAbs() || parsed.Host == "" {
		return false
	}
	return parsed.Scheme == "https" || parsed.Scheme == "http"
}

// runKeyBuyCredit handles `un key --buy-credit`: open our portal's
// buy credit page (CLI_SPEC.md "`un key --buy-credit`").
func runKeyBuyCredit(creds *Credentials) int {
	link := BuyCreditURL(creds.PublicKey)
	if !safeBrowserURL(link) {
		fmt.Fprintln(os.Stderr, "Error: refusing to open unsafe URL")
		return ExitGeneralError
	}
	fmt.Println("Opening buy credit page in browser...")
	fmt.Printf("If browser doesn't open, visit: %s\n", link)
	var cmd *exec.Cmd
	switch runtime.GOOS {
	case "darwin":
		cmd = exec.Command("open", link)
	case "windows":
		// rundll32 takes the URL as a plain argument: no cmd.exe parsing of & | ^ etc.
		cmd = exec.Command("rundll32", "url.dll,FileProtocolHandler", link)
	default:
		cmd = exec.Command("xdg-open", link)
	}
	// Launch failure is not fatal: our URL was printed above.
	_ = cmd.Run()
	return ExitSuccess
}

// ============================================================================
// Key rotation (`un key --rotate [--otp CODE]`)
// ============================================================================

// credentialsCsvPath returns our accounts.csv the credentials came from, or ""
// for flags / env vars. Mirrors ResolveCredentials' tiers.
func credentialsCsvPath(opts *CLIOptions) string {
	if opts.PublicKey != "" && opts.SecretKey != "" {
		return ""
	}
	index := opts.AccountIndex
	if index < 0 {
		if os.Getenv("UNSANDBOX_PUBLIC_KEY") != "" && os.Getenv("UNSANDBOX_SECRET_KEY") != "" {
			return ""
		}
		index = 0
		if v, err := strconv.Atoi(os.Getenv("UNSANDBOX_ACCOUNT")); err == nil {
			index = v
		}
	}
	candidates := []string{}
	if dir, err := getUnsandboxDir(); err == nil {
		candidates = append(candidates, filepath.Join(dir, "accounts.csv"))
	}
	candidates = append(candidates, "accounts.csv")
	for _, p := range candidates {
		if loadCredentialsFromCsv(p, index) != nil {
			return p
		}
	}
	return ""
}

// rewriteAccountsCsv replaces our secret on the line whose first field is publicKey.
// Every other line, field, comment and our order stay as they are. Temp file (0600) + rename.
func rewriteAccountsCsv(path, publicKey, newSecret string) bool {
	data, err := readPrivateNoFollow(path)
	if err != nil {
		return false
	}
	lines := strings.Split(string(data), "\n")
	changed := false
	for i, line := range lines {
		stripped := strings.TrimSpace(line)
		if stripped == "" || strings.HasPrefix(stripped, "#") {
			continue
		}
		fields := strings.Split(line, ",")
		if len(fields) >= 2 && strings.TrimSpace(fields[0]) == publicKey {
			fields[1] = newSecret
			lines[i] = strings.Join(fields, ",")
			changed = true
			break
		}
	}
	if !changed {
		return false
	}
	return writePrivateAtomic(path, []byte(strings.Join(lines, "\n"))) == nil
}

// stdinIsTerminal reports whether stdin is an interactive terminal
// (a character device other than our null device).
func stdinIsTerminal() bool {
	fi, err := os.Stdin.Stat()
	if err != nil || fi.Mode()&os.ModeCharDevice == 0 {
		return false
	}
	if null, err := os.Stat(os.DevNull); err == nil && os.SameFile(fi, null) {
		return false
	}
	return true
}

// runKeyRotate handles `un key --rotate [--otp CODE]` (see CLI_SPEC.md)
func runKeyRotate(creds *Credentials, opts *CLIOptions, otpFlag string) int {
	const path = "/keys/self/rotate-secret"
	body := []byte("{}")
	unsandboxDir, err := getUnsandboxDir()
	if err != nil {
		return cliErrorFrom(err, ExitGeneralError)
	}
	pkHash := sha256.Sum256([]byte(creds.PublicKey))
	challengeFile := filepath.Join(unsandboxDir, "rotate-"+hex.EncodeToString(pkHash[:])[:16]+".challenge")

	post := func(otp, challenge string) (int, map[string]interface{}, http.Header, error) {
		timestamp := time.Now().Unix()
		req, err := http.NewRequest("POST", APIBase+path, bytes.NewReader(body))
		if err != nil {
			return 0, nil, nil, err
		}
		req.Header.Set("Authorization", fmt.Sprintf("Bearer %s", creds.PublicKey))
		req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
		req.Header.Set("X-Signature", signRequest(creds.SecretKey, timestamp, "POST", path, body))
		req.Header.Set("Content-Type", "application/json")
		req.Header.Set("User-Agent", "un-go-async/2.0")
		if otp != "" {
			req.Header.Set("X-Sudo-OTP", otp)
			req.Header.Set("X-Sudo-Challenge", challenge)
		}
		client := noRedirectClient(120 * time.Second)
		resp, err := client.Do(req)
		if err != nil {
			return 0, nil, nil, err
		}
		defer resp.Body.Close()
		respBody, _ := io.ReadAll(resp.Body)
		var data map[string]interface{}
		_ = json.Unmarshal(respBody, &data)
		if data == nil {
			data = map[string]interface{}{}
		}
		return resp.StatusCode, data, resp.Header, nil
	}

	str := func(data map[string]interface{}, key string) string {
		if v, ok := data[key].(string); ok {
			return v
		}
		return ""
	}

	var status int
	var data map[string]interface{}
	var respHeader http.Header
	if otpFlag != "" {
		raw, err := readPrivateNoFollow(challengeFile)
		if err != nil {
			return cliError("no rotation in progress; run: un key --rotate", ExitInvalidArgs)
		}
		status, data, respHeader, err = post(strings.TrimSpace(otpFlag), strings.TrimSpace(string(raw)))
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		// Keep our challenge on 400/401/403/429/5xx so our user can retry; only
		// drop it on success or when our server says it is gone (404/410).
		if (status >= 200 && status < 300) || status == 404 || status == 410 {
			os.Remove(challengeFile)
		}
	} else {
		status, data, respHeader, err = post("", "")
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if status == 428 {
			challenge := str(data, "challenge_id")
			if stdinIsTerminal() {
				fmt.Fprintln(os.Stderr, "One-time code emailed to the key owner.")
				fmt.Fprint(os.Stderr, "Code: ")
				line, _ := bufio.NewReader(os.Stdin).ReadString('\n')
				otp := strings.TrimSpace(line)
				if otp == "" {
					return cliError("cancelled", ExitGeneralError)
				}
				status, data, respHeader, err = post(otp, challenge)
				if err != nil {
					return cliErrorFrom(err, ExitAPIError)
				}
			} else {
				if err := os.MkdirAll(unsandboxDir, 0700); err != nil {
					return cliErrorFrom(err, ExitGeneralError)
				}
				if err := os.Chmod(unsandboxDir, 0700); err != nil {
					return cliErrorFrom(err, ExitGeneralError)
				}
				if err := writePrivateAtomic(challengeFile, []byte(challenge)); err != nil {
					return cliErrorFrom(err, ExitGeneralError)
				}
				fmt.Println("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
				return ExitSuccess
			}
		}
	}

	if status != 200 {
		if raw, merr := json.Marshal(data); merr == nil {
			if hint := apiErrorHint(newAPIError(status, respHeader, raw)); hint != "" {
				fmt.Fprint(os.Stderr, hint)
				return ExitAPIError
			}
		}
		if status == 403 && str(data, "error") == "email_required" {
			return cliError("this key has no email; add one or use POST /keys/recover", ExitAuthError)
		}
		if status == 401 {
			return cliError("authentication failed", ExitAuthError)
		}
		msg := str(data, "message")
		if msg == "" {
			msg = str(data, "error")
		}
		if msg == "" {
			msg = fmt.Sprintf("HTTP %d", status)
		}
		return cliError(msg, ExitAPIError)
	}
	newSecret := str(data, "secret")
	if newSecret == "" {
		return cliError("API returned no secret", ExitAPIError)
	}

	if csvPath := credentialsCsvPath(opts); csvPath != "" && rewriteAccountsCsv(csvPath, creds.PublicKey, newSecret) {
		fmt.Printf("Secret rotated. Updated %s (public key %s).\n", csvPath, creds.PublicKey)
	} else {
		fmt.Printf("New secret (shown once, store it now): %s\n", newSecret)
		fmt.Println("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
	}
	return ExitSuccess
}

// runLanguages handles the languages command
func runLanguages(creds *Credentials, args []string) int {
	// Check for --json flag
	jsonOutput := false
	for _, arg := range args {
		if arg == "--json" {
			jsonOutput = true
		}
	}

	result := <-GetLanguages(creds)
	if result.Err != nil {
		return cliErrorFrom(result.Err, ExitAPIError)
	}

	languages := result.Languages
	if languages == nil {
		languages = []string{}
	}

	if jsonOutput {
		// Output as JSON array
		jsonOut, _ := json.Marshal(languages)
		fmt.Println(string(jsonOut))
	} else {
		// Output one language per line (pipe-friendly)
		for _, lang := range languages {
			fmt.Println(lang)
		}
	}
	return ExitSuccess
}

// osMissingValue marks a --os flag given without a value (fails NormalizeOS).
const osMissingValue = "\x00missing"

// NormalizeOS validates a target OS name case-insensitively and returns its
// canonical form: "" (not given, field omitted), "linux" or "freebsd".
func NormalizeOS(v string) (string, error) {
	if v == "" {
		return "", nil
	}
	if v == osMissingValue {
		return "", fmt.Errorf("--os requires a value: linux or freebsd")
	}
	switch strings.ToLower(v) {
	case "linux":
		return "linux", nil
	case "freebsd":
		return "freebsd", nil
	}
	return "", fmt.Errorf("invalid --os '%s' (expected linux or freebsd)", v)
}

// parseGlobalFlags parses global CLI options
func parseGlobalFlags(args []string) (*CLIOptions, []string) {
	opts := &CLIOptions{AccountIndex: -1}
	remaining := []string{}
	inSubcommand := false

	for i := 0; i < len(args); i++ {
		arg := args[i]
		if inSubcommand && (arg == "-h" || arg == "--help" || arg == "-s" || arg == "--shell") {
			remaining = append(remaining, arg)
			if (arg == "-s" || arg == "--shell") && i+1 < len(args) {
				remaining = append(remaining, args[i+1])
				i++
			}
			continue
		}
		switch {
		case arg == "-s" || arg == "--shell":
			if i+1 < len(args) {
				opts.Shell = args[i+1]
				i++
			}
		case arg == "-e" || arg == "--env":
			if i+1 < len(args) {
				opts.Env = append(opts.Env, args[i+1])
				i++
			}
		case arg == "-f" || arg == "--file":
			if i+1 < len(args) {
				opts.Files = append(opts.Files, args[i+1])
				i++
			}
		case arg == "-F" || arg == "--file-path":
			if i+1 < len(args) {
				opts.FilePaths = append(opts.FilePaths, args[i+1])
				i++
			}
		case arg == "-a" || arg == "--artifacts":
			opts.Artifacts = true
		case arg == "-o" || arg == "--output":
			if i+1 < len(args) {
				opts.OutputDir = args[i+1]
				i++
			}
		case arg == "-p" || arg == "--public-key":
			if i+1 < len(args) {
				opts.PublicKey = args[i+1]
				i++
			}
		case arg == "-k" || arg == "--secret-key":
			if i+1 < len(args) {
				opts.SecretKey = args[i+1]
				i++
			}
		case arg == "--account":
			if i+1 >= len(args) {
				opts.AccountError = "--account requires a non-negative integer"
			} else {
				raw := args[i+1]
				v, err := strconv.Atoi(raw)
				if err != nil || v < 0 {
					opts.AccountError = fmt.Sprintf("invalid --account '%s' (expected non-negative integer)", raw)
				} else {
					opts.AccountIndex = v
					opts.AccountError = ""
				}
				i++
			}
		case strings.HasPrefix(arg, "--account="):
			raw := strings.TrimPrefix(arg, "--account=")
			v, err := strconv.Atoi(raw)
			if err != nil || v < 0 {
				opts.AccountError = fmt.Sprintf("invalid --account '%s' (expected non-negative integer)", raw)
			} else {
				opts.AccountIndex = v
				opts.AccountError = ""
			}
		case arg == "-n" || arg == "--network":
			opts.NetworkSet = true
			if i+1 < len(args) {
				opts.Network = args[i+1]
				i++
			}
		case strings.HasPrefix(arg, "--network="):
			opts.NetworkSet = true
			opts.Network = strings.TrimPrefix(arg, "--network=")
		case arg == "--os":
			// An empty value (--os "") is as invalid as a missing one
			if i+1 < len(args) && args[i+1] != "" {
				opts.OS = args[i+1]
				i++
			} else {
				opts.OS = osMissingValue
				if i+1 < len(args) {
					i++
				}
			}
		case strings.HasPrefix(arg, "--os="):
			opts.OS = strings.TrimPrefix(arg, "--os=")
			if opts.OS == "" {
				opts.OS = osMissingValue
			}
		case arg == "-v" || arg == "--vcpu":
			if i+1 >= len(args) {
				opts.VCPUError = fmt.Sprintf("%s requires an integer between 1 and 8", arg)
			} else {
				raw := args[i+1]
				v, err := strconv.Atoi(raw)
				if err != nil || v < 1 || v > 8 {
					opts.VCPUError = fmt.Sprintf("invalid %s '%s' (expected integer 1-8)", arg, raw)
				} else {
					opts.VCPU = v
					opts.VCPUError = ""
				}
				i++
			}
		case strings.HasPrefix(arg, "--vcpu="):
			raw := strings.TrimPrefix(arg, "--vcpu=")
			v, err := strconv.Atoi(raw)
			if err != nil || v < 1 || v > 8 {
				opts.VCPUError = fmt.Sprintf("invalid --vcpu '%s' (expected integer 1-8)", raw)
			} else {
				opts.VCPU = v
				opts.VCPUError = ""
			}
		case arg == "-y" || arg == "--yes":
			opts.Yes = true
		case arg == "-h" || arg == "--help":
			opts.Help = true
		default:
			if len(remaining) == 0 {
				switch arg {
				case "session", "service", "snapshot", "image", "key", "languages":
					inSubcommand = true
				}
			}
			remaining = append(remaining, arg)
		}
	}

	return opts, remaining
}

// hasHelpFlag reports whether args contains -h or --help.
func hasHelpFlag(args []string) bool {
	for _, a := range args {
		if a == "-h" || a == "--help" {
			return true
		}
	}
	return false
}

// isNonNegDigits reports whether s is a non-empty ASCII decimal integer.
func isNonNegDigits(s string) bool {
	if s == "" {
		return false
	}
	for i := 0; i < len(s); i++ {
		if s[i] < '0' || s[i] > '9' {
			return false
		}
	}
	return true
}

// CliMain is the main entry point for the CLI
func CliMain() {
	if len(os.Args) < 2 {
		printUsage()
		os.Exit(ExitInvalidArgs)
	}

	// Pre-scan leading global --account before paas early-dispatch
	rawArgs := os.Args[1:]
	paasIdx := 0
	preAccount := ""
	hasPreAccount := false
	for paasIdx < len(rawArgs) {
		tok := rawArgs[paasIdx]
		if tok == "--account" {
			if paasIdx+1 >= len(rawArgs) {
				fmt.Fprintln(os.Stderr, "Error: --account requires a non-negative integer")
				os.Exit(ExitInvalidArgs)
			}
			raw := rawArgs[paasIdx+1]
			if n, err := strconv.Atoi(raw); !isNonNegDigits(raw) || err != nil || n < 0 {
				fmt.Fprintf(os.Stderr, "Error: invalid --account '%s' (expected non-negative integer)\n", raw)
				os.Exit(ExitInvalidArgs)
			}
			preAccount = raw
			hasPreAccount = true
			paasIdx += 2
		} else if strings.HasPrefix(tok, "--account=") {
			raw := strings.TrimPrefix(tok, "--account=")
			if n, err := strconv.Atoi(raw); !isNonNegDigits(raw) || err != nil || n < 0 {
				fmt.Fprintf(os.Stderr, "Error: invalid --account '%s' (expected non-negative integer)\n", raw)
				os.Exit(ExitInvalidArgs)
			}
			preAccount = raw
			hasPreAccount = true
			paasIdx++
		} else {
			break
		}
	}

	// paas has its own flags (-n, -l, -f mean lines/level/follow there)
	if paasIdx < len(rawArgs) && rawArgs[paasIdx] == "paas" {
		paasRest := rawArgs[paasIdx+1:]
		if hasPreAccount && len(paasRest) > 0 && paasRest[0] == "logs" {
			forwarded := make([]string, 0, len(paasRest)+2)
			forwarded = append(forwarded, paasRest[0], "--account", preAccount)
			forwarded = append(forwarded, paasRest[1:]...)
			paasRest = forwarded
		}
		os.Exit(runPaas(paasRest))
	}

	opts, remaining := parseGlobalFlags(os.Args[1:])

	// Validate --os before any request is made
	if osName, err := NormalizeOS(opts.OS); err != nil {
		fmt.Fprintf(os.Stderr, "Error: %s\n", err)
		os.Exit(ExitInvalidArgs)
	} else {
		opts.OS = osName
	}
	if opts.VCPUError != "" {
		fmt.Fprintf(os.Stderr, "Error: %s\n", opts.VCPUError)
		os.Exit(ExitInvalidArgs)
	}
	if opts.AccountError != "" {
		fmt.Fprintf(os.Stderr, "Error: %s\n", opts.AccountError)
		os.Exit(ExitInvalidArgs)
	}

	if opts.Help && len(remaining) == 0 {
		printUsage()
		os.Exit(ExitSuccess)
	}

	// Determine command
	command := ""
	cmdArgs := remaining
	if len(remaining) > 0 {
		switch remaining[0] {
		case "session", "service", "snapshot", "image", "key", "languages":
			command = remaining[0]
			cmdArgs = remaining[1:]
		default:
			command = "execute"
			opts.Args = remaining
		}
	}

	if opts.Help || hasHelpFlag(cmdArgs) {
		switch command {
		case "session":
			printSessionUsage()
			os.Exit(ExitSuccess)
		case "service":
			printServiceUsage()
			os.Exit(ExitSuccess)
		case "snapshot":
			printSnapshotUsage()
			os.Exit(ExitSuccess)
		case "image":
			printImageUsage()
			os.Exit(ExitSuccess)
		case "key", "languages", "execute", "":
			printUsage()
			os.Exit(ExitSuccess)
		}
	}

	if command == "service" {
		fs := &serviceFlags{}
		parseServiceFlags(cmdArgs, fs)
		if !fs.help {
			if err := validateServiceForkCronCLI(fs, opts); err != nil {
				os.Exit(cliError(err.Error(), ExitInvalidArgs))
			}
		}
	}

	if command == "snapshot" {
		fs := &snapshotFlags{}
		parseSnapshotFlags(cmdArgs, fs)
		if fs.parseErr != "" {
			os.Exit(cliError(fs.parseErr, ExitGeneralError))
		}
	}

	// Resolve credentials
	creds, err := resolvePaasCredentials(opts.PublicKey, opts.SecretKey, opts.AccountIndex)
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %s\n", err)
		os.Exit(ExitAuthError)
	}

	// Dispatch command
	var exitCode int
	switch command {
	case "execute", "":
		if opts.Help {
			printUsage()
			exitCode = ExitSuccess
		} else {
			exitCode = runExecute(creds, opts)
		}
	case "session":
		exitCode = runSession(creds, cmdArgs, opts)
	case "service":
		exitCode = runService(creds, cmdArgs, opts)
	case "snapshot":
		exitCode = runSnapshot(creds, cmdArgs, opts)
	case "image":
		exitCode = runImage(creds, cmdArgs, opts)
	case "key":
		rotate, buyCredit, otp := false, false, ""
		for i := 0; i < len(cmdArgs); i++ {
			switch cmdArgs[i] {
			case "--buy-credit":
				buyCredit = true
			case "--rotate":
				rotate = true
			case "--otp":
				if i+1 < len(cmdArgs) {
					otp = cmdArgs[i+1]
					i++
				}
			}
		}
		if rotate {
			exitCode = runKeyRotate(creds, opts, otp)
		} else if buyCredit {
			exitCode = runKeyBuyCredit(creds)
		} else {
			exitCode = runKey(creds)
		}
	case "languages":
		exitCode = runLanguages(creds, cmdArgs)
	default:
		printUsage()
		exitCode = ExitInvalidArgs
	}

	os.Exit(exitCode)
}
