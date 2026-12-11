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

package un

import (
	"bufio"
	"bytes"
	"context"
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
	"os/user"
	"path/filepath"
	"runtime"
	"strconv"
	"strings"
	"sync"
	"time"
	"unicode"
)

const (
	LanguagesCacheTTL = 3600 // 1 hour
)

// APIBase is the API endpoint, overridable via UNSANDBOX_API_URL (trailing slash stripped)
var APIBase = func() string {
	if v := os.Getenv("UNSANDBOX_API_URL"); v != "" {
		return strings.TrimRight(v, "/")
	}
	return "https://api.unsandbox.com"
}()

var (
	PollDelaysMs = []int{300, 450, 700, 900, 650, 1600, 2000}

	// Language detection mapping (file extension -> language)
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

// CredentialsError is raised when credentials cannot be found or are invalid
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

// getUnsandboxDir returns ~/.unsandbox directory path, creating if necessary
func getUnsandboxDir() (string, error) {
	home, err := os.UserHomeDir()
	if err != nil || home == "" {
		u, uerr := user.Current()
		if uerr != nil {
			return "", uerr
		}
		home = u.HomeDir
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
//  1. Function arguments (publicKey, secretKey non-empty)
//  2. accountIndex >= 0 → load from accounts.csv row N (before env vars)
//  3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
//  4. Default CSV lookup (account 0 or UNSANDBOX_ACCOUNT env)
//
// Pass accountIndex = -1 to mean "not specified".
func ResolveCredentials(publicKey, secretKey string, accountIndex int) (*Credentials, error) {
	// Tier 1: Function arguments
	if publicKey != "" && secretKey != "" {
		return &Credentials{
			PublicKey: publicKey,
			SecretKey: secretKey,
		}, nil
	}

	// Tier 2: Explicit account index → load from CSV before checking env vars
	if accountIndex >= 0 {
		unsandboxDir, err := getUnsandboxDir()
		if err == nil {
			if creds := loadCredentialsFromCsv(filepath.Join(unsandboxDir, "accounts.csv"), accountIndex); creds != nil {
				return creds, nil
			}
		}
		if creds := loadCredentialsFromCsv("accounts.csv", accountIndex); creds != nil {
			return creds, nil
		}
		return nil, &CredentialsError{
			Message: fmt.Sprintf("No credentials found at account index %d in accounts.csv", accountIndex),
		}
	}

	// Tier 3: Environment variables
	envPk := os.Getenv("UNSANDBOX_PUBLIC_KEY")
	envSk := os.Getenv("UNSANDBOX_SECRET_KEY")
	if envPk != "" && envSk != "" {
		return &Credentials{
			PublicKey: envPk,
			SecretKey: envSk,
		}, nil
	}

	// Determine default account index from env
	defaultIndex := 0
	if envAccount := os.Getenv("UNSANDBOX_ACCOUNT"); envAccount != "" {
		var err error
		defaultIndex, err = strconv.Atoi(envAccount)
		if err != nil {
			defaultIndex = 0
		}
	}

	// Tier 4: ~/.unsandbox/accounts.csv
	unsandboxDir, err := getUnsandboxDir()
	if err == nil {
		if creds := loadCredentialsFromCsv(filepath.Join(unsandboxDir, "accounts.csv"), defaultIndex); creds != nil {
			return creds, nil
		}
	}

	// Tier 5: ./accounts.csv
	if creds := loadCredentialsFromCsv("accounts.csv", defaultIndex); creds != nil {
		return creds, nil
	}

	return nil, &CredentialsError{
		Message: "No credentials found. Please provide via:\n" +
			"  1. Function arguments (publicKey, secretKey)\n" +
			"  2. --account N flag (CSV row N)\n" +
			"  3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n" +
			"  4. ~/.unsandbox/accounts.csv\n" +
			"  5. ./accounts.csv",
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

// writePrivateAtomic writes content to targetPath via an exclusive 0600 random temp file.
// A symlink at targetPath (including a dangling one) is refused, never followed.
func writePrivateAtomic(targetPath string, content []byte) error {
	return writePrivateAtomicMode(targetPath, content, 0600)
}

// writePrivateAtomicMode writes content to targetPath via an exclusive random temp file
// with the requested permissions (e.g. 0600 or 0700).
// A symlink at targetPath (including a dangling one) is refused, never followed.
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

// makeRequestRawContext makes an authenticated HTTP request to the API with context support
// and returns the raw response body
func makeRequestRawContext(ctx context.Context, method, path string, creds *Credentials, data interface{}) ([]byte, error) {
	if creds == nil {
		return nil, fmt.Errorf("credentials are required")
	}
	if ctx == nil {
		ctx = context.Background()
	}
	reqURL := APIBase + path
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

	req, err := http.NewRequestWithContext(ctx, method, reqURL, bytes.NewReader(body))
	if err != nil {
		return nil, err
	}

	req.Header.Set("Authorization", fmt.Sprintf("Bearer %s", creds.PublicKey))
	req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
	req.Header.Set("X-Signature", signature)
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("User-Agent", "un-go/2.0")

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

// makeRequestContext makes an authenticated HTTP request and decodes a JSON object response
func makeRequestContext(ctx context.Context, method, path string, creds *Credentials, data interface{}) (map[string]interface{}, error) {
	respBody, err := makeRequestRawContext(ctx, method, path, creds, data)
	if err != nil {
		return nil, err
	}

	var result map[string]interface{}
	if err := json.Unmarshal(respBody, &result); err != nil {
		return nil, fmt.Errorf("failed to parse response: %w", err)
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

// makeRequest makes an authenticated HTTP request to the API
func makeRequest(method, path string, creds *Credentials, data interface{}) (map[string]interface{}, error) {
	return makeRequestContext(context.Background(), method, path, creds, data)
}

// SudoChallengeError represents a 428 response requiring OTP confirmation
type SudoChallengeError struct {
	ChallengeID string
	Message     string
	StatusCode  int
	Body        []byte
}

func (e *SudoChallengeError) Error() string {
	return fmt.Sprintf("HTTP 428: sudo challenge required (challenge_id: %s)", e.ChallengeID)
}

// makeRequestWithSudo makes an authenticated HTTP request with optional sudo headers
func makeRequestWithSudo(method, path string, creds *Credentials, data interface{}, sudoOTP, sudoChallengeID string) (map[string]interface{}, int, []byte, error) {
	if creds == nil {
		return nil, 0, nil, fmt.Errorf("credentials are required")
	}
	url := APIBase + path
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

	req, err := http.NewRequest(method, url, bytes.NewReader(body))
	if err != nil {
		return nil, 0, nil, err
	}

	req.Header.Set("Authorization", fmt.Sprintf("Bearer %s", creds.PublicKey))
	req.Header.Set("X-Timestamp", fmt.Sprintf("%d", timestamp))
	req.Header.Set("X-Signature", signature)
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("User-Agent", "un-go/2.0")

	// Add sudo headers if provided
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
	if err := json.Unmarshal(respBody, &result); err != nil {
		return nil, resp.StatusCode, respBody, fmt.Errorf("failed to parse response: %w", err)
	}

	return result, resp.StatusCode, respBody, nil
}

// handleSudoChallenge handles 428 sudo OTP challenge - prompts user for OTP and retries request
func handleSudoChallenge(method, path string, creds *Credentials, data interface{}, responseBody []byte) (map[string]interface{}, error) {
	// Extract challenge_id from response
	var resp map[string]interface{}
	if err := json.Unmarshal(responseBody, &resp); err != nil {
		return nil, fmt.Errorf("failed to parse 428 response: %w", err)
	}

	challengeID, _ := resp["challenge_id"].(string)

	// Never read an OTP from piped stdin: refuse rather than hang or
	// consume script input as the code.
	if !stdinIsTerminal() {
		fmt.Fprintln(os.Stderr, "Error: sudo OTP required but stdin is not a terminal; re-run interactively")
		return nil, fmt.Errorf("sudo OTP required but stdin is not a terminal; re-run interactively")
	}

	// Prompt user for OTP
	fmt.Fprintf(os.Stderr, "\033[33mConfirmation required. Check your email for a one-time code.\033[0m\n")
	fmt.Fprintf(os.Stderr, "Enter OTP: ")

	reader := bufio.NewReader(os.Stdin)
	otp, err := reader.ReadString('\n')
	if err != nil {
		return nil, fmt.Errorf("failed to read OTP: %w", err)
	}
	otp = strings.TrimSpace(otp)

	if otp == "" {
		return nil, fmt.Errorf("operation cancelled")
	}

	// Retry the request with sudo headers
	result, statusCode, retryBody, err := makeRequestWithSudo(method, path, creds, data, otp, challengeID)
	if err != nil {
		if statusCode >= 200 && statusCode < 300 {
			return result, nil
		}
		// Keep structured payment / rate-limit errors intact for our CLI hint
		if apiErrorHint(err) != "" {
			return nil, err
		}
		// Extract error message from response if available
		if retryBody != nil {
			var errResp map[string]interface{}
			if json.Unmarshal(retryBody, &errResp) == nil {
				if errMsg, ok := errResp["error"].(string); ok {
					return nil, fmt.Errorf("%s", errMsg)
				}
			}
		}
		return nil, err
	}

	fmt.Fprintf(os.Stderr, "\033[32mOperation completed successfully\033[0m\n")
	return result, nil
}

// makeDestructiveRequest makes a request that may require sudo OTP confirmation (for 428 responses)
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

// ExecuteCode executes code synchronously (blocks until completion)
func ExecuteCode(creds *Credentials, language, code string) (map[string]interface{}, error) {
	data := map[string]string{
		"language": language,
		"code":     code,
	}

	response, err := makeRequest("POST", "/execute", creds, data)
	if err != nil {
		return nil, err
	}

	// If we got a job_id, poll until completion
	if jobID, ok := response["job_id"].(string); ok && jobID != "" {
		status, _ := response["status"].(string)
		_, hasStdout := response["stdout"]
		isTerminal := status == "completed" || status == "failed" || status == "timeout" || status == "cancelled"
		if (!hasStdout && !isTerminal) || status == "pending" || status == "running" || status == "queued" {
			return WaitForJob(creds, jobID)
		}
	}

	return response, nil
}

// ExecuteAsync executes code asynchronously (returns immediately with job_id)
func ExecuteAsync(creds *Credentials, language, code string) (string, error) {
	data := map[string]string{
		"language": language,
		"code":     code,
	}

	response, err := makeRequest("POST", "/execute/async", creds, data)
	if err != nil {
		return "", err
	}

	if jobID, ok := response["job_id"].(string); ok {
		return jobID, nil
	}

	return "", fmt.Errorf("no job_id in response")
}

// GetJob gets current status/result of a job (single poll, no waiting)
func GetJob(creds *Credentials, jobID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(jobID, "jobID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/jobs/%s", id), creds, nil)
}

// WaitForJobContext waits for job completion with exponential backoff polling and context cancellation.
func WaitForJobContext(ctx context.Context, creds *Credentials, jobID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(jobID, "jobID")
	if err != nil {
		return nil, err
	}
	if ctx == nil {
		ctx = context.Background()
	}
	pollCount := 0
	rateLimited := 0
	var extraWait time.Duration

	for {
		// Sleep before polling, honoring ctx cancellation
		delayIdx := pollCount
		if delayIdx >= len(PollDelaysMs) {
			delayIdx = len(PollDelaysMs) - 1
		}
		wait := time.Duration(PollDelaysMs[delayIdx]) * time.Millisecond
		if extraWait > 0 {
			wait = extraWait
			extraWait = 0
		}
		timer := time.NewTimer(wait)
		select {
		case <-ctx.Done():
			timer.Stop()
			return nil, ctx.Err()
		case <-timer.C:
		}
		pollCount++

		response, err := makeRequestContext(ctx, "GET", fmt.Sprintf("/jobs/%s", id), creds, nil)
		if err != nil {
			// Bounded retry on 429: honor Retry-After, give up after
			// MaxRateLimitRetries consecutive rate-limit responses.
			var ae *APIError
			if errors.As(err, &ae) && ae.StatusCode == 429 {
				rateLimited++
				if rateLimited >= MaxRateLimitRetries {
					return nil, fmt.Errorf("job %s: giving up after %d consecutive 429 responses: %w", id, rateLimited, err)
				}
				extraWait = rateLimitWait(ae, rateLimited)
				continue
			}
			return nil, err
		}
		rateLimited = 0

		if status, ok := response["status"].(string); ok {
			if status == "completed" || status == "failed" || status == "timeout" || status == "cancelled" {
				// Some API versions nest stdout/stderr/exit_code/artifacts
				// under "result"; flatten them, keeping status & job_id.
				if _, hasStdout := response["stdout"]; !hasStdout {
					if nested, ok := response["result"].(map[string]interface{}); ok {
						savedStatus := response["status"]
						savedJobID, hadJobID := response["job_id"]
						for k, v := range nested {
							response[k] = v
						}
						response["status"] = savedStatus
						if hadJobID {
							response["job_id"] = savedJobID
						} else {
							response["job_id"] = id
						}
					}
				}
				return response, nil
			}
		}

		// Still running, continue polling
	}
}

// WaitForJob waits for job completion with exponential backoff polling
//
// Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
// Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+
//
// Polling is bounded by a default 600s timeout; use WaitForJobContext for
// custom deadlines.
func WaitForJob(creds *Credentials, jobID string) (map[string]interface{}, error) {
	ctx, cancel := context.WithTimeout(context.Background(), 600*time.Second)
	defer cancel()
	return WaitForJobContext(ctx, creds, jobID)
}

// CancelJob cancels a running job
func CancelJob(creds *Credentials, jobID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(jobID, "jobID")
	if err != nil {
		return nil, err
	}
	return makeRequest("DELETE", fmt.Sprintf("/jobs/%s", id), creds, nil)
}

// ListJobs lists all jobs for the authenticated account
func ListJobs(creds *Credentials) ([]map[string]interface{}, error) {
	body, err := makeRequestRawContext(context.Background(), "GET", "/jobs", creds, nil)
	if err != nil {
		return nil, err
	}
	return decodeJobsList(body)
}

// GetLanguages gets list of supported programming languages
//
// Results are cached for 1 hour in ~/.unsandbox/languages.json
func GetLanguages(creds *Credentials) ([]string, error) {
	// Try cache first
	if cached, ok := loadLanguagesCache(); ok {
		return cached, nil
	}

	response, err := makeRequest("GET", "/languages", creds, nil)
	if err != nil {
		return nil, err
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
	return languages, nil
}

// DetectLanguage detects programming language from filename extension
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

// SessionSnapshot creates a snapshot of a session (NEW)
func SessionSnapshot(creds *Credentials, sessionID, name string, hot bool) (string, error) {
	sid, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return "", err
	}
	data := map[string]interface{}{
		"hot": hot,
	}
	if name != "" {
		data["name"] = name
	}

	response, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/snapshot", sid), creds, data)
	if err != nil {
		return "", err
	}

	if snapshotID, ok := snapshotIDFromResponse(response); ok {
		return snapshotID, nil
	}

	return "", fmt.Errorf("no snapshot_id in response")
}

// ServiceSnapshot creates a snapshot of a service (NEW)
func ServiceSnapshot(creds *Credentials, serviceID, name string, hot bool) (string, error) {
	sid, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return "", err
	}
	data := map[string]interface{}{
		"hot": hot,
	}
	if name != "" {
		data["name"] = name
	}

	response, err := makeRequest("POST", fmt.Sprintf("/services/%s/snapshot", sid), creds, data)
	if err != nil {
		return "", err
	}

	if snapshotID, ok := snapshotIDFromResponse(response); ok {
		return snapshotID, nil
	}

	return "", fmt.Errorf("no snapshot_id in response")
}

// ListSnapshots lists all snapshots (NEW)
func ListSnapshots(creds *Credentials) ([]map[string]interface{}, error) {
	response, err := makeRequest("GET", "/snapshots", creds, nil)
	if err != nil {
		return nil, err
	}

	if snapshots, ok := response["snapshots"].([]interface{}); ok {
		result := make([]map[string]interface{}, len(snapshots))
		for i, snapshot := range snapshots {
			if m, ok := snapshot.(map[string]interface{}); ok {
				result[i] = m
			}
		}
		return result, nil
	}

	return []map[string]interface{}{}, nil
}

// RestoreSnapshot restores a snapshot (NEW)
func RestoreSnapshot(creds *Credentials, snapshotID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/snapshots/%s/restore", id), creds, map[string]interface{}{})
}

// DeleteSnapshot deletes a snapshot (NEW)
// This operation may require sudo OTP confirmation (428 response handling)
func DeleteSnapshot(creds *Credentials, snapshotID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("DELETE", fmt.Sprintf("/snapshots/%s", id), creds, nil)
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

// ListSessions lists all active sessions for the authenticated account.
func ListSessions(creds *Credentials) ([]map[string]interface{}, error) {
	response, err := makeRequest("GET", "/sessions", creds, nil)
	if err != nil {
		return nil, err
	}

	if sessions, ok := response["sessions"].([]interface{}); ok {
		result := make([]map[string]interface{}, len(sessions))
		for i, session := range sessions {
			if m, ok := session.(map[string]interface{}); ok {
				result[i] = m
			}
		}
		return result, nil
	}

	return []map[string]interface{}{}, nil
}

// GetSession gets details of a specific session.
func GetSession(creds *Credentials, sessionID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/sessions/%s", id), creds, nil)
}

// CreateSession creates a new interactive session.
//
// Args:
//
//	creds: API credentials
//	opts: Optional session configuration (can be nil for defaults)
//
// Returns:
//
//	Session info including session_id and container_name
func CreateSession(creds *Credentials, opts *SessionOptions) (map[string]interface{}, error) {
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
		if opts.OS != "" {
			data["os"] = opts.OS
		}
	}

	return makeRequest("POST", "/sessions", creds, data)
}

// DeleteSession terminates a session.
func DeleteSession(creds *Credentials, sessionID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	return makeRequest("DELETE", fmt.Sprintf("/sessions/%s", id), creds, nil)
}

// FreezeSession freezes a session (pauses execution, preserves state).
func FreezeSession(creds *Credentials, sessionID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/sessions/%s/freeze", id), creds, map[string]interface{}{})
}

// UnfreezeSession unfreezes a previously frozen session.
func UnfreezeSession(creds *Credentials, sessionID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/sessions/%s/unfreeze", id), creds, map[string]interface{}{})
}

// BoostSession increases the vCPU allocation for a session.
//
// Args:
//
//	creds: API credentials
//	sessionID: Session ID to boost
//	vcpu: Number of vCPUs (2, 4, 8, etc.)
func BoostSession(creds *Credentials, sessionID string, vcpu int) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"vcpu": vcpu,
	}
	return makeRequest("POST", fmt.Sprintf("/sessions/%s/boost", id), creds, data)
}

// UnboostSession resets the vCPU allocation for a session to default.
func UnboostSession(creds *Credentials, sessionID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/sessions/%s/unboost", id), creds, map[string]interface{}{})
}

// ShellSession executes a command in a session's shell.
//
// Note: For interactive shell access, use the WebSocket-based shell endpoint.
// This function is for executing single commands.
func ShellSession(creds *Credentials, sessionID, command string) (map[string]interface{}, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"language": "bash",
		"code":     command,
	}
	result, err := makeRequest("POST", fmt.Sprintf("/sessions/%s/execute", id), creds, data)
	if err != nil {
		return nil, err
	}
	// POST /sessions/:id/execute answers 202 {"job_id", "status": "pending"};
	// poll our job to a terminal status so callers receive real output.
	jobID, _ := result["job_id"].(string)
	status, _ := result["status"].(string)
	hasOutput := result["stdout"] != nil || result["output"] != nil
	if jobID != "" && (!hasOutput || status == "pending" || status == "running" || status == "queued") {
		if _, err := validatePathSegment(jobID, "jobID"); err != nil {
			return nil, err
		}
		return WaitForJob(creds, jobID)
	}
	return result, nil
}

// ============================================================================
// Service Operations
// ============================================================================

// InputFile represents a file to upload with a service create or redeploy.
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

// ListServices lists all services for the authenticated account.
func ListServices(creds *Credentials) ([]map[string]interface{}, error) {
	response, err := makeRequest("GET", "/services", creds, nil)
	if err != nil {
		return nil, err
	}

	if services, ok := response["services"].([]interface{}); ok {
		result := make([]map[string]interface{}, len(services))
		for i, service := range services {
			if m, ok := service.(map[string]interface{}); ok {
				result[i] = m
			}
		}
		return result, nil
	}

	return []map[string]interface{}{}, nil
}

// CreateService creates a new persistent service.
//
// Args:
//
//	creds: API credentials
//	name: Service name
//	ports: Array of port numbers to expose
//	bootstrap: Bootstrap script to run on service start
//	opts: Optional service configuration (can be nil for defaults)
func CreateService(creds *Credentials, name string, ports []int, bootstrap string, opts *ServiceOptions) (map[string]interface{}, error) {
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
		if opts.OS != "" {
			data["os"] = opts.OS
		}
		if len(opts.CustomDomains) > 0 {
			data["custom_domains"] = opts.CustomDomains
		}
		if opts.ServiceType != "" {
			data["service_type"] = opts.ServiceType
		}
	}

	return makeRequest("POST", "/services", creds, data)
}

// GetService gets details of a specific service.
func GetService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/services/%s", id), creds, nil)
}

// UpdateService updates a service's configuration.
func UpdateService(creds *Credentials, serviceID string, opts *ServiceUpdateOptions) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	data := make(map[string]interface{})
	if opts != nil {
		if opts.VCPU > 0 {
			data["vcpu"] = opts.VCPU
		}
	}
	return makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, data)
}

// DeleteService destroys a service.
// This operation may require sudo OTP confirmation (428 response handling)
func DeleteService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("DELETE", fmt.Sprintf("/services/%s", id), creds, nil)
}

// FreezeService freezes a service (pauses execution, preserves state).
func FreezeService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/freeze", id), creds, map[string]interface{}{})
}

// UnfreezeService unfreezes a previously frozen service.
func UnfreezeService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/unfreeze", id), creds, map[string]interface{}{})
}

// LockService locks a service to prevent modifications or deletion.
func LockService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/lock", id), creds, map[string]interface{}{})
}

// UnlockService unlocks a previously locked service.
// This operation may require sudo OTP confirmation (428 response handling)
func UnlockService(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("POST", fmt.Sprintf("/services/%s/unlock", id), creds, map[string]interface{}{})
}

// UpdateServiceDomains updates custom domains for a service.
// action must be "custom_domains", "add", or "remove".
func UpdateServiceDomains(creds *Credentials, serviceID, action string, domains []string) (map[string]interface{}, error) {
	if action != "custom_domains" && action != "add" && action != "remove" {
		return nil, fmt.Errorf("invalid domain action %q (allowed: custom_domains, add, remove)", action)
	}
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	cleaned := make([]string, 0, len(domains))
	for _, d := range domains {
		trimmed := strings.TrimSpace(d)
		if trimmed != "" {
			cleaned = append(cleaned, trimmed)
		}
	}
	if (action == "add" || action == "remove") && len(cleaned) == 0 {
		return nil, fmt.Errorf("domains must contain at least one domain for %s", action)
	}
	return makeRequest("PUT", fmt.Sprintf("/services/%s/domains", id), creds, map[string]interface{}{
		action: cleaned,
	})
}

// SetUnfreezeOnDemand enables or disables automatic unfreezing on HTTP request.
func SetUnfreezeOnDemand(creds *Credentials, serviceID string, enabled bool) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, map[string]interface{}{
		"unfreeze_on_demand": enabled,
	})
}

// SetShowFreezePage enables or disables the freeze page display for a service.
// When enabled, frozen services show a branded "waking up" page instead of an error.
func SetShowFreezePage(creds *Credentials, serviceID string, enabled bool) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, map[string]interface{}{
		"show_freeze_page": enabled,
	})
}

// GetServiceLogs retrieves logs from a service.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	all: If true, returns all logs; if false, returns only recent logs
func GetServiceLogs(creds *Credentials, serviceID string, all bool) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	path := fmt.Sprintf("/services/%s/logs", id)
	if all {
		path = fmt.Sprintf("/services/%s/logs?all=true", id)
	}
	return makeRequest("GET", path, creds, nil)
}

// GetServiceEnv retrieves the environment variable names for a service.
// Note: Values are not returned for security; use ExportServiceEnv for full export.
func GetServiceEnv(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/services/%s/env", id), creds, nil)
}

// SetServiceEnv sets environment variables for a service.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	env: Map of environment variable names to values
func SetServiceEnv(creds *Credentials, serviceID string, env map[string]string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("PUT", fmt.Sprintf("/services/%s/env", id), creds, map[string]interface{}{"env": env})
}

// DeleteServiceEnv deletes environment variables from a service.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	keys: List of environment variable names to delete (nil deletes all)
func DeleteServiceEnv(creds *Credentials, serviceID string, keys []string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	var data interface{}
	if keys != nil {
		data = map[string]interface{}{"keys": keys}
	}
	return makeRequest("DELETE", fmt.Sprintf("/services/%s/env", id), creds, data)
}

// ExportServiceEnv exports all environment variables for a service.
// Returns the full .env format content with values.
func ExportServiceEnv(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/env/export", id), creds, map[string]interface{}{})
}

// RedeployService redeploys a service with optional new bootstrap script.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	bootstrap: New bootstrap script (empty string to keep existing)
//	inputFiles: Optional files to include (written to /tmp/ in container)
func RedeployService(creds *Credentials, serviceID string, bootstrap string, inputFiles []InputFile) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	data := make(map[string]interface{})
	if bootstrap != "" {
		data["bootstrap"] = bootstrap
	}
	if len(inputFiles) > 0 {
		data["input_files"] = inputFiles
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/redeploy", id), creds, data)
}

// ExecuteInService executes a command in a running service.
func ExecuteInService(creds *Credentials, serviceID, command string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"command": command,
	}
	result, err := makeRequest("POST", fmt.Sprintf("/services/%s/execute", id), creds, data)
	if err != nil {
		return nil, err
	}
	// POST /services/:id/execute answers 202 {"job_id", "status": "pending"};
	// poll our job to a terminal status so callers receive real output.
	jobID, _ := result["job_id"].(string)
	if jobID != "" && result["stdout"] == nil {
		if _, err := validatePathSegment(jobID, "jobID"); err != nil {
			return nil, err
		}
		return WaitForJob(creds, jobID)
	}
	return result, nil
}

// ResizeService changes the vCPU count for a running service.
//
// Args:
//
//	creds: API credentials
//	serviceID: Service ID
//	vcpu: New vCPU count (1-8)
func ResizeService(creds *Credentials, serviceID string, vcpu int) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"vcpu": vcpu,
	}
	return makeRequest("PATCH", fmt.Sprintf("/services/%s", id), creds, data)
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
func ServiceFork(creds *Credentials, serviceID string, opts *ServiceForkOptions) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	if err := validateServiceForkOptions(opts); err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/services/%s/fork", id), creds, serviceForkBody(opts))
}

// ServiceCronGet returns a service's cron entries, next run, unattended runs,
// paused state and recent runs (GET /services/{id}/cron).
func ServiceCronGet(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/services/%s/cron", id), creds, nil)
}

// ServiceCronSet replaces a service's cron entries with one schedule + command
// (PUT /services/{id}/cron). maxUnattended < 0 omits max_unattended.
func ServiceCronSet(creds *Credentials, serviceID, schedule, command string, maxUnattended int) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	if schedule == "" || command == "" {
		return nil, fmt.Errorf("schedule and command are required")
	}
	if err := validateMaxUnattended(maxUnattended); err != nil {
		return nil, err
	}
	return makeRequest("PUT", fmt.Sprintf("/services/%s/cron", id), creds, serviceCronSetBody(schedule, command, maxUnattended))
}

// ServiceCronSync loads cron entries from /etc/crontabs/root in the service
// (PUT /services/{id}/cron). maxUnattended < 0 omits max_unattended.
func ServiceCronSync(creds *Credentials, serviceID string, maxUnattended int) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	if err := validateMaxUnattended(maxUnattended); err != nil {
		return nil, err
	}
	return makeRequest("PUT", fmt.Sprintf("/services/%s/cron", id), creds, serviceCronSyncBody(maxUnattended))
}

// ServiceCronClear removes all cron entries from a service (DELETE /services/{id}/cron).
func ServiceCronClear(creds *Credentials, serviceID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return nil, err
	}
	return makeRequest("DELETE", fmt.Sprintf("/services/%s/cron", id), creds, nil)
}

// ============================================================================
// Additional Snapshot Operations
// ============================================================================

// LockSnapshot locks a snapshot to prevent deletion.
func LockSnapshot(creds *Credentials, snapshotID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/snapshots/%s/lock", id), creds, map[string]interface{}{})
}

// UnlockSnapshot unlocks a previously locked snapshot.
// This operation may require sudo OTP confirmation (428 response handling)
func UnlockSnapshot(creds *Credentials, snapshotID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("POST", fmt.Sprintf("/snapshots/%s/unlock", id), creds, map[string]interface{}{})
}

// CloneSnapshotOptions contains optional parameters for snapshot cloning.
type CloneSnapshotOptions struct {
	Name  string // Name for the cloned resource
	Shell string // Shell to use (for session clones)
	Ports []int  // Ports to expose (for service clones)
}

// CloneSnapshot clones a snapshot into a new session or service.
//
// Args:
//
//	creds: API credentials
//	snapshotID: Snapshot ID to clone
//	cloneType: "session" or "service"
//	opts: Optional clone configuration (can be nil)
func CloneSnapshot(creds *Credentials, snapshotID, cloneType string, opts *CloneSnapshotOptions) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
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

	return makeRequest("POST", fmt.Sprintf("/snapshots/%s/clone", id), creds, data)
}

// ============================================================================
// Key Validation
// ============================================================================

// ValidateKeys validates the API credentials with the server.
// Returns account information if valid, error if invalid.
func ValidateKeys(creds *Credentials) (map[string]interface{}, error) {
	return makeRequest("POST", "/keys/validate", creds, nil)
}

// ============================================================================
// Snapshot Info
// ============================================================================

// GetSnapshot gets details of a specific snapshot.
func GetSnapshot(creds *Credentials, snapshotID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(snapshotID, "snapshotID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/snapshots/%s", id), creds, nil)
}

// ============================================================================
// LXD Container Images API
// ============================================================================

// ImagePublishOptions contains options for publishing an LXD container image.
type ImagePublishOptions struct {
	Name        string // Optional name for the image
	Description string // Optional description for the image
}

// ImagePublish publishes an LXD container image from a service or snapshot.
//
// Args:
//
//	creds: API credentials
//	sourceType: Source type ("service" or "snapshot")
//	sourceID: ID of the service or snapshot to publish
//	opts: Optional image configuration (can be nil)
//
// Returns:
//
//	Image info including image_id
func ImagePublish(creds *Credentials, sourceType, sourceID string, opts *ImagePublishOptions) (map[string]interface{}, error) {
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

	return makeRequest("POST", "/images", creds, data)
}

// ListImages lists LXD container images.
//
// Args:
//
//	creds: API credentials
//	filterType: Optional filter type ("mine", "shared", "public", or empty for all accessible)
//
// Returns:
//
//	List of images
func ListImages(creds *Credentials, filterType string) ([]map[string]interface{}, error) {
	path := "/images"
	if filterType != "" {
		ft, err := validatePathSegment(filterType, "filterType")
		if err != nil {
			return nil, err
		}
		path = fmt.Sprintf("/images/%s", ft)
	}

	response, err := makeRequest("GET", path, creds, nil)
	if err != nil {
		return nil, err
	}

	if images, ok := response["images"].([]interface{}); ok {
		result := make([]map[string]interface{}, len(images))
		for i, image := range images {
			if m, ok := image.(map[string]interface{}); ok {
				result[i] = m
			}
		}
		return result, nil
	}

	return []map[string]interface{}{}, nil
}

// GetImage gets details of a specific LXD container image.
func GetImage(creds *Credentials, imageID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	return makeRequest("GET", fmt.Sprintf("/images/%s", id), creds, nil)
}

// DeleteImage deletes an LXD container image.
//
// Note: Locked images cannot be deleted. Use UnlockImage first if needed.
// This operation may require sudo OTP confirmation (428 response handling)
func DeleteImage(creds *Credentials, imageID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("DELETE", fmt.Sprintf("/images/%s", id), creds, nil)
}

// LockImage locks an LXD container image to prevent deletion.
func LockImage(creds *Credentials, imageID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	return makeRequest("POST", fmt.Sprintf("/images/%s/lock", id), creds, map[string]interface{}{})
}

// UnlockImage unlocks a previously locked LXD container image.
// This operation may require sudo OTP confirmation (428 response handling)
func UnlockImage(creds *Credentials, imageID string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	return makeDestructiveRequest("POST", fmt.Sprintf("/images/%s/unlock", id), creds, map[string]interface{}{})
}

// SetImageVisibility sets the visibility of an LXD container image.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID
//	visibility: Visibility level ("private", "unlisted", or "public")
func SetImageVisibility(creds *Credentials, imageID, visibility string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"visibility": visibility,
	}
	return makeRequest("POST", fmt.Sprintf("/images/%s/visibility", id), creds, data)
}

// GrantImageAccess grants access to an LXD container image for another API key.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID
//	trustedKey: The public API key to grant access to
func GrantImageAccess(creds *Credentials, imageID, trustedKey string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"api_key": trustedKey,
	}
	return makeRequest("POST", fmt.Sprintf("/images/%s/grant", id), creds, data)
}

// RevokeImageAccess revokes access to an LXD container image from another API key.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID
//	trustedKey: The public API key to revoke access from
func RevokeImageAccess(creds *Credentials, imageID, trustedKey string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"api_key": trustedKey,
	}
	return makeRequest("POST", fmt.Sprintf("/images/%s/revoke", id), creds, data)
}

// ListOwnedImages lists images owned by this API key (GET /images/owned).
func ListOwnedImages(creds *Credentials) ([]map[string]interface{}, error) {
	return ListImages(creds, "owned")
}

// ListSharedImages lists images shared with this API key (GET /images/shared).
func ListSharedImages(creds *Credentials) ([]map[string]interface{}, error) {
	return ListImages(creds, "shared")
}

// ListPublicImages lists images marked public (GET /images/public).
func ListPublicImages(creds *Credentials) ([]map[string]interface{}, error) {
	return ListImages(creds, "public")
}

// ListImageTrusted lists the API keys that have been granted access to an image.
func ListImageTrusted(creds *Credentials, imageID string) ([]map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	response, err := makeRequest("GET", fmt.Sprintf("/images/%s/trusted", id), creds, nil)
	if err != nil {
		return nil, err
	}

	trusted, ok := response["trusted_keys"].([]interface{})
	if !ok {
		trusted, ok = response["trusted"].([]interface{})
	}
	if ok {
		result := make([]map[string]interface{}, 0, len(trusted))
		for _, t := range trusted {
			switch v := t.(type) {
			case map[string]interface{}:
				result = append(result, v)
			case string:
				result = append(result, map[string]interface{}{"api_key": v})
			}
		}
		return result, nil
	}

	return []map[string]interface{}{}, nil
}

// TransferImage transfers ownership of an LXD container image to another API key.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID
//	toAPIKey: The public API key to transfer ownership to
func TransferImage(creds *Credentials, imageID, toAPIKey string) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"to_api_key": toAPIKey,
	}
	return makeDestructiveRequest("POST", fmt.Sprintf("/images/%s/transfer", id), creds, data)
}

// SpawnFromImageOptions contains options for spawning a service from an image.
type SpawnFromImageOptions struct {
	Name        string // Service name
	Ports       []int  // Ports to expose
	Bootstrap   string // Bootstrap script
	NetworkMode string // "zerotrust" or "semitrusted"
}

// SpawnFromImage spawns a new service from an LXD container image.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID to spawn from
//	opts: Spawn configuration options
//
// Returns:
//
//	Service info including service_id
func SpawnFromImage(creds *Credentials, imageID string, opts *SpawnFromImageOptions) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := make(map[string]interface{})

	if opts != nil {
		if opts.Name != "" {
			data["name"] = opts.Name
		}
		if opts.Ports != nil {
			data["ports"] = opts.Ports
		}
		if opts.Bootstrap != "" {
			data["bootstrap"] = opts.Bootstrap
		}
		if opts.NetworkMode != "" {
			data["network_mode"] = opts.NetworkMode
		}
	}

	return makeRequest("POST", fmt.Sprintf("/images/%s/spawn", id), creds, data)
}

// CloneImageOptions contains options for cloning an LXD container image.
type CloneImageOptions struct {
	Name        string // Name for the cloned image
	Description string // Description for the cloned image
}

// CloneImage creates a copy of an LXD container image.
//
// Args:
//
//	creds: API credentials
//	imageID: Image ID to clone
//	opts: Clone configuration options (can be nil)
//
// Returns:
//
//	New image info including image_id
func CloneImage(creds *Credentials, imageID string, opts *CloneImageOptions) (map[string]interface{}, error) {
	id, err := validatePathSegment(imageID, "imageID")
	if err != nil {
		return nil, err
	}
	data := make(map[string]interface{})

	if opts != nil {
		if opts.Name != "" {
			data["name"] = opts.Name
		}
		if opts.Description != "" {
			data["description"] = opts.Description
		}
	}

	return makeRequest("POST", fmt.Sprintf("/images/%s/clone", id), creds, data)
}

// ============================================================================
// PaaS Logs API
// ============================================================================

// PortalBase is the portal endpoint (/logs, /buy-credit), overridable via
// UNSANDBOX_PORTAL_URL (trailing slash stripped).
var PortalBase = func() string {
	if v := os.Getenv("UNSANDBOX_PORTAL_URL"); v != "" {
		return strings.TrimRight(v, "/")
	}
	return "https://unsandbox.com"
}()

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

// KeysSelf returns the authenticated key's account state (GET /keys/self):
// paid, billing, balance_usd, concurrency_max, features, free_allowance,
// buy_credit_url, fund, ...
func KeysSelf(creds *Credentials) (map[string]interface{}, error) {
	return makeRequest("GET", "/keys/self", creds, nil)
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

// CreateInvoice creates a credit invoice on our portal (POST {PortalBase}/api/invoices,
// unauthenticated). paymentMethod defaults to CARD; supported: CARD, BTC, LTC,
// XMR, DOGE. Minimums: CARD/BTC $20, LTC/XMR/DOGE $10. CARD requires publicKey.
func CreateInvoice(amountUSD float64, paymentMethod, publicKey string) (map[string]interface{}, error) {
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

// LogsFetchOptions contains options for fetching logs.
type LogsFetchOptions struct {
	Lines int    // Number of lines (1-10000)
	Since string // Time window ("1m", "5m", "1h", "1d")
	Grep  string // Optional filter pattern
	Level string // Optional minimum level (debug, info, notice, warning, err, crit)
}

// logsPath returns the portal path for a source: /logs/{source}[/stream].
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

// portalGet signs path only (the server verifies conn.request_path, no query)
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
	req.Header.Set("User-Agent", "un-go/2.0")
	return client.Do(req)
}

// logsFetchRaw fetches {PortalBase}/logs/{source}; returns status and body.
func logsFetchRaw(creds *Credentials, source string, opts *LogsFetchOptions) (int, http.Header, []byte, error) {
	if opts == nil {
		opts = &LogsFetchOptions{}
	}
	lines := opts.Lines
	if lines <= 0 {
		lines = 100
	}
	lp, err := logsPath(source, false)
	if err != nil {
		return 0, nil, nil, err
	}
	q := logsQuery("lines", strconv.Itoa(lines), "since", opts.Since, "grep", opts.Grep, "level", opts.Level)
	resp, err := portalGet(creds, lp, q, noRedirectClient(120*time.Second))
	if err != nil {
		return 0, nil, nil, err
	}
	defer resp.Body.Close()
	body, err := io.ReadAll(resp.Body)
	return resp.StatusCode, resp.Header, body, err
}

// LogsFetch fetches batch logs from the portal (GET {portal}/logs/{source}).
//
// Args:
//
//	creds: API credentials (partner key with log access)
//	source: Log source ("all", "api", "portal", "pool/cammy", "pool/ai")
//	opts: Fetch options (can be nil for defaults)
//
// Returns:
//
//	JSON response with log entries
func LogsFetch(creds *Credentials, source string, opts *LogsFetchOptions) (map[string]interface{}, error) {
	status, hdr, body, err := logsFetchRaw(creds, source, opts)
	if err != nil {
		return nil, err
	}
	if status != 200 {
		return nil, newAPIError(status, hdr, body)
	}
	var result map[string]interface{}
	if err := json.Unmarshal(body, &result); err != nil {
		return nil, fmt.Errorf("failed to parse response: %w", err)
	}
	return result, nil
}

// LogCallback is called for each log line received during streaming.
type LogCallback func(source, line string)

// logsStreamOnce opens one SSE connection; returns HTTP status (0 on network error).
// On a non-200 status our error is an *APIError carrying our API message.
func logsStreamOnce(creds *Credentials, source, grep, level, since string, callback LogCallback) (int, error) {
	lp, err := logsPath(source, true)
	if err != nil {
		return 0, err
	}
	q := logsQuery("grep", grep, "level", level, "since", since)
	// No overall timeout (stream is long-lived), but bound connect and
	// time-to-first-header so a dead portal cannot hang us forever.
	client := noRedirectClient(0)
	tr := &http.Transport{
		Proxy:                 http.ProxyFromEnvironment,
		DialContext:           (&net.Dialer{Timeout: 30 * time.Second, KeepAlive: 30 * time.Second}).DialContext,
		TLSHandshakeTimeout:   30 * time.Second,
		ResponseHeaderTimeout: 30 * time.Second,
	}
	client.Transport = tr
	defer tr.CloseIdleConnections()
	resp, err := portalGet(creds, lp, q, client)
	if err != nil {
		return 0, err
	}
	defer resp.Body.Close()
	if resp.StatusCode != 200 {
		body, _ := io.ReadAll(io.LimitReader(resp.Body, 64*1024))
		return resp.StatusCode, newAPIError(resp.StatusCode, resp.Header, body)
	}
	reader := bufio.NewReader(resp.Body)
	for {
		line, err := reader.ReadString('\n')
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

// LogsStream streams logs via Server-Sent Events from {portal}/logs/{source}/stream.
// Blocks; reconnects on drops (2s backoff doubling to 30s, since= overlap).
// Returns an *APIError on 401/403 and other 4xx responses; 429 is retried
// (bounded by MaxRateLimitRetries) honoring Retry-After.
func LogsStream(creds *Credentials, source, grep string, callback LogCallback) error {
	return LogsStreamLevel(creds, source, grep, "", callback)
}

// LogsStreamLevel is LogsStream with a minimum log level.
func LogsStreamLevel(creds *Credentials, source, grep, level string, callback LogCallback) error {
	// Validate our source up front: an invalid source would otherwise come
	// back from logsStreamOnce as status 0 and be retried forever.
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
				fmt.Fprintln(os.Stderr, "Error: --account requires a non-negative integer")
				return 1
			}
			n, err := strconv.Atoi(v)
			if err != nil || n < 0 {
				fmt.Fprintf(os.Stderr, "Error: invalid --account '%s' (expected non-negative integer)\n", v)
				return 1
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
					fmt.Fprintf(os.Stderr, "Error: invalid --account '%s' (expected non-negative integer)\n", v)
					return 1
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
	if _, err := logsPath(source, follow); err != nil {
		fmt.Fprintf(os.Stderr, "Error: %s\n", err)
		return 1
	}
	creds, err := ResolveCredentials(pk, sk, account)
	if err != nil || creds == nil || creds.PublicKey == "" {
		fmt.Fprint(os.Stderr, "Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n")
		return 1
	}
	if follow {
		fmt.Fprintf(os.Stderr, "Streaming %s logs... (Ctrl+C to stop)\n", source)
		err := LogsStreamLevel(creds, source, grep, level, func(src, l string) {
			if src != "" {
				fmt.Printf("\033[36m%-12s\033[0m %s\n", src, l)
			} else {
				fmt.Println(l)
			}
		})
		if err != nil {
			return cliErrorFrom(err, 1)
		}
		return 0
	}
	if since == "" {
		if since = readLogCursor(cursorPath); since == "" {
			since = "5m"
		}
	}
	status, hdr, body, err := logsFetchRaw(creds, source, &LogsFetchOptions{Lines: lines, Since: since, Grep: grep, Level: level})
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: Network error fetching logs: %s\n", err)
		return 1
	}
	if status != 200 {
		if hint := apiErrorHint(newAPIError(status, hdr, body)); hint != "" {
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
// Utility Functions
// ============================================================================

// SDKVersion is the version of this SDK.
const SDKVersion = "4.4.0"

// HmacSign computes an HMAC-SHA256 signature for the given message using the secret key.
// Returns the signature as a lowercase hex string.
func HmacSign(secretKey, message string) string {
	mac := hmac.New(sha256.New, []byte(secretKey))
	mac.Write([]byte(message))
	return hex.EncodeToString(mac.Sum(nil))
}

// HealthCheck checks if the API is reachable and responding.
// Returns true if healthy, false otherwise.
func HealthCheck() bool {
	client := noRedirectClient(10 * time.Second)
	resp, err := client.Get(APIBase + "/health")
	if err != nil {
		return false
	}
	defer resp.Body.Close()
	return resp.StatusCode == 200
}

// Version returns the SDK version string.
func Version() string {
	return SDKVersion
}

// lastError holds the most recent error message for thread-safe access.
var (
	lastErrorMu sync.RWMutex
	lastError   string
)

// SetLastError sets the last error message (internal use).
func SetLastError(msg string) {
	lastErrorMu.Lock()
	lastError = msg
	lastErrorMu.Unlock()
}

// LastError returns the most recent error message from the SDK.
func LastError() string {
	lastErrorMu.RLock()
	msg := lastError
	lastErrorMu.RUnlock()
	return msg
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
	fmt.Fprintf(os.Stderr, `unsandbox - Execute code securely in sandboxed containers

Usage:
  un [options] <source_file>        Execute code file
  un [options] -s LANG 'code'       Execute inline code
  un session [options]              Interactive session
  un service [options]              Manage services
  un snapshot [options]             Manage snapshots
  un key                            Check API key
  un key --buy-credit               Open portal to buy credit
  un key --rotate [--otp CODE]      Rotate API secret (sudo OTP)
  un languages [--json]             List available languages

Global Options:
  -s, --shell LANG       Language for inline code
  -e, --env KEY=VAL      Set environment variable (can repeat)
  -f, --file FILE        Add input file to /tmp/
  -F, --file-path FILE   Add input file with path preserved
  -a, --artifacts        Return compiled artifacts
  -o, --output DIR       Output directory for artifacts
  -p, --public-key KEY   API public key
  -k, --secret-key KEY   API secret key
  -n, --network MODE     Network: zerotrust (default) or semitrusted
      --os OS            Target OS: linux (default) or freebsd (execute, session, service)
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
  un languages                      List available languages
  un languages --json               List languages as JSON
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
  un image --list                 List all images
  un image --info ID              Get details
  un image --delete ID            Delete image
  un image --publish ID --source-type TYPE [--name N] [--description D]
                                  Publish image from service/snapshot

Options:
  -l, --list             List all images
  --owned                List images owned by this key
  --shared               List images shared with this key
  --public               List public images
  --info ID              Get image details
  --delete ID            Delete image
  --lock ID              Prevent deletion
  --unlock ID            Allow deletion
  --publish ID           Publish image (requires --source-type)
  --source-type TYPE     Source type: service or snapshot
  --visibility ID MODE   Set visibility (private, unlisted, public)
  --spawn ID             Spawn new service from image
  --clone ID             Clone an image
  --grant ID KEY         Grant API key access to image
  --revoke ID KEY        Revoke API key access to image
  --trusted ID           List API keys with access
  --transfer ID KEY      Transfer ownership to API key
  --name NAME            Name for spawned service or cloned image
  --description D        Description for published or cloned image
  --ports PORTS          Ports for spawned service

Examples:
  un image --list
  un image --info abc123
  un image --publish svc123 --source-type service --name myimage
  un image --spawn img123 --name myservice --ports 80,443
  un image --visibility img123 public
  un image --owned
  un image --grant img123 unsb-pk-xxxx-xxxx-xxxx-xxxx
  un image --trusted img123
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

// buildInputFiles reads files from paths and returns InputFile structs with base64-encoded content.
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

	// Execute
	result, err := makeRequest("POST", "/execute", creds, data)
	if err != nil {
		return cliErrorFrom(err, ExitAPIError)
	}

	// Poll if job is pending/running/queued or the response (HTTP 202) has no output yet
	if jobID, ok := result["job_id"].(string); ok && jobID != "" {
		_, hasStdout := result["stdout"]
		status, _ := result["status"].(string)
		if !hasStdout || status == "pending" || status == "running" || status == "queued" {
			result, err = WaitForJob(creds, jobID)
			if err != nil {
				return cliErrorFrom(err, ExitAPIError)
			}
		}
	}

	// Print output
	if stdout, ok := result["stdout"].(string); ok && stdout != "" {
		fmt.Print(stdout)
	}
	if stderr, ok := result["stderr"].(string); ok && stderr != "" {
		fmt.Fprint(os.Stderr, stderr)
	}

	// Save returned artifacts (strict filename validation, no symlinks)
	if opts.Artifacts || opts.OutputDir != "" {
		saveArtifacts(result, opts.OutputDir)
	}

	// Print summary
	fmt.Println("---")
	if exitCode, ok := result["exit_code"].(float64); ok {
		fmt.Printf("Exit code: %d\n", int(exitCode))
	}
	if execTime, ok := result["execution_time_ms"].(float64); ok {
		fmt.Printf("Execution time: %dms\n", int(execTime))
	}

	rc := 0
	if exitCode, ok := result["exit_code"].(float64); ok {
		rc = int(exitCode)
	}
	if rc == 0 {
		if status, _ := result["status"].(string); status == "failed" || status == "timeout" || status == "cancelled" {
			rc = 1
		}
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
		sessions, err := ListSessions(creds)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		formatList(sessions, []string{"session_id", "status", "shell", "created_at"})
		return ExitSuccess
	}

	// Attach to session
	if fs.attach != "" {
		session, err := GetSession(creds, fs.attach)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		// Print connection info
		fmt.Printf("Session: %s\n", fs.attach)
		if wsURL, ok := session["websocket_url"].(string); ok {
			fmt.Printf("Connect via: %s\n", wsURL)
		}
		return ExitSuccess
	}

	// Kill session
	if fs.kill != "" {
		_, err := DeleteSession(creds, fs.kill)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Session %s terminated\n", fs.kill)
		return ExitSuccess
	}

	// Freeze session
	if fs.freeze != "" {
		_, err := FreezeSession(creds, fs.freeze)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Session %s frozen\n", fs.freeze)
		return ExitSuccess
	}

	// Unfreeze session
	if fs.unfreeze != "" {
		_, err := UnfreezeSession(creds, fs.unfreeze)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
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
		_, err := BoostSession(creds, fs.boost, vcpu)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Session %s boosted to %d vCPUs\n", fs.boost, vcpu)
		return ExitSuccess
	}

	// Unboost session
	if fs.unboost != "" {
		_, err := UnboostSession(creds, fs.unboost)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Session %s unboost\n", fs.unboost)
		return ExitSuccess
	}

	// Snapshot session
	if fs.snapshot != "" {
		snapshotID, err := SessionSnapshot(creds, fs.snapshot, fs.snapshotName, fs.hot)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Snapshot created: %s\n", snapshotID)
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
	if opts.VCPU > 0 {
		sessionOpts.VCPU = opts.VCPU
	}
	sessionOpts.OS = opts.OS
	if fs.tmux {
		sessionOpts.Multiplexer = "tmux"
	} else if fs.screen {
		sessionOpts.Multiplexer = "screen"
	}
	if fs.audit {
		sessionOpts.Audit = true
	}

	session, err := CreateSession(creds, sessionOpts)
	if err != nil {
		return cliErrorFrom(err, ExitAPIError)
	}

	fmt.Printf("Session created: %v\n", session["session_id"])
	if wsURL, ok := session["websocket_url"].(string); ok {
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
		result, err := ServiceFork(creds, fs.fork, forkOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		printServiceForkResult(result, fs.fork, fs.jsonOut)
		return ExitSuccess
	}
	if fs.cron != "" {
		result, err := ServiceCronGet(creds, fs.cron)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		printServiceCronState(result, fs.cron, fs.jsonOut, false)
		return ExitSuccess
	}
	if fs.cronSet {
		result, err := ServiceCronSet(creds, fs.cronSetID, fs.cronSetSchedule, fs.cronSetCommand, fs.maxUnattended)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		printServiceCronState(result, fs.cronSetID, fs.jsonOut, true)
		return ExitSuccess
	}
	if fs.cronSync != "" {
		result, err := ServiceCronSync(creds, fs.cronSync, fs.maxUnattended)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		printServiceCronState(result, fs.cronSync, fs.jsonOut, true)
		return ExitSuccess
	}
	if fs.cronClear != "" {
		result, err := ServiceCronClear(creds, fs.cronClear)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		printServiceCronClear(result, fs.cronClear, fs.jsonOut)
		return ExitSuccess
	}

	// Handle env subcommand
	if fs.envCmd != "" {
		return runServiceEnv(creds, fs, opts)
	}

	// List services
	if fs.list {
		services, err := ListServices(creds)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		formatList(services, []string{"service_id", "name", "status", "created_at"})
		return ExitSuccess
	}

	// Get service info
	if fs.info != "" {
		service, err := GetService(creds, fs.info)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(service, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Get service logs
	if fs.logs != "" {
		logs, err := GetServiceLogs(creds, fs.logs, true)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if content, ok := logs["log"].(string); ok {
			fmt.Print(content)
		} else if content, ok := logs["logs"].(string); ok {
			fmt.Print(content)
		}
		return ExitSuccess
	}

	// Get service tail logs
	if fs.tail != "" {
		logs, err := GetServiceLogs(creds, fs.tail, false)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if content, ok := logs["log"].(string); ok {
			fmt.Print(content)
		} else if content, ok := logs["logs"].(string); ok {
			fmt.Print(content)
		}
		return ExitSuccess
	}

	// Freeze service
	if fs.freeze != "" {
		_, err := FreezeService(creds, fs.freeze)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s frozen\n", fs.freeze)
		return ExitSuccess
	}

	// Unfreeze service
	if fs.unfreeze != "" {
		_, err := UnfreezeService(creds, fs.unfreeze)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s unfrozen\n", fs.unfreeze)
		return ExitSuccess
	}

	// Set unfreeze-on-demand
	if fs.setUnfreezeOnDemand != "" {
		_, err := SetUnfreezeOnDemand(creds, fs.setUnfreezeOnDemand, fs.setUnfreezeOnDemandOn)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s unfreeze_on_demand set to %t\n", fs.setUnfreezeOnDemand, fs.setUnfreezeOnDemandOn)
		return ExitSuccess
	}

	// Enable auto-unfreeze
	if fs.autoUnfreeze != "" {
		_, err := SetUnfreezeOnDemand(creds, fs.autoUnfreeze, true)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s auto-unfreeze enabled\n", fs.autoUnfreeze)
		return ExitSuccess
	}

	// Disable auto-unfreeze
	if fs.noAutoUnfreeze != "" {
		_, err := SetUnfreezeOnDemand(creds, fs.noAutoUnfreeze, false)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s auto-unfreeze disabled\n", fs.noAutoUnfreeze)
		return ExitSuccess
	}

	// Enable show-freeze-page
	if fs.showFreezePage != "" {
		_, err := SetShowFreezePage(creds, fs.showFreezePage, true)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s show_freeze_page enabled\n", fs.showFreezePage)
		return ExitSuccess
	}

	// Disable show-freeze-page
	if fs.noShowFreezePage != "" {
		_, err := SetShowFreezePage(creds, fs.noShowFreezePage, false)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s show_freeze_page disabled\n", fs.noShowFreezePage)
		return ExitSuccess
	}

	// Destroy service
	if fs.destroy != "" {
		_, err := DeleteService(creds, fs.destroy)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s destroyed\n", fs.destroy)
		return ExitSuccess
	}

	// Lock service
	if fs.lock != "" {
		_, err := LockService(creds, fs.lock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s locked\n", fs.lock)
		return ExitSuccess
	}

	// Unlock service
	if fs.unlock != "" {
		_, err := UnlockService(creds, fs.unlock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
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
		result, err := UpdateServiceDomains(creds, fs.addDomain, "add", domains)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result, "", "  ")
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
		result, err := UpdateServiceDomains(creds, fs.removeDomain, "remove", domains)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Set custom domains (replaces all; empty string clears all)
	if fs.setDomains != "" {
		if !fs.domainsSet {
			return cliError("--domains required with --set-domains", ExitInvalidArgs)
		}
		domains := splitCSV(fs.domains)
		result, err := UpdateServiceDomains(creds, fs.setDomains, "custom_domains", domains)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Resize service
	if fs.resize != "" {
		if opts.VCPU == 0 {
			return cliError("--vcpu required for resize", ExitInvalidArgs)
		}
		_, err := UpdateService(creds, fs.resize, &ServiceUpdateOptions{VCPU: opts.VCPU})
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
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
		_, err := RedeployService(creds, fs.redeploy, bootstrap, inputFiles)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Service %s redeployed\n", fs.redeploy)
		return ExitSuccess
	}

	// Execute in service
	if fs.execute != "" && fs.executeCmd != "" {
		result, err := ExecuteInService(creds, fs.execute, fs.executeCmd)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if stdout, ok := result["stdout"].(string); ok {
			fmt.Print(stdout)
		}
		if stderr, ok := result["stderr"].(string); ok {
			fmt.Fprint(os.Stderr, stderr)
		}
		if rc := jsonExitCode(result); rc != 0 {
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
		execResult, err := ExecuteInService(creds, fs.dumpBootstrap, "cat /tmp/bootstrap.sh")
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		bootstrap, _ := execResult["stdout"].(string)
		exitCode := jsonExitCode(execResult)
		if nested, ok := execResult["result"].(map[string]interface{}); ok {
			if bootstrap == "" {
				bootstrap, _ = nested["stdout"].(string)
			}
			if _, hasTopCode := execResult["exit_code"]; !hasTopCode {
				exitCode = jsonExitCode(nested)
			}
		}
		status, _ := execResult["status"].(string)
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
		snapshotID, err := ServiceSnapshot(creds, fs.snapshot, fs.snapshotName, fs.hot)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Snapshot created: %s\n", snapshotID)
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
		if opts.VCPU > 0 {
			serviceOpts.VCPU = opts.VCPU
		}
		serviceOpts.OS = opts.OS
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

		service, err := CreateService(creds, fs.name, ports, bootstrap, serviceOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}

		serviceID, _ := service["service_id"].(string)
		if serviceID == "" {
			serviceID, _ = service["id"].(string)
		}
		fmt.Printf("Service created: %s\n", serviceID)
		if url, ok := service["url"].(string); ok {
			fmt.Printf("URL: %s\n", url)
		}
		if len(vaultEnv) > 0 {
			if serviceID == "" {
				return cliError("service created but no service id returned; cannot upload env vault", ExitAPIError)
			}
			if _, err := SetServiceEnv(creds, serviceID, vaultEnv); err != nil {
				return cliErrorFrom(err, ExitAPIError)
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

// runServiceEnv handles service env subcommands
func runServiceEnv(creds *Credentials, fs *serviceFlags, opts *CLIOptions) int {
	if fs.envID == "" {
		return cliError("service ID required for env command", ExitInvalidArgs)
	}

	switch fs.envCmd {
	case "status":
		env, err := GetServiceEnv(creds, fs.envID)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(env, "", "  ")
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
		_, err = SetServiceEnv(creds, fs.envID, env)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Println("Environment variables set")

	case "export":
		env, err := ExportServiceEnv(creds, fs.envID)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if content, ok := env["env"].(string); ok {
			fmt.Print(content)
		} else if content, ok := env["content"].(string); ok {
			fmt.Print(content)
		}

	case "delete":
		_, err := DeleteServiceEnv(creds, fs.envID, nil)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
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
		snapshots, err := ListSnapshots(creds)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		normalizeSnapshotIDs(snapshots)
		formatList(snapshots, []string{"snapshot_id", "name", "type", "created_at"})
		return ExitSuccess
	}

	// Get snapshot info
	if fs.info != "" {
		snapshot, err := GetSnapshot(creds, fs.info)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(snapshot, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Delete snapshot
	if fs.deleteID != "" {
		_, err := DeleteSnapshot(creds, fs.deleteID)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s deleted\n", fs.deleteID)
		return ExitSuccess
	}

	// Lock snapshot
	if fs.lock != "" {
		_, err := LockSnapshot(creds, fs.lock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s locked\n", fs.lock)
		return ExitSuccess
	}

	// Unlock snapshot
	if fs.unlock != "" {
		_, err := UnlockSnapshot(creds, fs.unlock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Snapshot %s unlocked\n", fs.unlock)
		return ExitSuccess
	}

	// Restore snapshot
	if fs.restore != "" {
		result, err := RestoreSnapshot(creds, fs.restore)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result, "", "  ")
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

		result, err := CloneSnapshot(creds, fs.clone, cloneType, cloneOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(result, "", "  ")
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
	info        string
	deleteID    string
	lock        string
	unlock      string
	publish     string
	sourceType  string
	visibility  string
	visMode     string
	spawn       string
	clone       string
	name        string
	ports       string
	help        bool
	filter      string
	description string
	grant       string
	revoke      string
	trusted     string
	transfer    string
	trustedKey  string
}

func parseImageFlags(args []string, fs *imageFlags) {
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
		case "--publish":
			if i+1 < len(args) {
				fs.publish = args[i+1]
				i++
			}
		case "--source-type":
			if i+1 < len(args) {
				fs.sourceType = args[i+1]
				i++
			}
		case "--visibility":
			if i+1 < len(args) {
				fs.visibility = args[i+1]
				i++
			}
			if i+1 < len(args) && !strings.HasPrefix(args[i+1], "-") {
				fs.visMode = args[i+1]
				i++
			}
		case "--spawn":
			if i+1 < len(args) {
				fs.spawn = args[i+1]
				i++
			}
		case "--clone":
			if i+1 < len(args) {
				fs.clone = args[i+1]
				i++
			}
		case "--name":
			if i+1 < len(args) {
				fs.name = args[i+1]
				i++
			}
		case "--ports":
			if i+1 < len(args) {
				fs.ports = args[i+1]
				i++
			}
		case "--owned", "--shared", "--public":
			fs.filter = strings.TrimPrefix(arg, "--")
		case "--description":
			if i+1 < len(args) {
				fs.description = args[i+1]
				i++
			}
		case "--grant", "--revoke", "--transfer":
			id := ""
			if i+1 < len(args) {
				id = args[i+1]
				i++
			}
			switch arg {
			case "--grant":
				fs.grant = id
			case "--revoke":
				fs.revoke = id
			default:
				fs.transfer = id
			}
			if i+1 < len(args) && !strings.HasPrefix(args[i+1], "-") {
				fs.trustedKey = args[i+1]
				i++
			}
		case "--trusted":
			if i+1 < len(args) {
				fs.trusted = args[i+1]
				i++
			}
		case "-h", "--help":
			fs.help = true
		}
	}
}

// imageIDFrom returns the first non-empty string value among keys in an
// image API response (our API uses image_id, id, or job_id depending on
// endpoint).
func imageIDFrom(data map[string]interface{}, keys ...string) string {
	for _, k := range keys {
		if v, ok := data[k].(string); ok && v != "" {
			return v
		}
	}
	return ""
}

func runImage(creds *Credentials, args []string, opts *CLIOptions) int {
	fs := &imageFlags{}
	parseImageFlags(args, fs)

	if fs.help {
		printImageUsage()
		return ExitSuccess
	}

	// List images (optionally filtered with --owned, --shared, --public)
	otherAction := fs.info != "" || fs.deleteID != "" || fs.lock != "" || fs.unlock != "" ||
		fs.publish != "" || fs.visibility != "" || fs.spawn != "" || fs.clone != "" ||
		fs.grant != "" || fs.revoke != "" || fs.trusted != "" || fs.transfer != ""
	if fs.list || (fs.filter != "" && !otherAction) {
		images, err := ListImages(creds, fs.filter)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		// Our API may key an image's ID as "image_id" or "id"; normalize
		// so our ID column is never blank.
		for _, img := range images {
			if img == nil {
				continue
			}
			if id := imageIDFrom(img, "image_id", "id"); id != "" {
				img["image_id"] = id
			}
		}
		formatList(images, []string{"image_id", "name", "visibility", "source_type", "created_at"})
		return ExitSuccess
	}

	// Get image info
	if fs.info != "" {
		image, err := GetImage(creds, fs.info)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		jsonOut, _ := json.MarshalIndent(image, "", "  ")
		fmt.Println(string(jsonOut))
		return ExitSuccess
	}

	// Delete image
	if fs.deleteID != "" {
		_, err := DeleteImage(creds, fs.deleteID)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s deleted\n", fs.deleteID)
		return ExitSuccess
	}

	// Lock image
	if fs.lock != "" {
		_, err := LockImage(creds, fs.lock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s locked\n", fs.lock)
		return ExitSuccess
	}

	// Unlock image
	if fs.unlock != "" {
		_, err := UnlockImage(creds, fs.unlock)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s unlocked\n", fs.unlock)
		return ExitSuccess
	}

	// Publish image
	if fs.publish != "" {
		if fs.sourceType == "" {
			return cliError("--source-type required for --publish", ExitInvalidArgs)
		}
		pubOpts := &ImagePublishOptions{}
		if fs.name != "" {
			pubOpts.Name = fs.name
		}
		if fs.description != "" {
			pubOpts.Description = fs.description
		}
		result, err := ImagePublish(creds, fs.sourceType, fs.publish, pubOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		// POST /images is async and returns job_id; fall back to id/image_id.
		fmt.Printf("Image published: %s\n", imageIDFrom(result, "job_id", "id", "image_id"))
		return ExitSuccess
	}

	// Set visibility
	if fs.visibility != "" && fs.visMode != "" {
		if fs.visMode != "private" && fs.visMode != "unlisted" && fs.visMode != "public" {
			return cliError("visibility must be private, unlisted, or public", ExitInvalidArgs)
		}
		_, err := SetImageVisibility(creds, fs.visibility, fs.visMode)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s visibility set to %s\n", fs.visibility, fs.visMode)
		return ExitSuccess
	}

	// Spawn from image
	if fs.spawn != "" {
		if fs.name == "" {
			return cliError("--name required for --spawn", ExitInvalidArgs)
		}
		spawnOpts := &SpawnFromImageOptions{
			Name: fs.name,
		}
		if fs.ports != "" {
			ports, err := parsePorts(fs.ports)
			if err != nil {
				return cliErrorFrom(err, ExitInvalidArgs)
			}
			spawnOpts.Ports = ports
		}
		result, err := SpawnFromImage(creds, fs.spawn, spawnOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		serviceID := ""
		if id, ok := result["service_id"].(string); ok {
			serviceID = id
		} else if id, ok := result["id"].(string); ok {
			serviceID = id
		}
		fmt.Printf("Service spawned: %s\n", serviceID)
		return ExitSuccess
	}

	// Clone image
	if fs.clone != "" {
		cloneOpts := &CloneImageOptions{}
		if fs.name != "" {
			cloneOpts.Name = fs.name
		}
		if fs.description != "" {
			cloneOpts.Description = fs.description
		}
		result, err := CloneImage(creds, fs.clone, cloneOpts)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image cloned: %s\n", imageIDFrom(result, "id", "image_id"))
		return ExitSuccess
	}

	// Grant image access
	if fs.grant != "" {
		if fs.trustedKey == "" {
			return cliError("--grant requires ID KEY", ExitInvalidArgs)
		}
		if _, err := GrantImageAccess(creds, fs.grant, fs.trustedKey); err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s access granted to %s\n", fs.grant, fs.trustedKey)
		return ExitSuccess
	}

	// Revoke image access
	if fs.revoke != "" {
		if fs.trustedKey == "" {
			return cliError("--revoke requires ID KEY", ExitInvalidArgs)
		}
		if _, err := RevokeImageAccess(creds, fs.revoke, fs.trustedKey); err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s access revoked from %s\n", fs.revoke, fs.trustedKey)
		return ExitSuccess
	}

	// List trusted API keys
	if fs.trusted != "" {
		keys, err := ListImageTrusted(creds, fs.trusted)
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		if len(keys) == 0 {
			fmt.Println("No trusted API keys.")
		}
		for _, k := range keys {
			if v, ok := k["api_key"].(string); ok && v != "" {
				fmt.Println(v)
			} else if v, ok := k["trusted_api_key"].(string); ok && v != "" {
				fmt.Println(v)
			} else {
				out, _ := json.Marshal(k)
				fmt.Println(string(out))
			}
		}
		return ExitSuccess
	}

	// Transfer image ownership
	if fs.transfer != "" {
		if fs.trustedKey == "" {
			return cliError("--transfer requires ID KEY", ExitInvalidArgs)
		}
		if _, err := TransferImage(creds, fs.transfer, fs.trustedKey); err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		fmt.Printf("Image %s transferred to %s\n", fs.transfer, fs.trustedKey)
		return ExitSuccess
	}

	printImageUsage()
	return ExitInvalidArgs
}

// safeBrowserURL reports whether u is an http(s) URL with no whitespace or
// control characters, so it is safe to hand to an OS browser launcher.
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
	fmt.Println("Opening buy credit page in browser...")
	fmt.Printf("If browser doesn't open, visit: %s\n", link)
	if !safeBrowserURL(link) {
		fmt.Fprintln(os.Stderr, "Error: refusing to open unsafe URL")
		return ExitGeneralError
	}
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
	_ = cmd.Run()
	return ExitSuccess
}

// runKey handles the key command (CLI_SPEC.md "`un key` output").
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

// credentialsCsvPath returns the accounts.csv the credentials came from, or ""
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

// rewriteAccountsCsv replaces the secret on the line whose first field is publicKey.
// Every other line, field, comment and the order stay as they are. Temp file (0600) + rename.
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
// (a character device other than the null device).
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
		req.Header.Set("User-Agent", "un-go/2.0")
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
		// Refuse to follow a symlink planted at our challenge path.
		if fi, lerr := os.Lstat(challengeFile); lerr == nil && fi.Mode()&os.ModeSymlink != 0 {
			return cliError("refusing to read challenge file: "+challengeFile+" is a symlink", ExitInvalidArgs)
		}
		raw, err := readPrivateNoFollow(challengeFile)
		if err != nil {
			return cliError("no rotation in progress; run: un key --rotate", ExitInvalidArgs)
		}
		status, data, respHeader, err = post(strings.TrimSpace(otpFlag), strings.TrimSpace(string(raw)))
		if err != nil {
			return cliErrorFrom(err, ExitAPIError)
		}
		// Keep the challenge on 400/401/403/429/5xx so the user can retry; only
		// drop it on success or when the server says it is gone (404/410).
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

	languages, err := GetLanguages(creds)
	if err != nil {
		return cliErrorFrom(err, ExitAPIError)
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

// osEmptyValue marks "--os ”", an explicitly empty value (fails NormalizeOS).
const osEmptyValue = "\x00empty"

// NormalizeOS validates a target OS name case-insensitively and returns its
// canonical form: "" (not given, field omitted), "linux" or "freebsd".
func NormalizeOS(v string) (string, error) {
	if v == "" {
		return "", nil
	}
	if v == osMissingValue {
		return "", fmt.Errorf("--os requires a value: linux or freebsd")
	}
	if v == osEmptyValue {
		return "", fmt.Errorf("invalid --os '' (expected linux or freebsd)")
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
			if i+1 < len(args) {
				opts.OS = args[i+1]
				if opts.OS == "" {
					opts.OS = osEmptyValue
				}
				i++
			} else {
				opts.OS = osMissingValue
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

	// Handle subcommand help before credential resolution so `--help` never
	// requires credentials or touches the API.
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
	creds, err := ResolveCredentials(opts.PublicKey, opts.SecretKey, opts.AccountIndex)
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
