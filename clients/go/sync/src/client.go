// Client provides a struct-based API around the function-based SDK.
// Designed for consumers like orchestra that prefer method receivers
// and context-aware patterns.
package un

import (
	"context"
	"fmt"
)

// Client wraps resolved credentials for method-based API access.
type Client struct {
	Creds *Credentials
}

// NewClient creates a client from explicit credentials.
func NewClient(publicKey, secretKey string) *Client {
	return &Client{Creds: &Credentials{PublicKey: publicKey, SecretKey: secretKey}}
}

// NewClientFromEnv resolves credentials from the 4-tier priority system.
func NewClientFromEnv() (*Client, error) {
	creds, err := ResolveCredentials("", "", -1)
	if err != nil {
		return nil, err
	}
	return &Client{Creds: creds}, nil
}

// ExecuteResult holds typed execution output.
type ExecuteResult struct {
	JobID  string
	Status string
	Output string
	Error  string
	Raw    map[string]interface{}
}

func toExecuteResult(raw map[string]interface{}) *ExecuteResult {
	r := &ExecuteResult{Raw: raw}
	if v, ok := raw["job_id"].(string); ok {
		r.JobID = v
	}
	if v, ok := raw["status"].(string); ok {
		r.Status = v
	}
	// unsandbox API returns stdout/stderr, not output/error
	if v, ok := raw["output"].(string); ok {
		r.Output = v
	}
	if v, ok := raw["stdout"].(string); ok && r.Output == "" {
		r.Output = v
	}
	if v, ok := raw["error"].(string); ok {
		r.Error = v
	}
	if v, ok := raw["stderr"].(string); ok && r.Error == "" {
		r.Error = v
	}
	return r
}

// Execute runs code synchronously (blocks until completion).
func (c *Client) Execute(ctx context.Context, language, code string) (*ExecuteResult, error) {
	return c.ExecuteWithOpts(ctx, language, code, "")
}

// ExecuteWithOpts runs code with optional network mode.
func (c *Client) ExecuteWithOpts(ctx context.Context, language, code, networkMode string) (*ExecuteResult, error) {
	// Use the low-level makeRequestContext to support network_mode and ctx cancellation
	data := map[string]interface{}{
		"language": language,
		"code":     code,
	}
	if networkMode != "" {
		data["network_mode"] = networkMode
	}

	resp, err := makeRequestContext(ctx, "POST", "/execute", c.Creds, data)
	if err != nil {
		return nil, err
	}

	result := toExecuteResult(resp)

	// Poll only if the server explicitly returned an in-progress async job status
	if result.JobID != "" && (result.Status == "pending" || result.Status == "running" || result.Status == "queued" ||
		(result.Stdout == "" && result.Status != "completed" && result.Status != "failed" && result.Status != "timeout" && result.Status != "cancelled")) {
		polled, err := WaitForJobContext(ctx, c.Creds, result.JobID)
		if err != nil {
			return nil, err
		}
		return toExecuteResult(polled), nil
	}

	return result, nil
}

// WaitForJobResult polls a job until completion.
func (c *Client) WaitForJobResult(ctx context.Context, jobID string) (*ExecuteResult, error) {
	raw, err := WaitForJobContext(ctx, c.Creds, jobID)
	if err != nil {
		return nil, err
	}
	return toExecuteResult(raw), nil
}

// SessionResult holds typed session info.
type SessionResult struct {
	ID     string
	Status string
	Raw    map[string]interface{}
}

// CreateSession creates a new execution session.
func (c *Client) CreateSession(ctx context.Context, language, networkMode string) (*SessionResult, error) {
	data := make(map[string]interface{})
	if language != "" {
		data["shell"] = language
	}
	if networkMode != "" {
		data["network_mode"] = networkMode
	}

	raw, err := makeRequestContext(ctx, "POST", "/sessions", c.Creds, data)
	if err != nil {
		return nil, err
	}

	s := &SessionResult{Raw: raw}
	if v, ok := raw["session_id"].(string); ok {
		s.ID = v
	}
	if v, ok := raw["id"].(string); ok && s.ID == "" {
		s.ID = v
	}
	if v, ok := raw["status"].(string); ok {
		s.Status = v
	}
	return s, nil
}

// ShellExec runs a command in an existing session.
func (c *Client) ShellExec(ctx context.Context, sessionID, command string) (*ExecuteResult, error) {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return nil, err
	}
	data := map[string]interface{}{
		"language": "bash",
		"code":     command,
	}
	raw, err := makeRequestContext(ctx, "POST", fmt.Sprintf("/sessions/%s/execute", id), c.Creds, data)
	if err != nil {
		return nil, err
	}

	result := toExecuteResult(raw)

	// Poll only if async
	if result.JobID != "" && (result.Status == "pending" || result.Status == "running" || result.Status == "queued" ||
		(result.Stdout == "" && result.Status != "completed" && result.Status != "failed" && result.Status != "timeout" && result.Status != "cancelled")) {
		polled, err := WaitForJobContext(ctx, c.Creds, result.JobID)
		if err != nil {
			return nil, err
		}
		return toExecuteResult(polled), nil
	}

	return result, nil
}

// DestroySession deletes a session.
func (c *Client) DestroySession(ctx context.Context, sessionID string) error {
	id, err := validatePathSegment(sessionID, "sessionID")
	if err != nil {
		return err
	}
	_, err = makeRequestContext(ctx, "DELETE", fmt.Sprintf("/sessions/%s", id), c.Creds, nil)
	return err
}

// Sessions returns all active sessions.
func (c *Client) Sessions(ctx context.Context) ([]map[string]interface{}, error) {
	response, err := makeRequestContext(ctx, "GET", "/sessions", c.Creds, nil)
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

// Services returns all services.
func (c *Client) Services(ctx context.Context) ([]map[string]interface{}, error) {
	response, err := makeRequestContext(ctx, "GET", "/services", c.Creds, nil)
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

// ServiceLogs retrieves logs for a service.
func (c *Client) ServiceLogs(ctx context.Context, serviceID string) (string, error) {
	id, err := validatePathSegment(serviceID, "serviceID")
	if err != nil {
		return "", err
	}
	raw, err := makeRequestContext(ctx, "GET", fmt.Sprintf("/services/%s/logs", id), c.Creds, nil)
	if err != nil {
		return "", err
	}
	if v, ok := raw["log"].(string); ok {
		return v, nil
	}
	if v, ok := raw["logs"].(string); ok {
		return v, nil
	}
	return "", nil
}

// CheckKeys verifies credentials are valid and returns key info.
func (c *Client) CheckKeys(ctx context.Context) (map[string]interface{}, error) {
	return makeRequestContext(ctx, "POST", "/keys/validate", c.Creds, nil)
}

// InjectDirectory uploads a local directory to a session as a tarball.
// This is a higher-level operation that creates a tar.gz, base64-chunks it,
// and streams it into the session via shell commands.
func (c *Client) InjectDirectory(ctx context.Context, sessionID, localDir, remoteDir string) error {
	if ctx != nil && ctx.Err() != nil {
		return ctx.Err()
	}
	return fmt.Errorf("InjectDirectory not implemented in SDK client; use orchestra's upload package")
}
