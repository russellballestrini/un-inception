# Unsandbox SDK Clients

Multi-language SDK implementations for the Unsandbox API.

**Each SDK is BOTH a library AND a CLI tool** - see [CLI_SPEC.md](CLI_SPEC.md) for the full CLI specification.

```bash
# Library usage
python -c "from un import execute_code; print(execute_code('python', 'print(1)'))"

# CLI usage (identical across all 44 languages)
python un.py script.py
python un.py -s bash 'echo hello'
python un.py session --tmux
python un.py service --list
```

## Directory Structure

Our API executes **44 languages** (`GET /languages`). Every language with a client
has its source under `clients/<lang>/sync/src/`; eight languages also ship an async
variant under `clients/<lang>/async/src/`. See our root [README.md](../README.md)
for API ids per language.

```
clients/
├── c/src/un.c, un.h                    # Reference implementation (CLI + library)
├── python/      sync/src/un.py         async/src/un_async.py        # requests / aiohttp
├── javascript/  sync/src/un.js         async/src/un_async.js        # https / fetch
├── go/          sync/src/un.go         async/src/un_async.go        # net/http / goroutines
├── java/        sync/src/Un.java       async/src/UnsandboxAsync.java  # HttpURLConnection / CompletableFuture
├── ruby/        sync/src/un.rb         async/src/un_async.rb        # net/http / Future
├── rust/        sync/src/lib.rs        async/src/lib.rs             # reqwest blocking / tokio
├── php/         sync/src/un.php        async/src/UnsandboxAsync.php # cURL / Guzzle promises
├── dotnet/      sync/src/Un.cs         async/src/Un.cs              # .NET (API id: dotnet)
├── typescript/  sync/src/un.ts
├── awk/ bash/ clojure/ cobol/ cpp/ crystal/ csharp/ d/ dart/ elixir/
├── erlang/ forth/ fortran/ fsharp/ groovy/ haskell/ julia/ kotlin/
├── lisp/ lua/ nim/ objective-c/ ocaml/ perl/ powershell/ prolog/ r/
├── raku/ scheme/ swift/ tcl/ v/ zig/   # sync/src/un.<ext> each
├── scala/                              # placeholder only (no source yet)
└── CLI_SPEC.md                         # CLI specification every client follows
```

Two API languages are execution targets without a dedicated client: `deno`
(`*.deno.ts`) and `lumbda`. Swift has a client (`clients/swift`) but is not one
of our 44 API languages.

## API Functions

Our library-grade SDKs (C, Python, JavaScript, Go, Java, Ruby, Rust, PHP) expose
our Unsandbox API as functions; every client exposes it through our CLI described
in [CLI_SPEC.md](CLI_SPEC.md). Names below are our Python spellings; other
languages use their own casing.

### Execute & Jobs (6 functions)
| Function | Description | Endpoint |
|----------|-------------|----------|
| `execute_code` | Execute code synchronously | POST /execute |
| `execute_async` | Execute code, return job ID | POST /execute (async mode) |
| `get_job` | Get job status | GET /jobs/{id} |
| `wait_for_job` | Poll until completion | GET /jobs/{id} (polling) |
| `cancel_job` | Cancel running job | DELETE /jobs/{id} |
| `list_jobs` | List all jobs | GET /jobs |

### Sessions (9 functions)
| Function | Description | Endpoint |
|----------|-------------|----------|
| `list_sessions` | List all sessions | GET /sessions |
| `get_session` | Get session details | GET /sessions/{id} |
| `create_session` | Create interactive session | POST /sessions |
| `delete_session` | Terminate session | DELETE /sessions/{id} |
| `freeze_session` | Pause session | POST /sessions/{id}/freeze |
| `unfreeze_session` | Resume session | POST /sessions/{id}/unfreeze |
| `boost_session` | Add vCPUs | POST /sessions/{id}/boost |
| `unboost_session` | Remove boost | POST /sessions/{id}/unboost |
| `shell_session` | Execute shell command | POST /sessions/{id}/shell |

### Services (16 functions)
| Function | Description | Endpoint |
|----------|-------------|----------|
| `list_services` | List all services | GET /services |
| `create_service` | Create persistent service | POST /services |
| `get_service` | Get service details | GET /services/{id} |
| `update_service` | Update/resize service | PATCH /services/{id} |
| `delete_service` | Destroy service | DELETE /services/{id} |
| `freeze_service` | Pause service | POST /services/{id}/freeze |
| `unfreeze_service` | Resume service | POST /services/{id}/unfreeze |
| `lock_service` | Prevent deletion | POST /services/{id}/lock |
| `unlock_service` | Allow deletion | POST /services/{id}/unlock |
| `get_service_logs` | Get bootstrap logs | GET /services/{id}/logs |
| `get_service_env` | Get env vault status | GET /services/{id}/env |
| `set_service_env` | Set environment vars | PUT /services/{id}/env |
| `delete_service_env` | Delete env vars | DELETE /services/{id}/env |
| `export_service_env` | Export decrypted env | POST /services/{id}/env/export |
| `redeploy_service` | Re-run bootstrap | POST /services/{id}/redeploy |
| `execute_in_service` | Run command in service | POST /services/{id}/execute |

### Snapshots (8 functions)
| Function | Description | Endpoint |
|----------|-------------|----------|
| `list_snapshots` | List all snapshots | GET /snapshots |
| `get_snapshot` | Get snapshot details | GET /snapshots/{id} |
| `delete_snapshot` | Delete snapshot | DELETE /snapshots/{id} |
| `session_snapshot` | Snapshot a session | POST /sessions/{id}/snapshot |
| `service_snapshot` | Snapshot a service | POST /services/{id}/snapshot |
| `restore_snapshot` | Restore from snapshot | POST /snapshots/{id}/restore |
| `lock_snapshot` | Prevent deletion | POST /snapshots/{id}/lock |
| `unlock_snapshot` | Allow deletion | POST /snapshots/{id}/unlock |
| `clone_snapshot` | Clone snapshot | POST /snapshots/{id}/clone |

### Images (13 functions)

Container images are portable LXD images published from a service or snapshot.
They survive service deletion and can be shared, transferred or spawned into new
services. CLI: `un image --list|--info|--delete|--lock|--unlock|--publish|--visibility|--spawn|--clone`.

| Function | Description | Endpoint |
|----------|-------------|----------|
| `list_images` | List owned, shared and public images | GET /images (or /images/{filter}) |
| `get_image` | Get image details | GET /images/{id} |
| `image_publish` | Publish image from a service or snapshot | POST /images |
| `delete_image` | Delete image | DELETE /images/{id} |
| `lock_image` | Prevent deletion | POST /images/{id}/lock |
| `unlock_image` | Allow deletion | POST /images/{id}/unlock |
| `set_image_visibility` | Set private / unlisted / public | POST /images/{id}/visibility |
| `grant_image_access` | Share with another API key | POST /images/{id}/grant |
| `revoke_image_access` | Revoke shared access | POST /images/{id}/revoke |
| `list_image_trusted` | List keys with access | GET /images/{id}/trusted |
| `transfer_image` | Transfer ownership | POST /images/{id}/transfer |
| `spawn_from_image` | Create a service from an image | POST /images/{id}/spawn |
| `clone_image` | Clone image | POST /images/{id}/clone |

### Utilities (3 functions)
| Function | Description | Endpoint |
|----------|-------------|----------|
| `get_languages` | Get supported languages | GET /languages (cached 1hr) |
| `detect_language` | Detect from filename | Local (no API call) |
| `validate_keys` | Validate API credentials | POST /keys/validate |

## Authentication

### 4-Tier Credential Resolution

All SDKs resolve credentials in this priority order:

1. **Function arguments** (highest priority)
   ```python
   result = execute_code("python", code, public_key="pk-xxx", secret_key="sk-xxx")
   ```

2. **Environment variables**
   ```bash
   export UNSANDBOX_PUBLIC_KEY="unsb-pk-xxxx"
   export UNSANDBOX_SECRET_KEY="unsb-sk-xxxx"
   ```

3. **Home directory config**
   ```
   ~/.unsandbox/accounts.csv
   Format: public_key,secret_key (one per line)
   ```

4. **Local directory config**
   ```
   ./accounts.csv
   Format: public_key,secret_key (one per line)
   ```

### HMAC-SHA256 Request Signing

Every API request includes:

```
Authorization: Bearer <public_key>
X-Timestamp: <unix_seconds>
X-Signature: HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
```

Example signature message:
```
1704067200:POST:/execute:{"language":"python","code":"print(1)"}
```

## Caching

### Languages Cache

All SDKs cache the `/languages` response:
- **Location**: `~/.unsandbox/languages.json`
- **TTL**: 1 hour (3600 seconds)
- **Behavior**: Check cache freshness before API call

## Line Count Comparison

### Why un.c is 15,203 lines vs Python's 4,593 lines

Every SDK is BOTH a library AND a CLI (see [CLI_SPEC.md](CLI_SPEC.md)), so both counts include a full CLI. Our C reference implementation is larger because it also carries infrastructure that high-level languages get from standard libraries:

| Component | un.c | Python (`un.py`) |
|-----------|------|------------------|
| **API functions** | Hand-written | Hand-written |
| **CLI (argument parsing, help, output)** | Hand-written | Hand-written (`argparse`) |
| **HTTP client** | libcurl glue + response buffers | `requests` library |
| **JSON parsing/building** | Hand-written | `json` module |
| **HMAC-SHA256** | OpenSSL glue | `hmac` / `hashlib` modules |
| **WebSocket sessions** | libwebsockets glue | Library-provided |
| **Memory management** | Manual `malloc`/`free`, secret wiping | Garbage collected |
| **Total (lines)** | **15,203** | **4,593** |

### What Python Gets "For Free"

```python
import requests      # Replaces our libcurl glue
import json          # Replaces hand-written JSON parsing
import hmac          # Replaces our OpenSSL HMAC glue
import hashlib       # Replaces SHA-256 plumbing
```

### Feature Parity

Despite our line count difference, every SDK implements:
- ✅ Our API surface: execute, jobs, sessions, services, snapshots, images
- ✅ Full CLI matching [CLI_SPEC.md](CLI_SPEC.md)
- ✅ 4-tier credential resolution
- ✅ HMAC-SHA256 request signing (secret never on a command line)
- ✅ 1-hour languages caching
- ✅ Exponential backoff polling
- ✅ Proper error handling

## SDK Size Summary

| Language | Sync | Async | Total | Notes |
|----------|------|-------|-------|-------|
| Python | 4,593 | 4,653 | 9,246 | requests/aiohttp |
| JavaScript | 4,254 | 3,210 | 7,464 | https/fetch |
| Go | 4,776 | 3,802 | 8,578 | net/http + goroutines |
| Java | 5,295 | 3,443 | 8,738 | HttpURLConnection |
| Ruby | 4,116 | 3,036 | 7,152 | net/http + Future |
| Rust | 5,856 | 4,038 | 9,894 | reqwest + tokio (sync = lib.rs + main.rs) |
| PHP | 4,751 | 3,136 | 7,887 | cURL + Guzzle |
| **Total** | | | **58,959** | |

Reference: `un.c` = 15,203 lines (CLI + library). Counts measured 2026-12-06 with `wc -l`.

## Usage Examples

### Python (Sync)

```python
from un import execute_code, list_services, list_images

# Execute code
result = execute_code("python", 'print("Hello, World!")')
print(result["stdout"])

# List services
services = list_services()
for svc in services:
    print(f"{svc['name']}: {svc['status']}")

# List container images (owned + shared + public)
for img in list_images().get("images", []):
    print(img["id"], img.get("name"))
```

### Python (Async)

```python
import asyncio
from un_async import execute_code, list_services

async def main():
    result = await execute_code("python", 'print("Hello!")')
    print(result["stdout"])

asyncio.run(main())
```

### JavaScript (Sync)

```javascript
const un = require('./un');

const result = un.executeCode("javascript", 'console.log("Hello!")');
console.log(result.stdout);
```

### Go

```go
import "un"

func main() {
    creds, _ := un.ResolveCredentials("", "")
    result, _ := un.ExecuteCode(creds, "python", `print("Hello")`)
    fmt.Println(result.Stdout)
}
```

### Rust

```rust
use un::{execute_code, resolve_credentials};

fn main() -> Result<()> {
    let creds = resolve_credentials(None, None)?;
    let result = execute_code("python", r#"print("Hello")"#, &creds)?;
    println!("{}", result.output);
    Ok(())
}
```

## Error Handling

All SDKs define these error types:

| Error | Description |
|-------|-------------|
| `CredentialsError` | No credentials found or invalid |
| `APIError` | API returned error response |
| `TimeoutError` | Job polling exceeded timeout |
| `NetworkError` | Connection failed |

## Contributing

When adding new API endpoints:

1. Update our C reference (`clients/c/src/un.c`) and every client under `clients/`
   (sync for all languages, plus async for python, javascript, go, java, ruby,
   rust, php and dotnet), keeping [CLI_SPEC.md](CLI_SPEC.md) in sync
2. Follow existing patterns for authentication and error handling
3. Add proper documentation (docstrings/comments)
4. Test with the SDK test framework

## License

PUBLIC DOMAIN - No license, no warranty.

Part of the permacomputer project: https://permacomputer.com
