#!/usr/bin/env elixir
# This is free software for the public good of a permacomputer hosted at
# permacomputer.com, an always-on computer by the people, for the people.
# One which is durable, easy to repair, & distributed like tap water
# for machine learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around
# four values:
#
#   TRUTH      First principles, math & science, open source code freely distributed
#   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE       Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.

# un.ex - Unsandbox CLI client in Elixir
#
# Full-featured CLI matching un.py capabilities:
# - Execute code with env vars, input files, artifacts
# - Interactive sessions with shell/REPL support
# - Persistent services with domains and ports
#
# Usage:
#   chmod +x un.ex
#   export UNSANDBOX_API_KEY="your_key_here"
#   ./un.ex [options] <source_file>
#   ./un.ex session [options]
#   ./un.ex service [options]
#
# Uses curl for HTTP (no external dependencies)

defmodule Un do
  defmodule APIError do
    @moduledoc """
    Raised when our API answers HTTP 402 (payment / credit required), a 403
    whose body says credit is required, or 429 (rate limited). `url` is a
    top-up link when our API supplies one;
    `retry_after` is seconds to wait (429 only) when known.
    """
    defexception [:status, :message, :url, :retry_after, :body]
  end

  @moduledoc """
  unsandbox.com Elixir SDK - Full API with execution, sessions, services, snapshots, and images.

  ## Library Usage

      # Execute code synchronously
      result = Un.execute("python", "print(42)")
      IO.puts(result.stdout)

      # List sessions
      sessions = Un.session_list()

      # Create a service
      service_id = Un.service_create("myapp", ports: "8080")

  ## Authentication

  Credentials are loaded in priority order:
  1. Function arguments (public_key, secret_key)
  2. --account N -> accounts.csv row N (bypasses env vars)
  3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
  4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
  5. ./accounts.csv row 0
  """

  @blue "\e[34m"
  @red "\e[31m"
  @green "\e[32m"
  @yellow "\e[33m"
  @reset "\e[0m"

  @languages_cache_ttl 3600
  @version "4.4.0"

  # ============================================================================
  # Types
  # ============================================================================

  @type result :: %{
    success: boolean(),
    stdout: String.t(),
    stderr: String.t(),
    exit_code: integer(),
    job_id: String.t() | nil,
    language: String.t() | nil,
    execution_time: float() | nil
  }

  @type job :: %{
    id: String.t(),
    status: String.t(),
    language: String.t() | nil,
    created_at: integer() | nil,
    completed_at: integer() | nil
  }

  @type session :: %{
    id: String.t(),
    status: String.t(),
    container_name: String.t() | nil,
    network_mode: String.t() | nil,
    vcpu: integer() | nil,
    created_at: integer() | nil
  }

  @type service :: %{
    id: String.t(),
    name: String.t(),
    status: String.t(),
    ports: String.t() | nil,
    domains: String.t() | nil,
    vcpu: integer() | nil,
    locked: boolean(),
    unfreeze_on_demand: boolean(),
    created_at: integer() | nil
  }

  @type snapshot :: %{
    id: String.t(),
    name: String.t() | nil,
    type: String.t(),
    source_id: String.t(),
    hot: boolean(),
    locked: boolean(),
    created_at: integer() | nil,
    size_bytes: integer() | nil
  }

  @type image :: %{
    id: String.t(),
    name: String.t() | nil,
    description: String.t() | nil,
    visibility: String.t(),
    source_type: String.t(),
    source_id: String.t(),
    locked: boolean(),
    created_at: integer() | nil,
    size_bytes: integer() | nil
  }

  @type key_info :: %{
    valid: boolean(),
    tier: String.t() | nil,
    rate_limit_per_minute: integer() | nil,
    concurrency_limit: integer() | nil,
    expires_at: integer() | nil
  }

  @ext_map %{
    ".py" => "python", ".js" => "javascript", ".mjs" => "javascript", ".cjs" => "javascript",
    ".ts" => "typescript", ".rb" => "ruby", ".php" => "php", ".pl" => "perl",
    ".pm" => "perl", ".raku" => "raku", ".rakumod" => "raku", ".p6" => "raku",
    ".pl6" => "raku", ".sh" => "bash", ".bash" => "bash", ".r" => "r",
    ".R" => "r", ".lua" => "lua", ".go" => "go", ".rs" => "rust",
    ".c" => "c", ".cpp" => "cpp", ".cc" => "cpp", ".cxx" => "cpp",
    ".java" => "java", ".kt" => "kotlin", ".kts" => "kotlin", ".m" => "objc",
    ".cs" => "csharp", ".fs" => "fsharp", ".fsx" => "fsharp", ".hs" => "haskell",
    ".ml" => "ocaml", ".clj" => "clojure", ".scm" => "scheme", ".ss" => "scheme",
    ".erl" => "erlang", ".ex" => "elixir", ".exs" => "elixir", ".jl" => "julia",
    ".d" => "d", ".nim" => "nim", ".zig" => "zig", ".v" => "v",
    ".cr" => "crystal", ".dart" => "dart", ".groovy" => "groovy", ".f" => "fortran",
    ".f90" => "fortran", ".f95" => "fortran", ".f03" => "fortran", ".f08" => "fortran",
    ".lisp" => "commonlisp", ".cl" => "commonlisp", ".lsp" => "lumbda", ".cob" => "cobol",
    ".cbl" => "cobol", ".tcl" => "tcl", ".awk" => "awk", ".pro" => "prolog",
    ".p" => "prolog", ".4th" => "forth", ".forth" => "forth", ".fth" => "forth",
    ".ps1" => "powershell"
  }

  # ============================================================================
  # Utility Functions
  # ============================================================================

  @doc """
  Return the SDK version.
  """
  @spec version() :: String.t()
  def version, do: @version

  # Seconds before a non-streaming curl call gives up (curl --max-time).
  @curl_max_time "120"

  @doc """
  Check API health.

  Returns true if API is healthy, false otherwise.
  """
  @spec health_check() :: boolean()
  def health_check do
    try do
      {output, 0} = System.cmd("curl", ["-s", "--max-time", @curl_max_time, "-o", "/dev/null", "-w", "%{http_code}", "#{api_base()}/health"])
      String.trim(output) == "200"
    rescue
      _ -> false
    end
  end

  @doc """
  Generate HMAC-SHA256 signature for a message.
  """
  @spec hmac_sign(String.t(), String.t()) :: String.t()
  def hmac_sign(secret_key, message) do
    hmac_sha256(secret_key, message)
  end

  @doc """
  Detect language from filename extension.
  """
  @spec detect_language(String.t()) :: String.t() | nil
  def detect_language(filename) do
    compound_language(filename, true) ||
      Map.get(@ext_map, Path.extname(filename) |> String.downcase())
  end

  # Compound suffixes (".deno.ts", ".dotnet.cs") are checked before our single
  # extension, and need a stem: "x.deno.ts" is deno, ".deno.ts" alone is not.
  @compound_ext [{".deno.ts", "deno"}, {".dotnet.cs", "dotnet"}]

  defp compound_language(filename, ignore_case) do
    base = Path.basename(filename)
    base = if ignore_case, do: String.downcase(base), else: base

    Enum.find_value(@compound_ext, fn {suffix, lang} ->
      if byte_size(base) > byte_size(suffix) and String.ends_with?(base, suffix), do: lang
    end)
  end

  # ============================================================================
  # Execution Functions (8)
  # ============================================================================

  @doc """
  Execute code synchronously.

  ## Options
    * `:network` - Network mode ("zerotrust" or "semitrusted")
    * `:vcpu` - Number of vCPUs (1-8)
    * `:ttl` - Time to live in seconds
    * `:env` - Environment variables as keyword list
    * `:input_files` - List of file paths to include
    * `:return_artifacts` - Return compiled artifacts
    * `:os` - Target OS, "linux" or "freebsd" (omitted = API default, linux)
    * `:public_key` - API public key (optional)
    * `:secret_key` - API secret key (optional)

  ## Examples

      result = Un.execute("python", "print('Hello World')")
      IO.puts(result.stdout)

  """
  @spec execute(String.t(), String.t(), keyword()) :: result()
  def execute(language, code, opts \\ []) do
    json = build_execute_json_full(language, code, opts)
    response = api_post("/execute", json, opts)
    parse_result(response)
  end

  @doc """
  Execute code asynchronously, returning a job ID.
  """
  @spec execute_async(String.t(), String.t(), keyword()) :: String.t() | nil
  def execute_async(language, code, opts \\ []) do
    json = build_execute_json_full(language, code, opts)
    response = api_post("/execute/async", json, opts)
    extract_json_value(response, "job_id")
  end

  @doc """
  Wait for a job to complete and return the result.
  """
  @spec wait_job(String.t(), keyword()) :: result()
  def wait_job(job_id, opts \\ []) do
    poll_delays = [300, 450, 700, 900, 650, 1600, 2000]
    max_polls = Keyword.get(opts, :max_polls, 100)
    do_wait_job(job_id, poll_delays, 0, max_polls, opts)
  end

  defp do_wait_job(job_id, _poll_delays, poll_count, max_polls, _opts) when poll_count >= max_polls do
    %{success: false, stdout: "", stderr: "Max polls exceeded", exit_code: 1, job_id: job_id, language: nil, execution_time: nil,
      poll_exhausted: true}
  end

  defp do_wait_job(job_id, poll_delays, poll_count, max_polls, opts) do
    delay_idx = min(poll_count, length(poll_delays) - 1)
    delay = Enum.at(poll_delays, delay_idx)
    Process.sleep(delay)

    job = get_job(job_id, opts)
    case job.status do
      status when status in ["completed", "failed", "timeout", "cancelled"] ->
        response = api_get("/jobs/#{validate_resource_id!(job_id)}", opts)
        result = Map.put(parse_result(response), :status, status)

        # failed / timeout / cancelled is never a success, whatever exit_code says
        if status == "completed" do
          result
        else
          %{result | success: false, exit_code: if(result.exit_code == 0, do: 1, else: result.exit_code)}
        end
      _ ->
        do_wait_job(job_id, poll_delays, poll_count + 1, max_polls, opts)
    end
  end

  @doc """
  Get job status and details.
  """
  @spec get_job(String.t(), keyword()) :: job()
  def get_job(job_id, opts \\ []) do
    response = api_get("/jobs/#{validate_resource_id!(job_id)}", opts)
    %{
      id: job_id,
      status: extract_json_value(response, "status") || "unknown",
      language: extract_json_value(response, "language"),
      created_at: extract_json_int(response, "created_at"),
      completed_at: extract_json_int(response, "completed_at")
    }
  end

  @doc """
  Cancel a running job.
  """
  @spec cancel_job(String.t(), keyword()) :: boolean()
  def cancel_job(job_id, opts \\ []) do
    response = api_delete("/jobs/#{validate_resource_id!(job_id)}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  List all active jobs.
  """
  @spec list_jobs(keyword()) :: String.t()
  def list_jobs(opts \\ []) do
    api_get("/jobs", opts)
  end

  @doc """
  Get list of supported languages.
  """
  @spec get_languages(keyword()) :: [String.t()]
  def get_languages(opts \\ []) do
    case load_languages_cache() do
      nil ->
        response = api_get("/languages", opts)
        langs = extract_json_array(response, "languages")
        save_languages_cache(langs)
        langs
      cached ->
        cached
    end
  end

  # ============================================================================
  # Session Functions (9)
  # ============================================================================

  @doc """
  List all sessions.
  """
  @spec session_list(keyword()) :: String.t()
  def session_list(opts \\ []), do: api_get("/sessions", opts)

  @doc """
  Get session details.
  """
  @spec session_get(String.t(), keyword()) :: session()
  def session_get(session_id, opts \\ []) do
    response = api_get("/sessions/#{validate_resource_id!(session_id)}", opts)
    %{
      id: session_id,
      status: extract_json_value(response, "status") || "unknown",
      container_name: extract_json_value(response, "container_name"),
      network_mode: extract_json_value(response, "network_mode"),
      vcpu: extract_json_int(response, "vcpu"),
      created_at: extract_json_int(response, "created_at")
    }
  end

  @doc """
  Create a new session.

  ## Options
    * `:shell` - Shell to use (default "bash")
    * `:network` - Network mode
    * `:vcpu` - Number of vCPUs
    * `:input_files` - List of file paths
    * `:multiplexer` - Terminal multiplexer, "tmux" or "screen"
    * `:os` - Target OS, "linux" or "freebsd" (omitted = API default, linux)
  """
  @spec session_create(keyword()) :: session()
  def session_create(opts \\ []) do
    shell = Keyword.get(opts, :shell, "bash")
    network = Keyword.get(opts, :network)
    vcpu = Keyword.get(opts, :vcpu)
    input_files = Keyword.get(opts, :input_files, [])

    multiplexer =
      case Keyword.get(opts, :multiplexer) do
        val when is_binary(val) and val != "" ->
          val

        _ ->
          cond do
            Keyword.get(opts, :tmux, false) -> "tmux"
            Keyword.get(opts, :screen, false) -> "screen"
            true -> nil
          end
      end

    network_json = if network, do: ",\"network_mode\":\"#{escape_json(network)}\"", else: ""
    vcpu_json = if vcpu, do: ",\"vcpu\":#{validate_vcpu!(vcpu)}", else: ""
    multiplexer_json = if multiplexer, do: ",\"multiplexer\":\"#{escape_json(multiplexer)}\"", else: ""
    input_files_json = build_input_files_json(input_files)

    os_json = os_json(Keyword.get(opts, :os))

    json = "{\"shell\":\"#{escape_json(shell)}\"#{network_json}#{vcpu_json}#{multiplexer_json}#{input_files_json}#{os_json}}"
    response = api_post("/sessions", json, opts)

    %{
      id: extract_json_value(response, "session_id") || extract_json_value(response, "id") || "",
      status: extract_json_value(response, "status") || "created",
      container_name: extract_json_value(response, "container_name"),
      network_mode: extract_json_value(response, "network_mode"),
      vcpu: extract_json_int(response, "vcpu"),
      created_at: extract_json_int(response, "created_at")
    }
  end

  @doc """
  Destroy a session.
  """
  @spec session_destroy(String.t(), keyword()) :: boolean()
  def session_destroy(session_id, opts \\ []) do
    response = api_delete("/sessions/#{validate_resource_id!(session_id)}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Freeze a session.
  """
  @spec session_freeze(String.t(), keyword()) :: boolean()
  def session_freeze(session_id, opts \\ []) do
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/freeze", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unfreeze a session.
  """
  @spec session_unfreeze(String.t(), keyword()) :: boolean()
  def session_unfreeze(session_id, opts \\ []) do
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/unfreeze", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Boost session resources (increase vCPU).
  """
  @spec session_boost(String.t(), integer(), keyword()) :: boolean()
  def session_boost(session_id, vcpu, opts \\ []) do
    json = "{\"vcpu\":#{validate_vcpu!(vcpu)}}"
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/boost", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unboost session (reset to default resources).
  """
  @spec session_unboost(String.t(), keyword()) :: boolean()
  def session_unboost(session_id, opts \\ []) do
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/unboost", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Execute a command in a session.
  """
  @spec session_execute(String.t(), String.t(), keyword()) :: result()
  def session_execute(session_id, command, opts \\ []) do
    json = "{\"language\":\"bash\",\"code\":\"#{escape_json(command)}\"}"
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/execute", json, opts)
    service_execute_result(response, opts)
  end

  # ============================================================================
  # Service Functions (17)
  # ============================================================================

  @doc """
  List all services.
  """
  @spec service_list(keyword()) :: String.t()
  def service_list(opts \\ []), do: api_get("/services", opts)

  @doc """
  Get service details.
  """
  @spec service_get(String.t(), keyword()) :: service()
  def service_get(service_id, opts \\ []) do
    response = api_get("/services/#{validate_resource_id!(service_id)}", opts)
    %{
      id: service_id,
      name: extract_json_value(response, "name") || "",
      status: extract_json_value(response, "status") || "unknown",
      ports: extract_json_value(response, "ports"),
      domains: extract_json_value(response, "domains"),
      vcpu: extract_json_int(response, "vcpu"),
      locked: extract_json_value(response, "locked") == "true",
      unfreeze_on_demand: extract_json_value(response, "unfreeze_on_demand") == "true",
      created_at: extract_json_int(response, "created_at")
    }
  end

  @doc """
  Create a new service.

  ## Options
    * `:ports` - Ports to expose (e.g., "8080" or "80,443")
    * `:domains` - Custom domains
    * `:bootstrap` - Bootstrap script content
    * `:network` - Network mode
    * `:vcpu` - Number of vCPUs
    * `:input_files` - List of file paths
    * `:os` - Target OS, "linux" or "freebsd" (omitted = API default, linux)
  """
  @spec service_create(String.t(), keyword()) :: String.t() | nil
  def service_create(name, opts \\ []) do
    ports = Keyword.get(opts, :ports)
    domains = Keyword.get(opts, :domains)
    bootstrap = Keyword.get(opts, :bootstrap)
    network = Keyword.get(opts, :network)
    vcpu = Keyword.get(opts, :vcpu)
    input_files = Keyword.get(opts, :input_files, [])

    ports_json = if ports, do: ",\"ports\":[#{ports_json_list(ports)}]", else: ""
    domains_json = if domains, do: ",\"custom_domains\":[#{domains_json_list(domains)}]", else: ""
    bootstrap_json = if bootstrap, do: ",\"bootstrap\":\"#{escape_json(bootstrap)}\"", else: ""
    network_json = if network, do: ",\"network_mode\":\"#{escape_json(network)}\"", else: ""
    vcpu_json = if vcpu, do: ",\"vcpu\":#{validate_vcpu!(vcpu)}", else: ""
    input_files_json = build_input_files_json(input_files)

    os_json = os_json(Keyword.get(opts, :os))

    json = "{\"name\":\"#{escape_json(name)}\"#{ports_json}#{domains_json}#{bootstrap_json}#{network_json}#{vcpu_json}#{input_files_json}#{os_json}}"
    response = api_post("/services", json, opts)
    extract_json_value(response, "service_id") || extract_json_value(response, "id")
  end

  @doc """
  Destroy a service.
  """
  @spec service_destroy(String.t(), keyword()) :: boolean()
  def service_destroy(service_id, opts \\ []) do
    sudo_ok?(api_delete_with_sudo("/services/#{validate_resource_id!(service_id)}", opts))
  end

  @doc """
  Freeze a service.
  """
  @spec service_freeze(String.t(), keyword()) :: boolean()
  def service_freeze(service_id, opts \\ []) do
    response = api_post("/services/#{validate_resource_id!(service_id)}/freeze", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unfreeze a service.
  """
  @spec service_unfreeze(String.t(), keyword()) :: boolean()
  def service_unfreeze(service_id, opts \\ []) do
    response = api_post("/services/#{validate_resource_id!(service_id)}/unfreeze", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Lock a service to prevent deletion.
  """
  @spec service_lock(String.t(), keyword()) :: boolean()
  def service_lock(service_id, opts \\ []) do
    response = api_post("/services/#{validate_resource_id!(service_id)}/lock", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unlock a service.
  """
  @spec service_unlock(String.t(), keyword()) :: boolean()
  def service_unlock(service_id, opts \\ []) do
    sudo_ok?(api_post_with_sudo("/services/#{validate_resource_id!(service_id)}/unlock", "{}", opts))
  end

  @doc """
  Set unfreeze-on-demand for a service.
  """
  @spec service_set_unfreeze_on_demand(String.t(), boolean(), keyword()) :: boolean()
  def service_set_unfreeze_on_demand(service_id, enabled, opts \\ []) do
    unless is_boolean(enabled),
      do: raise(ArgumentError, "invalid enabled #{inspect(enabled)} (expected true or false)")

    json = "{\"unfreeze_on_demand\":#{if enabled, do: "true", else: "false"}}"
    response = api_patch("/services/#{validate_resource_id!(service_id)}", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Set show-freeze-page for a service.
  """
  @spec service_set_show_freeze_page(String.t(), boolean(), keyword()) :: boolean()
  def service_set_show_freeze_page(service_id, enabled, opts \\ []) do
    unless is_boolean(enabled),
      do: raise(ArgumentError, "invalid enabled #{inspect(enabled)} (expected true or false)")

    json = "{\"show_freeze_page\":#{if enabled, do: "true", else: "false"}}"
    response = api_patch("/services/#{validate_resource_id!(service_id)}", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Fork an existing service (POST /services/:id/fork).

  Options: `:name`, `:ports` (list of integers or comma-separated string),
  `:vcpu` (1..8), `:network_mode` (or `:network`, "zerotrust" | "semitrusted"),
  `:start` (boolean; false creates without starting).
  Omitted options inherit from the source service.
  """
  @spec service_fork(String.t(), keyword()) :: String.t()
  def service_fork(service_id, opts \\ []) do
    sid = validate_resource_id!(service_id)
    parts = []

    parts =
      case Keyword.get(opts, :name) do
        nil -> parts
        "" -> parts
        name when is_binary(name) -> parts ++ ["\"name\":\"#{escape_json(name)}\""]
        other -> raise ArgumentError, "invalid name #{inspect(other)}"
      end

    parts =
      case Keyword.get(opts, :ports) do
        nil ->
          parts

        ports ->
          parts ++ ["\"ports\":[#{validate_fork_ports!(ports)}]"]
      end

    parts =
      case Keyword.get(opts, :vcpu) do
        nil ->
          parts

        v when is_integer(v) and v >= 1 and v <= 8 ->
          parts ++ ["\"vcpu\":#{v}"]

        other ->
          raise ArgumentError, "invalid vcpu #{inspect(other)} (expected integer 1-8)"
      end

    network = Keyword.get(opts, :network_mode, Keyword.get(opts, :network))

    parts =
      case network do
        nil -> parts
        "" -> parts
        nm when nm in ["zerotrust", "semitrusted"] -> parts ++ ["\"network_mode\":\"#{nm}\""]
        other -> raise ArgumentError, "invalid network_mode #{inspect(other)} (expected zerotrust or semitrusted)"
      end

    parts =
      case Keyword.get(opts, :start) do
        nil -> parts
        true -> parts ++ ["\"start\":true"]
        false -> parts ++ ["\"start\":false"]
        other -> raise ArgumentError, "invalid start #{inspect(other)} (expected true or false)"
      end

    json = "{#{Enum.join(parts, ",")}}"
    api_post("/services/#{sid}/fork", json, opts)
  end

  defp validate_fork_ports!(ports) do
    tokens =
      case ports do
        l when is_list(l) -> Enum.map(l, &to_string/1)
        p when is_binary(p) -> String.split(p, ",")
        other -> raise ArgumentError, "invalid ports #{inspect(other)}"
      end
      |> Enum.map(&String.trim/1)

    valid =
      tokens != [] and
        Enum.all?(tokens, fn t ->
          Regex.match?(~r/\A[0-9]{1,5}\z/, t) and String.to_integer(t) in 1..65535
        end)

    if valid do
      tokens |> Enum.map(&Integer.to_string(String.to_integer(&1))) |> Enum.join(",")
    else
      raise ArgumentError, "invalid ports #{inspect(ports)} (expected comma-separated integers 1-65535)"
    end
  end

  @doc """
  Get a service's cron entries (GET /services/:id/cron).
  """
  @spec service_cron_get(String.t(), keyword()) :: String.t()
  def service_cron_get(service_id, opts \\ []) do
    sid = validate_resource_id!(service_id)
    api_get("/services/#{sid}/cron", opts)
  end

  @doc """
  Set a service's cron entries (PUT /services/:id/cron).

  Accepts either `(service_id, schedule, command, opts)` or `(service_id, entries, opts)`
  where `entries` is a non-empty list of maps with `:schedule`/`"schedule"` and `:command`/`"command"`.
  """
  def service_cron_set(service_id, entries) when is_list(entries) do
    service_cron_set(service_id, entries, [])
  end

  def service_cron_set(service_id, entries, opts) when is_list(entries) and is_list(opts) do
    sid = validate_resource_id!(service_id)
    entries_json = encode_cron_entries!(entries)
    mu_part = encode_max_unattended_part!(Keyword.get(opts, :max_unattended))
    json = "{\"entries\":[#{entries_json}]#{mu_part}}"
    api_put("/services/#{sid}/cron", json, opts)
  end

  def service_cron_set(service_id, schedule, command) do
    service_cron_set(service_id, schedule, command, [])
  end

  def service_cron_set(service_id, schedule, command, opts) do
    sid = validate_resource_id!(service_id)

    if not is_binary(schedule) or schedule == "" or not is_binary(command) or command == "" do
      raise ArgumentError, "schedule and command must be non-empty strings"
    end

    mu_part = encode_max_unattended_part!(Keyword.get(opts, :max_unattended))

    json =
      "{\"entries\":[{\"schedule\":\"#{escape_json(schedule)}\",\"command\":\"#{escape_json(command)}\"}]#{mu_part}}"

    api_put("/services/#{sid}/cron", json, opts)
  end

  @doc """
  Sync cron entries from /etc/crontabs/root (PUT /services/:id/cron with {"sync_crontab": true}).
  """
  @spec service_cron_sync(String.t(), keyword()) :: String.t()
  def service_cron_sync(service_id, opts \\ []) do
    sid = validate_resource_id!(service_id)
    mu_part = encode_max_unattended_part!(Keyword.get(opts, :max_unattended))
    json = "{\"sync_crontab\":true#{mu_part}}"
    api_put("/services/#{sid}/cron", json, opts)
  end

  @doc """
  Remove all cron entries for a service (DELETE /services/:id/cron).
  """
  @spec service_cron_clear(String.t(), keyword()) :: String.t()
  def service_cron_clear(service_id, opts \\ []) do
    sid = validate_resource_id!(service_id)
    api_delete("/services/#{sid}/cron", opts)
  end

  defp encode_cron_entries!([]), do: raise(ArgumentError, "schedule and command are required")

  defp encode_cron_entries!(entries) do
    entries
    |> Enum.map(fn e ->
      s = if is_map(e), do: Map.get(e, :schedule) || Map.get(e, "schedule"), else: nil
      c = if is_map(e), do: Map.get(e, :command) || Map.get(e, "command"), else: nil

      if not is_binary(s) or s == "" or not is_binary(c) or c == "" do
        raise ArgumentError, "schedule and command are required"
      end

      "{\"schedule\":\"#{escape_json(s)}\",\"command\":\"#{escape_json(c)}\"}"
    end)
    |> Enum.join(",")
  end

  defp encode_max_unattended_part!(nil), do: ""

  defp encode_max_unattended_part!(v) when is_integer(v) and v >= 1 and v <= 100 do
    ",\"max_unattended\":#{v}"
  end

  defp encode_max_unattended_part!(other) do
    raise ArgumentError, "max_unattended must be an integer between 1 and 100 (got #{inspect(other)})"
  end

  @doc """
  Redeploy a service with optional new bootstrap.
  """
  @spec service_redeploy(String.t(), String.t() | nil, keyword()) :: boolean()
  def service_redeploy(service_id, bootstrap \\ nil, opts \\ []) do
    bootstrap_json = if bootstrap, do: "\"bootstrap\":\"#{escape_json(bootstrap)}\"", else: ""
    json = "{#{bootstrap_json}}"
    response = api_post("/services/#{validate_resource_id!(service_id)}/redeploy", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Get service bootstrap logs.
  """
  @spec service_logs(String.t(), keyword()) :: String.t()
  def service_logs(service_id, opts \\ []) do
    all_logs = Keyword.get(opts, :all_logs, false)
    endpoint = if all_logs, do: "/services/#{validate_resource_id!(service_id)}/logs?all=true", else: "/services/#{validate_resource_id!(service_id)}/logs"
    api_get(endpoint, opts)
  end

  @doc """
  Execute a command in a service.
  """
  @spec service_execute(String.t(), String.t(), keyword()) :: result()
  def service_execute(service_id, command, opts \\ []) do
    timeout = Keyword.get(opts, :timeout) || Keyword.get(opts, :timeout_ms)
    timeout_json = if timeout, do: ",\"timeout\":#{validate_positive_int!(timeout, "timeout")}", else: ""
    json = "{\"command\":\"#{escape_json(command)}\"#{timeout_json}}"
    response = api_post("/services/#{validate_resource_id!(service_id)}/execute", json, opts)
    service_execute_result(response, opts)
  end

  # POST /services/:id/execute answers 202 {job_id} without stdout when our
  # command runs async; poll GET /jobs/:job_id until terminal and return that
  # result. An unsafe job_id raises ArgumentError instead of reaching a URL path.
  defp service_execute_result(response, opts) do
    job_id = extract_json_value(response, "job_id")
    status = extract_json_value(response, "status")

    # A queued / pending / running job is incomplete even if it carries a
    # (partial) stdout: poll it rather than returning early.
    if job_id &&
         (status in ["queued", "pending", "running"] or
            not Regex.match?(~r/"stdout"\s*:/, response)) do
      wait_job(validate_job_id!(job_id), opts)
    else
      parse_result(response)
    end
  end

  # A job_id from a response, safe for a URL path: only [A-Za-z0-9_-], 1..256 chars.
  defp validate_job_id!(job_id) do
    if Regex.match?(~r/\A[A-Za-z0-9_-]{1,256}\z/, job_id) do
      job_id
    else
      raise ArgumentError, "invalid job_id #{inspect(job_id)} in service execute response"
    end
  end

  # CLI form of service_execute_result: a bad job_id or a poll that gives up is
  # reported on stderr with exit 1, never an empty success.
  defp cli_service_execute_result(response) do
    result =
      try do
        service_execute_result(response, [])
      rescue
        e in ArgumentError ->
          IO.puts(:stderr, "#{@red}Error: #{Exception.message(e)}#{@reset}")
          System.halt(1)
      end

    if Map.get(result, :poll_exhausted) do
      IO.puts(:stderr, "#{@red}Error: job #{result.job_id} did not finish while polling#{@reset}")
      System.halt(1)
    end

    result
  end

  @doc """
  Get service environment vault.
  """
  @spec service_env_get(String.t(), keyword()) :: String.t()
  def service_env_get(service_id, opts \\ []) do
    api_get("/services/#{validate_resource_id!(service_id)}/env", opts)
  end

  @doc """
  Set service environment vault.
  """
  @spec service_env_set(String.t(), String.t(), keyword()) :: boolean()
  def service_env_set(service_id, env_content, opts \\ []) do
    api_put_text("/services/#{validate_resource_id!(service_id)}/env", env_content, opts)
  end

  @doc """
  Delete service environment vault.
  """
  @spec service_env_delete(String.t(), keyword()) :: boolean()
  def service_env_delete(service_id, opts \\ []) do
    response = api_delete("/services/#{validate_resource_id!(service_id)}/env", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Export service environment vault.
  """
  @spec service_env_export(String.t(), keyword()) :: String.t()
  def service_env_export(service_id, opts \\ []) do
    response = api_post("/services/#{validate_resource_id!(service_id)}/env/export", "{}", opts)
    extract_json_value(response, "env") || extract_json_value(response, "content") || ""
  end

  @doc """
  Resize a service (change vCPU).
  """
  @spec service_resize(String.t(), integer(), keyword()) :: boolean()
  def service_resize(service_id, vcpu, opts \\ []) do
    json = "{\"vcpu\":#{validate_vcpu!(vcpu)}}"
    response = api_patch("/services/#{validate_resource_id!(service_id)}", json, opts)
    not String.contains?(response, "\"error\"")
  end

  # ============================================================================
  # Snapshot Functions (9)
  # ============================================================================

  @doc """
  List all snapshots.
  """
  @spec snapshot_list(keyword()) :: String.t()
  def snapshot_list(opts \\ []), do: api_get("/snapshots", opts)

  @doc """
  Get snapshot details.
  """
  @spec snapshot_get(String.t(), keyword()) :: snapshot()
  def snapshot_get(snapshot_id, opts \\ []) do
    response = api_get("/snapshots/#{validate_resource_id!(snapshot_id)}", opts)
    %{
      id: snapshot_id,
      name: extract_json_value(response, "name"),
      type: extract_json_value(response, "type") || "unknown",
      source_id: extract_json_value(response, "source_id") || "",
      hot: extract_json_value(response, "hot") == "true",
      locked: extract_json_value(response, "locked") == "true",
      created_at: extract_json_int(response, "created_at"),
      size_bytes: extract_json_int(response, "size_bytes")
    }
  end

  @doc """
  Create a snapshot of a session.
  """
  @spec snapshot_session(String.t(), keyword()) :: String.t() | nil
  def snapshot_session(session_id, opts \\ []) do
    name = Keyword.get(opts, :name)
    hot = Keyword.get(opts, :hot, false)
    name_json = if name, do: "\"name\":\"#{escape_json(name)}\",", else: ""
    json = "{#{name_json}\"hot\":#{hot}}"
    response = api_post("/sessions/#{validate_resource_id!(session_id)}/snapshot", json, opts)
    extract_json_value(response, "id")
  end

  @doc """
  Create a snapshot of a service.
  """
  @spec snapshot_service(String.t(), keyword()) :: String.t() | nil
  def snapshot_service(service_id, opts \\ []) do
    name = Keyword.get(opts, :name)
    hot = Keyword.get(opts, :hot, false)
    name_json = if name, do: "\"name\":\"#{escape_json(name)}\",", else: ""
    json = "{#{name_json}\"hot\":#{hot}}"
    response = api_post("/services/#{validate_resource_id!(service_id)}/snapshot", json, opts)
    extract_json_value(response, "id")
  end

  @doc """
  Restore from a snapshot.
  """
  @spec snapshot_restore(String.t(), keyword()) :: String.t() | nil
  def snapshot_restore(snapshot_id, opts \\ []) do
    response = api_post("/snapshots/#{validate_resource_id!(snapshot_id)}/restore", "{}", opts)
    extract_json_value(response, "id")
  end

  @doc """
  Delete a snapshot.
  """
  @spec snapshot_delete(String.t(), keyword()) :: boolean()
  def snapshot_delete(snapshot_id, opts \\ []) do
    sudo_ok?(api_delete_with_sudo("/snapshots/#{validate_resource_id!(snapshot_id)}", opts))
  end

  @doc """
  Lock a snapshot to prevent deletion.
  """
  @spec snapshot_lock(String.t(), keyword()) :: boolean()
  def snapshot_lock(snapshot_id, opts \\ []) do
    response = api_post("/snapshots/#{validate_resource_id!(snapshot_id)}/lock", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unlock a snapshot.
  """
  @spec snapshot_unlock(String.t(), keyword()) :: boolean()
  def snapshot_unlock(snapshot_id, opts \\ []) do
    sudo_ok?(api_post_with_sudo("/snapshots/#{validate_resource_id!(snapshot_id)}/unlock", "{}", opts))
  end

  @doc """
  Clone a snapshot to create a new session or service.

  ## Options
    * `:type` - "session" or "service" (required)
    * `:name` - Name for cloned service
    * `:ports` - Ports for cloned service
    * `:shell` - Shell for cloned session
  """
  @spec snapshot_clone(String.t(), keyword()) :: String.t() | nil
  def snapshot_clone(snapshot_id, opts \\ []) do
    clone_type = Keyword.get(opts, :type)
    name = Keyword.get(opts, :name)
    ports = Keyword.get(opts, :ports)
    shell = Keyword.get(opts, :shell)

    type_json = "\"type\":\"#{escape_json(clone_type)}\""
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    ports_json = if ports, do: ",\"ports\":[#{ports_json_list(ports)}]", else: ""
    shell_json = if shell, do: ",\"shell\":\"#{escape_json(shell)}\"", else: ""
    json = "{#{type_json}#{name_json}#{ports_json}#{shell_json}}"
    response = api_post("/snapshots/#{validate_resource_id!(snapshot_id)}/clone", json, opts)
    extract_json_value(response, "service_id") || extract_json_value(response, "session_id") ||
      extract_json_value(response, "id")
  end

  # ============================================================================
  # Image Functions (13)
  # ============================================================================

  @doc """
  List images.

  ## Options
    * `:filter` - "owned", "shared", "public", or nil for all
  """
  @spec image_list(keyword()) :: String.t()
  def image_list(opts \\ []) do
    filter = Keyword.get(opts, :filter)
    endpoint =
      cond do
        filter in [nil, ""] -> "/images"
        filter in ["owned", "shared", "public"] -> "/images/#{filter}"
        true -> raise ArgumentError, "invalid image filter #{inspect(filter)} (expected owned, shared, or public)"
      end
    api_get(endpoint, opts)
  end

  @doc """
  Get image details.
  """
  @spec image_get(String.t(), keyword()) :: image()
  def image_get(image_id, opts \\ []) do
    response = api_get("/images/#{validate_resource_id!(image_id)}", opts)
    %{
      id: image_id,
      name: extract_json_value(response, "name"),
      description: extract_json_value(response, "description"),
      visibility: extract_json_value(response, "visibility") || "private",
      source_type: extract_json_value(response, "source_type") || "",
      source_id: extract_json_value(response, "source_id") || "",
      locked: extract_json_value(response, "locked") == "true",
      created_at: extract_json_int(response, "created_at"),
      size_bytes: extract_json_int(response, "size_bytes")
    }
  end

  @doc """
  Publish an image from a service or snapshot.

  ## Options
    * `:name` - Image name
    * `:description` - Image description
  """
  @spec image_publish(String.t(), String.t(), keyword()) :: String.t() | nil
  def image_publish(source_type, source_id, opts \\ []) do
    name = Keyword.get(opts, :name)
    description = Keyword.get(opts, :description)
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    desc_json = if description, do: ",\"description\":\"#{escape_json(description)}\"", else: ""
    json = "{\"source_type\":\"#{escape_json(source_type)}\",\"source_id\":\"#{escape_json(source_id)}\"#{name_json}#{desc_json}}"
    response = api_post("/images", json, opts)
    extract_json_value(response, "job_id") || extract_json_value(response, "id")
  end

  @doc """
  Delete an image.
  """
  @spec image_delete(String.t(), keyword()) :: boolean()
  def image_delete(image_id, opts \\ []) do
    sudo_ok?(api_delete_with_sudo("/images/#{validate_resource_id!(image_id)}", opts))
  end

  @doc """
  Lock an image to prevent deletion.
  """
  @spec image_lock(String.t(), keyword()) :: boolean()
  def image_lock(image_id, opts \\ []) do
    response = api_post("/images/#{validate_resource_id!(image_id)}/lock", "{}", opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Unlock an image.
  """
  @spec image_unlock(String.t(), keyword()) :: boolean()
  def image_unlock(image_id, opts \\ []) do
    sudo_ok?(api_post_with_sudo("/images/#{validate_resource_id!(image_id)}/unlock", "{}", opts))
  end

  @doc """
  Set image visibility.
  """
  @spec image_set_visibility(String.t(), String.t(), keyword()) :: boolean()
  def image_set_visibility(image_id, visibility, opts \\ []) do
    json = "{\"visibility\":\"#{escape_json(visibility)}\"}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/visibility", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Grant access to an image for another API key.
  """
  @spec image_grant_access(String.t(), String.t(), keyword()) :: boolean()
  def image_grant_access(image_id, trusted_api_key, opts \\ []) do
    json = "{\"api_key\":\"#{escape_json(trusted_api_key)}\"}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/grant", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Revoke access to an image from another API key.
  """
  @spec image_revoke_access(String.t(), String.t(), keyword()) :: boolean()
  def image_revoke_access(image_id, trusted_api_key, opts \\ []) do
    json = "{\"api_key\":\"#{escape_json(trusted_api_key)}\"}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/revoke", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  List trusted API keys for an image.
  """
  @spec image_list_trusted(String.t(), keyword()) :: [String.t()]
  def image_list_trusted(image_id, opts \\ []) do
    response = api_get("/images/#{validate_resource_id!(image_id)}/trusted", opts)
    trusted_keys_from_response(response)
  end

  @doc """
  Transfer image ownership to another API key.
  """
  @spec image_transfer(String.t(), String.t(), keyword()) :: boolean()
  def image_transfer(image_id, to_api_key, opts \\ []) do
    json = "{\"to_api_key\":\"#{escape_json(to_api_key)}\"}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/transfer", json, opts)
    not String.contains?(response, "\"error\"")
  end

  @doc """
  Spawn a new service from an image.

  ## Options
    * `:name` - Service name
    * `:ports` - Ports to expose
    * `:bootstrap` - Bootstrap command
    * `:network` - Network mode
  """
  @spec image_spawn(String.t(), keyword()) :: String.t() | nil
  def image_spawn(image_id, opts \\ []) do
    name = Keyword.get(opts, :name)
    ports = Keyword.get(opts, :ports)
    bootstrap = Keyword.get(opts, :bootstrap)
    network = Keyword.get(opts, :network)

    fields =
      [
        if(name, do: "\"name\":\"#{escape_json(name)}\""),
        if(ports, do: "\"ports\":[#{ports_json_list(ports)}]"),
        if(bootstrap, do: "\"bootstrap\":\"#{escape_json(bootstrap)}\""),
        if(network, do: "\"network_mode\":\"#{escape_json(network)}\"")
      ]
      |> Enum.reject(&is_nil/1)

    json = "{#{Enum.join(fields, ",")}}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/spawn", json, opts)
    extract_json_value(response, "service_id") || extract_json_value(response, "id")
  end

  @doc """
  Clone an image.

  ## Options
    * `:name` - Name for cloned image
    * `:description` - Description for cloned image
  """
  @spec image_clone(String.t(), keyword()) :: String.t() | nil
  def image_clone(image_id, opts \\ []) do
    name = Keyword.get(opts, :name)
    description = Keyword.get(opts, :description)
    name_json = if name, do: "\"name\":\"#{escape_json(name)}\"", else: ""
    desc_json = if description, do: "#{if name, do: ",", else: ""}\"description\":\"#{escape_json(description)}\"", else: ""
    json = "{#{name_json}#{desc_json}}"
    response = api_post("/images/#{validate_resource_id!(image_id)}/clone", json, opts)
    extract_json_value(response, "id")
  end

  # ============================================================================
  # PaaS Logs Functions (2) — portal: GET {PORTAL}/logs/{source}[/stream]
  # ============================================================================

  @doc """
  Fetch batch logs from the portal (`UNSANDBOX_PORTAL_URL`, default
  https://unsandbox.com). Returns the raw JSON response body.

  ## Options
    * `:source` - "all", "api", "portal", "pool/cammy", "pool/ai"
    * `:lines` - Number of lines (1-10000)
    * `:since` - Time window ("1m", "5m", "1h", "1d")
    * `:grep` - Filter pattern
    * `:level` - Minimum level (debug, info, notice, warning, err, crit)
  """
  @spec logs_fetch(keyword()) :: String.t()
  def logs_fetch(opts \\ []) do
    {_code, body} =
      portal_logs_get(Keyword.get(opts, :source, "all"), Keyword.get(opts, :lines, 100),
        Keyword.get(opts, :since, "5m"), Keyword.get(opts, :grep), Keyword.get(opts, :level), opts)
    body
  end

  @doc """
  Stream logs via SSE (`/logs/{source}/stream`), calling `callback.(source, line)`
  per log line. Reconnects with backoff; returns `{:error, code}` on 401/403.
  """
  @spec logs_stream(keyword(), (String.t() | nil, String.t() -> any())) :: :ok | {:error, integer()}
  def logs_stream(opts \\ [], callback) do
    paas_stream_loop(Keyword.get(opts, :source, "all"), Keyword.get(opts, :grep),
      Keyword.get(opts, :level), callback, opts, 2, false, 0)
  end

  defp pct_encode(s) do
    s |> to_string() |> :binary.bin_to_list()
    |> Enum.map_join(fn c ->
      if c in ?a..?z or c in ?A..?Z or c in ?0..?9 or c in [?-, ?_, ?., ?~],
        do: <<c>>, else: "%" <> String.pad_leading(Integer.to_string(c, 16), 2, "0")
    end)
  end

  defp logs_query(pairs) do
    parts = for {k, v} <- pairs, v not in [nil, ""], do: "#{k}=#{pct_encode(v)}"
    if parts == [], do: "", else: "?" <> Enum.join(parts, "&")
  end

  # curl argv for a signed portal GET. HMAC covers "ts:GET:<path>:" (path only,
  # no query) — the portal verifies conn.request_path. Auth headers travel in a
  # 0600 file (-H @file), never argv where `ps` shows them. Returns
  # {args, hdr_file}; our caller MUST File.rm(hdr_file) (use try/after).
  defp portal_curl_args(path, url, extra, opts) do
    {public_key, secret_key} = get_api_keys_from_opts(opts)
    auth =
      if secret_key do
        ts = Integer.to_string(System.os_time(:second))
        ["Authorization: Bearer #{header_value(public_key)}", "X-Timestamp: #{ts}",
         "X-Signature: #{make_signature(secret_key, ts, "GET", path, "")}"]
      else
        ["Authorization: Bearer #{header_value(public_key)}"]
      end
    hdr_file = private_temp_file("hdr", Enum.join(["User-Agent: un-cli/2.0" | auth], "\n") <> "\n")
    {["-s" | extra] ++ ["-H", "@#{hdr_file}", "-w", "\n__UN_HTTP__%{http_code}\n", url], hdr_file}
  end

  # Strip CR/LF and every other control byte from a header value so it can
  # never split into extra header lines inside our -H @file.
  defp header_value(nil), do: ""
  defp header_value(v), do: v |> to_string() |> String.replace(~r/[\x00-\x1f\x7f]/, "")

  # File.read that refuses symlinks (dangling ones too).
  # $HOME, or nil when unset or empty (never fall back to "." or "/").
  defp get_home_dir do
    case System.get_env("HOME") do
      nil -> nil
      "" -> nil
      h -> h
    end
  end

  defp read_no_symlink(nil), do: {:error, :enoent}

  defp read_no_symlink(path) do
    case File.lstat(path) do
      {:ok, %File.Stat{type: :symlink}} -> {:error, :symlink}
      _ -> File.read(path)
    end
  end

  defp curl_exe do
    System.find_executable("curl") ||
      (IO.puts(:stderr, "Error: curl not found"); System.halt(1))
  end

  # {http_code, body} for a batch logs request (code 0 on network failure)
  defp portal_logs_get(source, lines, since, grep, level, opts) do
    path = "/logs/#{source}"
    url = portal_base() <> path <>
      logs_query([{"lines", to_string(lines)}, {"since", since}, {"grep", grep}, {"level", level}])
    {args, hdr_file} = portal_curl_args(path, url, [], opts)
    {out, _} =
      try do
        System.cmd(curl_exe(), args)
      after
        File.rm(hdr_file)
      end
    case :binary.split(out, "\n__UN_HTTP__", [:global]) do
      [_ | _] = parts when length(parts) >= 2 ->
        code_str = List.last(parts)
        body = parts |> Enum.drop(-1) |> Enum.join("\n__UN_HTTP__")
        {case Integer.parse(String.trim(code_str)) do {n, _} -> n; :error -> 0 end, body}
      _ -> {0, out}
    end
  end

  # One SSE connection; returns {http_code, last_recv_unix}
  defp paas_stream_once(source, grep, level, callback, opts, since_arg, last_recv) do
    path = "/logs/#{source}/stream"
    url = portal_base() <> path <> logs_query([{"grep", grep}, {"level", level}, {"since", since_arg}])
    {args, hdr_file} = portal_curl_args(path, url, ["-N", "--http1.1", "-H", "Accept: text/event-stream", "-Y", "1", "-y", "120"], opts)
    try do
      port = Port.open({:spawn_executable, curl_exe()}, [:binary, :exit_status, :use_stdio, {:line, 1_048_576}, args: args])
      paas_stream_read(port, callback, [], 0, last_recv)
    after
      File.rm(hdr_file)
    end
  end

  defp paas_stream_read(port, callback, part, code, last_recv) do
    receive do
      {^port, {:data, {:noeol, d}}} -> paas_stream_read(port, callback, [d | part], code, last_recv)
      {^port, {:data, {:eol, d}}} ->
        line = IO.iodata_to_binary(Enum.reverse([d | part]))
        case line do
          "__UN_HTTP__" <> c ->
            paas_stream_read(port, callback, [], parse_code(c), last_recv)
          "data: " <> payload ->
            case sse_payload(payload) do
              :skip -> paas_stream_read(port, callback, [], code, last_recv)
              {src, l} ->
                callback.(src, l)
                paas_stream_read(port, callback, [], code, System.os_time(:second))
            end
          _ -> paas_stream_read(port, callback, [], code, last_recv)
        end
      {^port, {:exit_status, _}} ->
        case IO.iodata_to_binary(Enum.reverse(part)) do
          "__UN_HTTP__" <> c -> {parse_code(c), last_recv}
          _ -> {code, last_recv}
        end
    end
  end

  defp parse_code(c), do: (case Integer.parse(String.trim(c)) do {n, _} -> n; :error -> 0 end)

  defp sse_payload(":keepalive"), do: :skip
  defp sse_payload(payload) do
    case (try do mini_json(payload) rescue _ -> nil end) do
      %{"line" => l} = m -> {Map.get(m, "source"), l}
      %{} -> :skip   # timeout / exit / error notices
      _ -> {nil, payload}
    end
  end

  defp paas_stream_loop(source, grep, level, callback, opts, delay, reconnect?, last_recv) do
    since_arg =
      if reconnect? and last_recv > 0,
        do: "#{max(10, System.os_time(:second) - last_recv + 5)}s", else: nil
    t0 = System.os_time(:second)
    {code, last} = paas_stream_once(source, grep, level, callback, opts, since_arg, last_recv)
    d0 = if System.os_time(:second) - t0 > 30, do: 2, else: delay
    cond do
      code in [401, 403] -> {:error, code}
      code == 200 or code == 0 or code >= 500 ->
        if Keyword.get(opts, :reconnect, true) do
          Process.sleep(d0 * 1000)
          paas_stream_loop(source, grep, level, callback, opts, min(30, d0 * 2), true, last)
        else
          :ok
        end
      true -> {:error, code}
    end
  end

  # Minimal JSON decoder (Jason stays optional): maps, lists, strings, numbers, literals
  defp mini_json(s) do
    {v, _} = jv(String.trim_leading(s))
    v
  end
  defp jws(s), do: String.trim_leading(s)
  defp jv("{" <> r), do: jobj(jws(r), %{})
  defp jv("[" <> r), do: jarr(jws(r), [])
  defp jv("\"" <> r), do: jstr(r, [])
  defp jv("true" <> r), do: {true, r}
  defp jv("false" <> r), do: {false, r}
  defp jv("null" <> r), do: {nil, r}
  defp jv(s) do
    [n] = Regex.run(~r/^-?[0-9.eE+-]+/, s)
    {(case Integer.parse(n) do {i, ""} -> i; _ -> String.to_float(n) end), binary_part(s, byte_size(n), byte_size(s) - byte_size(n))}
  end
  defp jobj("}" <> r, m), do: {m, r}
  defp jobj("," <> r, m), do: jobj(jws(r), m)
  defp jobj("\"" <> r, m) do
    {k, r1} = jstr(r, [])
    ":" <> r2 = jws(r1)
    {v, r3} = jv(jws(r2))
    jobj(jws(r3), Map.put(m, k, v))
  end
  defp jarr("]" <> r, a), do: {Enum.reverse(a), r}
  defp jarr("," <> r, a), do: jarr(jws(r), a)
  defp jarr(s, a) do
    {v, r} = jv(s)
    jarr(jws(r), [v | a])
  end
  defp jstr("\"" <> r, a), do: {a |> Enum.reverse() |> IO.iodata_to_binary(), r}
  defp jstr("\\u" <> <<h::binary-size(4), r::binary>>, a), do: jstr(r, [<<String.to_integer(h, 16)::utf8>> | a])
  defp jstr("\\" <> <<c, r::binary>>, a) do
    ch = case c do ?n -> "\n"; ?t -> "\t"; ?r -> "\r"; ?b -> "\b"; ?f -> "\f"; _ -> <<c>> end
    jstr(r, [ch | a])
  end
  defp jstr(<<c, r::binary>>, a), do: jstr(r, [<<c>> | a])

  # --cursor-file PATH (non-empty; HOME never consulted), else
  # ~/.unsandbox/paas_log_cursor: Unix time of the last successful fetch
  defp paas_cursor_path(cf) when is_binary(cf) and cf != "", do: cf
  defp paas_cursor_path(_) do
    case get_home_dir() do
      nil -> nil
      h -> Path.join([h, ".unsandbox", "paas_log_cursor"])
    end
  end

  defp paas_read_cursor(cf) do
    with p when p != nil <- paas_cursor_path(cf),
         {:ok, %File.Stat{type: :regular}} <- File.lstat(p),
         {:ok, b} <- File.read(p),
         {ts, _} when ts > 0 <- Integer.parse(String.trim(b)) do
      "#{max(5, System.os_time(:second) - ts)}s"
    else
      _ -> nil
    end
  end

  # Only our default ~/.unsandbox is created & tightened to 0700; a custom
  # --cursor-file's parent directory is never created or chmodded.
  defp paas_write_cursor(cf) do
    custom? = is_binary(cf) and cf != ""
    case paas_cursor_path(cf) do
      nil -> :ok
      p ->
        dir = Path.dirname(p)
        if not custom? and not File.dir?(dir), do: (File.mkdir_p(dir); File.chmod(dir, 0o700))
        write_private_atomic(p, "#{System.os_time(:second)}\n")
    end
  end

  # Atomic private write: refuse symlinks (dangling ones too), create a random
  # temp in our target's directory with O_CREAT|O_EXCL (:exclusive) and chmod
  # it 0600 BEFORE any content is written, then rename over our target. Our
  # temp is removed on any error. Returns :ok or {:error, reason}.
  # Optional mode (e.g. 0o700 for an executable bootstrap) is applied to our
  # temp after writing and before our rename; default 0o600.
  defp write_private_atomic(path, content, mode \\ 0o600) do
    case File.lstat(path) do
      {:ok, %File.Stat{type: :symlink}} ->
        {:error, :symlink}

      _ ->
        rand = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)
        tmp = Path.join(Path.dirname(path), ".#{Path.basename(path)}.#{rand}.tmp")

        case File.open(tmp, [:write, :exclusive, :binary]) do
          {:ok, io} ->
            result =
              with :ok <- File.chmod(tmp, 0o600),
                   :ok <- IO.binwrite(io, content),
                   :ok <- File.close(io),
                   :ok <- File.chmod(tmp, mode),
                   :ok <- File.rename(tmp, path) do
                :ok
              end

            if result != :ok do
              if Process.alive?(io), do: File.close(io)
              File.rm(tmp)
            end

            result

          err ->
            err
        end
    end
  end

  # ============================================================================
  # paas logs CLI (mirrors the C client)
  # ============================================================================

  defp paas_command(["logs" | rest]), do: paas_logs_command(rest)
  defp paas_command([]) do
    IO.puts(:stderr, "Usage: un.ex paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un.ex paas <command> -h' for help on a specific command.")
    System.halt(1)
  end
  defp paas_command([cmd | _]) do
    IO.puts(:stderr, "Error: Unknown paas command '#{cmd}'\nRun 'un.ex paas' for available commands.")
    System.halt(1)
  end

  defp paas_logs_parse([], o), do: o
  defp paas_logs_parse(["-p", v | r], o), do: paas_logs_parse(r, Map.put(o, :public_key, v))
  defp paas_logs_parse(["-k", v | r], o), do: paas_logs_parse(r, Map.put(o, :secret_key, v))
  defp paas_logs_parse(["--source", v | r], o), do: paas_logs_parse(r, Map.put(o, :source, v))
  defp paas_logs_parse(["--all" | r], o), do: paas_logs_parse(r, Map.put(o, :source, "all"))
  defp paas_logs_parse(["--api" | r], o), do: paas_logs_parse(r, Map.put(o, :source, "api"))
  defp paas_logs_parse(["--portal" | r], o), do: paas_logs_parse(r, Map.put(o, :source, "portal"))
  defp paas_logs_parse(["--pool", v | r], o), do: paas_logs_parse(r, Map.put(o, :source, "pool/" <> v))
  defp paas_logs_parse([f, v | r], o) when f in ["--lines", "-n"] do
    n = case Integer.parse(v) do {i, _} -> i; :error -> 0 end
    paas_logs_parse(r, Map.put(o, :lines, n |> max(1) |> min(10000)))
  end
  defp paas_logs_parse(["--since", v | r], o), do: paas_logs_parse(r, Map.put(o, :since, v))
  defp paas_logs_parse(["--cursor-file=" <> v | r], o), do: paas_logs_parse(r, Map.put(o, :cursor_file, v))
  defp paas_logs_parse(["--cursor-file", v | r], o), do: paas_logs_parse(r, Map.put(o, :cursor_file, v))
  defp paas_logs_parse(["--grep", v | r], o), do: paas_logs_parse(r, Map.put(o, :grep, v))
  defp paas_logs_parse([f, v | r], o) when f in ["--level", "-l"], do: paas_logs_parse(r, Map.put(o, :level, v))
  defp paas_logs_parse([f | r], o) when f in ["--follow", "-f"], do: paas_logs_parse(r, Map.put(o, :follow, true))
  defp paas_logs_parse(["--json" | r], o), do: paas_logs_parse(r, Map.put(o, :json, true))
  defp paas_logs_parse([f | r], o) when f in ["-h", "--help"], do: paas_logs_parse(r, Map.put(o, :help, true))
  defp paas_logs_parse([_ | r], o), do: paas_logs_parse(r, o)

  defp paas_logs_help do
    IO.puts(:stderr, """
    Usage: un.ex paas logs [options]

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

    Portal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)
    Requires a partner API key with log access enabled.\
    """)
  end

  defp paas_print_tagged(nil, l), do: IO.puts(l)
  defp paas_print_tagged(src, l) do
    if System.get_env("NO_COLOR"),
      do: IO.puts("#{String.pad_trailing(src, 12)} #{l}"),
      else: IO.puts("\e[36m#{String.pad_trailing(src, 12)}\e[0m #{l}")
  end

  defp paas_logs_command(args) do
    o = paas_logs_parse(args, %{})
    if o[:help], do: (paas_logs_help(); System.halt(0))
    # -p/-k count only as a pair; otherwise use the normal credential chain
    kopts = if o[:public_key] && o[:secret_key], do: [public_key: o[:public_key], secret_key: o[:secret_key]], else: []
    source = Map.get(o, :source, "all")
    if o[:follow] do
      IO.puts(:stderr, "Streaming #{source} logs... (Ctrl+C to stop)")
      case paas_stream_loop(source, o[:grep], o[:level], &paas_print_tagged/2, kopts, 2, false, 0) do
        {:error, c} when c in [401, 403] -> IO.puts(:stderr, "Error: HTTP #{c} (auth failed)"); System.halt(1)
        {:error, c} -> IO.puts(:stderr, "Error: HTTP #{c}"); System.halt(1)
        _ -> System.halt(0)
      end
    else
      since = o[:since] || paas_read_cursor(o[:cursor_file]) || "5m"
      {code, body} = portal_logs_get(source, Map.get(o, :lines, 100), since, o[:grep], o[:level], kopts)
      cond do
        code == 0 ->
          IO.puts(:stderr, "Error: Network error fetching logs"); System.halt(1)
        code != 200 ->
          err = case (try do mini_json(body) rescue _ -> nil end) do
            %{"error" => e} when is_binary(e) and e != "" -> " — " <> e
            _ -> ""
          end
          IO.puts(:stderr, "Error: HTTP #{code}#{err}"); System.halt(1)
        true -> :ok
      end
      paas_write_cursor(o[:cursor_file])
      if o[:json], do: (IO.puts(body); System.halt(0))
      case (try do mini_json(body) rescue _ -> nil end) do
        %{"lines" => lines} = m when is_list(lines) ->
          all? = Map.has_key?(m, "sources")
          Enum.each(lines, fn
            %{"line" => l} = e when all? -> paas_print_tagged(Map.get(e, "source"), l)
            %{"line" => l} -> IO.puts(l)
            l when is_binary(l) -> IO.puts(l)
            _ -> :ok
          end)
          System.halt(0)
        _ ->
          IO.puts(:stderr, "Error: Invalid response format"); System.halt(1)
      end
    end
  end

  # ============================================================================
  # Key Validation (1)
  # ============================================================================

  @doc """
  Validate API keys and get account information.
  """
  @spec validate_keys(keyword()) :: key_info()
  def validate_keys(opts \\ []) do
    # Invalid keys answer non-2xx with a JSON status body we report, not raise on.
    # POST /keys/validate takes an empty body; an active key answers
    # "valid": true and/or "status": "active", with "valid_through" (ms).
    response = signed_curl(get_api_keys_from_opts(opts), "POST", "/keys/validate", "", check_status: false)
    check_clock_drift(response)
    valid_flag = Regex.match?(~r/"valid"\s*:\s*true/, response)
    %{
      valid: valid_flag or extract_json_value(response, "status") == "active",
      tier: extract_json_value(response, "tier"),
      rate_limit_per_minute: extract_json_int(response, "rate_per_minute"),
      concurrency_limit: extract_json_int(response, "concurrency"),
      expires_at: extract_json_int(response, "valid_through")
    }
  end

  # ============================================================================
  # Private API Functions
  # ============================================================================

  defp api_get(endpoint, opts) do
    output = signed_curl(get_api_keys_from_opts(opts), "GET", endpoint, nil)
    check_clock_drift(output)
    output
  end

  defp api_post(endpoint, json, opts) do
    output = signed_curl(get_api_keys_from_opts(opts), "POST", endpoint, json)
    check_clock_drift(output)
    output
  end

  defp api_delete(endpoint, opts) do
    output = signed_curl(get_api_keys_from_opts(opts), "DELETE", endpoint, nil)
    check_clock_drift(output)
    output
  end

  defp api_patch(endpoint, json, opts) do
    output = signed_curl(get_api_keys_from_opts(opts), "PATCH", endpoint, json)
    check_clock_drift(output)
    output
  end

  defp api_put(endpoint, json, opts) do
    output = signed_curl(get_api_keys_from_opts(opts), "PUT", endpoint, json)
    check_clock_drift(output)
    output
  end

  defp api_put_text(endpoint, body, opts) do
    output =
      signed_curl(get_api_keys_from_opts(opts), "PUT", endpoint, body,
        check_status: false,
        content_type: "text/plain",
        curl_args: ["-w", "\n%{http_code}"]
      )

    case Integer.parse(String.trim(List.last(String.split(output, "\n")))) do
      {status_code, _} -> status_code >= 200 and status_code < 300
      :error -> false
    end
  end

  defp get_api_keys_from_opts(opts) do
    public_key = Keyword.get(opts, :public_key)
    secret_key = Keyword.get(opts, :secret_key)

    if public_key && secret_key do
      {public_key, secret_key}
    else
      get_api_keys()
    end
  end

  defp build_execute_json_full(language, code, opts) do
    network = Keyword.get(opts, :network)
    vcpu = Keyword.get(opts, :vcpu)
    ttl = Keyword.get(opts, :ttl)
    env = Keyword.get(opts, :env, [])
    input_files = Keyword.get(opts, :input_files, [])
    return_artifacts = Keyword.get(opts, :return_artifacts, false)

    network_json = if network, do: ",\"network_mode\":\"#{escape_json(network)}\"", else: ""
    vcpu_json = if vcpu, do: ",\"vcpu\":#{validate_vcpu!(vcpu)}", else: ""
    ttl_json = if ttl, do: ",\"ttl\":#{validate_positive_int!(ttl, "ttl")}", else: ""
    env_json = if env != [], do: ",\"env\":{" <> Enum.map_join(env, ",", fn {k, v} -> "\"#{escape_json(k)}\":\"#{escape_json(v)}\"" end) <> "}", else: ""
    input_files_json = build_input_files_json(input_files)
    artifacts_json = if return_artifacts, do: ",\"return_artifact\":true", else: ""
    os_json = os_json(Keyword.get(opts, :os))

    "{\"language\":\"#{escape_json(language)}\",\"code\":\"#{escape_json(code)}\"#{network_json}#{vcpu_json}#{ttl_json}#{env_json}#{input_files_json}#{artifacts_json}#{os_json}}"
  end

  @doc """
  Validate a resource ID (job, session, service, snapshot, image) before it is
  interpolated into a URL path. Rejects empty IDs, IDs over 256 characters, IDs
  containing "..", and any character outside [A-Za-z0-9._-].
  Returns the ID unchanged; raises ArgumentError otherwise.
  """
  @spec validate_resource_id!(String.t()) :: String.t()
  def validate_resource_id!(id) when is_binary(id) do
    cond do
      id == "" -> raise ArgumentError, "invalid resource id: empty"
      byte_size(id) > 256 -> raise ArgumentError, "invalid resource id: longer than 256 characters"
      String.contains?(id, "..") -> raise ArgumentError, "invalid resource id #{inspect(id)}: contains '..'"
      not Regex.match?(~r/\A[A-Za-z0-9._-]+\z/, id) -> raise ArgumentError, "invalid resource id #{inspect(id)}: only [A-Za-z0-9._-] allowed"
      true -> id
    end
  end

  def validate_resource_id!(id), do: raise(ArgumentError, "invalid resource id #{inspect(id)}: expected a string")

  @doc """
  Validate that vcpu is a positive integer. Returns it unchanged; raises ArgumentError otherwise.
  """
  @spec validate_vcpu!(pos_integer()) :: pos_integer()
  def validate_vcpu!(vcpu) when is_integer(vcpu) and vcpu > 0, do: vcpu
  def validate_vcpu!(vcpu), do: raise(ArgumentError, "invalid vcpu #{inspect(vcpu)} (expected a positive integer)")

  # Positive-integer check for numbers spliced raw into request JSON (ttl, timeout)
  defp validate_positive_int!(n, _name) when is_integer(n) and n > 0, do: n
  defp validate_positive_int!(n, name), do: raise(ArgumentError, "invalid #{name} #{inspect(n)} (expected a positive integer)")

  # trusted_keys (fallback: trusted) from an /images/{id}/trusted response.
  # Elements may be strings or objects carrying an api_key field.
  defp trusted_keys_from_response(response) do
    data = parse_json_map(response)
    list =
      case data["trusted_keys"] || data["trusted"] do
        l when is_list(l) -> l
        _ -> []
      end

    list
    |> Enum.map(fn
      %{} = m -> m["api_key"]
      k when is_binary(k) -> k
      _ -> nil
    end)
    |> Enum.filter(&is_binary/1)
  end

  # CLI wrappers: print a clean error and exit 1 instead of raising
  defp cli_resource_id(id) do
    validate_resource_id!(id)
  rescue
    e in ArgumentError ->
      IO.puts(:stderr, "#{@red}Error: #{Exception.message(e)}#{@reset}")
      System.halt(1)
  end

  defp cli_vcpu(value) do
    case Integer.parse(to_string(value)) do
      {n, ""} when n > 0 -> n
      _ ->
        IO.puts(:stderr, "#{@red}Error: invalid vcpu '#{value}' (expected a positive integer)#{@reset}")
        System.halt(1)
    end
  end

  @doc """
  Normalize a target OS ("linux" or "freebsd", any case) to lowercase.
  Raises ArgumentError for any other value.
  """
  @spec normalize_os(String.t()) :: String.t()
  def normalize_os(value) when is_binary(value) do
    case String.downcase(value) do
      os when os in ["linux", "freebsd"] -> os
      _ -> raise ArgumentError, "invalid os '#{value}' (expected linux or freebsd)"
    end
  end

  def normalize_os(value), do: raise(ArgumentError, "invalid os #{inspect(value)} (expected linux or freebsd)")

  # ,"os":"..." fragment for a request body, empty when no target OS was given
  defp os_json(nil), do: ""
  defp os_json(os), do: ",\"os\":\"#{normalize_os(os)}\""

  # Decode via mini_json and flatten a nested "result" so escaped quotes,
  # newlines and GET /jobs {"result": {...}} payloads all survive; falls back
  # to escape-aware field extraction when our body is not a JSON object.
  defp parse_result(response) do
    case safe_mini_json(response) do
      %{} = m ->
        job = unwrap_job_result(m)
        raw_exit_code = if is_integer(job["exit_code"]), do: job["exit_code"], else: nil
        terminal_err = job["status"] in ["failed", "timeout", "cancelled"]

        {exit_code, success} =
          if terminal_err and raw_exit_code in [nil, 0] do
            {1, false}
          else
            {raw_exit_code || 0, not terminal_err and raw_exit_code == 0}
          end

        %{
          success: success,
          stdout: json_string_or_nil(job["stdout"]) || "",
          stderr: json_string_or_nil(job["stderr"]) || "",
          exit_code: exit_code,
          job_id: json_string_or_nil(job["job_id"]),
          language: json_string_or_nil(job["language"]),
          execution_time: nil
        }

      _ ->
        raw_exit_code = extract_json_int(response, "exit_code")
        terminal_err = extract_json_value(response, "status") in ["failed", "timeout", "cancelled"]

        {exit_code, success} =
          if terminal_err and raw_exit_code in [nil, 0] do
            {1, false}
          else
            {raw_exit_code || 0, not terminal_err and raw_exit_code == 0}
          end

        %{
          success: success,
          stdout: extract_json_value(response, "stdout") || "",
          stderr: extract_json_value(response, "stderr") || "",
          exit_code: exit_code,
          job_id: extract_json_value(response, "job_id"),
          language: extract_json_value(response, "language"),
          execution_time: nil
        }
    end
  end

  defp json_string_or_nil(v) when is_binary(v), do: v
  defp json_string_or_nil(_), do: nil

  # mini_json that never raises: nil for empty / malformed / non-binary input
  defp safe_mini_json(s) when is_binary(s) do
    try do
      mini_json(s)
    rescue
      _ -> nil
    catch
      _, _ -> nil
    end
  end

  defp safe_mini_json(_), do: nil

  # GET /jobs/:id may nest stdout/stderr/exit_code/artifacts under "result":
  # merge that inner map over our top level, keeping top-level "status" and
  # "job_id" when our inner map lacks them.
  defp unwrap_job_result(job) when is_map(job) do
    if not Map.has_key?(job, "stdout") and is_map(job["result"]) do
      inner = job["result"]
      merged = Map.merge(job, inner)

      Enum.reduce(["status", "job_id"], merged, fn k, acc ->
        if Map.has_key?(inner, k) or not Map.has_key?(job, k), do: acc, else: Map.put(acc, k, job[k])
      end)
    else
      job
    end
  end

  defp unwrap_job_result(job), do: job

  defp extract_json_int(json_str, key) do
    case Regex.run(~r/"#{key}"\s*:\s*(-?\d+)/, json_str) do
      [_, value] -> String.to_integer(value)
      _ -> nil
    end
  end

  # ============================================================================
  # CLI Entry Point
  # ============================================================================

  def main(raw_args) do
    {account_index, args} = extract_account_arg(raw_args, nil, [])
    if account_index != nil do
      Process.put(:account_index, account_index)
    end
    {target_os, args} = extract_os_arg(args, nil, [])
    if target_os != nil do
      Process.put(:target_os, target_os)
    end
    dispatch(args)
  rescue
    e in APIError ->
      print_api_error(e)
      System.halt(1)
  end

  # Our stderr report for HTTP 402 / credit-403 / 429 (Un.APIError).
  defp print_api_error(e) do
    IO.puts(:stderr, "Error: #{e.message}")
    if e.url, do: IO.puts(:stderr, "Top up credit: #{e.url}")
    if e.status == 429 and e.retry_after, do: IO.puts(:stderr, "Retry after #{e.retry_after}s")
  end

  defp dispatch([]), do: print_usage()
  defp dispatch(["session" | rest]), do: session_command(rest)
  defp dispatch(["service" | rest]) do
    counts = scan_service_fork_cron_flags(rest, %{
      fork: 0,
      cron: 0,
      cron_set: 0,
      cron_sync: 0,
      cron_clear: 0,
      no_start: false,
      max_unattended: false
    })

    total = counts.fork + counts.cron + counts.cron_set + counts.cron_sync + counts.cron_clear

    if total > 1 do
      IO.puts(:stderr, "#{@red}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear#{@reset}")
      System.halt(1)
    end

    if counts.max_unattended and counts.cron_set == 0 and counts.cron_sync == 0 do
      IO.puts(:stderr, "#{@red}Error: --max-unattended applies to --cron-set or --cron-sync#{@reset}")
      System.halt(1)
    end

    if counts.no_start and counts.fork == 0 do
      IO.puts(:stderr, "#{@red}Error: --no-start applies to --fork#{@reset}")
      System.halt(1)
    end

    cond do
      counts.fork > 0 ->
        handle_service_fork(rest)

      counts.cron + counts.cron_set + counts.cron_sync + counts.cron_clear > 0 ->
        handle_service_cron(rest)

      true ->
        service_command(rest)
    end
  end
  defp dispatch(["snapshot" | rest]), do: snapshot_command(rest)
  defp dispatch(["image" | rest]), do: image_command(rest)
  defp dispatch(["key" | rest]), do: key_command(rest)
  defp dispatch(["languages" | rest]), do: languages_command(rest)
  defp dispatch(["paas" | rest]), do: paas_command(rest)
  defp dispatch(args), do: execute_command(args)

  defp extract_account_arg([], acc, rest_acc), do: {acc, Enum.reverse(rest_acc)}
  defp extract_account_arg(["--account"], _acc, _rest_acc) do
    IO.puts(:stderr, "Error: --account requires a non-negative integer argument")
    System.halt(1)
  end
  defp extract_account_arg(["--account", n_str | rest], _acc, rest_acc) do
    extract_account_arg(rest, parse_cli_account_arg(n_str), rest_acc)
  end
  defp extract_account_arg(["--account=" <> n_str | rest], _acc, rest_acc) do
    extract_account_arg(rest, parse_cli_account_arg(n_str), rest_acc)
  end
  defp extract_account_arg([arg | rest], acc, rest_acc) do
    extract_account_arg(rest, acc, [arg | rest_acc])
  end

  defp parse_cli_account_arg(n_str) do
    if Regex.match?(~r/\A[0-9]+\z/, n_str) do
      case Integer.parse(n_str) do
        {n, ""} when n >= 0 -> n
        _ ->
          IO.puts(:stderr, "Error: --account requires a non-negative integer argument")
          System.halt(1)
      end
    else
      IO.puts(:stderr, "Error: --account requires a non-negative integer argument")
      System.halt(1)
    end
  end

  # Global --os OS / --os=OS, validated before any request or credential lookup
  defp extract_os_arg([], os, rest_acc), do: {os, Enum.reverse(rest_acc)}
  defp extract_os_arg(["--os"], _os, _rest_acc) do
    IO.puts(:stderr, "Error: --os requires a value: linux or freebsd")
    System.halt(1)
  end
  defp extract_os_arg(["--os", value | rest], _os, rest_acc), do: extract_os_arg(rest, cli_os(value), rest_acc)
  defp extract_os_arg(["--os=" <> value | rest], _os, rest_acc), do: extract_os_arg(rest, cli_os(value), rest_acc)
  defp extract_os_arg([arg | rest], os, rest_acc), do: extract_os_arg(rest, os, [arg | rest_acc])

  defp cli_os(value) do
    normalize_os(value)
  rescue
    ArgumentError ->
      IO.puts(:stderr, "Error: invalid --os '#{value}' (expected linux or freebsd)")
      System.halt(1)
  end

  defp print_usage do
    IO.puts("Usage: un.ex [--account N] [options] <source_file>")
    IO.puts("       un.ex [--account N] -s <language> <code>")
    IO.puts("       un.ex [--account N] session [options]")
    IO.puts("       un.ex [--account N] service [options]")
    IO.puts("       un.ex [--account N] service env <action> <service_id>")
    IO.puts("       un.ex [--account N] snapshot [options]")
    IO.puts("       un.ex [--account N] image [options]")
    IO.puts("       un.ex [--account N] key [--buy-credit]   (buy credit)")
    IO.puts("       un.ex languages [--json]")
    IO.puts("       un.ex [--account N] paas logs [options]")
    IO.puts("")
    IO.puts("Global options:")
    IO.puts("  --account N    Use accounts.csv row N (bypasses env vars)")
    IO.puts("  --os OS        Target OS: linux (default) or freebsd (execute, session, service)")
    IO.puts("")
    IO.puts("Execute options: -a/--artifacts, -o/--output DIR (implies -a), -e KEY=VALUE, -f/--file FILE, -F/--file-path FILE, -n MODE, -v N")
    IO.puts("Session options: --list, --kill ID, --freeze ID, --unfreeze ID, --boost ID [--vcpu/-v N], --unboost ID, --shell/-s SHELL, --tmux, --screen, --snapshot ID, --restore ID")
    IO.puts("Service options: --list, --info ID, --logs ID, --tail ID, --name, --ports, --domains, --bootstrap, --dump-bootstrap ID [FILE], --dump-file FILE, -e KEY=VALUE, --env-file FILE")
    IO.puts("                --add-domain ID --domains DOMAINS, --remove-domain ID --domains DOMAINS, --set-domains ID --domains DOMAINS")
    IO.puts("                --unfreeze-on-demand, --set-unfreeze-on-demand ID true|false")
    IO.puts("                --show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID")
    IO.puts("                --fork ID [--name NAME] [--ports PORTS] [-v|--vcpu N] [-n|--network MODE] [--no-start] [--json]")
    IO.puts("                --cron ID [--json], --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N] [--json]")
    IO.puts("                --cron-sync ID [--max-unattended N] [--json], --cron-clear ID [--json]")
    IO.puts("Service env commands: status, set, export, delete")
    IO.puts("Snapshot options: --list, --info ID, --delete ID, --restore ID, --lock ID, --unlock ID, --clone ID --type TYPE")
    IO.puts("Image options: --list, --info ID, --delete ID, --lock ID, --unlock ID,")
    IO.puts("               --publish ID --source-type TYPE, --visibility ID MODE,")
    IO.puts("               --spawn ID, --clone ID, --name NAME, --ports PORTS,")
    IO.puts("               --owned, --shared, --public, --description TEXT,")
    IO.puts("               --grant ID KEY, --revoke ID KEY, --trusted ID, --transfer ID KEY")
    IO.puts("Languages options: --json (output as JSON array)")
    System.halt(1)
  end

  # Execute command
  # Inline code: un.ex [options] -s LANG 'CODE'
  # File:        un.ex [options] FILE
  # -a/--artifacts requests artifacts; -o/--output DIR implies -a.
  defp execute_command(args) do
    {file, opts} = parse_exec_args(args)

    {language, code} =
      case opts[:inline] do
        {lang, inline_code} ->
          {lang, inline_code}

        nil ->
          if is_nil(file) do
            IO.puts(:stderr, "Error: No source file specified")
            System.halt(1)
          end

          ext = Path.extname(file)
          lang = compound_language(file, false) || Map.get(@ext_map, ext)

          if is_nil(lang) do
            IO.puts(:stderr, "Error: Unknown extension: #{ext}")
            System.halt(1)
          end

          case File.read(file) do
            {:ok, c} ->
              {lang, c}

            {:error, reason} ->
              IO.puts(:stderr, "Error reading file: #{reason}")
              System.halt(1)
          end
      end

    api_key = get_api_key()
    json = build_execute_json(language, code, opts)
    response = curl_post(api_key, "/execute", json)
    result = cli_await_execute(api_key, cli_decode_json(response))

    stdout = if is_binary(result["stdout"]), do: result["stdout"], else: ""
    stderr = if is_binary(result["stderr"]), do: result["stderr"], else: ""
    if stdout != "", do: IO.write(stdout)
    if stderr != "", do: IO.write(:stderr, stderr)

    artifact_failures =
      if opts[:artifacts], do: save_artifacts(result["artifacts"], opts[:out_dir]), else: 0

    status = result["status"]

    exit_code =
      case result["exit_code"] do
        n when is_integer(n) -> n
        _ -> if status in [nil, "completed"], do: 0, else: 1
      end

    # failed / timeout / cancelled is never a success, whatever exit_code says
    exit_code = if exit_code == 0 and status in ["failed", "timeout", "cancelled"], do: 1, else: exit_code

    cond do
      exit_code != 0 -> System.halt(if exit_code > 0 and exit_code < 256, do: exit_code, else: 1)
      artifact_failures > 0 -> System.halt(1)
      true -> :ok
    end
  end

  # Decode a JSON object response; anything else is a hard error.
  defp cli_decode_json(response) do
    case (try do mini_json(response) rescue _ -> nil end) do
      %{} = m ->
        m

      _ ->
        IO.puts(:stderr, "#{@red}Error: unexpected response from API: #{String.slice(response, 0, 500)}#{@reset}")
        System.halt(1)
    end
  end

  @terminal_job_statuses ["completed", "failed", "timeout", "cancelled"]

  # POST /execute may answer HTTP 202 with a job_id while the run continues:
  # poll GET /jobs/ID until our job reaches a terminal status.
  defp cli_await_execute(api_key, result) do
    job_id = result["job_id"]
    status = result["status"]

    pending =
      is_binary(job_id) and job_id != "" and
        (status in ["pending", "running", "queued"] or
           (not Map.has_key?(result, "exit_code") and status not in @terminal_job_statuses))

    if pending do
      job_id =
        try do
          validate_resource_id!(job_id)
        rescue
          e in ArgumentError ->
            IO.puts(:stderr, "#{@red}Error: #{Exception.message(e)}#{@reset}")
            System.halt(1)
        end

      cli_poll_job(api_key, job_id, 0)
    else
      unwrap_job_result(result)
    end
  end

  @cli_poll_delays [300, 450, 700, 900, 650, 1600, 2000]
  @cli_max_polls 600

  defp cli_poll_job(_api_key, job_id, n) when n >= @cli_max_polls do
    IO.puts(:stderr, "#{@red}Error: job #{job_id} did not finish while polling#{@reset}")
    System.halt(1)
  end

  defp cli_poll_job(api_key, job_id, n) do
    Process.sleep(Enum.at(@cli_poll_delays, min(n, length(@cli_poll_delays) - 1)))
    job = cli_decode_json(curl_get(api_key, "/jobs/#{validate_resource_id!(job_id)}"))

    if job["status"] in @terminal_job_statuses do
      unwrap_job_result(job)
    else
      cli_poll_job(api_key, job_id, n + 1)
    end
  end

  # Strict basename for a server-supplied artifact filename: non-empty, at most
  # 255 bytes, valid UTF-8, not "." / "..", no leading "-", no "/" or "\\",
  # and no control bytes (< 0x20) or DEL.
  defp safe_artifact_filename?(name) when is_binary(name) and name != "" do
    byte_size(name) <= 255 and String.valid?(name) and name not in [".", ".."] and
      not String.starts_with?(name, "-") and
      not Enum.any?(:binary.bin_to_list(name), fn b -> b in [?/, ?\\, 0x7F] or b < 0x20 end)
  end

  defp safe_artifact_filename?(_), do: false

  defp decode_artifact_b64(encoded) do
    case Base.decode64(encoded, ignore: :whitespace) do
      {:ok, data} -> {:ok, data}
      :error -> Base.decode64(encoded, ignore: :whitespace, padding: false)
    end
  end

  # Write execute-response artifacts into out_dir (default "."; created 0700 if
  # missing). Unsafe names are skipped, a symlink at our target is refused, and
  # each file goes to an exclusive 0700 temp file renamed into place.
  # Returns our count of artifacts not saved.
  defp save_artifacts(artifacts, out_dir) when is_list(artifacts) and artifacts != [] do
    dir = out_dir || "."

    dir_ok =
      case File.lstat(dir) do
        {:ok, %File.Stat{type: :directory}} ->
          :ok

        {:ok, _} ->
          IO.puts(:stderr, "#{@red}Error: artifact output path is not a directory: #{dir}#{@reset}")
          :error

        {:error, :enoent} ->
          case File.mkdir_p(dir) do
            :ok ->
              File.chmod(dir, 0o700)
              :ok

            {:error, reason} ->
              IO.puts(:stderr, "#{@red}Error: cannot create artifact directory #{dir}: #{inspect(reason)}#{@reset}")
              :error
          end

        {:error, reason} ->
          IO.puts(:stderr, "#{@red}Error: cannot access artifact directory #{dir}: #{inspect(reason)}#{@reset}")
          :error
      end

    if dir_ok == :ok do
      Enum.count(artifacts, fn artifact -> save_artifact(artifact, dir) != :ok end)
    else
      length(artifacts)
    end
  end

  defp save_artifacts(_artifacts, _out_dir), do: 0

  defp save_artifact(artifact, dir) do
    filename = if is_map(artifact), do: artifact["filename"], else: nil

    encoded =
      cond do
        not is_map(artifact) -> nil
        is_binary(artifact["content_base64"]) -> artifact["content_base64"]
        is_binary(artifact["content"]) -> artifact["content"]
        true -> nil
      end

    cond do
      not safe_artifact_filename?(filename) ->
        IO.puts(:stderr, "Warning: skipping artifact with unsafe filename #{inspect(filename)}")
        :error

      is_nil(encoded) ->
        IO.puts(:stderr, "Warning: skipping artifact #{inspect(filename)} with no content")
        :error

      true ->
        case decode_artifact_b64(encoded) do
          {:ok, data} ->
            write_artifact(Path.join(dir, filename), dir, data)

          :error ->
            IO.puts(:stderr, "Warning: skipping artifact #{inspect(filename)}: invalid base64")
            :error
        end
    end
  end

  defp write_artifact(target, dir, data) do
    case File.lstat(target) do
      {:ok, %File.Stat{type: :symlink}} ->
        IO.puts(:stderr, "#{@red}Error: could not write artifact #{target}: refusing to write through symlink#{@reset}")
        :error

      _ ->
        rand = :crypto.strong_rand_bytes(8) |> Base.encode16(case: :lower)
        tmp = Path.join(dir, ".un-artifact.#{rand}.tmp")

        result =
          with :ok <- File.write(tmp, "", [:write, :exclusive]),
               :ok <- File.chmod(tmp, 0o700),
               :ok <- File.write(tmp, data),
               :ok <- File.rename(tmp, target) do
            :ok
          end

        case result do
          :ok ->
            IO.puts(:stderr, "Saved: #{target}")
            :ok

          {:error, reason} ->
            File.rm(tmp)
            IO.puts(:stderr, "#{@red}Error: could not write artifact #{target}: #{inspect(reason)}#{@reset}")
            :error
        end
    end
  end

  # Session command
  defp session_command(["--list" | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/sessions")
    IO.puts(response)
  end

  defp session_command(["--kill", session_id | _]) do
    api_key = get_api_key()
    curl_delete(api_key, "/sessions/#{cli_resource_id(session_id)}")
    IO.puts("#{@green}Session terminated: #{session_id}#{@reset}")
  end

  defp session_command(["--freeze", session_id | _]) do
    cli_session_freeze(session_id)
  end

  defp session_command(["--freeze"]) do
    IO.puts(:stderr, "#{@red}Error: --freeze requires session ID#{@reset}")
    System.halt(1)
  end

  defp session_command(["--unfreeze", session_id | _]) do
    cli_session_unfreeze(session_id)
  end

  defp session_command(["--unfreeze"]) do
    IO.puts(:stderr, "#{@red}Error: --unfreeze requires session ID#{@reset}")
    System.halt(1)
  end

  defp session_command(["--boost", session_id | rest]) do
    cli_session_boost(session_id, get_opt(rest, "--vcpu", "-v", nil))
  end

  defp session_command(["--boost"]) do
    IO.puts(:stderr, "#{@red}Error: --boost requires session ID#{@reset}")
    System.halt(1)
  end

  defp session_command(["--unboost", session_id | _]) do
    cli_session_unboost(session_id)
  end

  defp session_command(["--unboost"]) do
    IO.puts(:stderr, "#{@red}Error: --unboost requires session ID#{@reset}")
    System.halt(1)
  end

  defp session_command(["--snapshot", session_id | rest]) do
    api_key = get_api_key()
    name = get_opt(rest, "--snapshot-name", nil, nil)
    hot = "--hot" in rest
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    hot_json = if hot, do: ",\"hot\":true", else: ""
    json = "{#{String.slice(name_json <> hot_json, 1..-1)}}"
    response = curl_post(api_key, "/sessions/#{cli_resource_id(session_id)}/snapshot", json)
    IO.puts("#{@green}Snapshot created#{@reset}")
    IO.puts(response)
  end

  defp session_command(["--restore", snapshot_id | _rest]) do
    # --restore takes snapshot ID directly, calls /snapshots/:id/restore
    api_key = get_api_key()
    response = curl_post(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/restore", "{}")
    IO.puts("#{@green}Session restored from snapshot#{@reset}")
    IO.puts(response)
  end

  defp session_command(args) do
    validate_session_args(args)
    freeze_id = get_opt(args, "--freeze", nil, nil)
    unfreeze_id = get_opt(args, "--unfreeze", nil, nil)
    boost_id = get_opt(args, "--boost", nil, nil)
    unboost_id = get_opt(args, "--unboost", nil, nil)
    vcpu = get_opt(args, "--vcpu", "-v", nil)

    cond do
      not is_nil(freeze_id) ->
        cli_session_freeze(freeze_id)

      not is_nil(unfreeze_id) ->
        cli_session_unfreeze(unfreeze_id)

      not is_nil(boost_id) ->
        cli_session_boost(boost_id, vcpu)

      not is_nil(unboost_id) ->
        cli_session_unboost(unboost_id)

      true ->
        api_key = get_api_key()
        shell = get_opt(args, "--shell", "-s", "bash")
        network = get_opt(args, "--network", "-n", nil)
        input_files = get_all_input_files(args)

        multiplexer =
          Enum.reduce(args, nil, fn
            "--tmux", _acc -> "tmux"
            "--screen", _acc -> "screen"
            _, acc -> acc
          end)

        network_json = if network, do: ",\"network_mode\":\"#{escape_json(network)}\"", else: ""
        vcpu_json = if vcpu, do: ",\"vcpu\":#{cli_vcpu(vcpu)}", else: ""
        multiplexer_json = if multiplexer, do: ",\"multiplexer\":\"#{escape_json(multiplexer)}\"", else: ""
        input_files_json = build_input_files_json(input_files)

        os_json = os_json(Process.get(:target_os))

        json = "{\"shell\":\"#{escape_json(shell)}\"#{network_json}#{vcpu_json}#{multiplexer_json}#{input_files_json}#{os_json}}"
        response = curl_post(api_key, "/sessions", json)
        IO.puts("#{@yellow}Session created (WebSocket required)#{@reset}")
        IO.puts(response)
    end
  end

  defp cli_session_freeze(session_id) do
    api_key = get_api_key()
    curl_post(api_key, "/sessions/#{cli_resource_id(session_id)}/freeze", "{}")
    IO.puts("#{@green}Session frozen: #{session_id}#{@reset}")
  end

  defp cli_session_unfreeze(session_id) do
    api_key = get_api_key()
    curl_post(api_key, "/sessions/#{cli_resource_id(session_id)}/unfreeze", "{}")
    IO.puts("#{@green}Session unfreezing: #{session_id}#{@reset}")
  end

  defp cli_session_boost(session_id, vcpu_raw) do
    vcpu_int =
      if is_nil(vcpu_raw) do
        2
      else
        v = cli_vcpu(vcpu_raw)
        if v < 1 or v > 8 do
          IO.puts(:stderr, "#{@red}Error: --vcpu must be between 1 and 8#{@reset}")
          System.halt(1)
        end
        v
      end

    api_key = get_api_key()
    json = "{\"vcpu\":#{vcpu_int}}"
    curl_post(api_key, "/sessions/#{cli_resource_id(session_id)}/boost", json)
    IO.puts("#{@green}Session boosted to #{vcpu_int} vCPU: #{session_id}#{@reset}")
  end

  defp cli_session_unboost(session_id) do
    api_key = get_api_key()
    curl_post(api_key, "/sessions/#{cli_resource_id(session_id)}/unboost", "{}")
    IO.puts("#{@green}Session unboosted: #{session_id}#{@reset}")
  end

  defp validate_session_args([]), do: :ok
  defp validate_session_args(["--shell", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["-s", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args([flag, _ | rest]) when flag in ["-f", "--file", "-F", "--file-path"], do: validate_session_args(rest)
  defp validate_session_args([flag]) when flag in ["-f", "--file", "-F", "--file-path"] do
    IO.puts(:stderr, "#{@red}Error: #{flag} requires a value#{@reset}")
    System.halt(1)
  end
  defp validate_session_args(["-n", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--network", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["-v", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--vcpu", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["-k", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--freeze", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--freeze"]) do
    IO.puts(:stderr, "#{@red}Error: --freeze requires session ID#{@reset}")
    System.halt(1)
  end
  defp validate_session_args(["--unfreeze", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--unfreeze"]) do
    IO.puts(:stderr, "#{@red}Error: --unfreeze requires session ID#{@reset}")
    System.halt(1)
  end
  defp validate_session_args(["--boost", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--unboost", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--snapshot", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--restore", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--from", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--snapshot-name", _ | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--hot" | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--tmux" | rest]), do: validate_session_args(rest)
  defp validate_session_args(["--screen" | rest]), do: validate_session_args(rest)
  defp validate_session_args([arg | _]) do
    if String.starts_with?(arg, "-") do
      IO.puts(:stderr, "Unknown option: #{arg}")
      IO.puts(:stderr, "Usage: un.ex session [options]")
      System.halt(1)
    else
      validate_session_args([])
    end
  end

  # Service command
  defp service_command(["--list" | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/services")
    IO.puts(response)
  end

  defp service_command(["--info", service_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/services/#{cli_resource_id(service_id)}")
    IO.puts(response)
  end

  defp service_command(["--logs", service_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/services/#{cli_resource_id(service_id)}/logs?all=true")
    IO.puts(response)
  end

  defp service_command(["--logs"]) do
    IO.puts(:stderr, "#{@red}Error: --logs requires service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--tail", service_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/services/#{cli_resource_id(service_id)}/logs")
    IO.puts(response)
  end

  defp service_command(["--tail"]) do
    IO.puts(:stderr, "#{@red}Error: --tail requires service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--freeze", service_id | _]) do
    api_key = get_api_key()
    curl_post(api_key, "/services/#{cli_resource_id(service_id)}/freeze", "{}")
    IO.puts("#{@green}Service frozen: #{service_id}#{@reset}")
  end

  defp service_command(["--unfreeze", service_id | _]) do
    api_key = get_api_key()
    curl_post(api_key, "/services/#{cli_resource_id(service_id)}/unfreeze", "{}")
    IO.puts("#{@green}Service unfreezing: #{service_id}#{@reset}")
  end

  defp service_command(["--destroy", service_id | _]) do
    api_key = get_api_key()
    case curl_delete_with_sudo(api_key, "/services/#{cli_resource_id(service_id)}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Service destroyed: #{service_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Service destroyed: #{service_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp service_command(["--lock", service_id | _]) do
    api_key = get_api_key()
    curl_post(api_key, "/services/#{cli_resource_id(service_id)}/lock", "{}")
    IO.puts("#{@green}Service locked: #{service_id}#{@reset}")
  end

  defp service_command(["--unlock", service_id | _]) do
    api_key = get_api_key()
    case curl_post_with_sudo(api_key, "/services/#{cli_resource_id(service_id)}/unlock", "{}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Service unlocked: #{service_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Service unlocked: #{service_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp service_command(["--resize", service_id | rest]) do
    vcpu = get_opt(rest, "--vcpu", "-v", nil)

    if is_nil(vcpu) do
      IO.puts(:stderr, "#{@red}Error: --resize requires --vcpu N#{@reset}")
      System.halt(1)
    end

    vcpu_int = cli_vcpu(vcpu)

    if vcpu_int < 1 or vcpu_int > 8 do
      IO.puts(:stderr, "#{@red}Error: --vcpu must be between 1 and 8#{@reset}")
      System.halt(1)
    end

    api_key = get_api_key()
    json = "{\"vcpu\":#{vcpu_int}}"
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", json)
    ram = vcpu_int * 2
    IO.puts("#{@green}Service resized to #{vcpu_int} vCPU, #{ram} GB RAM#{@reset}")
  end

  defp service_command(["--set-unfreeze-on-demand", service_id, enabled | _]) do
    enabled_bool =
      case String.downcase(enabled) do
        v when v in ["true", "1", "yes", "on"] ->
          true
        v when v in ["false", "0", "no", "off"] ->
          false
        _ ->
          IO.puts(:stderr, "#{@red}Error: --set-unfreeze-on-demand requires true|false|1|0|yes|no|on|off (got '#{enabled}')#{@reset}")
          System.halt(1)
      end
    api_key = get_api_key()
    json = "{\"unfreeze_on_demand\":#{enabled_bool}}"
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", json)
    IO.puts("#{@green}Service unfreeze_on_demand set to #{enabled_bool}: #{service_id}#{@reset}")
  end

  defp service_command(["--set-unfreeze-on-demand" | _]) do
    IO.puts(:stderr, "#{@red}Error: --set-unfreeze-on-demand requires service ID and true|false#{@reset}")
    System.halt(1)
  end

  defp service_command(["--show-freeze-page", <<first, _::binary>> = service_id | _]) when first != ?- do
    api_key = get_api_key()
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", "{\"show_freeze_page\":true}")
    IO.puts("#{@green}Service show_freeze_page set to true: #{service_id}#{@reset}")
  end

  defp service_command(["--show-freeze-page" | _]) do
    IO.puts(:stderr, "#{@red}Error: --show-freeze-page requires a service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--no-show-freeze-page", <<first, _::binary>> = service_id | _]) when first != ?- do
    api_key = get_api_key()
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", "{\"show_freeze_page\":false}")
    IO.puts("#{@green}Service show_freeze_page set to false: #{service_id}#{@reset}")
  end

  defp service_command(["--no-show-freeze-page" | _]) do
    IO.puts(:stderr, "#{@red}Error: --no-show-freeze-page requires a service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--auto-unfreeze", <<first, _::binary>> = service_id | _]) when first != ?- do
    api_key = get_api_key()
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", "{\"unfreeze_on_demand\":true}")
    IO.puts("#{@green}Service unfreeze_on_demand set to true: #{service_id}#{@reset}")
  end

  defp service_command(["--auto-unfreeze" | _]) do
    IO.puts(:stderr, "#{@red}Error: --auto-unfreeze requires a service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--no-auto-unfreeze", <<first, _::binary>> = service_id | _]) when first != ?- do
    api_key = get_api_key()
    curl_patch(api_key, "/services/#{cli_resource_id(service_id)}", "{\"unfreeze_on_demand\":false}")
    IO.puts("#{@green}Service unfreeze_on_demand set to false: #{service_id}#{@reset}")
  end

  defp service_command(["--no-auto-unfreeze" | _]) do
    IO.puts(:stderr, "#{@red}Error: --no-auto-unfreeze requires a service ID#{@reset}")
    System.halt(1)
  end

  defp service_command(["--add-domain" | _] = args) do
    handle_service_domains(args, "--add-domain", "add")
  end

  defp service_command(["--remove-domain" | _] = args) do
    handle_service_domains(args, "--remove-domain", "remove")
  end

  defp service_command(["--set-domains" | _] = args) do
    handle_service_domains(args, "--set-domains", "custom_domains")
  end

  defp service_command(["--snapshot", service_id | rest]) do
    api_key = get_api_key()
    name = get_opt(rest, "--snapshot-name", nil, nil)
    hot = "--hot" in rest
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    hot_json = if hot, do: ",\"hot\":true", else: ""
    json = "{#{String.slice(name_json <> hot_json, 1..-1)}}"
    response = curl_post(api_key, "/services/#{cli_resource_id(service_id)}/snapshot", json)
    IO.puts("#{@green}Snapshot created#{@reset}")
    IO.puts(response)
  end

  defp service_command(["--restore", snapshot_id | _rest]) do
    # --restore takes snapshot ID directly, calls /snapshots/:id/restore
    api_key = get_api_key()
    response = curl_post(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/restore", "{}")
    IO.puts("#{@green}Service restored from snapshot#{@reset}")
    IO.puts(response)
  end

  defp service_command(["--redeploy", service_id | rest]) do
    api_key = get_api_key()
    bootstrap = get_opt(rest, "--bootstrap", nil, nil)
    bootstrap_file = get_opt(rest, "--bootstrap-file", nil, nil)
    input_files = get_all_input_files(rest)

    bootstrap_part = if bootstrap, do: "\"bootstrap\":\"#{escape_json(bootstrap)}\"", else: nil
    bootstrap_content_part =
      if bootstrap_file do
        case File.read(bootstrap_file) do
          {:ok, content} -> "\"bootstrap_content\":\"#{escape_json(content)}\""
          {:error, _} ->
            IO.puts(:stderr, "#{@red}Error: Bootstrap file not found: #{bootstrap_file}#{@reset}")
            System.halt(1)
        end
      else
        nil
      end
    input_files_raw = build_input_files_json(input_files)
    input_files_part =
      if input_files_raw != "", do: String.trim_leading(input_files_raw, ","), else: nil

    parts = Enum.reject([bootstrap_part, bootstrap_content_part, input_files_part], &is_nil/1)
    json = "{#{Enum.join(parts, ",")}}"
    curl_post(api_key, "/services/#{cli_resource_id(service_id)}/redeploy", json)
    IO.puts("#{@green}Service redeploying: #{service_id}#{@reset}")
  end

  defp service_command(["--execute", service_id, "--command", command | _]) do
    api_key = get_api_key()
    json = "{\"command\":\"#{escape_json(command)}\"}"
    response = curl_post(api_key, "/services/#{cli_resource_id(service_id)}/execute", json)
    result = cli_service_execute_result(response)

    if result.stdout != "", do: IO.write("#{@blue}#{result.stdout}#{@reset}")
    if result.stderr != "", do: IO.write(:stderr, "#{@red}#{result.stderr}#{@reset}")

    case result.exit_code do
      0 -> :ok
      code when is_integer(code) and code > 0 and code < 256 -> System.halt(code)
      _ -> System.halt(1)
    end
  end

  defp service_command(["--dump-bootstrap", service_id, "--dump-file", file | _]) do
    if file == "" or String.starts_with?(file, "-") do
      IO.puts(:stderr, "#{@red}Error: --dump-file requires a file path#{@reset}")
      System.halt(1)
    end
    dump_bootstrap_to_file(service_id, file)
  end

  defp service_command(["--dump-bootstrap", _service_id, "--dump-file"]) do
    IO.puts(:stderr, "#{@red}Error: --dump-file requires a file path#{@reset}")
    System.halt(1)
  end

  defp service_command(["--dump-file", file, "--dump-bootstrap", service_id | _]) do
    if file == "" or String.starts_with?(file, "-") do
      IO.puts(:stderr, "#{@red}Error: --dump-file requires a file path#{@reset}")
      System.halt(1)
    end
    dump_bootstrap_to_file(service_id, file)
  end

  defp service_command(["--dump-file" | rest]) do
    case rest do
      [path | _] when path != "" ->
        if String.starts_with?(path, "-") do
          IO.puts(:stderr, "#{@red}Error: --dump-file requires a file path#{@reset}")
        else
          IO.puts(:stderr, "#{@red}Error: --dump-file requires --dump-bootstrap ID#{@reset}")
        end
      _ ->
        IO.puts(:stderr, "#{@red}Error: --dump-file requires a file path#{@reset}")
    end
    System.halt(1)
  end

  defp service_command(["--dump-bootstrap", service_id, file | _]) do
    dump_bootstrap_to_file(service_id, file)
  end

  defp service_command(["--dump-bootstrap", service_id | _]) do
    api_key = get_api_key()
    IO.puts(:stderr, "Fetching bootstrap script from #{service_id}...")
    json = "{\"command\":\"cat /tmp/bootstrap.sh\"}"
    response = curl_post(api_key, "/services/#{cli_resource_id(service_id)}/execute", json)

    case cli_service_execute_result(response).stdout do
      "" ->
        IO.puts(:stderr, "#{@red}Error: Failed to fetch bootstrap (service not running or no bootstrap file)#{@reset}")
        System.halt(1)
      script ->
        IO.write(script)
    end
  end

  defp service_command(["env", "status", service_id | _]) do
    response = service_env_status(service_id)
    has_vault = extract_json_value(response, "has_vault") == "true"
    if has_vault do
      IO.puts("#{@green}Vault: configured#{@reset}")
      env_count = extract_json_value(response, "env_count")
      if env_count, do: IO.puts("Variables: #{env_count}")
      updated_at = extract_json_value(response, "updated_at")
      if updated_at, do: IO.puts("Updated: #{updated_at}")
    else
      IO.puts("#{@yellow}Vault: not configured#{@reset}")
    end
  end

  defp service_command(["env", "set", service_id | rest]) do
    envs = get_all_opts(rest, ["-e", "--env"])
    env_file = get_opt(rest, "--env-file", nil, nil)
    if Enum.empty?(envs) and is_nil(env_file) do
      IO.puts(:stderr, "#{@red}Error: service env set requires -e or --env-file#{@reset}")
      System.halt(1)
    end
    env_content = build_env_content(envs, env_file)
    if cli_service_env_set(service_id, env_content) do
      IO.puts("#{@green}Vault updated for service #{service_id}#{@reset}")
    else
      IO.puts(:stderr, "#{@red}Error: Failed to update vault#{@reset}")
      System.halt(1)
    end
  end

  defp service_command(["env", "export", service_id | _]) do
    response = cli_service_env_export(service_id)
    content = extract_json_value(response, "env") || extract_json_value(response, "content")
    if content, do: IO.write(content)
  end

  defp service_command(["env", "delete", service_id | _]) do
    if cli_service_env_delete(service_id) do
      IO.puts("#{@green}Vault deleted for service #{service_id}#{@reset}")
    else
      IO.puts(:stderr, "#{@red}Error: Failed to delete vault#{@reset}")
      System.halt(1)
    end
  end

  defp service_command(["env" | _]) do
    IO.puts(:stderr, "#{@red}Error: Usage: un.ex service env <status|set|export|delete> <service_id>#{@reset}")
    System.halt(1)
  end

  defp service_command(args) do
    cond do
      "--add-domain" in args -> handle_service_domains(args, "--add-domain", "add")
      "--remove-domain" in args -> handle_service_domains(args, "--remove-domain", "remove")
      "--set-domains" in args -> handle_service_domains(args, "--set-domains", "custom_domains")
      true ->
        name = get_opt(args, "--name", nil, nil)

        if is_nil(name) do
          IO.puts(:stderr, "Error: --name required to create service")
          System.halt(1)
        end

        api_key = get_api_key()
        ports = get_opt(args, "--ports", nil, nil)
        domains = get_opt(args, "--domains", nil, nil)
        bootstrap = get_opt(args, "--bootstrap", nil, nil)
        bootstrap_file = get_opt(args, "--bootstrap-file", nil, nil)
        network = get_opt(args, "--network", "-n", nil)
        vcpu = get_opt(args, "--vcpu", "-v", nil)
        service_type = get_opt(args, "--type", nil, nil)
        unfreeze_on_demand = "--unfreeze-on-demand" in args
        input_files = get_all_input_files(args)
        envs = get_all_opts(args, ["-e", "--env"])
        env_file = get_opt(args, "--env-file", nil, nil)

        ports_json = if ports, do: ",\"ports\":[#{ports_json_list(ports)}]", else: ""
        domains_json = if domains, do: ",\"custom_domains\":[#{domains_json_list(domains)}]", else: ""
        bootstrap_json = if bootstrap, do: ",\"bootstrap\":\"#{escape_json(bootstrap)}\"", else: ""
        bootstrap_content_json = if bootstrap_file do
          case File.read(bootstrap_file) do
            {:ok, content} -> ",\"bootstrap_content\":\"#{escape_json(content)}\""
            {:error, _} ->
              IO.puts(:stderr, "#{@red}Error: Bootstrap file not found: #{bootstrap_file}#{@reset}")
              System.halt(1)
          end
        else
          ""
        end
        network_json = if network, do: ",\"network_mode\":\"#{escape_json(network)}\"", else: ""
        vcpu_json = if vcpu, do: ",\"vcpu\":#{cli_vcpu(vcpu)}", else: ""
        type_json = if service_type, do: ",\"service_type\":\"#{escape_json(service_type)}\"", else: ""
        unfreeze_on_demand_json = if unfreeze_on_demand, do: ",\"unfreeze_on_demand\":true", else: ""
        input_files_json = build_input_files_json(input_files)

        os_json = os_json(Process.get(:target_os))

        json = "{\"name\":\"#{escape_json(name)}\"#{ports_json}#{domains_json}#{bootstrap_json}#{bootstrap_content_json}#{network_json}#{vcpu_json}#{type_json}#{unfreeze_on_demand_json}#{input_files_json}#{os_json}}"
        response = curl_post(api_key, "/services", json)
        IO.puts("#{@green}Service created#{@reset}")
        IO.puts(response)

        # Auto-set vault if env vars were provided
        service_id = extract_json_value(response, "service_id") || extract_json_value(response, "id")
        wants_vault = not Enum.empty?(envs) or env_file != nil

        if wants_vault and is_nil(service_id) do
          IO.puts(:stderr, "#{@red}Error: no service id in response; vault not set#{@reset}")
          System.halt(1)
        end

        if service_id && wants_vault do
          env_content = build_env_content(envs, env_file)
          if String.length(env_content) > 0 do
            if cli_service_env_set(service_id, env_content) do
              IO.puts("#{@green}Vault configured with environment variables#{@reset}")
            else
              IO.puts("#{@yellow}Warning: Failed to set vault#{@reset}")
            end
          end
        end
    end
  end

  defp handle_service_fork(args) do
    opts = parse_service_fork_args(args, %{
      fork_id: nil,
      name: nil,
      ports: nil,
      vcpu: nil,
      network: nil,
      no_start: false,
      json: false
    })

    service_id = opts.fork_id

    if is_nil(service_id) or service_id == "" or String.starts_with?(service_id, "-") do
      IO.puts(:stderr, "#{@red}Error: --fork requires a service ID#{@reset}")
      System.halt(1)
    end

    sid = cli_resource_id(service_id)
    parts = []

    parts =
      if opts.name && opts.name != "" do
        parts ++ ["\"name\":\"#{escape_json(opts.name)}\""]
      else
        parts
      end

    parts =
      if not is_nil(opts.ports) do
        parts ++ ["\"ports\":[#{ports_json_list(opts.ports)}]"]
      else
        parts
      end

    parts =
      if not is_nil(opts.vcpu) do
        case Integer.parse(to_string(opts.vcpu)) do
          {n, ""} when n >= 1 and n <= 8 ->
            parts ++ ["\"vcpu\":#{n}"]

          _ ->
            IO.puts(:stderr, "#{@red}Error: invalid --vcpu '#{opts.vcpu}' (expected integer 1-8)#{@reset}")
            System.halt(1)
        end
      else
        parts
      end

    parts =
      if not is_nil(opts.network) and opts.network != "" do
        if opts.network in ["zerotrust", "semitrusted"] do
          parts ++ ["\"network_mode\":\"#{opts.network}\""]
        else
          IO.puts(:stderr, "#{@red}Error: invalid --network '#{opts.network}' (expected zerotrust or semitrusted)#{@reset}")
          System.halt(1)
        end
      else
        parts
      end

    parts =
      if opts.no_start do
        parts ++ ["\"start\":false"]
      else
        parts
      end

    json = "{#{Enum.join(parts, ",")}}"
    api_key = get_api_key()
    response = curl_post(api_key, "/services/#{sid}/fork", json)

    if opts.json do
      IO.puts(response)
    else
      new_id = extract_json_value(response, "id") || extract_json_value(response, "service_id") || ""
      new_name = extract_json_value(response, "name")
      forked_from = extract_json_value(response, "forked_from")
      url = extract_json_value(response, "url")
      status = extract_json_value(response, "status")
      IO.puts("#{@green}Service forked: #{new_id}#{@reset}")
      if new_name, do: IO.puts("Name: #{new_name}")
      if forked_from, do: IO.puts("Forked from: #{forked_from}")
      if url, do: IO.puts("URL: #{url}")
      if status, do: IO.puts("Status: #{status}")
    end
  end

  defp parse_service_fork_args([], acc), do: acc

  defp parse_service_fork_args(["--fork", id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --fork requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_fork_args(rest, %{acc | fork_id: id})
  end

  defp parse_service_fork_args(["--fork"], _acc) do
    IO.puts(:stderr, "#{@red}Error: --fork requires a service ID#{@reset}")
    System.halt(1)
  end

  defp parse_service_fork_args(["--fork=" <> id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --fork requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_fork_args(rest, %{acc | fork_id: id})
  end

  defp parse_service_fork_args(["--name", val | rest], acc) do
    parse_service_fork_args(rest, %{acc | name: val})
  end

  defp parse_service_fork_args(["--name=" <> val | rest], acc) do
    parse_service_fork_args(rest, %{acc | name: val})
  end

  defp parse_service_fork_args(["--ports", val | rest], acc) do
    parse_service_fork_args(rest, %{acc | ports: val})
  end

  defp parse_service_fork_args(["--ports=" <> val | rest], acc) do
    parse_service_fork_args(rest, %{acc | ports: val})
  end

  defp parse_service_fork_args([flag, val | rest], acc) when flag in ["-v", "--vcpu"] do
    parse_service_fork_args(rest, %{acc | vcpu: val})
  end

  defp parse_service_fork_args(["--vcpu=" <> val | rest], acc) do
    parse_service_fork_args(rest, %{acc | vcpu: val})
  end

  defp parse_service_fork_args([flag, val | rest], acc) when flag in ["-n", "--network"] do
    parse_service_fork_args(rest, %{acc | network: val})
  end

  defp parse_service_fork_args(["--network=" <> val | rest], acc) do
    parse_service_fork_args(rest, %{acc | network: val})
  end

  defp parse_service_fork_args(["--no-start" | rest], acc) do
    parse_service_fork_args(rest, %{acc | no_start: true})
  end

  defp parse_service_fork_args(["--json" | rest], acc) do
    parse_service_fork_args(rest, %{acc | json: true})
  end

  defp parse_service_fork_args([_ | rest], acc) do
    parse_service_fork_args(rest, acc)
  end

  defp scan_service_fork_cron_flags([], acc), do: acc
  defp scan_service_fork_cron_flags(["--" | _], acc), do: acc

  defp scan_service_fork_cron_flags(["--fork" | rest], acc) do
    next = case rest do
      [_ | tail] -> tail
      [] -> []
    end
    scan_service_fork_cron_flags(next, %{acc | fork: acc.fork + 1})
  end

  defp scan_service_fork_cron_flags(["--fork=" <> _ | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | fork: acc.fork + 1})
  end

  defp scan_service_fork_cron_flags(["--no-start" | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | no_start: true})
  end

  defp scan_service_fork_cron_flags(["--cron" | rest], acc) do
    next = case rest do
      [_ | tail] -> tail
      [] -> []
    end
    scan_service_fork_cron_flags(next, %{acc | cron: acc.cron + 1})
  end

  defp scan_service_fork_cron_flags(["--cron=" <> _ | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | cron: acc.cron + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-set" | rest], acc) do
    next = case rest do
      [_, _, _ | tail] -> tail
      _ -> []
    end
    scan_service_fork_cron_flags(next, %{acc | cron_set: acc.cron_set + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-set=" <> _ | rest], acc) do
    next = case rest do
      [_, _ | tail] -> tail
      _ -> []
    end
    scan_service_fork_cron_flags(next, %{acc | cron_set: acc.cron_set + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-sync" | rest], acc) do
    next = case rest do
      [_ | tail] -> tail
      [] -> []
    end
    scan_service_fork_cron_flags(next, %{acc | cron_sync: acc.cron_sync + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-sync=" <> _ | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | cron_sync: acc.cron_sync + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-clear" | rest], acc) do
    next = case rest do
      [_ | tail] -> tail
      [] -> []
    end
    scan_service_fork_cron_flags(next, %{acc | cron_clear: acc.cron_clear + 1})
  end

  defp scan_service_fork_cron_flags(["--cron-clear=" <> _ | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | cron_clear: acc.cron_clear + 1})
  end

  defp scan_service_fork_cron_flags(["--max-unattended" | rest], acc) do
    next = case rest do
      [_ | tail] -> tail
      [] -> []
    end
    scan_service_fork_cron_flags(next, %{acc | max_unattended: true})
  end

  defp scan_service_fork_cron_flags(["--max-unattended=" <> _ | rest], acc) do
    scan_service_fork_cron_flags(rest, %{acc | max_unattended: true})
  end

  defp scan_service_fork_cron_flags([_ | rest], acc) do
    scan_service_fork_cron_flags(rest, acc)
  end

  defp handle_service_cron(args) do
    opts = parse_service_cron_args(args, %{
      action: nil,
      service_id: nil,
      schedule: nil,
      command: nil,
      max_unattended: nil,
      json: false
    })

    sid = cli_resource_id(opts.service_id)

    case opts.action do
      :cron ->
        api_key = get_api_key()
        response = curl_get(api_key, "/services/#{sid}/cron")

        if opts.json do
          IO.puts(response)
        else
          print_cron_state(response, opts.service_id)
        end

      :cron_set ->
        if is_nil(opts.schedule) or opts.schedule == "" or is_nil(opts.command) or opts.command == "" do
          IO.puts(:stderr, "#{@red}Error: --cron-set needs a non-empty schedule and command#{@reset}")
          System.halt(1)
        end

        mu_part =
          case opts.max_unattended do
            nil -> ""
            v -> ",\"max_unattended\":#{v}"
          end

        json =
          "{\"entries\":[{\"schedule\":\"#{escape_json(opts.schedule)}\",\"command\":\"#{escape_json(opts.command)}\"}]#{mu_part}}"

        api_key = get_api_key()
        response = curl_put(api_key, "/services/#{sid}/cron", json)

        if opts.json do
          IO.puts(response)
        else
          IO.puts("#{@green}Cron updated#{@reset}")
          print_cron_state(response, opts.service_id)
        end

      :cron_sync ->
        mu_part =
          case opts.max_unattended do
            nil -> ""
            v -> ",\"max_unattended\":#{v}"
          end

        json = "{\"sync_crontab\":true#{mu_part}}"
        api_key = get_api_key()
        response = curl_put(api_key, "/services/#{sid}/cron", json)

        if opts.json do
          IO.puts(response)
        else
          IO.puts("#{@green}Cron updated#{@reset}")
          print_cron_state(response, opts.service_id)
        end

      :cron_clear ->
        api_key = get_api_key()
        response = curl_delete(api_key, "/services/#{sid}/cron")

        if opts.json do
          IO.puts(response)
        else
          IO.puts("#{@green}Cron cleared for #{opts.service_id}#{@reset}")
        end
    end
  end

  defp parse_cli_max_unattended(raw) do
    if Regex.match?(~r/\A[0-9]+\z/, raw) do
      case Integer.parse(raw) do
        {n, ""} when n >= 1 and n <= 100 ->
          n

        _ ->
          IO.puts(:stderr, "#{@red}Error: --max-unattended must be an integer between 1 and 100 (got '#{raw}')#{@reset}")
          System.halt(1)
      end
    else
      IO.puts(:stderr, "#{@red}Error: --max-unattended must be an integer between 1 and 100 (got '#{raw}')#{@reset}")
      System.halt(1)
    end
  end

  defp parse_service_cron_args([], acc), do: acc

  defp parse_service_cron_args(["--cron", id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron, service_id: id})
  end

  defp parse_service_cron_args(["--cron"], _acc) do
    IO.puts(:stderr, "#{@red}Error: --cron requires a service ID#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--cron=" <> id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron, service_id: id})
  end

  defp parse_service_cron_args(["--cron-set", id, sched, cmd | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_set, service_id: id, schedule: sched, command: cmd})
  end

  defp parse_service_cron_args(["--cron-set" | _], _acc) do
    IO.puts(:stderr, "#{@red}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--cron-set=" <> id, sched, cmd | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_set, service_id: id, schedule: sched, command: cmd})
  end

  defp parse_service_cron_args(["--cron-set=" <> _ | _], _acc) do
    IO.puts(:stderr, "#{@red}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--cron-sync", id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-sync requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_sync, service_id: id})
  end

  defp parse_service_cron_args(["--cron-sync"], _acc) do
    IO.puts(:stderr, "#{@red}Error: --cron-sync requires a service ID#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--cron-sync=" <> id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-sync requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_sync, service_id: id})
  end

  defp parse_service_cron_args(["--cron-clear", id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-clear requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_clear, service_id: id})
  end

  defp parse_service_cron_args(["--cron-clear"], _acc) do
    IO.puts(:stderr, "#{@red}Error: --cron-clear requires a service ID#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--cron-clear=" <> id | rest], acc) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: --cron-clear requires a service ID#{@reset}")
      System.halt(1)
    end

    parse_service_cron_args(rest, %{acc | action: :cron_clear, service_id: id})
  end

  defp parse_service_cron_args(["--max-unattended", raw | rest], acc) do
    n = parse_cli_max_unattended(raw)
    parse_service_cron_args(rest, %{acc | max_unattended: n})
  end

  defp parse_service_cron_args(["--max-unattended"], _acc) do
    IO.puts(:stderr, "#{@red}Error: --max-unattended requires an integer between 1 and 100#{@reset}")
    System.halt(1)
  end

  defp parse_service_cron_args(["--max-unattended=" <> raw | rest], acc) do
    n = parse_cli_max_unattended(raw)
    parse_service_cron_args(rest, %{acc | max_unattended: n})
  end

  defp parse_service_cron_args(["--json" | rest], acc) do
    parse_service_cron_args(rest, %{acc | json: true})
  end

  defp parse_service_cron_args([_ | rest], acc) do
    parse_service_cron_args(rest, acc)
  end

  defp print_cron_state(response, service_id) do
    IO.puts("Cron for #{service_id}")

    case Regex.run(~r/"paused"\s*:\s*(true|false)/, response) do
      [_, "true"] ->
        why = extract_json_value(response, "pause_reason") || extract_json_value(response, "paused_reason")
        if why && why != "", do: IO.puts("  Paused: yes (#{why})"), else: IO.puts("  Paused: yes")

      [_, "false"] ->
        IO.puts("  Paused: no")

      _ ->
        :ok
    end

    runs = extract_json_int(response, "unattended_runs")
    max_u = extract_json_int(response, "max_unattended")

    if runs != nil or max_u != nil do
      IO.puts("  Unattended runs: #{runs || 0}/#{max_u || "N/A"}")
    end

    nxt = extract_json_value(response, "next_run_at") || extract_json_value(response, "next_run")
    IO.puts("  Next run: #{if nxt && nxt != "", do: nxt, else: "N/A"}")

    entries =
      Regex.scan(~r/\{[^{}]*"schedule"\s*:\s*"((?:[^"\\]|\\.)*)"[^{}]*\}/, response)
      |> Enum.map(fn [obj, _] ->
        {extract_json_value(obj, "schedule") || "?", extract_json_value(obj, "command") || ""}
      end)

    if entries == [] do
      IO.puts("  Entries: none")
    else
      IO.puts("  Entries:")
      Enum.each(entries, fn {sched, cmd} ->
        IO.puts("    #{String.pad_trailing(sched, 16)} #{cmd}")
      end)
    end
  end

  defp handle_service_domains(args, flag, wire_key) do
    {service_id, has_domains, domains_raw} = parse_service_domains_args(args, flag, nil, false, "")

    if is_nil(service_id) or service_id == "" or String.starts_with?(service_id, "-") do
      IO.puts(:stderr, "#{@red}Error: #{flag} requires a service ID#{@reset}")
      System.halt(1)
    end

    if not has_domains do
      IO.puts(:stderr, "#{@red}Error: --domains required with #{flag}#{@reset}")
      System.halt(1)
    end

    domains =
      domains_raw
      |> String.split(",")
      |> Enum.map(&String.trim/1)
      |> Enum.reject(&(&1 == ""))

    if wire_key in ["add", "remove"] and domains == [] do
      IO.puts(:stderr, "#{@red}Error: --domains must contain at least one domain#{@reset}")
      System.halt(1)
    end

    api_key = get_api_key()
    items = Enum.map_join(domains, ",", &"\"#{escape_json(&1)}\"")
    json = "{\"#{wire_key}\":[#{items}]}"
    response = curl_put(api_key, "/services/#{cli_resource_id(service_id)}/domains", json)
    IO.puts(response)
  end

  defp parse_service_domains_args([], _flag, sid, has_domains, domains_raw) do
    {sid, has_domains, domains_raw}
  end

  defp parse_service_domains_args([flag, id | rest], flag, _sid, has_domains, domains_raw) do
    if id == "" or String.starts_with?(id, "-") do
      IO.puts(:stderr, "#{@red}Error: #{flag} requires a service ID#{@reset}")
      System.halt(1)
    end
    parse_service_domains_args(rest, flag, id, has_domains, domains_raw)
  end

  defp parse_service_domains_args([flag], flag, _sid, _has_domains, _domains_raw) do
    IO.puts(:stderr, "#{@red}Error: #{flag} requires a service ID#{@reset}")
    System.halt(1)
  end

  defp parse_service_domains_args(["--domains", val | rest], flag, sid, _has_domains, _domains_raw) do
    parse_service_domains_args(rest, flag, sid, true, val)
  end

  defp parse_service_domains_args(["--domains"], _flag, _sid, _has_domains, _domains_raw) do
    IO.puts(:stderr, "#{@red}Error: --domains requires a value#{@reset}")
    System.halt(1)
  end

  defp parse_service_domains_args([_other | rest], flag, sid, has_domains, domains_raw) do
    parse_service_domains_args(rest, flag, sid, has_domains, domains_raw)
  end

  defp dump_bootstrap_to_file(service_id, file) do
    api_key = get_api_key()
    IO.puts(:stderr, "Fetching bootstrap script from #{service_id}...")
    json = "{\"command\":\"cat /tmp/bootstrap.sh\"}"
    response = curl_post(api_key, "/services/#{cli_resource_id(service_id)}/execute", json)

    case cli_service_execute_result(response).stdout do
      "" ->
        IO.puts(:stderr, "#{@red}Error: Failed to fetch bootstrap (service not running or no bootstrap file)#{@reset}")
        System.halt(1)
      script ->
        case write_private_atomic(file, script, 0o700) do
          :ok ->
            IO.puts("Bootstrap saved to #{file}")

          {:error, reason} ->
            IO.puts(:stderr, "#{@red}Error: cannot write #{file}: #{inspect(reason)}#{@reset}")
            System.halt(1)
        end
    end
  end

  # Snapshot command
  defp snapshot_command(["--list" | _]) do
    snapshot_command(["-l"])
  end

  defp snapshot_command(["-l" | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/snapshots")
    IO.puts(response)
  end

  defp snapshot_command(["--info", snapshot_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}")
    IO.puts(response)
  end

  defp snapshot_command(["--delete", snapshot_id | _]) do
    api_key = get_api_key()
    case curl_delete_with_sudo(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Snapshot deleted: #{snapshot_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Snapshot deleted: #{snapshot_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp snapshot_command(["--lock", snapshot_id | _]) do
    api_key = get_api_key()
    curl_post(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/lock", "{}")
    IO.puts("#{@green}Snapshot locked: #{snapshot_id}#{@reset}")
  end

  defp snapshot_command(["--unlock", snapshot_id | _]) do
    api_key = get_api_key()
    case curl_post_with_sudo(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/unlock", "{}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Snapshot unlocked: #{snapshot_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Snapshot unlocked: #{snapshot_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp snapshot_command(["--restore", snapshot_id | _]) do
    if snapshot_id == "" or String.starts_with?(snapshot_id, "-") do
      IO.puts(:stderr, "#{@red}Error: --restore requires snapshot ID#{@reset}")
      System.halt(1)
    end
    api_key = get_api_key()
    response = curl_post(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/restore", "{}")
    IO.puts("#{@green}Snapshot restored: #{snapshot_id}#{@reset}")
    IO.puts(response)
  end

  defp snapshot_command(["--restore"]) do
    IO.puts(:stderr, "#{@red}Error: --restore requires snapshot ID#{@reset}")
    System.halt(1)
  end

  defp snapshot_command(["--clone", snapshot_id | rest]) do
    api_key = get_api_key()
    clone_type = get_opt(rest, "--type", nil, nil)
    name = get_opt(rest, "--name", nil, nil)
    shell = get_opt(rest, "--shell", nil, nil)
    ports = get_opt(rest, "--ports", nil, nil)

    if !clone_type do
      IO.puts(:stderr, "#{@red}Error: --type required (session or service)#{@reset}")
      System.halt(1)
    end

    type_json = "\"type\":\"#{escape_json(clone_type)}\""
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    shell_json = if shell, do: ",\"shell\":\"#{escape_json(shell)}\"", else: ""
    ports_json = if ports, do: ",\"ports\":[#{ports_json_list(ports)}]", else: ""
    json = "{#{type_json}#{name_json}#{shell_json}#{ports_json}}"

    response = curl_post(api_key, "/snapshots/#{cli_resource_id(snapshot_id)}/clone", json)
    IO.puts("#{@green}Created from snapshot#{@reset}")
    IO.puts(response)
  end

  defp snapshot_command(_) do
    IO.puts(:stderr, "Error: Use --list, --info ID, --delete ID, --restore ID, --lock ID, --unlock ID, or --clone ID --type TYPE")
    System.halt(1)
  end

  # Image command
  defp image_command(["--list" | _]) do
    image_command(["-l"])
  end

  defp image_command(["-l" | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/images")
    IO.puts(response)
  end

  defp image_command([filter_flag | _]) when filter_flag in ["--owned", "--shared", "--public"] do
    filter = String.trim_leading(filter_flag, "-")
    unless filter in ["owned", "shared", "public"] do
      IO.puts(:stderr, "#{@red}Error: invalid image filter '#{filter}' (expected owned, shared, or public)#{@reset}")
      System.halt(1)
    end
    api_key = get_api_key()
    response = curl_get(api_key, "/images/#{filter}")
    IO.puts(response)
  end

  defp image_command(["--grant", image_id, key | _]) do
    api_key = get_api_key()
    json = "{\"api_key\":\"#{escape_json(key)}\"}"
    response = curl_post(api_key, "/images/#{cli_resource_id(image_id)}/grant", json)
    cli_image_check_error(response)
    IO.puts("#{@green}Image #{image_id} access granted to #{key}#{@reset}")
  end

  defp image_command(["--revoke", image_id, key | _]) do
    api_key = get_api_key()
    json = "{\"api_key\":\"#{escape_json(key)}\"}"
    response = curl_post(api_key, "/images/#{cli_resource_id(image_id)}/revoke", json)
    cli_image_check_error(response)
    IO.puts("#{@green}Image #{image_id} access revoked from #{key}#{@reset}")
  end

  defp image_command(["--transfer", image_id, key | _]) do
    api_key = get_api_key()
    json = "{\"to_api_key\":\"#{escape_json(key)}\"}"
    response = curl_post(api_key, "/images/#{cli_resource_id(image_id)}/transfer", json)
    cli_image_check_error(response)
    IO.puts("#{@green}Image #{image_id} transferred to #{key}#{@reset}")
  end

  defp image_command(["--trusted", image_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/images/#{cli_resource_id(image_id)}/trusted")
    cli_image_check_error(response)
    case trusted_keys_from_response(response) do
      [] -> IO.puts("No trusted API keys.")
      keys -> Enum.each(keys, &IO.puts/1)
    end
  end

  defp image_command([flag | _]) when flag in ["--grant", "--revoke", "--transfer"] do
    IO.puts(:stderr, "#{@red}Error: #{flag} requires ID KEY#{@reset}")
    System.halt(1)
  end

  defp image_command(["--trusted" | _]) do
    IO.puts(:stderr, "#{@red}Error: --trusted requires ID#{@reset}")
    System.halt(1)
  end

  defp image_command(["--info", image_id | _]) do
    api_key = get_api_key()
    response = curl_get(api_key, "/images/#{cli_resource_id(image_id)}")
    IO.puts(response)
  end

  defp image_command(["--delete", image_id | _]) do
    api_key = get_api_key()
    case curl_delete_with_sudo(api_key, "/images/#{cli_resource_id(image_id)}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Image deleted: #{image_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Image deleted: #{image_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp image_command(["--lock", image_id | _]) do
    api_key = get_api_key()
    curl_post(api_key, "/images/#{cli_resource_id(image_id)}/lock", "{}")
    IO.puts("#{@green}Image locked: #{image_id}#{@reset}")
  end

  defp image_command(["--unlock", image_id | _]) do
    api_key = get_api_key()
    case curl_post_with_sudo(api_key, "/images/#{cli_resource_id(image_id)}/unlock", "{}") do
      {:ok, _, _} ->
        IO.puts("#{@green}Image unlocked: #{image_id}#{@reset}")
      {:ok, _} ->
        IO.puts("#{@green}Image unlocked: #{image_id}#{@reset}")
      {:error, :cancelled} ->
        System.halt(1)
      {:error, msg} ->
        IO.puts(:stderr, "#{@red}Error: #{msg}#{@reset}")
        System.halt(1)
    end
  end

  defp image_command(["--publish", source_id | rest]) do
    source_type = get_opt(rest, "--source-type", nil, nil)
    if is_nil(source_type) do
      IO.puts(:stderr, "#{@red}Error: --source-type required (service or snapshot)#{@reset}")
      System.halt(1)
    end
    api_key = get_api_key()
    name = get_opt(rest, "--name", nil, nil)
    description = get_opt(rest, "--description", nil, nil)
    name_json = if name, do: ",\"name\":\"#{escape_json(name)}\"", else: ""
    desc_json = if description, do: ",\"description\":\"#{escape_json(description)}\"", else: ""
    json = "{\"source_type\":\"#{escape_json(source_type)}\",\"source_id\":\"#{escape_json(source_id)}\"#{name_json}#{desc_json}}"
    response = curl_post(api_key, "/images", json)
    IO.puts("#{@green}Image published#{@reset}")
    IO.puts(response)
  end

  defp image_command(["--visibility", image_id, mode | _]) do
    api_key = get_api_key()
    json = "{\"visibility\":\"#{escape_json(mode)}\"}"
    curl_post(api_key, "/images/#{cli_resource_id(image_id)}/visibility", json)
    IO.puts("#{@green}Image visibility set to #{mode}#{@reset}")
  end

  defp image_command(["--spawn", image_id | rest]) do
    api_key = get_api_key()
    name = get_opt(rest, "--name", nil, nil)
    ports = get_opt(rest, "--ports", nil, nil)
    name_json = if name, do: "\"name\":\"#{escape_json(name)}\"", else: ""
    ports_json = if ports, do: "\"ports\":[#{ports_json_list(ports)}]", else: ""
    parts = [name_json, ports_json] |> Enum.filter(&(&1 != "")) |> Enum.join(",")
    json = "{#{parts}}"
    response = curl_post(api_key, "/images/#{cli_resource_id(image_id)}/spawn", json)
    IO.puts("#{@green}Service spawned from image#{@reset}")
    IO.puts(response)
  end

  defp image_command(["--clone", image_id | rest]) do
    api_key = get_api_key()
    name = get_opt(rest, "--name", nil, nil)
    description = get_opt(rest, "--description", nil, nil)
    name_json = if name, do: "\"name\":\"#{escape_json(name)}\"", else: ""
    desc_json = if description, do: "\"description\":\"#{escape_json(description)}\"", else: ""
    parts = [name_json, desc_json] |> Enum.filter(&(&1 != "")) |> Enum.join(",")
    json = "{#{parts}}"
    response = curl_post(api_key, "/images/#{cli_resource_id(image_id)}/clone", json)
    IO.puts("#{@green}Image cloned#{@reset}")
    IO.puts(response)
  end

  defp image_command(_) do
    IO.puts(:stderr, "Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID [--description TEXT], --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY")
    System.halt(1)
  end

  # Print the API error (if any) and exit 1 so image access commands never report false success
  defp cli_image_check_error(response) do
    data = parse_json_map(response)
    if is_binary(data["error"]) and data["error"] != "" do
      IO.puts(:stderr, "#{@red}Error: #{data["error"]}#{@reset}")
      System.halt(1)
    end
  end

  # Languages cache functions
  defp get_languages_cache_path do
    case get_home_dir() do
      nil -> nil
      home -> Path.join([home, ".unsandbox", "languages.json"])
    end
  end

  # Jason is optional: resolve it at runtime so builds without it compile
  # cleanly. Without Jason this raises UndefinedFunctionError, which callers
  # rescue into manual JSON parsing (same behaviour as a direct call).
  defp jason_decode(data), do: apply(:"Elixir.Jason", :decode, [data])

  defp load_languages_cache do
    cache_path = get_languages_cache_path()

    case read_no_symlink(cache_path) do
      {:ok, content} ->
        case jason_decode(content) do
          {:ok, data} ->
            timestamp = Map.get(data, "timestamp", 0)
            now = System.system_time(:second)

            if now - timestamp < @languages_cache_ttl do
              Map.get(data, "languages", [])
            else
              nil
            end

          {:error, _} ->
            # Fallback to manual JSON parsing for environments without Jason
            timestamp = extract_json_number(content, "timestamp")
            now = System.system_time(:second)

            if timestamp != 0 and now - timestamp < @languages_cache_ttl do
              extract_json_array(content, "languages")
            else
              nil
            end
        end

      {:error, _} ->
        nil
    end
  rescue
    UndefinedFunctionError ->
      # Jason not available, use manual parsing
      cache_path = get_languages_cache_path()

      case read_no_symlink(cache_path) do
        {:ok, content} ->
          timestamp = extract_json_number(content, "timestamp")
          now = System.system_time(:second)

          if timestamp != 0 and now - timestamp < @languages_cache_ttl do
            extract_json_array(content, "languages")
          else
            nil
          end

        {:error, _} ->
          nil
      end
  end

  defp save_languages_cache(languages) do
    case get_languages_cache_path() do
      nil -> :ok
      cache_path -> save_languages_cache(cache_path, languages)
    end
  end

  defp save_languages_cache(cache_path, languages) do
    cache_dir = Path.dirname(cache_path)

    # Ensure directory exists
    File.mkdir_p(cache_dir)

    timestamp = System.system_time(:second)
    languages_json = "[" <> Enum.map_join(languages, ",", &("\"#{escape_json(to_string(&1))}\"")) <> "]"
    json = "{\"languages\":#{languages_json},\"timestamp\":#{timestamp}}"

    # Refuses symlinks; random 0600 temp + rename (see write_private_atomic)
    write_private_atomic(cache_path, json)
  end

  defp extract_json_number(json_str, key) do
    case Regex.run(~r/"#{key}"\s*:\s*(\d+)/, json_str) do
      [_, value] -> String.to_integer(value)
      _ -> 0
    end
  end

  # Languages command
  defp languages_command(args) do
    json_output = "--json" in args

    # Try to load from cache first
    languages =
      case load_languages_cache() do
        nil ->
          # Cache miss or expired, fetch from API
          api_key = get_api_key()
          response = curl_get(api_key, "/languages")
          langs = extract_json_array(response, "languages")
          save_languages_cache(langs)
          langs

        cached_languages ->
          cached_languages
      end

    if json_output do
      # Output as JSON array
      json_str = "[" <> Enum.map_join(languages, ",", &("\"#{&1}\"")) <> "]"
      IO.puts(json_str)
    else
      # Output one language per line
      Enum.each(languages, &IO.puts/1)
    end
  end

  defp extract_json_array(json_str, key) do
    case Regex.run(~r/"#{key}"\s*:\s*\[([^\]]*)\]/, json_str) do
      [_, array_content] ->
        Regex.scan(~r/"([^"]*)"/, array_content)
        |> Enum.map(fn [_, val] -> val end)
      _ -> []
    end
  end

  # Key command
  defp key_command(args) do
    if "--rotate" in args do
      key_rotate(args)
    else
      key_command_validate(args)
    end
  end

  defp key_command_validate(args) do
    api_key = get_api_key()

    if "--buy-credit" in args do
      validate_key(api_key, buy_credit: true)
    else
      validate_key(api_key, buy_credit: false)
    end
  end

  defp validate_key(_api_key, buy_credit: buy_credit) do
    {public_key, secret_key} = get_api_keys()

    if buy_credit do
      url = "#{portal_base()}/buy-credit?key=#{URI.encode_www_form(public_key)}"
      IO.puts("Opening buy credit page in browser...")
      IO.puts("If browser doesn't open, visit: #{url}")
      open_browser(url)
    else
      {code, resp} = key_validate_post(public_key, secret_key)
      display_key_result(code, resp, public_key)
    end
  end

  # POST /keys/validate, empty body, signed; headers go through a 0600 file.
  defp key_validate_post(public_key, secret_key) do
    path = "/keys/validate"
    timestamp = System.system_time(:second) |> Integer.to_string()

    header_lines =
      ["Authorization: Bearer #{header_value(public_key)}", "Content-Type: application/json"] ++
        if(secret_key,
          do: ["X-Timestamp: #{timestamp}", "X-Signature: #{make_signature(secret_key, timestamp, "POST", path, "")}"],
          else: []
        )

    hdr_file = private_temp_file("hdr", Enum.join(header_lines, "\n") <> "\n")
    dump_file = private_temp_file("resp", "")

    args = ["-s", "--max-time", @curl_max_time, "-X", "POST", "-w", "\n%{http_code}", "-D", dump_file,
            "-H", "@#{hdr_file}", "#{api_base()}#{path}"]
    {output, exit_code, resp_headers} =
      try do
        {output, exit_code} = System.cmd("curl", args)
        {_status, resp_headers} = last_response_head(read_no_symlink(dump_file))
        {output, exit_code, resp_headers}
      after
        File.rm(hdr_file)
        File.rm(dump_file)
      end

    if exit_code != 0 do
      IO.puts(:stderr, "#{@red}Error: request to #{api_base()}#{path} failed#{@reset}")
      System.halt(1)
    end

    {body_lines, [status]} = Enum.split(String.split(output, "\n"), -1)
    code = case Integer.parse(String.trim(status)) do {n, _} -> n; :error -> 0 end
    resp = Enum.join(body_lines, "\n")
    raise_if_limited(code, resp, resp_headers)
    {code, resp}
  end

  defp json_int(json_str, key) do
    case Regex.run(~r/"#{key}"\s*:\s*(-?[0-9]+)/, json_str) do
      [_, v] -> String.to_integer(v)
      _ -> nil
    end
  end

  # Billing (ticket #155): "billing" wins; else derived from deprecated "tier"
  # (-1 free, 0 demo, other credit). Tier itself is never printed.
  defp key_billing(resp) do
    case extract_json_value(resp, "billing") do
      b when is_binary(b) and b != "" ->
        b

      _ ->
        case json_int(resp, "tier") do
          nil -> "N/A"
          -1 -> "free"
          0 -> "demo"
          _ -> "credit"
        end
    end
  end

  defp display_key_result(code, resp, public_key) do
    {state, reason} =
      case code do
        200 ->
          st = extract_json_value(resp, "status") || if(String.contains?(resp, "\"valid\":true"), do: "active", else: "invalid")
          {st, "status #{st}"}

        401 ->
          err = extract_json_value(resp, "error") || "unauthorized"
          st = cond do
            err in [":expired", "expired"] -> "expired"
            err in [":suspended", "suspended"] -> "suspended"
            true -> "invalid"
          end
          {st, err}

        _ ->
          msg = extract_json_value(resp, "error") || extract_json_value(resp, "message") || ""
          IO.puts(:stderr, "#{@red}Error: HTTP #{code} #{msg}#{@reset}")
          System.halt(4)
      end

    case state do
      "active" ->
        billing = key_billing(resp)
        concurrency = json_int(resp, "concurrency")
        credit = if billing == "credit", do: extract_json_value(resp, "credit_balance_usd")
        status = extract_json_value(resp, "status")
        vt = json_int(resp, "valid_through")

        {expires, remaining} =
          if vt do
            secs = div(vt, 1000)
            exp = secs |> DateTime.from_unix!() |> DateTime.truncate(:second) |> DateTime.to_iso8601()
            left = secs - System.system_time(:second)
            left_s =
              if left <= 0,
                do: "expired",
                else: "#{div(left, 86400)}d #{div(rem(left, 86400), 3600)}h #{div(rem(left, 3600), 60)}m"
            {exp, left_s}
          else
            {"N/A", "N/A"}
          end

        IO.puts("#{@green}Valid#{@reset}")
        IO.puts("Public Key: #{public_key}")
        IO.puts("Billing: #{billing}")
        IO.puts("Concurrency: #{concurrency || "N/A"}")
        if credit, do: IO.puts("Credit: $#{credit}")
        IO.puts("Status: #{status || "N/A"}")
        IO.puts("Expires: #{expires}")
        IO.puts("Time Remaining: #{remaining}")

      "expired" ->
        IO.puts("#{@red}Expired#{@reset}")
        IO.puts("Public Key: #{public_key}")
        IO.puts("#{@yellow}To buy credit: Visit #{portal_base()}/buy-credit?key=#{public_key}#{@reset}")
        System.halt(3)

      "suspended" ->
        IO.puts("#{@red}Suspended#{@reset}")
        IO.puts("Public Key: #{public_key}")
        System.halt(3)

      _ ->
        IO.puts("#{@red}Invalid#{@reset}")
        IO.puts("Public Key: #{public_key}")
        IO.puts("Reason: #{reason}")
        System.halt(3)
    end
  end

  # String value of key: decoded via mini_json (top level first, then a nested
  # "result" map), else an escape-aware scan of a partial / non-object body.
  defp extract_json_value(json_str, key) when is_binary(json_str) do
    case safe_mini_json(json_str) do
      %{} = m ->
        case m[key] do
          v when is_binary(v) ->
            v

          _ ->
            nested =
              case m["result"] do
                %{} = r -> json_string_or_nil(r[key])
                _ -> nil
              end

            # Deeper nesting (e.g. {"service": {...}}): first string match, as before
            nested || scan_json_string_field(json_str, key)
        end

      _ ->
        scan_json_string_field(json_str, key)
    end
  end

  defp extract_json_value(_, _), do: nil

  # Find "key" : "..." and decode our string with jstr (handles \" \\ \/ \n
  # \t \r \b \f \uXXXX); nil when absent, not a string, or unterminated.
  defp scan_json_string_field(json_str, key) do
    case Regex.run(~r/"#{Regex.escape(key)}"\s*:\s*"/, json_str, return: :index) do
      [{start, len}] ->
        rest = binary_part(json_str, start + len, byte_size(json_str) - start - len)

        try do
          {v, _} = jstr(rest, [])
          v
        rescue
          _ -> nil
        end

      _ ->
        nil
    end
  end

  defp open_browser(url) do
    IO.puts("#{@blue}Opening browser: #{url}#{@reset}")

    # Only plain http(s) URLs with a non-empty host and no whitespace / control
    # characters reach an opener, and never through a shell (Windows: rundll32,
    # not cmd /c start).
    safe_url? = Regex.match?(~r/\Ahttps?:\/\/[^\/?#]+/i, url) and not Regex.match?(~r/[\s\x00-\x1f\x7f]/, url)

    case if(safe_url?, do: :os.type(), else: :unsafe_url) do
      :unsafe_url ->
        IO.puts(:stderr, "#{@yellow}Refusing to open unexpected URL; please open manually: #{inspect(url)}#{@reset}")

      {:unix, :linux} ->
        System.cmd("xdg-open", [url], stderr_to_stdout: true)
      {:unix, :darwin} ->
        System.cmd("open", [url], stderr_to_stdout: true)
      {:win32, _} ->
        System.cmd("rundll32", ["url.dll,FileProtocolHandler", url], stderr_to_stdout: true)
      _ ->
        IO.puts("#{@yellow}Please open manually: #{url}#{@reset}")
    end
  end

  # Helpers

  defp load_credentials_from_csv(nil, _account_index), do: :error

  defp load_credentials_from_csv(csv_path, account_index) do
    case File.read(csv_path) do
      {:ok, content} ->
        accounts =
          content
          |> String.split("\n")
          |> Enum.map(&String.trim/1)
          |> Enum.filter(fn line -> line != "" and not String.starts_with?(line, "#") end)
          |> Enum.flat_map(fn line ->
            case String.split(line, ",") do
              [pk, sk | _] ->
                pk = String.trim(pk)
                sk = String.trim(sk)
                if String.length(pk) > 8 and String.length(sk) > 8 do
                  [{pk, sk}]
                else
                  []
                end
              _ -> []
            end
          end)
        if not is_integer(account_index) or account_index < 0 do
          :error
        else
          case Enum.at(accounts, account_index) do
            nil -> :error
            creds -> {:ok, creds}
          end
        end
      _ -> :error
    end
  end

  defp parse_env_account_index do
    case System.get_env("UNSANDBOX_ACCOUNT") do
      nil -> 0
      s ->
        trimmed = String.trim(s)
        if Regex.match?(~r/\A[0-9]+\z/, trimmed) do
          case Integer.parse(trimmed) do
            {n, ""} when n >= 0 -> n
            _ -> 0
          end
        else
          0
        end
    end
  end

  defp get_api_keys do
    home_csv =
      case get_home_dir() do
        nil -> nil
        home -> Path.join([home, ".unsandbox", "accounts.csv"])
      end

    # Priority 1: --account N (stored in process dict by main/1)
    case Process.get(:account_index) do
      nil ->
        # Priority 2: environment variables
        public_key = System.get_env("UNSANDBOX_PUBLIC_KEY")
        secret_key = System.get_env("UNSANDBOX_SECRET_KEY")
        api_key = System.get_env("UNSANDBOX_API_KEY")

        cond do
          public_key && secret_key ->
            {public_key, secret_key}
          api_key ->
            {api_key, nil}
          true ->
            # Priority 3: ~/.unsandbox/accounts.csv (or UNSANDBOX_ACCOUNT index)
            default_index = parse_env_account_index()
            case load_credentials_from_csv(home_csv, default_index) do
              {:ok, {pk, sk}} -> {pk, sk}
              :error ->
                # Priority 4: ./accounts.csv
                case load_credentials_from_csv("accounts.csv", default_index) do
                  {:ok, {pk, sk}} -> {pk, sk}
                  :error ->
                    IO.puts(:stderr, "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)")
                    System.halt(1)
                end
            end
        end

      account_index ->
        # Priority 1: --account N -> accounts.csv
        case load_credentials_from_csv(home_csv, account_index) do
          {:ok, {pk, sk}} -> {pk, sk}
          :error ->
            case load_credentials_from_csv("accounts.csv", account_index) do
              {:ok, {pk, sk}} -> {pk, sk}
              :error ->
                IO.puts(:stderr, "Error: No credentials found for account index #{account_index} in accounts.csv")
                System.halt(1)
            end
        end
    end
  end

  defp get_api_key do
    {public_key, _} = get_api_keys()
    public_key
  end

  # Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash
  defp portal_base do
    case System.get_env("UNSANDBOX_PORTAL_URL") do
      nil -> "https://unsandbox.com"
      "" -> "https://unsandbox.com"
      url -> String.trim_trailing(url, "/")
    end
  end

  # API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
  defp api_base do
    case System.get_env("UNSANDBOX_API_URL") do
      nil -> "https://api.unsandbox.com"
      "" -> "https://api.unsandbox.com"
      url -> String.trim_trailing(url, "/")
    end
  end

  # The accounts.csv the credentials came from, or nil (environment variables).
  # Mirrors get_api_keys/0 tiers.
  defp credentials_csv_path do
    home_csv =
      case get_home_dir() do
        nil -> nil
        home -> Path.join([home, ".unsandbox", "accounts.csv"])
      end

    index =
      case Process.get(:account_index) do
        nil ->
          if (System.get_env("UNSANDBOX_PUBLIC_KEY") && System.get_env("UNSANDBOX_SECRET_KEY")) ||
               System.get_env("UNSANDBOX_API_KEY") do
            nil
          else
            parse_env_account_index()
          end

        n ->
          n
      end

    if index == nil do
      nil
    else
      Enum.find([home_csv, "accounts.csv"], fn path ->
        load_credentials_from_csv(path, index) != :error
      end)
    end
  end

  # Replace the secret on the line whose first field equals public_key. Every other
  # line, field, comment and the order stay as they are. Refuses symlinks; random
  # O_EXCL 0600 temp + rename (write_private_atomic).
  defp rewrite_accounts_csv(path, public_key, new_secret) do
    lines = path |> File.read!() |> String.split("\n")

    idx =
      Enum.find_index(lines, fn line ->
        t = String.trim(line)
        fields = String.split(line, ",")
        t != "" and not String.starts_with?(t, "#") and length(fields) >= 2 and
          String.trim(hd(fields)) == public_key
      end)

    if idx == nil do
      false
    else
      [first, _old | rest] = String.split(Enum.at(lines, idx), ",")
      lines = List.replace_at(lines, idx, Enum.join([first, new_secret | rest], ","))
      write_private_atomic(path, Enum.join(lines, "\n")) == :ok
    end
  end

  defp stdin_is_tty? do
    case File.read_link("/proc/self/fd/0") do
      {:ok, target} -> String.starts_with?(target, "/dev/pts/") or String.starts_with?(target, "/dev/tty")
      _ -> false
    end
  end

  # POST /keys/self/rotate-secret, body {}; headers go through a 0600 file, never argv.
  # Returns {code, body, headers}; 402 / credit-403 / 429 are reported by
  # key_rotate after our OTP challenge file is handled.
  defp rotate_post(public_key, secret_key, otp, challenge) do
    path = "/keys/self/rotate-secret"
    body = "{}"
    timestamp = System.system_time(:second) |> Integer.to_string()
    signature = make_signature(secret_key, timestamp, "POST", path, body)

    header_lines =
      [
        "Authorization: Bearer #{header_value(public_key)}",
        "X-Timestamp: #{timestamp}",
        "X-Signature: #{signature}",
        "Content-Type: application/json"
      ] ++ if(otp, do: ["X-Sudo-OTP: #{header_value(otp)}", "X-Sudo-Challenge: #{header_value(challenge)}"], else: [])

    hdr_file = private_temp_file("hdr", Enum.join(header_lines, "\n") <> "\n")

    dump_file = private_temp_file("resp", "")

    args = ["-s", "--max-time", @curl_max_time, "-X", "POST", "-w", "\n%{http_code}", "-D", dump_file,
            "-H", "@#{hdr_file}", "--data-raw", body, "#{api_base()}#{path}"]
    {output, resp_headers} =
      try do
        {output, _exit} = System.cmd("curl", args)
        {_status, resp_headers} = last_response_head(read_no_symlink(dump_file))
        {output, resp_headers}
      after
        File.rm(hdr_file)
        File.rm(dump_file)
      end

    {body_lines, [status]} = Enum.split(String.split(output, "\n"), -1)
    code = case Integer.parse(String.trim(status)) do {n, _} -> n; :error -> 0 end
    resp = Enum.join(body_lines, "\n")
    {code, resp, resp_headers}
  end

  defp rotate_fail(code, resp) do
    cond do
      code == 403 and extract_json_value(resp, "error") == "email_required" ->
        IO.puts(:stderr, "Error: this key has no email; add one or use POST /keys/recover")
        System.halt(3)

      code == 401 ->
        IO.puts(:stderr, "Error: authentication failed")
        System.halt(3)

      true ->
        msg = extract_json_value(resp, "message") || extract_json_value(resp, "error") || "HTTP #{code}"
        IO.puts(:stderr, "Error: #{msg}")
        System.halt(4)
    end
  end

  # un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
  defp key_rotate(args) do
    {public_key, secret_key} = get_api_keys()

    if secret_key == nil do
      IO.puts(:stderr, "Error: authentication failed")
      System.halt(3)
    end

    unsandbox_dir =
      case get_home_dir() do
        nil ->
          IO.puts(:stderr, "Error: HOME is not set; cannot store rotation challenge")
          System.halt(1)

        home ->
          Path.join([home, ".unsandbox"])
      end

    hash = :crypto.hash(:sha256, public_key) |> Base.encode16(case: :lower) |> binary_part(0, 16)
    challenge_file = Path.join(unsandbox_dir, "rotate-#{hash}.challenge")

    otp_arg =
      case Enum.drop_while(args, &(&1 != "--otp")) do
        ["--otp", code | _] -> String.trim(code)
        _ -> nil
      end

    {code, resp, resp_headers} =
      if otp_arg do
        case read_no_symlink(challenge_file) do
          {:ok, challenge} ->
            {c, _, _} = result = rotate_post(public_key, secret_key, otp_arg, String.trim(challenge))
            # Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
            # so a mistyped code or a rate limit can be retried.
            if (c >= 200 and c < 300) or c == 404 or c == 410, do: File.rm(challenge_file)
            result

          _ ->
            IO.puts(:stderr, "Error: no rotation in progress; run: un key --rotate")
            System.halt(2)
        end
      else
        {code, resp, resp_headers} = rotate_post(public_key, secret_key, nil, nil)

        if code == 428 do
          challenge = extract_json_value(resp, "challenge_id") || ""

          if stdin_is_tty?() do
            IO.puts(:stderr, "One-time code emailed to the key owner.")
            IO.write(:stderr, "Code: ")
            otp = case IO.gets("") do s when is_binary(s) -> String.trim(s); _ -> "" end

            if otp == "" do
              IO.puts(:stderr, "Error: cancelled")
              System.halt(1)
            end

            rotate_post(public_key, secret_key, otp, challenge)
          else
            File.mkdir_p!(unsandbox_dir)
            File.chmod!(unsandbox_dir, 0o700)
            case write_private_atomic(challenge_file, challenge) do
              :ok ->
                :ok

              {:error, reason} ->
                IO.puts(:stderr, "Error: cannot write #{challenge_file}: #{inspect(reason)}")
                System.halt(1)
            end

            IO.puts("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
            System.halt(0)
          end
        else
          {code, resp, resp_headers}
        end
      end

    try do
      raise_if_limited(code, resp, resp_headers)
    rescue
      e in APIError ->
        print_api_error(e)
        System.halt(4)
    end

    if code != 200, do: rotate_fail(code, resp)

    new_secret = extract_json_value(resp, "secret")

    if new_secret in [nil, ""] do
      IO.puts(:stderr, "Error: API returned no secret")
      System.halt(4)
    end

    csv_path = credentials_csv_path()

    if csv_path && rewrite_accounts_csv(csv_path, public_key, new_secret) do
      IO.puts("Secret rotated. Updated #{csv_path} (public key #{public_key}).")
    else
      IO.puts("New secret (shown once, store it now): #{new_secret}")
      IO.puts("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
    end
  end

  defp hmac_sha256(secret, message) do
    :crypto.mac(:hmac, :sha256, secret, message)
    |> Base.encode16(case: :lower)
  end

  defp make_signature(secret_key, timestamp, method, path, body) do
    # Server verifies against the request path without its query string (conn.request_path)
    [sign_path | _] = String.split(path, "?", parts: 2)
    message = "#{timestamp}:#{method}:#{sign_path}:#{body}"
    hmac_sha256(secret_key, message)
  end

  defp escape_json(s) do
    s
    |> to_string()
    |> String.replace("\\", "\\\\")
    |> String.replace("\"", "\\\"")
    |> String.replace("\n", "\\n")
    |> String.replace("\r", "\\r")
    |> String.replace("\t", "\\t")
    |> String.replace("\b", "\\b")
    |> String.replace("\f", "\\f")
    |> String.replace(~r/[\x00-\x1f]/, fn <<c>> ->
      "\\u00" <> String.pad_leading(Integer.to_string(c, 16), 2, "0")
    end)
  end

  # Ports go into JSON unquoted, so every token must be an integer 1..65535.
  # Custom domains (list or comma-separated string) -> JSON array body of escaped strings
  defp domains_json_list(domains) do
    case domains do
      l when is_list(l) -> Enum.map(l, &to_string/1)
      d -> d |> to_string() |> String.split(",")
    end
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.map_join(",", &"\"#{escape_json(&1)}\"")
  end

  defp ports_json_list(ports) do
    tokens =
      case ports do
        l when is_list(l) -> Enum.map(l, &to_string/1)
        p -> p |> to_string() |> String.split(",")
      end
      |> Enum.map(&String.trim/1)

    valid =
      tokens != [] and
        Enum.all?(tokens, fn t ->
          Regex.match?(~r/\A[0-9]{1,5}\z/, t) and String.to_integer(t) in 1..65535
        end)

    if valid do
      tokens |> Enum.map(&Integer.to_string(String.to_integer(&1))) |> Enum.join(",")
    else
      IO.puts(:stderr, "#{@red}Error: invalid --ports value (expected comma-separated integers 1-65535)#{@reset}")
      System.halt(1)
    end
  end

  defp read_and_base64(filepath) do
    case File.read(filepath) do
      {:ok, content} -> Base.encode64(content)
      {:error, _} -> ""
    end
  end

  defp build_input_files_json([]), do: ""
  defp build_input_files_json(files) do
    file_jsons = files
      |> Enum.map(fn
        {:preserve_path, f} ->
          b64 = read_and_base64(f)
          "{\"filename\":\"#{escape_json(f)}\",\"content\":\"#{b64}\"}"
        f ->
          b64 = read_and_base64(f)
          basename = Path.basename(f)
          "{\"filename\":\"#{escape_json(basename)}\",\"content\":\"#{b64}\"}"
      end)
      |> Enum.join(",")
    ",\"input_files\":[#{file_jsons}]"
  end

  # CLI /execute body: -e/-f/-n/-v plus "return_artifact":true for -a / -o DIR.
  defp build_execute_json(language, code, opts) do
    build_execute_json_full(language, code,
      network: opts[:network],
      vcpu: opts[:vcpu],
      env: opts[:env] || [],
      input_files: opts[:input_files] || [],
      return_artifacts: opts[:artifacts] == true,
      os: Process.get(:target_os)
    )
  end

  defp curl_post(_api_key, endpoint, json) do
    output = signed_curl(get_api_keys(), "POST", endpoint, json)
    check_clock_drift(output)
    output
  end

  # Header lines that authenticate one request (signed when a secret key is known).
  defp auth_lines(public_key, nil, _method, _path, _body), do: ["Authorization: Bearer #{public_key}"]

  defp auth_lines(public_key, secret_key, method, path, body) do
    timestamp = System.system_time(:second) |> Integer.to_string()

    [
      "Authorization: Bearer #{public_key}",
      "X-Timestamp: #{timestamp}",
      "X-Signature: #{make_signature(secret_key, timestamp, method, path, body)}"
    ]
  end

  # Every authenticated request goes through here. Headers and body travel in
  # 0600 files, never argv (where `ps` shows them); --data-binary sends the body
  # byte-for-byte as signed (-d @file strips newlines).
  # Options: :content_type, :headers (extra lines), :curl_args (extra curl flags).
  defp signed_curl({public_key, secret_key}, method, endpoint, body, opts \\ []) do
    type_lines = if body, do: ["Content-Type: #{Keyword.get(opts, :content_type, "application/json")}"], else: []

    header_lines =
      auth_lines(public_key, secret_key, method, endpoint, body || "") ++
        Keyword.get(opts, :headers, []) ++ type_lines

    hdr_file = private_temp_file("hdr", Enum.join(Enum.map(header_lines, &header_value/1), "\n") <> "\n")
    body_file = if body, do: private_temp_file("body", body)
    dump_file = private_temp_file("resp", "")

    try do
      args =
        ["-s", "--max-time", @curl_max_time, "-X", method, "-D", dump_file] ++
          Keyword.get(opts, :curl_args, []) ++
          ["-H", "@#{hdr_file}"] ++
          if(body_file, do: ["--data-binary", "@#{body_file}"], else: []) ++
          ["#{api_base()}#{endpoint}"]

      {output, curl_exit} = System.cmd("curl", args, stderr_to_stdout: true)
      {status, resp_headers} = last_response_head(read_no_symlink(dump_file))
      raise_if_limited(status, output, resp_headers)

      # Any non-2xx (or a curl transport failure) is an error, never a silent
      # success. Callers that inspect our status themselves (sudo 428 flows,
      # PUT text, /keys/validate) pass check_status: false.
      if Keyword.get(opts, :check_status, true) do
        cond do
          curl_exit != 0 ->
            raise APIError, status: 0, message: "request to #{api_base()}#{endpoint} failed (curl exit #{curl_exit})",
              url: nil, retry_after: nil, body: output

          status < 200 or status >= 300 ->
            check_clock_drift(output)
            raise_http_error(status, output)

          true ->
            :ok
        end
      end

      output
    after
      File.rm(hdr_file)
      File.rm(dump_file)
      if body_file, do: File.rm(body_file)
    end
  end

  # Status and headers (lowercased names) of our final response in a curl -D
  # dump; earlier blocks (100 Continue) are discarded.
  defp last_response_head({:ok, dump}) do
    dump
    |> String.split(~r/\r?\n/)
    |> Enum.reduce({0, []}, fn line, {status, hdrs} ->
      case Regex.run(~r/^HTTP\/\S+\s+(\d{3})/, line) do
        [_, code] ->
          {String.to_integer(code), []}

        _ ->
          case String.split(line, ":", parts: 2) do
            [k, v] -> {status, [{String.downcase(String.trim(k)), String.trim(v)} | hdrs]}
            _ -> {status, hdrs}
          end
      end
    end)
  end

  defp last_response_head(_), do: {0, []}

  @credit_required_errors ["credit_required", "out_of_credit", "payment_required", "insufficient_credit"]

  defp parse_json_map(body) do
    case (try do mini_json(body) rescue _ -> nil end) do
      %{} = m -> m
      _ -> %{}
    end
  end

  # HTTP 402, 429, or a 403 whose body says credit is required (an `error` /
  # `code` in @credit_required_errors, or a buy_credit_url / fund.card_url / topup_url).
  defp payment_rate?(status, _body) when status in [402, 429], do: true

  defp payment_rate?(403, body) do
    data = parse_json_map(body)
    present? = fn v -> is_binary(v) and String.trim(v) != "" end
    fund = if is_map(data["fund"]), do: data["fund"], else: %{}

    data["error"] in @credit_required_errors or data["code"] in @credit_required_errors or
      Enum.any?([data["buy_credit_url"], fund["card_url"], data["topup_url"]], present?)
  end

  defp payment_rate?(_status, _body), do: false

  # HTTP 402 / credit-403 / 429 never pass as success: raise Un.APIError carrying
  # our API message, top-up URL, and Retry-After seconds (429).
  defp raise_if_limited(status, body, headers) do
    if payment_rate?(status, body), do: raise_limited(status, body, headers), else: :ok
  end

  defp raise_limited(status, body, headers) do
    data = parse_json_map(body)

    present? = fn v -> is_binary(v) and String.trim(v) != "" end
    msg = Enum.find([data["message"], data["error"]], present?) || "HTTP #{status}"
    fund = if is_map(data["fund"]), do: data["fund"], else: %{}
    url = Enum.find([data["buy_credit_url"], fund["card_url"], data["topup_url"]], present?)

    retry =
      if status == 429 do
        header =
          case List.keyfind(headers, "retry-after", 0) do
            {_, v} -> v
            nil -> nil
          end

        case header && Integer.parse(header) do
          {n, ""} when n >= 0 -> n
          _ ->
            cond do
              is_number(data["retry_after_s"]) -> ceil(data["retry_after_s"])
              is_number(data["retry_after"]) -> ceil(data["retry_after"])
              true -> nil
            end
        end
      end

    raise APIError, status: status, message: msg, url: url, retry_after: retry, body: body
  end

  # Non-2xx (other than 402 / credit-403 / 429, raised above): Un.APIError
  # carrying our API's message (or our raw body) and status.
  defp raise_http_error(status, body) do
    data = parse_json_map(body)
    present? = fn v -> is_binary(v) and String.trim(v) != "" end
    detail = Enum.find([data["message"], data["error"]], present?) || String.trim(body)
    msg = if detail == "", do: "HTTP #{status}", else: "HTTP #{status}: #{detail}"
    raise APIError, status: status, message: msg, url: nil, retry_after: nil, body: body
  end

  # A fresh file only this user can read: unguessable name, created exclusively
  # (never follows a planted symlink), mode 0600 before any content lands.
  defp private_temp_file(kind, data) do
    rand = :crypto.strong_rand_bytes(12) |> Base.encode16(case: :lower)
    path = Path.join(System.tmp_dir!(), "un_ex_#{kind}_#{rand}")
    File.write!(path, "", [:write, :exclusive])
    File.chmod!(path, 0o600)
    File.write!(path, data)
    path
  end

  defp curl_get(_api_key, endpoint) do
    output = signed_curl(get_api_keys(), "GET", endpoint, nil)
    check_clock_drift(output)
    output
  end

  defp curl_delete(_api_key, endpoint) do
    output = signed_curl(get_api_keys(), "DELETE", endpoint, nil)
    check_clock_drift(output)
    output
  end

  defp curl_patch(_api_key, endpoint, json) do
    output = signed_curl(get_api_keys(), "PATCH", endpoint, json)
    check_clock_drift(output)
    output
  end

  defp curl_put(_api_key, endpoint, json) do
    output = signed_curl(get_api_keys(), "PUT", endpoint, json)
    check_clock_drift(output)
    output
  end

  defp curl_put_text(endpoint, body) do
    output =
      signed_curl(get_api_keys(), "PUT", endpoint, body,
        check_status: false,
        content_type: "text/plain",
        curl_args: ["-w", "\n%{http_code}"]
      )

    case Integer.parse(String.trim(List.last(String.split(output, "\n")))) do
      {status_code, _} -> status_code >= 200 and status_code < 300
      :error -> false
    end
  end

  @max_env_content_size 65536

  defp read_env_file(path) do
    case File.read(path) do
      {:ok, content} -> content
      {:error, _} ->
        IO.puts(:stderr, "#{@red}Error: Env file not found: #{path}#{@reset}")
        System.halt(1)
    end
  end

  defp build_env_content(envs, env_file) do
    file_lines = if env_file do
      content = read_env_file(env_file)
      content
      |> String.split("\n")
      |> Enum.map(&String.trim/1)
      |> Enum.filter(fn line ->
        String.length(line) > 0 and not String.starts_with?(line, "#")
      end)
    else
      []
    end
    (envs ++ file_lines) |> Enum.join("\n")
  end

  defp service_env_status(service_id) do
    api_key = get_api_key()
    curl_get(api_key, "/services/#{cli_resource_id(service_id)}/env")
  end

  defp cli_service_env_set(service_id, env_content) do
    if String.length(env_content) > @max_env_content_size do
      IO.puts(:stderr, "#{@red}Error: Env content exceeds maximum size of 64KB#{@reset}")
      false
    else
      curl_put_text("/services/#{cli_resource_id(service_id)}/env", env_content)
    end
  end

  defp cli_service_env_export(service_id) do
    api_key = get_api_key()
    curl_post(api_key, "/services/#{cli_resource_id(service_id)}/env/export", "{}")
  end

  defp cli_service_env_delete(service_id) do
    api_key = get_api_key()
    curl_delete(api_key, "/services/#{cli_resource_id(service_id)}/env")
    true
  end

  # Execute flags: -s LANG CODE, -a/--artifacts, -o/--output DIR (implies -a),
  # -e KEY=VALUE, -f FILE, -n MODE, -v N. Other "-x" flags are ignored.
  defp parse_exec_args(args) do
    {file, opts} = parse_exec_args(args, nil, %{env: [], input_files: []})
    opts = if opts[:out_dir], do: Map.put(opts, :artifacts, true), else: opts
    {file, %{opts | env: Enum.reverse(opts.env), input_files: Enum.reverse(opts.input_files)}}
  end

  defp parse_exec_args([], file, opts), do: {file, opts}

  defp parse_exec_args(["-s", lang, code | rest], file, opts),
    do: parse_exec_args(rest, file, Map.put(opts, :inline, {lang, code}))

  defp parse_exec_args([flag | rest], file, opts) when flag in ["-a", "--artifacts"],
    do: parse_exec_args(rest, file, Map.put(opts, :artifacts, true))

  defp parse_exec_args([flag, dir | rest], file, opts) when flag in ["-o", "--output"],
    do: parse_exec_args(rest, file, Map.put(opts, :out_dir, dir))

  defp parse_exec_args(["--output=" <> dir | rest], file, opts),
    do: parse_exec_args(rest, file, Map.put(opts, :out_dir, dir))

  defp parse_exec_args([flag, kv | rest], file, opts) when flag in ["-e", "--env"] do
    case String.split(kv, "=", parts: 2) do
      [k, v] when k != "" -> parse_exec_args(rest, file, %{opts | env: [{k, v} | opts.env]})
      _ ->
        IO.puts(:stderr, "Error: #{flag} expects KEY=VALUE, got #{inspect(kv)}")
        System.halt(1)
    end
  end

  defp parse_exec_args([flag, path | rest], file, opts) when flag in ["-f", "--file"],
    do: parse_exec_args(rest, file, %{opts | input_files: [path | opts.input_files]})

  defp parse_exec_args([flag, path | rest], file, opts) when flag in ["-F", "--file-path"],
    do: parse_exec_args(rest, file, %{opts | input_files: [{:preserve_path, path} | opts.input_files]})

  defp parse_exec_args([flag, mode | rest], file, opts) when flag in ["-n", "--network"],
    do: parse_exec_args(rest, file, Map.put(opts, :network, mode))

  defp parse_exec_args([flag, n | rest], file, opts) when flag in ["-v", "--vcpu"],
    do: parse_exec_args(rest, file, Map.put(opts, :vcpu, cli_vcpu(n)))

  defp parse_exec_args([flag | _rest], _file, _opts)
       when flag in ["-s", "-o", "--output", "-e", "--env", "-f", "--file", "-F", "--file-path", "-n", "--network", "-v", "--vcpu"] do
    IO.puts(:stderr, "Error: #{flag} requires a value")
    System.halt(1)
  end

  defp parse_exec_args([arg | rest], file, opts) do
    cond do
      String.starts_with?(arg, "-") ->
        parse_exec_args(rest, file, opts)
      is_nil(file) ->
        parse_exec_args(rest, arg, opts)
      true ->
        parse_exec_args(rest, file, opts)
    end
  end

  defp get_opt([], _long, _short, default), do: default

  defp get_opt([arg, value | _rest], long, short, _default) when arg == long or arg == short do
    value
  end

  defp get_opt([_arg | rest], long, short, default) do
    get_opt(rest, long, short, default)
  end

  defp get_all_opts(args, flag), do: get_all_opts(args, flag, [])

  defp get_all_opts([], _flag, acc), do: Enum.reverse(acc)

  defp get_all_opts([arg, value | rest], flags, acc) when is_list(flags) do
    if arg in flags do
      get_all_opts(rest, flags, [value | acc])
    else
      get_all_opts([value | rest], flags, acc)
    end
  end

  defp get_all_opts([arg, value | rest], flag, acc) when arg == flag do
    get_all_opts(rest, flag, [value | acc])
  end

  defp get_all_opts([_arg | rest], flag, acc) do
    get_all_opts(rest, flag, acc)
  end

  defp get_all_input_files(args), do: get_all_input_files(args, [])

  defp get_all_input_files([], acc), do: Enum.reverse(acc)

  defp get_all_input_files([flag], _acc) when flag in ["-f", "--file", "-F", "--file-path"] do
    IO.puts(:stderr, "#{@red}Error: #{flag} requires a value#{@reset}")
    System.halt(1)
  end

  defp get_all_input_files([flag, path | rest], acc) when flag in ["-f", "--file"] do
    get_all_input_files(rest, [path | acc])
  end

  defp get_all_input_files([flag, path | rest], acc) when flag in ["-F", "--file-path"] do
    get_all_input_files(rest, [{:preserve_path, path} | acc])
  end

  defp get_all_input_files([_arg | rest], acc) do
    get_all_input_files(rest, acc)
  end

  defp check_clock_drift(response) do
    response_lower = String.downcase(response)

    # Check if response contains "timestamp" and error indicators
    has_timestamp = String.contains?(response_lower, "timestamp")
    has_error = String.contains?(response_lower, "401") or
                String.contains?(response_lower, "expired") or
                String.contains?(response_lower, "invalid")

    if has_timestamp and has_error do
      IO.puts(:stderr, "#{@red}Error: Request timestamp expired (must be within 5 minutes of server time)#{@reset}")
      IO.puts(:stderr, "#{@yellow}Your computer's clock may have drifted.")
      IO.puts(:stderr, "Check your system time and sync with NTP if needed:")
      IO.puts(:stderr, "  Linux:   sudo ntpdate -s time.nist.gov")
      IO.puts(:stderr, "  macOS:   sudo sntp -sS time.apple.com")
      IO.puts(:stderr, "  Windows: w32tm /resync#{@reset}")
      System.halt(1)
    end
  end

  # Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
  defp handle_sudo_challenge(response, method, endpoint, body, keys \\ nil) do
    challenge_id = extract_json_value(response, "challenge_id")

    if not stdin_is_tty?() do
      IO.puts(:stderr, "#{@red}Error: confirmation required but stdin is not a terminal; re-run interactively#{@reset}")
      System.halt(1)
    end

    IO.puts(:stderr, "#{@yellow}Confirmation required. Check your email for a one-time code.#{@reset}")
    IO.write(:stderr, "Enter OTP: ")

    otp = case IO.gets("") do
      line when is_binary(line) -> String.trim(line)
      _ -> ""
    end

    if otp == "" do
      IO.puts(:stderr, "#{@red}Error: Operation cancelled#{@reset}")
      {:error, :cancelled}
    else
      # Retry the same request: same body, fresh signature, sudo headers.
      sudo_lines = ["X-Sudo-OTP: #{header_value(otp)}"] ++ if(challenge_id, do: ["X-Sudo-Challenge: #{header_value(challenge_id)}"], else: [])
      retry_body = if body in [nil, ""], do: nil, else: body
      output =
        signed_curl(keys || get_api_keys(), method, endpoint, retry_body,
          check_status: false,
          headers: sudo_lines,
          curl_args: ["-w", "\n%{http_code}"]
        )

      {retry_body_out, retry_status} = split_status(output)

      if retry_status in 200..299 do
        {:ok, retry_body_out}
      else
        {:error, retry_body_out}
      end
    end
  end

  # Curl with 428 handling for destructive operations
  defp curl_delete_with_sudo(_api_key, endpoint) do
    signed_curl(get_api_keys(), "DELETE", endpoint, nil, check_status: false, curl_args: ["-w", "\n%{http_code}"])
    |> sudo_response("DELETE", endpoint, nil)
  end

  defp curl_post_with_sudo(_api_key, endpoint, json) do
    signed_curl(get_api_keys(), "POST", endpoint, json, check_status: false, curl_args: ["-w", "\n%{http_code}"])
    |> sudo_response("POST", endpoint, json)
  end

  # Library destructive calls: 428 asks for the emailed OTP and retries
  # with the caller's own keys.
  defp api_delete_with_sudo(endpoint, opts) do
    keys = get_api_keys_from_opts(opts)
    signed_curl(keys, "DELETE", endpoint, nil, check_status: false, curl_args: ["-w", "\n%{http_code}"])
    |> sudo_response("DELETE", endpoint, nil, keys)
  end

  defp api_post_with_sudo(endpoint, json, opts) do
    keys = get_api_keys_from_opts(opts)
    signed_curl(keys, "POST", endpoint, json, check_status: false, curl_args: ["-w", "\n%{http_code}"])
    |> sudo_response("POST", endpoint, json, keys)
  end

  defp sudo_ok?({:ok, _body, code}) when code in 200..299, do: true
  defp sudo_ok?({:ok, _body}), do: true
  defp sudo_ok?(_), do: false

  # Split curl's trailing -w status line off: {body, status} (status 0 if unparseable)
  defp split_status(output) do
    {body_lines, [status_code]} = Enum.split(String.split(output, "\n"), -1)
    body = Enum.join(body_lines, "\n")

    case Integer.parse(String.trim(status_code)) do
      {code, _} -> {body, code}
      :error -> {output, 0}
    end
  end

  # A 428 asks for the emailed OTP and retries; any other non-2xx is an error.
  defp sudo_response(output, method, endpoint, json, keys \\ nil) do
    {body, http_code} = split_status(output)
    check_clock_drift(body)

    cond do
      http_code == 428 -> handle_sudo_challenge(body, method, endpoint, json, keys)
      http_code in 200..299 -> {:ok, body, http_code}
      true -> {:error, "HTTP #{http_code}: #{String.trim(body)}"}
    end
  end
end

Un.main(System.argv())
