#!/usr/bin/env escript
%% PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
%%
%% This is free public domain software for the public good of a permacomputer hosted
%% at permacomputer.com - an always-on computer by the people, for the people. One
%% which is durable, easy to repair, and distributed like tap water for machine
%% learning intelligence.
%%
%% The permacomputer is community-owned infrastructure optimized around four values:
%%
%%   TRUTH    - First principles, math & science, open source code freely distributed
%%   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
%%   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
%%   LOVE     - Be yourself without hurting others, cooperation through natural law
%%
%% This software contributes to that vision by enabling code execution across 42+
%% programming languages through a unified interface, accessible to all. Code is
%% seeds to sprout on any abandoned technology.
%%
%% Learn more: https://www.permacomputer.com
%%
%% Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
%% software, either in source code form or as a compiled binary, for any purpose,
%% commercial or non-commercial, and by any means.
%%
%% NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
%%
%% That said, our permacomputer's digital membrane stratum continuously runs unit,
%% integration, and functional tests on all of it's own software - with our
%% permacomputer monitoring itself, repairing itself, with minimal human in the
%% loop guidance. Our agents do their best.
%%
%% Copyright 2025 TimeHexOn & foxhop & russell@unturf
%% https://www.timehexon.com
%% https://www.foxhop.net
%% https://www.unturf.com/software



%%% @doc unsandbox.com Erlang SDK
%%%
%%% Full API with execution, sessions, services, snapshots, and images.
%%%
%%% Library Usage:
%%% ```
%%%     %% Execute code synchronously
%%%     Result = un:execute("python", "print(42)"),
%%%     io:format("~s~n", [maps:get(stdout, Result)]).
%%%
%%%     %% List sessions
%%%     Sessions = un:session_list().
%%%
%%%     %% Create a service
%%%     ServiceId = un:service_create("myapp", #{ports => "8080"}).
%%% ```
%%%
%%% Authentication Priority:
%%%   1. Function arguments (PublicKey, SecretKey)
%%%   2. --account N -> accounts.csv row N (bypasses env vars)
%%%   3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
%%%   4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
%%%   5. ./accounts.csv row 0

%% Library API functions go unused when run as an escript CLI.
-compile([nowarn_unused_function]).

-define(API_BASE, api_base()).
-define(PORTAL_BASE, portal_base()).
-define(VERSION, "4.4.0").
%% Seconds before a non-streaming curl call gives up (curl --max-time).
-define(CURL_MAX_TIME, "120").
-define(LANGUAGES_CACHE_TTL, 3600).

%% ============================================================================
%% Utility Functions
%% ============================================================================

%% @doc Return the SDK version.
version() -> ?VERSION.

%% @doc Check API health.
health_check() ->
    Cmd = "curl -s --connect-timeout 30 --max-time " ++ ?CURL_MAX_TIME ++ " -o /dev/null -w '%{http_code}' " ++
          sh_quote(?API_BASE ++ "/health"),
    Result = os:cmd(Cmd),
    string:trim(Result) == "200".

%% @doc Generate HMAC-SHA256 signature for a message.
hmac_sign(SecretKey, Message) ->
    hmac_sha256(SecretKey, Message).

%% @doc Detect language from filename extension.
detect_language(Filename) ->
    file_to_lang(Filename).

%% ============================================================================
%% Execution Functions (8)
%% ============================================================================

%% @doc Execute code synchronously.
execute(Language, Code) ->
    execute(Language, Code, #{}).

execute(Language, Code, Opts) ->
    Json = build_execute_json_full(Language, Code, Opts),
    Response = api_post("/execute", Json, Opts),
    %% HTTP 202: job_id without stdout means our job is still running; poll it
    %% to a terminal state instead of returning an empty fake success.
    Data = json_map(Response),
    JobId = extract_json_field(Response, "job_id"),
    Pending = JobId =/= "" andalso not maps:is_key("stdout", Data)
        andalso not is_map(maps:get("result", Data, undefined)),
    case Pending of
        true -> wait_job(JobId, Opts);
        false -> parse_result(Response)
    end.

%% @doc Execute code asynchronously, returning a job ID.
execute_async(Language, Code) ->
    execute_async(Language, Code, #{}).

execute_async(Language, Code, Opts) ->
    Json = build_execute_json_full(Language, Code, Opts),
    Response = api_post("/execute/async", Json, Opts),
    extract_json_field(Response, "job_id").

%% @doc Wait for a job to complete and return the result.
wait_job(JobId) ->
    wait_job(JobId, #{}).

wait_job(JobId, Opts) ->
    MaxPolls = maps:get(max_polls, Opts, 100),
    PollDelays = [300, 450, 700, 900, 650, 1600, 2000],
    do_wait_job(JobId, PollDelays, 0, MaxPolls, Opts).

do_wait_job(JobId, _PollDelays, PollCount, MaxPolls, _Opts) when PollCount >= MaxPolls ->
    #{success => false, stdout => "", stderr => "Max polls exceeded", exit_code => 1, job_id => JobId,
      poll_exhausted => true};
do_wait_job(JobId, PollDelays, PollCount, MaxPolls, Opts) ->
    DelayIdx = min(PollCount, length(PollDelays) - 1),
    Delay = lists:nth(DelayIdx + 1, PollDelays),
    timer:sleep(Delay),
    Job = get_job(JobId, Opts),
    Status = maps:get(status, Job, "unknown"),
    case lists:member(Status, ["completed", "failed", "timeout", "cancelled"]) of
        true ->
            Response = api_get("/jobs/" ++ rid(JobId), Opts),
            Result = maps:put(status, Status, parse_result(Response)),
            %% failed / timeout / cancelled is never a success, whatever exit_code says
            case Status of
                "completed" -> Result;
                _ ->
                    Code = case maps:get(exit_code, Result) of 0 -> 1; C -> C end,
                    Result#{success => false, exit_code => Code}
            end;
        false ->
            do_wait_job(JobId, PollDelays, PollCount + 1, MaxPolls, Opts)
    end.

%% @doc Get job status and details.
get_job(JobId) ->
    get_job(JobId, #{}).

get_job(JobId, Opts) ->
    Response = api_get("/jobs/" ++ rid(JobId), Opts),
    #{
        id => JobId,
        status => case extract_json_field(Response, "status") of "" -> "unknown"; S -> S end,
        language => extract_json_field(Response, "language"),
        created_at => extract_json_number(Response, "created_at"),
        completed_at => extract_json_number(Response, "completed_at")
    }.

%% @doc Cancel a running job.
cancel_job(JobId) ->
    cancel_job(JobId, #{}).

cancel_job(JobId, Opts) ->
    Response = api_delete("/jobs/" ++ rid(JobId), Opts),
    not_contains_error(Response).

%% @doc List all active jobs.
list_jobs() ->
    list_jobs(#{}).

list_jobs(Opts) ->
    api_get("/jobs", Opts).

%% @doc Get list of supported languages.
get_languages() ->
    get_languages(#{}).

get_languages(Opts) ->
    case load_languages_cache() of
        undefined ->
            Response = api_get("/languages", Opts),
            Langs = extract_json_array(Response, "languages"),
            save_languages_cache(Langs),
            Langs;
        CachedLanguages ->
            CachedLanguages
    end.

%% ============================================================================
%% Session Functions (9)
%% ============================================================================

%% @doc List all sessions.
session_list() -> session_list(#{}).
session_list(Opts) -> api_get("/sessions", Opts).

%% @doc Get session details.
session_get(SessionId) -> session_get(SessionId, #{}).
session_get(SessionId, Opts) ->
    Response = api_get("/sessions/" ++ rid(SessionId), Opts),
    #{
        id => SessionId,
        status => case extract_json_field(Response, "status") of "" -> "unknown"; S -> S end,
        container_name => extract_json_field(Response, "container_name"),
        network_mode => extract_json_field(Response, "network_mode"),
        vcpu => extract_json_number(Response, "vcpu"),
        created_at => extract_json_number(Response, "created_at")
    }.

%% @doc Create a new session.
session_create() -> session_create(#{}).
session_create(Opts) ->
    Shell = maps:get(shell, Opts, "bash"),
    Network = maps:get(network, Opts, undefined),
    Vcpu = maps:get(vcpu, Opts, undefined),
    Multiplexer = case maps:get(multiplexer, Opts, undefined) of
        M when is_list(M), M =/= "" -> M;
        M when is_binary(M), M =/= <<>> -> binary_to_list(M);
        _ ->
            case {maps:get(tmux, Opts, false), maps:get(screen, Opts, false)} of
                {true, _} -> "tmux";
                {_, true} -> "screen";
                _ -> undefined
            end
    end,
    NetworkJson = case Network of undefined -> ""; N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\"" end,
    VcpuJson = case Vcpu of undefined -> ""; V -> ",\"vcpu\":" ++ integer_to_list(V) end,
    MultiplexerJson = case Multiplexer of undefined -> ""; Mux -> ",\"multiplexer\":\"" ++ escape_json(Mux) ++ "\"" end,
    OsJson = os_json(maps:get(os, Opts, undefined)),
    Json = "{\"shell\":\"" ++ escape_json(Shell) ++ "\"" ++ NetworkJson ++ VcpuJson ++ MultiplexerJson ++ OsJson ++ "}",
    Response = api_post("/sessions", Json, Opts),
    json_id_field(Response, "session_id").

%% @doc Destroy a session.
session_destroy(SessionId) -> session_destroy(SessionId, #{}).
session_destroy(SessionId, Opts) ->
    Response = api_delete("/sessions/" ++ rid(SessionId), Opts),
    not_contains_error(Response).

%% @doc Freeze a session.
session_freeze(SessionId) -> session_freeze(SessionId, #{}).
session_freeze(SessionId, Opts) ->
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/freeze", "{}", Opts),
    not_contains_error(Response).

%% @doc Unfreeze a session.
session_unfreeze(SessionId) -> session_unfreeze(SessionId, #{}).
session_unfreeze(SessionId, Opts) ->
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/unfreeze", "{}", Opts),
    not_contains_error(Response).

%% @doc Boost session resources.
session_boost(SessionId, Vcpu) -> session_boost(SessionId, Vcpu, #{}).
session_boost(SessionId, Vcpu, Opts) ->
    Json = "{\"vcpu\":" ++ integer_to_list(Vcpu) ++ "}",
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/boost", Json, Opts),
    not_contains_error(Response).

%% @doc Unboost session.
session_unboost(SessionId) -> session_unboost(SessionId, #{}).
session_unboost(SessionId, Opts) ->
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/unboost", "{}", Opts),
    not_contains_error(Response).

%% @doc Execute a command in a session.
session_execute(SessionId, Command) -> session_execute(SessionId, Command, #{}).
session_execute(SessionId, Command, Opts) ->
    Json = "{\"language\":\"bash\",\"code\":\"" ++ escape_json(Command) ++ "\"}",
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/execute", Json, Opts),
    service_execute_result(Response, Opts).

%% ============================================================================
%% Service Functions (17)
%% ============================================================================

%% @doc List all services.
service_list() -> service_list(#{}).
service_list(Opts) -> api_get("/services", Opts).

%% @doc Get service details.
service_get(ServiceId) -> service_get(ServiceId, #{}).
service_get(ServiceId, Opts) ->
    Response = api_get("/services/" ++ rid(ServiceId), Opts),
    #{
        id => ServiceId,
        name => extract_json_field(Response, "name"),
        status => case extract_json_field(Response, "status") of "" -> "unknown"; S -> S end,
        ports => extract_json_field(Response, "ports"),
        domains => extract_json_field(Response, "domains"),
        vcpu => extract_json_number(Response, "vcpu"),
        locked => extract_json_field(Response, "locked") == "true",
        unfreeze_on_demand => extract_json_field(Response, "unfreeze_on_demand") == "true",
        created_at => extract_json_number(Response, "created_at")
    }.

%% @doc Create a new service.
service_create(Name) -> service_create(Name, #{}).
service_create(Name, Opts) ->
    Ports = maps:get(ports, Opts, undefined),
    Bootstrap = maps:get(bootstrap, Opts, undefined),
    Network = maps:get(network, Opts, undefined),
    Vcpu = maps:get(vcpu, Opts, undefined),
    PortsJson = case Ports of undefined -> ""; P -> ",\"ports\":[" ++ ports_json_list(P) ++ "]" end,
    BootstrapJson = case Bootstrap of undefined -> ""; B -> ",\"bootstrap\":\"" ++ escape_json(B) ++ "\"" end,
    NetworkJson = case Network of undefined -> ""; N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\"" end,
    VcpuJson = case Vcpu of undefined -> ""; V -> ",\"vcpu\":" ++ integer_to_list(V) end,
    DomainsJson = domains_json(maps:get(domains, Opts, undefined)),
    OsJson = os_json(maps:get(os, Opts, undefined)),
    Json = "{\"name\":\"" ++ escape_json(Name) ++ "\"" ++ PortsJson ++ BootstrapJson ++ NetworkJson ++ VcpuJson ++ DomainsJson ++ OsJson ++ "}",
    Response = api_post("/services", Json, Opts),
    json_id_field(Response, "service_id").

%% @doc Destroy a service.
service_destroy(ServiceId) -> service_destroy(ServiceId, #{}).
service_destroy(ServiceId, Opts) ->
    sudo_ok(api_delete_with_sudo("/services/" ++ rid(ServiceId), Opts)).

%% @doc Freeze a service.
service_freeze(ServiceId) -> service_freeze(ServiceId, #{}).
service_freeze(ServiceId, Opts) ->
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/freeze", "{}", Opts),
    not_contains_error(Response).

%% @doc Unfreeze a service.
service_unfreeze(ServiceId) -> service_unfreeze(ServiceId, #{}).
service_unfreeze(ServiceId, Opts) ->
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/unfreeze", "{}", Opts),
    not_contains_error(Response).

%% @doc Lock a service.
service_lock(ServiceId) -> service_lock(ServiceId, #{}).
service_lock(ServiceId, Opts) ->
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/lock", "{}", Opts),
    not_contains_error(Response).

%% @doc Unlock a service.
service_unlock(ServiceId) -> service_unlock(ServiceId, #{}).
service_unlock(ServiceId, Opts) ->
    sudo_ok(api_post_with_sudo("/services/" ++ rid(ServiceId) ++ "/unlock", "{}", Opts)).

%% @doc Set unfreeze-on-demand for a service.
service_set_unfreeze_on_demand(ServiceId, Enabled) -> service_set_unfreeze_on_demand(ServiceId, Enabled, #{}).
service_set_unfreeze_on_demand(ServiceId, Enabled, Opts) ->
    EnabledStr = if Enabled -> "true"; true -> "false" end,
    Json = "{\"unfreeze_on_demand\":" ++ EnabledStr ++ "}",
    Response = api_patch("/services/" ++ rid(ServiceId), Json, Opts),
    not_contains_error(Response).

%% @doc Fork a service (POST /services/:id/fork).
service_fork(ServiceId) -> service_fork(ServiceId, #{}).
service_fork(ServiceId, Opts) ->
    Sid = rid(ServiceId),
    Parts0 = [],
    Parts1 = case maps:get(name, Opts, undefined) of
        undefined -> Parts0;
        "" -> Parts0;
        Name -> Parts0 ++ ["\"name\":\"" ++ escape_json(to_str(Name)) ++ "\""]
    end,
    Parts2 = case maps:get(ports, Opts, undefined) of
        undefined -> Parts1;
        Ports -> Parts1 ++ ["\"ports\":[" ++ validate_fork_ports_lib(Ports) ++ "]"]
    end,
    Parts3 = case maps:get(vcpu, Opts, undefined) of
        undefined -> Parts2;
        V when is_integer(V), V >= 1, V =< 8 -> Parts2 ++ ["\"vcpu\":" ++ integer_to_list(V)];
        V -> erlang:error({invalid_vcpu, V})
    end,
    Network = maps:get(network_mode, Opts, maps:get(network, Opts, undefined)),
    Parts4 = case Network of
        undefined -> Parts3;
        "" -> Parts3;
        "zerotrust" -> Parts3 ++ ["\"network_mode\":\"zerotrust\""];
        "semitrusted" -> Parts3 ++ ["\"network_mode\":\"semitrusted\""];
        <<"zerotrust">> -> Parts3 ++ ["\"network_mode\":\"zerotrust\""];
        <<"semitrusted">> -> Parts3 ++ ["\"network_mode\":\"semitrusted\""];
        Other -> erlang:error({invalid_network_mode, Other})
    end,
    Parts5 = case maps:get(start, Opts, undefined) of
        undefined -> Parts4;
        true -> Parts4 ++ ["\"start\":true"];
        false -> Parts4 ++ ["\"start\":false"];
        OtherStart -> erlang:error({invalid_start, OtherStart})
    end,
    Json = "{" ++ string:join(Parts5, ",") ++ "}",
    api_post("/services/" ++ Sid ++ "/fork", Json, Opts).

validate_fork_ports_lib(Ports) when is_binary(Ports) ->
    validate_fork_ports_lib(binary_to_list(Ports));
validate_fork_ports_lib(Ports) when is_list(Ports) ->
    Tokens = [string:trim(T) || T <- string:split(Ports, ",", all)],
    case Tokens =/= [] andalso lists:all(fun valid_port_token/1, Tokens) of
        true -> string:join([integer_to_list(list_to_integer(T)) || T <- Tokens], ",");
        false -> erlang:error({invalid_ports, Ports})
    end;
validate_fork_ports_lib(Other) ->
    erlang:error({invalid_ports, Other}).

to_str(V) when is_binary(V) -> binary_to_list(V);
to_str(V) when is_list(V) -> V.

%% @doc Get a service's cron entries (GET /services/:id/cron).
service_cron_get(ServiceId) -> service_cron_get(ServiceId, #{}).
service_cron_get(ServiceId, Opts) ->
    Sid = rid(ServiceId),
    api_get("/services/" ++ Sid ++ "/cron", Opts).

%% @doc Set a service's cron entries (PUT /services/:id/cron).
service_cron_set(ServiceId, Schedule, Command) ->
    service_cron_set(ServiceId, Schedule, Command, #{}).
service_cron_set(ServiceId, Schedule, Command, Opts) ->
    Sid = rid(ServiceId),
    SchedStr = case Schedule of
        S when is_binary(S) -> binary_to_list(S);
        S when is_list(S) -> S;
        OtherS -> erlang:error({invalid_schedule, OtherS})
    end,
    CmdStr = case Command of
        C when is_binary(C) -> binary_to_list(C);
        C when is_list(C) -> C;
        OtherC -> erlang:error({invalid_command, OtherC})
    end,
    case SchedStr =:= "" orelse CmdStr =:= "" of
        true -> erlang:error(schedule_and_command_required);
        false -> ok
    end,
    MuPart = encode_max_unattended_lib(maps:get(max_unattended, Opts, undefined)),
    Json = "{\"entries\":[{\"schedule\":\"" ++ escape_json(SchedStr) ++
           "\",\"command\":\"" ++ escape_json(CmdStr) ++ "\"}]" ++ MuPart ++ "}",
    api_put("/services/" ++ Sid ++ "/cron", Json, Opts).

%% @doc Sync cron entries from /etc/crontabs/root (PUT /services/:id/cron with {"sync_crontab": true}).
service_cron_sync(ServiceId) -> service_cron_sync(ServiceId, #{}).
service_cron_sync(ServiceId, Opts) ->
    Sid = rid(ServiceId),
    MuPart = encode_max_unattended_lib(maps:get(max_unattended, Opts, undefined)),
    Json = "{\"sync_crontab\":true" ++ MuPart ++ "}",
    api_put("/services/" ++ Sid ++ "/cron", Json, Opts).

%% @doc Remove all cron entries for a service (DELETE /services/:id/cron).
service_cron_clear(ServiceId) -> service_cron_clear(ServiceId, #{}).
service_cron_clear(ServiceId, Opts) ->
    Sid = rid(ServiceId),
    api_delete("/services/" ++ Sid ++ "/cron", Opts).

encode_max_unattended_lib(undefined) -> "";
encode_max_unattended_lib(V) when is_integer(V), V >= 1, V =< 100 ->
    ",\"max_unattended\":" ++ integer_to_list(V);
encode_max_unattended_lib(Other) ->
    erlang:error({invalid_max_unattended, Other}).

%% @doc Redeploy a service.
service_redeploy(ServiceId) -> service_redeploy(ServiceId, undefined, #{}).
service_redeploy(ServiceId, Bootstrap) -> service_redeploy(ServiceId, Bootstrap, #{}).
service_redeploy(ServiceId, Bootstrap, Opts) ->
    BootstrapJson = case Bootstrap of undefined -> ""; B -> "\"bootstrap\":\"" ++ escape_json(B) ++ "\"" end,
    Json = "{" ++ BootstrapJson ++ "}",
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/redeploy", Json, Opts),
    not_contains_error(Response).

%% @doc Get service logs.
service_logs(ServiceId) -> service_logs(ServiceId, #{}).
service_logs(ServiceId, Opts) ->
    AllLogs = maps:get(all_logs, Opts, false),
    Endpoint = if AllLogs -> "/services/" ++ rid(ServiceId) ++ "/logs?all=true"; true -> "/services/" ++ rid(ServiceId) ++ "/logs" end,
    api_get(Endpoint, Opts).

%% @doc Execute a command in a service.
service_execute(ServiceId, Command) -> service_execute(ServiceId, Command, #{}).
service_execute(ServiceId, Command, Opts) ->
    Timeout = maps:get(timeout, Opts, maps:get(timeout_ms, Opts, undefined)),
    TimeoutJson = case Timeout of
        undefined -> "";
        T when is_integer(T), T > 0 -> ",\"timeout\":" ++ integer_to_list(T);
        T -> erlang:error({invalid_timeout, T})
    end,
    Json = "{\"command\":\"" ++ escape_json(Command) ++ "\"" ++ TimeoutJson ++ "}",
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/execute", Json, Opts),
    service_execute_result(Response, Opts).

%% POST /services/:id/execute answers 202 {job_id} without stdout when the
%% command runs async; poll GET /jobs/:job_id until terminal and return that
%% result. An unsafe job_id errors (rid) instead of being put in a URL path.
service_execute_result(Response, Opts) ->
    JobId = extract_json_field(Response, "job_id"),
    HasStdout = string:str(Response, "\"stdout\"") > 0,
    case JobId =/= "" andalso not HasStdout of
        true -> wait_job(job_path_id(JobId), Opts);
        false -> parse_result(Response)
    end.

%% A job_id from a response, safe for a URL path: rid/1 plus no dots, so only
%% [A-Za-z0-9_-] (1..256 chars) passes.
job_path_id(JobId) ->
    case lists:member($., JobId) of
        true -> erlang:error({invalid_resource_id, JobId});
        false -> rid(JobId)
    end.

%% CLI form of service_execute_result: reports a bad job_id or a poll that
%% gives up on stderr and exits 1, never an empty success.
cli_service_execute_result(Response) ->
    try service_execute_result(Response, #{}) of
        #{poll_exhausted := true, job_id := JobId} ->
            io:format(standard_error, "\033[31mError: job ~s did not finish while polling\033[0m~n", [JobId]),
            halt(1);
        R -> R
    catch
        error:{invalid_resource_id, Bad} ->
            io:format(standard_error, "\033[31mError: API returned an invalid job_id: ~p\033[0m~n", [Bad]),
            halt(1)
    end.

%% @doc Get service environment vault.
service_env_get(ServiceId) -> service_env_get(ServiceId, #{}).
service_env_get(ServiceId, Opts) ->
    api_get("/services/" ++ rid(ServiceId) ++ "/env", Opts).

%% @doc Set service environment vault.
service_env_set(ServiceId, EnvContent) -> service_env_set(ServiceId, EnvContent, #{}).
service_env_set(ServiceId, EnvContent, Opts) ->
    api_put_text("/services/" ++ rid(ServiceId) ++ "/env", EnvContent, Opts).

%% @doc Delete service environment vault.
service_env_delete(ServiceId) -> service_env_delete(ServiceId, #{}).
service_env_delete(ServiceId, Opts) ->
    Response = api_delete("/services/" ++ rid(ServiceId) ++ "/env", Opts),
    not_contains_error(Response).

%% @doc Export service environment vault.
service_env_export(ServiceId) -> service_env_export(ServiceId, #{}).
service_env_export(ServiceId, Opts) ->
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/env/export", "{}", Opts),
    case extract_json_field(Response, "env") of
        "" -> extract_json_field(Response, "content");
        EnvStr -> EnvStr
    end.

%% @doc Resize a service.
service_resize(ServiceId, Vcpu) -> service_resize(ServiceId, Vcpu, #{}).
service_resize(ServiceId, Vcpu, Opts) ->
    Json = "{\"vcpu\":" ++ integer_to_list(Vcpu) ++ "}",
    Response = api_patch("/services/" ++ rid(ServiceId), Json, Opts),
    not_contains_error(Response).

%% ============================================================================
%% Snapshot Functions (9)
%% ============================================================================

%% @doc List all snapshots.
snapshot_list() -> snapshot_list(#{}).
snapshot_list(Opts) -> api_get("/snapshots", Opts).

%% @doc Get snapshot details.
snapshot_get(SnapshotId) -> snapshot_get(SnapshotId, #{}).
snapshot_get(SnapshotId, Opts) ->
    Response = api_get("/snapshots/" ++ rid(SnapshotId), Opts),
    #{
        id => SnapshotId,
        name => extract_json_field(Response, "name"),
        type => case extract_json_field(Response, "type") of "" -> "unknown"; T -> T end,
        source_id => extract_json_field(Response, "source_id"),
        hot => extract_json_field(Response, "hot") == "true",
        locked => extract_json_field(Response, "locked") == "true",
        created_at => extract_json_number(Response, "created_at"),
        size_bytes => extract_json_number(Response, "size_bytes")
    }.

%% @doc Create a snapshot of a session.
snapshot_session(SessionId) -> snapshot_session(SessionId, #{}).
snapshot_session(SessionId, Opts) ->
    Name = maps:get(name, Opts, undefined),
    Hot = maps:get(hot, Opts, false),
    NameJson = case Name of undefined -> ""; N -> "\"name\":\"" ++ escape_json(N) ++ "\"," end,
    HotJson = if Hot -> "\"hot\":true"; true -> "\"hot\":false" end,
    Json = "{" ++ NameJson ++ HotJson ++ "}",
    Response = api_post("/sessions/" ++ rid(SessionId) ++ "/snapshot", Json, Opts),
    extract_json_field(Response, "id").

%% @doc Create a snapshot of a service.
snapshot_service(ServiceId) -> snapshot_service(ServiceId, #{}).
snapshot_service(ServiceId, Opts) ->
    Name = maps:get(name, Opts, undefined),
    Hot = maps:get(hot, Opts, false),
    NameJson = case Name of undefined -> ""; N -> "\"name\":\"" ++ escape_json(N) ++ "\"," end,
    HotJson = if Hot -> "\"hot\":true"; true -> "\"hot\":false" end,
    Json = "{" ++ NameJson ++ HotJson ++ "}",
    Response = api_post("/services/" ++ rid(ServiceId) ++ "/snapshot", Json, Opts),
    extract_json_field(Response, "id").

%% @doc Restore from a snapshot.
snapshot_restore(SnapshotId) -> snapshot_restore(SnapshotId, #{}).
snapshot_restore(SnapshotId, Opts) ->
    Response = api_post("/snapshots/" ++ rid(SnapshotId) ++ "/restore", "{}", Opts),
    extract_json_field(Response, "id").

%% @doc Delete a snapshot.
snapshot_delete(SnapshotId) -> snapshot_delete(SnapshotId, #{}).
snapshot_delete(SnapshotId, Opts) ->
    sudo_ok(api_delete_with_sudo("/snapshots/" ++ rid(SnapshotId), Opts)).

%% @doc Lock a snapshot.
snapshot_lock(SnapshotId) -> snapshot_lock(SnapshotId, #{}).
snapshot_lock(SnapshotId, Opts) ->
    Response = api_post("/snapshots/" ++ rid(SnapshotId) ++ "/lock", "{}", Opts),
    not_contains_error(Response).

%% @doc Unlock a snapshot.
snapshot_unlock(SnapshotId) -> snapshot_unlock(SnapshotId, #{}).
snapshot_unlock(SnapshotId, Opts) ->
    sudo_ok(api_post_with_sudo("/snapshots/" ++ rid(SnapshotId) ++ "/unlock", "{}", Opts)).

%% @doc Clone a snapshot to create a new session or service.
snapshot_clone(SnapshotId, Opts) ->
    CloneType = maps:get(type, Opts),
    Name = maps:get(name, Opts, undefined),
    Ports = maps:get(ports, Opts, undefined),
    Shell = maps:get(shell, Opts, undefined),
    TypeJson = "\"type\":\"" ++ escape_json(CloneType) ++ "\"",
    NameJson = case Name of undefined -> ""; N -> ",\"name\":\"" ++ escape_json(N) ++ "\"" end,
    PortsJson = case Ports of undefined -> ""; P -> ",\"ports\":[" ++ ports_json_list(P) ++ "]" end,
    ShellJson = case Shell of undefined -> ""; S -> ",\"shell\":\"" ++ escape_json(S) ++ "\"" end,
    Json = "{" ++ TypeJson ++ NameJson ++ PortsJson ++ ShellJson ++ "}",
    Response = api_post("/snapshots/" ++ rid(SnapshotId) ++ "/clone", Json, Opts),
    case extract_json_field(Response, "service_id") of
        "" -> json_id_field(Response, "session_id");
        ServiceCloneId -> ServiceCloneId
    end.

%% ============================================================================
%% Image Functions (13)
%% ============================================================================

%% @doc List images.
image_list() -> image_list(#{}).
image_list(Opts) ->
    Filter = maps:get(filter, Opts, undefined),
    Endpoint = case Filter of
        undefined -> "/images";
        "" -> "/images";
        <<>> -> "/images";
        F when is_binary(F) -> "/images/" ++ image_filter(binary_to_list(F));
        F -> "/images/" ++ image_filter(F)
    end,
    api_get(Endpoint, Opts).

%% @doc Get image details.
image_get(ImageId) -> image_get(ImageId, #{}).
image_get(ImageId, Opts) ->
    Response = api_get("/images/" ++ rid(ImageId), Opts),
    #{
        id => ImageId,
        name => extract_json_field(Response, "name"),
        description => extract_json_field(Response, "description"),
        visibility => case extract_json_field(Response, "visibility") of "" -> "private"; V -> V end,
        source_type => extract_json_field(Response, "source_type"),
        source_id => extract_json_field(Response, "source_id"),
        locked => extract_json_field(Response, "locked") == "true",
        created_at => extract_json_number(Response, "created_at"),
        size_bytes => extract_json_number(Response, "size_bytes")
    }.

%% @doc Publish an image.
image_publish(SourceType, SourceId) -> image_publish(SourceType, SourceId, #{}).
image_publish(SourceType, SourceId, Opts) ->
    Name = maps:get(name, Opts, undefined),
    Description = maps:get(description, Opts, undefined),
    NameJson = case Name of undefined -> ""; N -> ",\"name\":\"" ++ escape_json(N) ++ "\"" end,
    DescJson = case Description of undefined -> ""; D -> ",\"description\":\"" ++ escape_json(D) ++ "\"" end,
    Json = "{\"source_type\":\"" ++ escape_json(SourceType) ++ "\",\"source_id\":\"" ++ escape_json(SourceId) ++ "\"" ++ NameJson ++ DescJson ++ "}",
    Response = api_post("/images", Json, Opts),
    json_id_field(Response, "job_id").

%% @doc Delete an image.
image_delete(ImageId) -> image_delete(ImageId, #{}).
image_delete(ImageId, Opts) ->
    sudo_ok(api_delete_with_sudo("/images/" ++ rid(ImageId), Opts)).

%% @doc Lock an image.
image_lock(ImageId) -> image_lock(ImageId, #{}).
image_lock(ImageId, Opts) ->
    Response = api_post("/images/" ++ rid(ImageId) ++ "/lock", "{}", Opts),
    not_contains_error(Response).

%% @doc Unlock an image.
image_unlock(ImageId) -> image_unlock(ImageId, #{}).
image_unlock(ImageId, Opts) ->
    sudo_ok(api_post_with_sudo("/images/" ++ rid(ImageId) ++ "/unlock", "{}", Opts)).

%% @doc Set image visibility.
image_set_visibility(ImageId, Visibility) -> image_set_visibility(ImageId, Visibility, #{}).
image_set_visibility(ImageId, Visibility, Opts) ->
    Json = "{\"visibility\":\"" ++ escape_json(Visibility) ++ "\"}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/visibility", Json, Opts),
    not_contains_error(Response).

%% @doc Grant access to an image.
image_grant_access(ImageId, TrustedApiKey) -> image_grant_access(ImageId, TrustedApiKey, #{}).
image_grant_access(ImageId, TrustedApiKey, Opts) ->
    Json = "{\"api_key\":\"" ++ escape_json(TrustedApiKey) ++ "\"}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/grant", Json, Opts),
    not_contains_error(Response).

%% @doc Revoke access to an image.
image_revoke_access(ImageId, TrustedApiKey) -> image_revoke_access(ImageId, TrustedApiKey, #{}).
image_revoke_access(ImageId, TrustedApiKey, Opts) ->
    Json = "{\"api_key\":\"" ++ escape_json(TrustedApiKey) ++ "\"}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/revoke", Json, Opts),
    not_contains_error(Response).

%% @doc List trusted API keys for an image.
image_list_trusted(ImageId) -> image_list_trusted(ImageId, #{}).
image_list_trusted(ImageId, Opts) ->
    Response = api_get("/images/" ++ rid(ImageId) ++ "/trusted", Opts),
    trusted_keys_from_response(Response).

%% Image list filters accepted by GET /images/{filter}.
image_filter("owned") -> "owned";
image_filter("shared") -> "shared";
image_filter("public") -> "public";
image_filter(F) -> erlang:error({invalid_image_filter, F}).

%% Parse "trusted_keys" (fallback "trusted") array; elements may be strings
%% or objects carrying an "api_key" field.
trusted_keys_from_response(Response) ->
    case json_array_rest(Response, "trusted_keys") of
        nomatch ->
            case json_array_rest(Response, "trusted") of
                nomatch -> [];
                Rest -> trusted_elems(Rest, [])
            end;
        Rest -> trusted_elems(Rest, [])
    end.

json_array_rest(Json, Field) ->
    Pattern = "\"" ++ Field ++ "\":[",
    case string:str(Json, Pattern) of
        0 -> nomatch;
        Pos -> lists:nthtail(Pos - 1 + length(Pattern), Json)
    end.

trusted_elems([], Acc) ->
    lists:reverse(Acc);
trusted_elems([$] | _], Acc) ->
    lists:reverse(Acc);
trusted_elems([$\" | Rest], Acc) ->
    {Elem, Remainder} = extract_until_quote_with_rest(Rest),
    trusted_elems(Remainder, [Elem | Acc]);
trusted_elems([${ | Rest], Acc) ->
    {Obj, Remainder} = take_json_object(Rest, 1, false, []),
    Key = case extract_json_field(Obj, "api_key") of
        "" -> extract_json_field(Obj, "trusted_api_key");
        K -> K
    end,
    case Key of
        "" -> trusted_elems(Remainder, [Obj | Acc]);
        _ -> trusted_elems(Remainder, [Key | Acc])
    end;
trusted_elems([_ | Rest], Acc) ->
    trusted_elems(Rest, Acc).

%% Consume a JSON object body (after its opening brace), string-aware.
take_json_object([], _Depth, _InStr, Acc) ->
    {"{" ++ lists:reverse(Acc), []};
take_json_object([$\\, C | Rest], Depth, true, Acc) ->
    take_json_object(Rest, Depth, true, [C, $\\ | Acc]);
take_json_object([$\" | Rest], Depth, InStr, Acc) ->
    take_json_object(Rest, Depth, not InStr, [$\" | Acc]);
take_json_object([C | Rest], Depth, true, Acc) ->
    take_json_object(Rest, Depth, true, [C | Acc]);
take_json_object([${ | Rest], Depth, false, Acc) ->
    take_json_object(Rest, Depth + 1, false, [${ | Acc]);
take_json_object([$} | Rest], 1, false, Acc) ->
    {"{" ++ lists:reverse(Acc) ++ "}", Rest};
take_json_object([$} | Rest], Depth, false, Acc) ->
    take_json_object(Rest, Depth - 1, false, [$} | Acc]);
take_json_object([C | Rest], Depth, false, Acc) ->
    take_json_object(Rest, Depth, false, [C | Acc]).

%% @doc Transfer image ownership.
image_transfer(ImageId, ToApiKey) -> image_transfer(ImageId, ToApiKey, #{}).
image_transfer(ImageId, ToApiKey, Opts) ->
    Json = "{\"to_api_key\":\"" ++ escape_json(ToApiKey) ++ "\"}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/transfer", Json, Opts),
    not_contains_error(Response).

%% @doc Spawn a service from an image.
image_spawn(ImageId) -> image_spawn(ImageId, #{}).
image_spawn(ImageId, Opts) ->
    Name = maps:get(name, Opts, undefined),
    Ports = maps:get(ports, Opts, undefined),
    Bootstrap = maps:get(bootstrap, Opts, undefined),
    Network = maps:get(network, Opts, undefined),
    Fields = [F || F <- [
        case Name of undefined -> ""; N -> "\"name\":\"" ++ escape_json(N) ++ "\"" end,
        case Ports of undefined -> ""; P -> "\"ports\":[" ++ ports_json_list(P) ++ "]" end,
        case Bootstrap of undefined -> ""; B -> "\"bootstrap\":\"" ++ escape_json(B) ++ "\"" end,
        case Network of undefined -> ""; Nn -> "\"network_mode\":\"" ++ escape_json(Nn) ++ "\"" end
    ], F =/= ""],
    Json = "{" ++ string:join(Fields, ",") ++ "}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/spawn", Json, Opts),
    json_id_field(Response, "service_id").

%% @doc Clone an image.
image_clone(ImageId) -> image_clone(ImageId, #{}).
image_clone(ImageId, Opts) ->
    Name = maps:get(name, Opts, undefined),
    Description = maps:get(description, Opts, undefined),
    NameJson = case Name of undefined -> ""; N -> "\"name\":\"" ++ escape_json(N) ++ "\"" end,
    DescJson = case Description of undefined -> ""; D -> (if Name =/= undefined -> ","; true -> "" end) ++ "\"description\":\"" ++ escape_json(D) ++ "\"" end,
    Json = "{" ++ NameJson ++ DescJson ++ "}",
    Response = api_post("/images/" ++ rid(ImageId) ++ "/clone", Json, Opts),
    extract_json_field(Response, "id").

%% ============================================================================
%% PaaS Logs Functions (2) — portal: GET {PORTAL}/logs/{source}[/stream]
%% ============================================================================

%% @doc Fetch batch logs from the portal. Returns the raw JSON response body.
%% Opts: source ("all" | "api" | "portal" | "pool/NODE"), lines, since, grep, level.
logs_fetch() -> logs_fetch(#{}).
logs_fetch(Opts) ->
    Source = maps:get(source, Opts, "all"),
    Lines = maps:get(lines, Opts, 100),
    {_Code, Body} = portal_logs_get(Source, Lines, maps:get(since, Opts, "5m"),
                                    maps:get(grep, Opts, undefined), maps:get(level, Opts, undefined), Opts),
    Body.

%% @doc Stream logs over SSE; Callback(Source, Line) per log line. Returns on
%% 401/403 or when the stream ends without reconnect (Opts reconnect => false).
logs_stream(Callback) -> logs_stream(Callback, #{}).
logs_stream(Callback, Opts) ->
    Source = maps:get(source, Opts, "all"),
    paas_stream_loop(Source, maps:get(grep, Opts, undefined), maps:get(level, Opts, undefined),
                     Callback, Opts, 2, false, 0).

portal_logs_path(Source) -> "/logs/" ++ Source.

pct_encode(S) ->
    lists:flatten([pct_char(C) || C <- binary_to_list(unicode:characters_to_binary(S))]).
pct_char(C) when (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z)
                 orelse (C >= $0 andalso C =< $9) orelse C == $- orelse C == $_
                 orelse C == $. orelse C == $~ -> [C];
pct_char(C) -> io_lib:format("%~2.16.0B", [C]).

logs_query(Pairs) ->
    Parts = [K ++ "=" ++ pct_encode(V) || {K, V} <- Pairs, V =/= undefined, V =/= ""],
    case Parts of [] -> ""; _ -> "?" ++ string:join(Parts, "&") end.

%% {CurlArgv, HdrFile} for a signed portal GET. HMAC covers "ts:GET:<path>:"
%% (path only, no query) — the portal verifies conn.request_path. Auth headers
%% travel in a 0600 file passed as -H @file, never argv (where `ps` shows
%% them), matching signed_curl. Caller must file:delete(HdrFile) (try/after).
portal_curl_args(Path, Url, Extra, Opts) ->
    {PublicKey, SecretKey} = get_api_keys_from_opts(Opts),
    HeaderLines = [header_line_clean(L) || L <- ["User-Agent: un-cli/2.0" |
                       auth_lines(PublicKey, SecretKey, "GET", Path, "")]],
    HdrFile = private_temp_file("hdr", string:join([strip_header_ctl(L) || L <- HeaderLines], "\n") ++ "\n"),
    {["-s" | Extra] ++ ["-H", "@" ++ HdrFile, "-w", "\n__UN_HTTP__%{http_code}\n", Url], HdrFile}.

%% Drop CR/LF and other control characters so a header value can never
%% inject extra header lines into the -H @file.
header_line_clean(Line) ->
    [C || C <- Line, C >= 16#20, C =/= 16#7f].

curl_exe() ->
    case os:find_executable("curl") of
        false -> io:format(standard_error, "Error: curl not found~n", []), halt(1);
        Exe -> Exe
    end.

%% {HttpCode, Body} for a batch logs request (code 0 on network failure).
portal_logs_get(Source, Lines, Since, Grep, Level, Opts) ->
    Path = portal_logs_path(Source),
    Url = ?PORTAL_BASE ++ Path ++ logs_query([{"lines", integer_to_list(Lines)}, {"since", Since},
                                              {"grep", Grep}, {"level", Level}]),
    Exe = curl_exe(),
    {Args, HdrFile} = portal_curl_args(Path, Url, ["--connect-timeout", "30", "--max-time", "120"], Opts),
    Out = try
        Port = open_port({spawn_executable, Exe}, [{args, Args}, binary, exit_status, use_stdio]),
        binary_to_list(unicode:characters_to_binary(collect_port(Port, [])))
    after
        file:delete(HdrFile)
    end,
    case string:split(Out, "\n__UN_HTTP__", trailing) of
        [Body, CodeStr] -> {try list_to_integer(string:trim(CodeStr)) catch _:_ -> 0 end, Body};
        _ -> {0, Out}
    end.

collect_port(Port, Acc) ->
    receive
        {Port, {data, D}} -> collect_port(Port, [D | Acc]);
        {Port, {exit_status, _}} -> iolist_to_binary(lists:reverse(Acc))
    end.

%% One SSE connection; returns {HttpCode, LastRecvTime}.
paas_stream_once(Source, Grep, Level, Callback, Opts, SinceArg, LastRecv) ->
    Path = portal_logs_path(Source) ++ "/stream",
    Url = ?PORTAL_BASE ++ Path ++ logs_query([{"grep", Grep}, {"level", Level}, {"since", SinceArg}]),
    Exe = curl_exe(),
    {Args, HdrFile} = portal_curl_args(Path, Url, ["-N", "--http1.1", "-H", "Accept: text/event-stream",
                                                   "--connect-timeout", "30",
                                                   "--speed-time", "120", "--speed-limit", "1"], Opts),
    try
        Port = open_port({spawn_executable, Exe}, [{args, Args}, {line, 1048576}, binary, exit_status, use_stdio]),
        paas_stream_read(Port, Callback, [], 0, LastRecv)
    after
        file:delete(HdrFile)
    end.

paas_stream_read(Port, Callback, Part, Code, LastRecv) ->
    receive
        {Port, {data, {noeol, D}}} -> paas_stream_read(Port, Callback, [D | Part], Code, LastRecv);
        {Port, {data, {eol, D}}} ->
            Line = binary_to_list(iolist_to_binary(lists:reverse([D | Part]))),
            case Line of
                "__UN_HTTP__" ++ C ->
                    paas_stream_read(Port, Callback, [], try list_to_integer(string:trim(C)) catch _:_ -> 0 end, LastRecv);
                "data: " ++ Payload ->
                    case sse_payload(Payload) of
                        skip -> paas_stream_read(Port, Callback, [], Code, LastRecv);
                        {Src, L} ->
                            Callback(Src, L),
                            paas_stream_read(Port, Callback, [], Code, erlang:system_time(second))
                    end;
                _ -> paas_stream_read(Port, Callback, [], Code, LastRecv)
            end;
        {Port, {exit_status, _}} ->
            %% curl's -w trailer has no newline, so it arrives unterminated
            case binary_to_list(iolist_to_binary(lists:reverse(Part))) of
                "__UN_HTTP__" ++ C -> {try list_to_integer(string:trim(C)) catch _:_ -> 0 end, LastRecv};
                _ -> {Code, LastRecv}
            end
    end.

sse_payload(":keepalive") -> skip;
sse_payload(Payload) ->
    case catch jdec(Payload) of
        {M, _} when is_map(M) ->
            case {maps:get("source", M, undefined), maps:get("line", M, undefined)} of
                {_, undefined} -> skip;   % event:timeout / exit / error notices
                {undefined, L} -> {undefined, L};
                {S, L} -> {S, L}
            end;
        _ -> {undefined, unicode:characters_to_list(list_to_binary(Payload))}
    end.

paas_stream_loop(Source, Grep, Level, Callback, Opts, Delay, IsReconnect, LastRecv) ->
    SinceArg = case IsReconnect andalso LastRecv > 0 of
        true -> integer_to_list(max(10, erlang:system_time(second) - LastRecv + 5)) ++ "s";
        false -> undefined
    end,
    T0 = erlang:system_time(second),
    {Code, Last} = paas_stream_once(Source, Grep, Level, Callback, Opts, SinceArg, LastRecv),
    D0 = case erlang:system_time(second) - T0 > 30 of true -> 2; false -> Delay end,
    if
        Code == 401; Code == 403 -> {error, Code};
        Code == 200; Code == 0; Code >= 500 ->
            case maps:get(reconnect, Opts, true) of
                false -> ok;
                true ->
                    timer:sleep(D0 * 1000),
                    paas_stream_loop(Source, Grep, Level, Callback, Opts, min(30, D0 * 2), true, Last)
            end;
        true -> {error, Code}
    end.

%% Minimal JSON decoder: objects -> maps (string keys), arrays -> lists,
%% strings -> lists (unicode), numbers, true/false/null. Returns {Value, Rest}.
jdec(S) -> jval(jws(S)).
jws([C | R]) when C == $\s; C == $\t; C == $\n; C == $\r -> jws(R);
jws(S) -> S.
jval([${ | R]) -> jobj(jws(R), #{});
jval([$[ | R]) -> jarr(jws(R), []);
jval([$" | R]) -> jstr(R, []);
jval("true" ++ R) -> {true, R};
jval("false" ++ R) -> {false, R};
jval("null" ++ R) -> {null, R};
jval(S) ->
    {N, R} = lists:splitwith(fun(C) -> lists:member(C, "+-0123456789.eE") end, S),
    {case string:to_float(N) of {error, _} -> list_to_integer(N); {F, _} -> F end, R}.
jobj([$} | R], M) -> {M, R};
jobj([$, | R], M) -> jobj(jws(R), M);
jobj([$" | R], M) ->
    {K, R1} = jstr(R, []),
    [$: | R2] = jws(R1),
    {V, R3} = jval(jws(R2)),
    jobj(jws(R3), M#{K => V}).
jarr([$] | R], A) -> {lists:reverse(A), R};
jarr([$, | R], A) -> jarr(jws(R), A);
jarr(S, A) -> {V, R} = jval(S), jarr(jws(R), [V | A]).
jstr([$" | R], A) -> {unicode:characters_to_list(list_to_binary(lists:reverse(A))), R};
jstr([$\\, $u, A1, A2, A3, A4 | R], A) ->
    Cp = list_to_integer([A1, A2, A3, A4], 16),
    jstr(R, lists:reverse(binary_to_list(unicode:characters_to_binary([Cp]))) ++ A);
jstr([$\\, C | R], A) ->
    jstr(R, [case C of $n -> $\n; $t -> $\t; $r -> $\r; $b -> $\b; $f -> $\f; _ -> C end | A]);
jstr([C | R], A) -> jstr(R, [C | A]).

%% --cursor-file PATH (non-empty; HOME never consulted), else
%% ~/.unsandbox/paas_log_cursor: Unix time of the last successful fetch.
paas_cursor_path(CF) when is_list(CF), CF =/= "" -> CF;
paas_cursor_path(_) ->
    case os:getenv("HOME") of
        false -> undefined;
        "" -> undefined;
        H -> filename:join([H, ".unsandbox", "paas_log_cursor"])
    end.

paas_read_cursor(CF) ->
    case paas_cursor_path(CF) of
        undefined -> undefined;
        P ->
            %% Refuse symlinks (dangling ones too): only a regular file is read
            Read = case file:read_link_info(P) of
                {ok, Info} when element(3, Info) =:= regular -> file:read_file(P);
                {ok, _} -> {error, not_regular};
                LErr -> LErr
            end,
            case Read of
                {ok, B} ->
                    case catch list_to_integer(string:trim(binary_to_list(B))) of
                        Ts when is_integer(Ts), Ts > 0 ->
                            integer_to_list(max(5, erlang:system_time(second) - Ts)) ++ "s";
                        _ -> undefined
                    end;
                _ -> undefined
            end
    end.

%% Only our default ~/.unsandbox is created & tightened to 0700; a custom
%% --cursor-file's parent directory is never created or chmodded.
paas_write_cursor(CF) ->
    Custom = is_list(CF) andalso CF =/= "",
    case paas_cursor_path(CF) of
        undefined -> ok;
        P ->
            Dir = filename:dirname(P),
            case (not Custom) andalso (not filelib:is_dir(Dir)) of
                true -> file:make_dir(Dir), file:change_mode(Dir, 8#700);
                false -> ok
            end,
            write_private_atomic(P, integer_to_list(erlang:system_time(second)) ++ "\n")
    end.

%% Write Data to Path as a private (0600) file, atomically: refuse to replace a
%% symlink, create an unguessable temp in the same directory exclusively, chmod
%% before any content lands, then rename over Path. Returns ok | {error, Reason};
%% the temp file is removed on any failure. write_private_atomic/3 takes a
%% final Mode (e.g. 8#700 for an executable bootstrap) applied to our temp
%% after writing and before our rename.
write_private_atomic(Path, Data) ->
    write_private_atomic(Path, Data, 8#600).

write_private_atomic(Path, Data, Mode) ->
    case file:read_link_info(Path) of
        {ok, Info} when element(3, Info) =:= symlink -> {error, symlink};
        _ ->
            Tmp = Path ++ "." ++ integer_to_list(erlang:unique_integer([positive])) ++
                  "." ++ integer_to_list(rand:uniform(1 bsl 30)) ++ ".tmp",
            case file:open(Tmp, [write, exclusive, raw, binary]) of
                {ok, Fd} ->
                    R = try
                        case file:change_mode(Tmp, 8#600) of
                            ok ->
                                case file:write(Fd, unicode:characters_to_binary(Data)) of
                                    ok -> file:change_mode(Tmp, Mode);
                                    E1 -> E1
                                end;
                            E2 -> E2
                        end
                    catch _:Why -> {error, Why}
                    end,
                    C = file:close(Fd),
                    Result = case {R, C} of
                        {ok, ok} -> file:rename(Tmp, Path);
                        {ok, _} -> C;
                        _ -> R
                    end,
                    case Result of
                        ok -> ok;
                        _ -> file:delete(Tmp), Result
                    end;
                Err -> Err
            end
    end.

%% ============================================================================
%% Key Validation (1)
%% ============================================================================

%% @doc Validate API keys.
validate_keys() -> validate_keys(#{}).
validate_keys(Opts) ->
    %% Rejected keys answer 401/403: report valid => false, never raise.
    %% POST /keys/validate takes an empty body; an active key answers
    %% "valid": true and/or "status": "active", with "valid_through" (ms).
    Raw = signed_curl(get_api_keys_from_opts(Opts), "POST", "/keys/validate", "",
                      #{check_status => false, curl_args => " -w '\\n%{http_code}'"}),
    {Response, StatusCode} = split_status(Raw),
    check_clock_drift_error(Response),
    ValidFlag = re:run(Response, "\"valid\"\\s*:\\s*true", [{capture, none}]) =:= match,
    #{
        valid => StatusCode >= 200 andalso StatusCode < 300
                 andalso (ValidFlag orelse extract_json_field(Response, "status") == "active"),
        tier => extract_json_field(Response, "tier"),
        rate_limit_per_minute => extract_json_number(Response, "rate_per_minute"),
        concurrency_limit => extract_json_number(Response, "concurrency"),
        expires_at => extract_json_number(Response, "valid_through")
    }.

%% ============================================================================
%% Private API Functions
%% ============================================================================

api_get(Endpoint, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "GET", Endpoint, undefined, #{}),
    check_clock_drift_error(Result),
    Result.

api_post(Endpoint, Json, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "POST", Endpoint, Json, #{}),
    check_clock_drift_error(Result),
    Result.

api_delete(Endpoint, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "DELETE", Endpoint, undefined, #{}),
    check_clock_drift_error(Result),
    Result.

api_patch(Endpoint, Json, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "PATCH", Endpoint, Json, #{}),
    check_clock_drift_error(Result),
    Result.

api_put(Endpoint, Json, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "PUT", Endpoint, Json, #{}),
    check_clock_drift_error(Result),
    Result.

api_put_text(Endpoint, Body, Opts) ->
    Result = signed_curl(get_api_keys_from_opts(Opts), "PUT", Endpoint, Body,
                         #{content_type => "text/plain", curl_args => " -w '\\n%{http_code}'",
                           check_status => false}),
    case string:to_integer(string:trim(lists:last(string:split(Result, "\n", all)))) of
        {StatusCode, _} when is_integer(StatusCode) -> StatusCode >= 200 andalso StatusCode < 300;
        _ -> false
    end.

%% Generic signed request used by the image CLI commands.
api_request(Endpoint, Method, Body, PublicKey, SecretKey) ->
    Opts = #{public_key => PublicKey, secret_key => SecretKey},
    case Method of
        "GET" -> api_get(Endpoint, Opts);
        "POST" -> api_post(Endpoint, Body, Opts);
        "DELETE" -> api_delete(Endpoint, Opts);
        "PATCH" -> api_patch(Endpoint, Body, Opts)
    end.

get_api_keys_from_opts(Opts) ->
    case {maps:get(public_key, Opts, undefined), maps:get(secret_key, Opts, undefined)} of
        {Pk, Sk} when Pk =/= undefined, Sk =/= undefined -> {Pk, Sk};
        _ -> get_api_keys()
    end.

build_execute_json_full(Language, Code, Opts) ->
    Network = maps:get(network, Opts, undefined),
    Vcpu = maps:get(vcpu, Opts, undefined),
    Ttl = maps:get(ttl, Opts, undefined),
    ReturnArtifacts = maps:get(return_artifacts, Opts, false) =:= true,
    NetworkJson = case Network of undefined -> ""; N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\"" end,
    VcpuJson = case Vcpu of undefined -> ""; V -> ",\"vcpu\":" ++ integer_to_list(V) end,
    TtlJson = case Ttl of undefined -> ""; T -> ",\"ttl\":" ++ integer_to_list(T) end,
    ArtifactsJson = if ReturnArtifacts -> ",\"return_artifact\":true"; true -> "" end,
    OsJson = os_json(maps:get(os, Opts, undefined)),
    "{\"language\":\"" ++ escape_json(Language) ++ "\",\"code\":\"" ++ escape_json(Code) ++ "\"" ++ NetworkJson ++ VcpuJson ++ TtlJson ++ ArtifactsJson ++ OsJson ++ "}".

%% @doc Normalize a target OS ("linux" or "freebsd", any case) to lowercase.
%% Errors with {invalid_os, Value} for any other value.
normalize_os(Value) when is_list(Value) ->
    case string:lowercase(Value) of
        "linux" -> "linux";
        "freebsd" -> "freebsd";
        _ -> erlang:error({invalid_os, Value})
    end;
normalize_os(Value) ->
    erlang:error({invalid_os, Value}).

%% ,"os":"..." fragment for a request body, empty when no target OS was given
os_json(undefined) -> "";
os_json(Os) -> ",\"os\":\"" ++ normalize_os(Os) ++ "\"".

%% @doc Validate a resource ID (job/session/service/snapshot/image) before it
%% is interpolated into a URL path. Rejects empty, >256 chars, "..", and any
%% character outside [A-Za-z0-9._-] (blocks / \\ ? # % whitespace control).
%% Errors with {invalid_resource_id, Id}; returns the ID as a string.
validate_resource_id(Id) when is_binary(Id) ->
    validate_resource_id(binary_to_list(Id));
validate_resource_id(Id) when is_list(Id) ->
    Valid = Id =/= []
        andalso length(Id) =< 256
        andalso string:find(Id, "..") =:= nomatch
        andalso lists:all(fun valid_id_char/1, Id),
    case Valid of
        true -> Id;
        false -> erlang:error({invalid_resource_id, Id})
    end;
validate_resource_id(Id) ->
    erlang:error({invalid_resource_id, Id}).

valid_id_char(C) when C >= $A, C =< $Z -> true;
valid_id_char(C) when C >= $a, C =< $z -> true;
valid_id_char(C) when C >= $0, C =< $9 -> true;
valid_id_char($.) -> true;
valid_id_char($_) -> true;
valid_id_char($-) -> true;
valid_id_char(_) -> false.

%% Short alias used at URL-path interpolation sites.
rid(Id) -> validate_resource_id(Id).

%% Decode with our JSON parser and flatten a nested "result" (GET /jobs), so
%% escaped quotes / newlines and nested stdout/stderr/exit_code survive; each
%% string falls back to extract_json_field/2 when absent from our decoded map.
parse_result(Response) ->
    Data = unwrap_job_result(json_map(Response)),
    ExitCode = case maps:get("exit_code", Data, undefined) of
        N when is_integer(N) -> N;
        F when is_float(F) -> trunc(F);
        _ ->
            case extract_json_number(Response, "exit_code") of
                M when is_integer(M) -> M;
                _ -> 0
            end
    end,
    Str = fun(K) ->
        case maps:get(K, Data, undefined) of
            V when is_list(V) -> json_str_bytes(V);
            _ -> extract_json_field(Response, K)
        end
    end,
    Status = Str("status"),
    FailedStatus = lists:member(Status, ["failed", "timeout", "cancelled"]),
    FinalExitCode = case FailedStatus andalso ExitCode == 0 of
        true -> 1;
        false -> ExitCode
    end,
    #{
        success => (FinalExitCode == 0 andalso not FailedStatus),
        stdout => Str("stdout"),
        stderr => Str("stderr"),
        exit_code => FinalExitCode,
        job_id => Str("job_id"),
        language => Str("language"),
        execution_time => undefined
    }.

not_contains_error(Response) ->
    string:str(Response, "\"error\"") == 0.

%% ============================================================================
%% CLI Entry Point
%% ============================================================================

main(RawArgs) ->
    %% Strip --account N from args and store index in process dict before dispatch
    {AccountIndex, Args} = extract_account_arg(RawArgs, undefined, []),
    case AccountIndex of
        undefined -> ok;
        N -> erlang:put(account_index, N)
    end,
    %% Strip global --os OS / --os=OS, validated before any request or credential lookup
    {TargetOs, Args2} = extract_os_arg(Args, undefined, []),
    case TargetOs of
        undefined -> ok;
        Os -> erlang:put(target_os, Os)
    end,
    try
        dispatch(Args2)
    catch
        error:{unsandbox_api_error, ApiErr} ->
            print_api_error(ApiErr),
            halt(1);
        error:{invalid_resource_id, BadId} ->
            io:format(standard_error, "\033[31mError: invalid resource ID ~p (allowed: [A-Za-z0-9._-], 1-256 chars, no '..')\033[0m~n", [BadId]),
            halt(1)
    end.

%% Our stderr report for HTTP 402 / credit-403 / 429 (unsandbox_api_error).
print_api_error(#{status := St, message := Msg, url := Url, retry_after := Retry}) ->
    io:format(standard_error, "Error: ~ts~n", [Msg]),
    case Url of
        undefined -> ok;
        _ -> io:format(standard_error, "Top up credit: ~ts~n", [Url])
    end,
    case {St, Retry} of
        {429, R} when is_integer(R) -> io:format(standard_error, "Retry after ~bs~n", [R]);
        _ -> ok
    end.

dispatch([]) ->
    io:format("Usage: un.erl [--account N] [options] <source_file>~n"),
    io:format("       un.erl [--account N] -s <language> <code>~n"),
    io:format("       un.erl [--account N] session [options]~n"),
    io:format("       un.erl [--account N] service [options]~n"),
    io:format("       un.erl [--account N] snapshot [options]~n"),
    io:format("       un.erl [--account N] image [options]~n"),
    io:format("       un.erl [--account N] key [options]~n"),
    io:format("         key --buy-credit open portal to buy credit~n"),
    io:format("       un.erl languages [--json]~n"),
    io:format("       un.erl [--account N] paas logs [options]~n"),
    io:format("~nGlobal options:~n"),
    io:format("  --account N    Use accounts.csv row N (bypasses env vars)~n"),
    io:format("  --os OS        Target OS: linux (default) or freebsd (execute, session, service)~n"),
    io:format("Session options: --list, --kill ID, --freeze ID, --unfreeze ID, --boost ID [--vcpu/-v N], --unboost ID, --shell/-s SHELL, --tmux, --screen, --snapshot ID, --restore ID~n"),
    io:format("Service options: --list, --info ID, --logs ID, --tail ID, --freeze ID, --unfreeze ID, --destroy ID, --lock ID, --unlock ID, --show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID, --add-domain ID --domains DOMAINS, --remove-domain ID --domains DOMAINS, --set-domains ID --domains DOMAINS, --fork ID [--name NAME] [--ports PORTS] [-v|--vcpu N] [-n|--network MODE] [--no-start] [--json], --cron ID [--json], --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N] [--json], --cron-sync ID [--max-unattended N] [--json], --cron-clear ID [--json], --dump-bootstrap ID [FILE], --dump-file FILE, --name NAME~n"),
    io:format("Snapshot options: --list, --info ID, --delete ID, --restore ID, --lock ID, --unlock ID, --clone ID --type TYPE~n"),
    halt(1);

dispatch(["session" | Rest]) ->
    session_command(Rest);

dispatch(["service" | Rest]) ->
    Counts = scan_service_fork_cron_flags(Rest, #{
        fork => 0,
        cron => 0,
        cron_set => 0,
        cron_sync => 0,
        cron_clear => 0,
        no_start => false,
        max_unattended => false
    }),
    ForkN = maps:get(fork, Counts),
    CronN = maps:get(cron, Counts),
    CronSetN = maps:get(cron_set, Counts),
    CronSyncN = maps:get(cron_sync, Counts),
    CronClearN = maps:get(cron_clear, Counts),
    Total = ForkN + CronN + CronSetN + CronSyncN + CronClearN,
    case Total > 1 of
        true ->
            io:format(standard_error, "\033[31mError: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear\033[0m~n", []),
            halt(1);
        false -> ok
    end,
    case maps:get(max_unattended, Counts) andalso CronSetN =:= 0 andalso CronSyncN =:= 0 of
        true ->
            io:format(standard_error, "\033[31mError: --max-unattended applies to --cron-set or --cron-sync\033[0m~n", []),
            halt(1);
        false -> ok
    end,
    case maps:get(no_start, Counts) andalso ForkN =:= 0 of
        true ->
            io:format(standard_error, "\033[31mError: --no-start applies to --fork\033[0m~n", []),
            halt(1);
        false -> ok
    end,
    if
        ForkN > 0 -> cli_service_fork(Rest);
        CronN + CronSetN + CronSyncN + CronClearN > 0 -> cli_service_cron(Rest);
        true -> service_command(Rest)
    end;

dispatch(["snapshot" | Rest]) ->
    snapshot_command(Rest);

dispatch(["image" | Rest]) ->
    image_command(Rest);

dispatch(["key" | Rest]) ->
    key_command(Rest);

dispatch(["languages" | Rest]) ->
    languages_command(Rest);

dispatch(["paas" | Rest]) ->
    paas_command(Rest);

dispatch(Args) ->
    execute_command(Args).

%% Strip --account N / --account=N from argument list, return {Index | undefined, RestArgs}
extract_account_arg([], Acc, RestAcc) ->
    {Acc, lists:reverse(RestAcc)};
extract_account_arg(["--account"], _Acc, _RestAcc) ->
    io:format(standard_error, "Error: --account requires a non-negative integer argument~n", []),
    halt(1);
extract_account_arg(["--account", NStr | Rest], _Acc, RestAcc) ->
    extract_account_arg(Rest, parse_cli_account_arg(NStr), RestAcc);
extract_account_arg(["--account=" ++ NStr | Rest], _Acc, RestAcc) ->
    extract_account_arg(Rest, parse_cli_account_arg(NStr), RestAcc);
extract_account_arg([Arg | Rest], Acc, RestAcc) ->
    extract_account_arg(Rest, Acc, [Arg | RestAcc]).

parse_cli_account_arg(NStr) ->
    case NStr =/= "" andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, NStr) of
        true ->
            try list_to_integer(NStr) of
                N when N >= 0 -> N;
                _ ->
                    io:format(standard_error, "Error: --account requires a non-negative integer argument~n", []),
                    halt(1)
            catch _:_ ->
                io:format(standard_error, "Error: --account requires a non-negative integer argument~n", []),
                halt(1)
            end;
        false ->
            io:format(standard_error, "Error: --account requires a non-negative integer argument~n", []),
            halt(1)
    end.

%% Strip --os OS / --os=OS from argument list, return {Os | undefined, RestArgs}
extract_os_arg([], Os, RestAcc) ->
    {Os, lists:reverse(RestAcc)};
extract_os_arg(["--os"], _Os, _RestAcc) ->
    io:format(standard_error, "Error: --os requires a value: linux or freebsd~n", []),
    halt(1);
extract_os_arg(["--os", Value | Rest], _Os, RestAcc) ->
    extract_os_arg(Rest, cli_os(Value), RestAcc);
extract_os_arg(["--os=" ++ Value | Rest], _Os, RestAcc) ->
    extract_os_arg(Rest, cli_os(Value), RestAcc);
extract_os_arg([Arg | Rest], Os, RestAcc) ->
    extract_os_arg(Rest, Os, [Arg | RestAcc]).

cli_os(Value) ->
    try normalize_os(Value)
    catch error:{invalid_os, _} ->
        io:format(standard_error, "Error: invalid --os '~s' (expected linux or freebsd)~n", [Value]),
        halt(1)
    end.

%% ,"os":"..." fragment from the global --os flag, empty without it
cli_os_json() -> os_json(erlang:get(target_os)).

%% Execute command
%% Inline code: un.erl [-a] [-o DIR] -s LANG 'CODE'
%% File:        un.erl [-a] [-o DIR] FILE
%% -a/--artifacts requests artifacts; -o/--output DIR implies -a.
execute_command(Args) ->
    {File, Opts} = parse_exec_args(Args, #{file => undefined}),
    case {maps:get(inline, Opts, undefined), File} of
        {{Language, Code}, _} ->
            run_execute(Language, Code, Opts);
        {undefined, undefined} ->
            io:format("Error: No source file specified~n"),
            halt(1);
        {undefined, _} ->
            Ext = filename:extension(File),
            case file_to_lang(File) of
                {ok, Language} ->
                    case file:read_file(File) of
                        {ok, CodeBin} ->
                            run_execute(Language, binary_to_list(CodeBin), Opts);
                        {error, Reason} ->
                            io:format("Error reading file: ~p~n", [Reason]),
                            halt(1)
                    end;
                {error, Ext} ->
                    io:format("Error: Unknown extension: ~s~n", [Ext]),
                    halt(1)
            end
    end.

%% POST /execute (return_artifact with -a), poll a 202 job_id to a terminal
%% state, print stdout/stderr, save artifacts, and exit with the remote
%% exit_code (1 if any artifact could not be saved).
run_execute(Language, Code, Opts) ->
    WantArtifacts = maps:get(artifacts, Opts, false),
    ApiKey = get_api_key(),
    TmpFile = write_temp_file(build_json(Language, Code, WantArtifacts, Opts)),
    Response = try curl_post(ApiKey, "/execute", TmpFile)
               after file:delete(TmpFile)
               end,
    Data = execute_await(ApiKey, json_map(Response)),
    io:setopts(standard_io, [{encoding, unicode}]),
    io:setopts(standard_error, [{encoding, unicode}]),
    put_text(standard_io, maps:get("stdout", Data, "")),
    put_text(standard_error, maps:get("stderr", Data, "")),
    ExitCode = remote_exit_code(Data),
    case maps:get("status", Data, undefined) of
        S when S == "failed"; S == "timeout"; S == "cancelled" ->
            io:format(standard_error, "\033[31mError: job ~ts~n\033[0m", [S]);
        _ -> ok
    end,
    Failures = case WantArtifacts of
        true -> save_artifacts(maps:get("artifacts", Data, []), maps:get(out_dir, Opts, undefined));
        false -> 0
    end,
    if
        ExitCode > 0, ExitCode < 256 -> halt(ExitCode);
        ExitCode =/= 0 -> halt(1);
        Failures > 0 -> halt(1);
        true -> halt(0)
    end.

put_text(Dev, S) when is_list(S), S =/= [] ->
    io:format(Dev, "~ts", [S]),
    case lists:last(S) of
        $\n -> ok;
        _ -> io:format(Dev, "~n", [])
    end;
put_text(_Dev, _S) ->
    ok.

%% A 202 answer carries job_id and no stdout: poll GET /jobs/:id until
%% completed / failed / timeout / cancelled. Never an empty success.
execute_await(ApiKey, Data0) ->
    Data = unwrap_job_result(Data0),
    JobId = maps:get("job_id", Data, undefined),
    case is_list(JobId) andalso JobId =/= "" andalso not maps:is_key("stdout", Data) of
        true -> poll_execute_job(ApiKey, job_path_id(JobId), 0);
        false ->
            case maps:is_key("stdout", Data) orelse maps:is_key("exit_code", Data) of
                true -> Data;
                false ->
                    io:format(standard_error, "\033[31mError: unexpected /execute response (no stdout, exit_code or job_id)\033[0m~n", []),
                    halt(1)
            end
    end.

poll_execute_job(_ApiKey, JobId, Polls) when Polls >= 100 ->
    io:format(standard_error, "\033[31mError: job ~s did not finish while polling\033[0m~n", [JobId]),
    halt(1);
poll_execute_job(ApiKey, JobId, Polls) ->
    Delays = [300, 450, 700, 900, 650, 1600, 2000],
    timer:sleep(lists:nth(min(Polls, length(Delays) - 1) + 1, Delays)),
    Data = json_map(curl_get(ApiKey, "/jobs/" ++ rid(JobId))),
    case maps:get("status", Data, undefined) of
        S when S == "completed"; S == "failed"; S == "timeout"; S == "cancelled" -> unwrap_job_result(Data);
        _ -> poll_execute_job(ApiKey, JobId, Polls + 1)
    end.

%% Job payloads may nest stdout/stderr/exit_code/artifacts under "result":
%% merge that map over our top level when top-level stdout is absent.
unwrap_job_result(Data) when is_map(Data) ->
    case {maps:is_key("stdout", Data), maps:get("result", Data, undefined)} of
        {false, R} when is_map(R) -> maps:merge(Data, R);
        _ -> Data
    end;
unwrap_job_result(Data) ->
    Data.

%% Remote exit_code; failed / timeout / cancelled is never 0.
remote_exit_code(Data) ->
    Code = case maps:get("exit_code", Data, 0) of
        N when is_integer(N) -> N;
        F when is_float(F) -> trunc(F);
        _ -> 0
    end,
    case maps:get("status", Data, undefined) of
        S when (S == "failed" orelse S == "timeout" orelse S == "cancelled"), Code == 0 -> 1;
        _ -> Code
    end.

%% Write execute-response artifacts into OutDir (default ".", created 0700 if
%% missing). Unsafe names are skipped, a symlink at our target is refused, and
%% each file goes to an exclusive temp file renamed into place. Returns our
%% count of artifacts not saved.
save_artifacts(Artifacts, OutDir) when is_list(Artifacts), Artifacts =/= [] ->
    Dir = case OutDir of undefined -> "."; D -> D end,
    case ensure_artifact_dir(Dir) of
        ok -> lists:sum([save_artifact(A, Dir) || A <- Artifacts]);
        error -> length(Artifacts)
    end;
save_artifacts(_Artifacts, _OutDir) ->
    0.

ensure_artifact_dir(Dir) ->
    case file:read_file_info(Dir) of
        {ok, Info} when element(3, Info) == directory -> ok;
        {ok, _} ->
            io:format(standard_error, "Error: artifact output path is not a directory: ~ts~n", [Dir]),
            error;
        {error, enoent} ->
            case filelib:ensure_dir(filename:join(Dir, "x")) of
                ok ->
                    _ = file:change_mode(Dir, 8#700),
                    ok;
                {error, Why} ->
                    io:format(standard_error, "Error: cannot create artifact directory ~ts: ~p~n", [Dir, Why]),
                    error
            end;
        {error, Why} ->
            io:format(standard_error, "Error: cannot use artifact directory ~ts: ~p~n", [Dir, Why]),
            error
    end.

save_artifact(A, Dir) when is_map(A) ->
    Name = maps:get("filename", A, undefined),
    Enc = case maps:get("content_base64", A, undefined) of
        E when is_list(E) -> E;
        _ -> maps:get("content", A, undefined)
    end,
    case safe_artifact_name(Name) of
        false ->
            io:format(standard_error, "Warning: skipping artifact with unsafe filename ~p~n", [Name]),
            1;
        true when not is_list(Enc) ->
            io:format(standard_error, "Warning: skipping artifact ~ts with no content~n", [Name]),
            1;
        true ->
            case catch base64:mime_decode(Enc) of
                Bin when is_binary(Bin) ->
                    write_artifact(filename:join(Dir, Name), Dir, Bin);
                _ ->
                    io:format(standard_error, "Warning: skipping artifact ~ts: invalid base64~n", [Name]),
                    1
            end
    end;
save_artifact(A, _Dir) ->
    io:format(standard_error, "Warning: skipping malformed artifact ~p~n", [A]),
    1.

write_artifact(Target, Dir, Bin) ->
    case file:read_link_info(Target) of
        {ok, Info} when element(3, Info) == symlink ->
            io:format(standard_error, "Error: could not write artifact ~ts: refusing to write through symlink~n", [Target]),
            1;
        _ ->
            Rand = lists:flatten([io_lib:format("~2.16.0b", [X]) || X <- binary_to_list(crypto:strong_rand_bytes(8))]),
            Tmp = filename:join(Dir, ".un-artifact." ++ Rand ++ ".tmp"),
            Result = case file:open(Tmp, [write, exclusive, raw, binary]) of
                {ok, Fd} ->
                    W = try
                        case file:write(Fd, Bin) of
                            ok -> file:sync(Fd);
                            WErr -> WErr
                        end
                    after
                        file:close(Fd)
                    end,
                    case W of
                        ok ->
                            case file:change_mode(Tmp, 8#700) of
                                ok -> file:rename(Tmp, Target);
                                CErr -> CErr
                            end;
                        _ -> W
                    end;
                {error, OWhy} -> {open_error, OWhy}
            end,
            case Result of
                ok ->
                    io:format(standard_error, "Saved: ~ts~n", [Target]),
                    0;
                {open_error, Why} ->
                    io:format(standard_error, "Error: could not write artifact ~ts: ~p~n", [Target, Why]),
                    1;
                {error, Why} ->
                    _ = file:delete(Tmp),
                    io:format(standard_error, "Error: could not write artifact ~ts: ~p~n", [Target, Why]),
                    1
            end
    end.

%% Strict basename for a server-supplied artifact filename: non-empty, at
%% most 255 UTF-8 bytes, not "." or "..", no leading "-", no "/" or "\",
%% and no control characters (< 0x20) or DEL.
safe_artifact_name(Name) when is_list(Name), Name =/= [], Name =/= ".", Name =/= ".." ->
    hd(Name) =/= $-
        andalso lists:all(fun(C) ->
                              is_integer(C) andalso C >= 16#20 andalso C =/= 16#7F
                                  andalso C =/= $/ andalso C =/= $\\
                          end, Name)
        andalso case unicode:characters_to_binary(Name) of
                    B when is_binary(B) -> byte_size(B) =< 255;
                    _ -> false
                end;
safe_artifact_name(_Name) ->
    false.

%% Session command
session_command(["--list" | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/sessions"),
    io:format("~s~n", [Response]);

session_command(["--kill", SessionId | _]) ->
    ApiKey = get_api_key(),
    _ = curl_delete(ApiKey, "/sessions/" ++ rid(SessionId)),
    io:format("\033[32mSession terminated: ~s\033[0m~n", [SessionId]);

session_command(["--freeze", SessionId | _]) ->
    cli_session_freeze(SessionId);

session_command(["--freeze"]) ->
    io:format(standard_error, "\033[31mError: --freeze requires session ID\033[0m~n", []),
    halt(1);

session_command(["--unfreeze", SessionId | _]) ->
    cli_session_unfreeze(SessionId);

session_command(["--unfreeze"]) ->
    io:format(standard_error, "\033[31mError: --unfreeze requires session ID\033[0m~n", []),
    halt(1);

session_command(["--boost", SessionId | Rest]) ->
    Vcpu = parse_boost_vcpu(Rest, 2),
    ApiKey = get_api_key(),
    Json = "{\"vcpu\":" ++ integer_to_list(Vcpu) ++ "}",
    TmpFile = write_temp_file(Json),
    _ = curl_post(ApiKey, "/sessions/" ++ rid(SessionId) ++ "/boost", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSession boosted to ~B vCPU: ~s\033[0m~n", [Vcpu, SessionId]);

session_command(["--boost"]) ->
    io:format(standard_error, "\033[31mError: --boost requires session ID\033[0m~n", []),
    halt(1);

session_command(["--unboost", SessionId | _]) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/sessions/" ++ rid(SessionId) ++ "/unboost", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSession unboosted: ~s\033[0m~n", [SessionId]);

session_command(["--unboost"]) ->
    io:format(standard_error, "\033[31mError: --unboost requires session ID\033[0m~n", []),
    halt(1);

%% Session snapshot commands
session_command(["--snapshot", SessionId | Rest]) ->
    ApiKey = get_api_key(),
    Name = get_snapshot_name(Rest),
    Hot = has_hot_flag(Rest),
    Json = build_snapshot_json(Name, Hot),
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/sessions/" ++ rid(SessionId) ++ "/snapshot", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSnapshot created\033[0m~n"),
    io:format("~s~n", [Response]);

session_command(["--restore", SnapshotId | _Rest]) ->
    % --restore takes snapshot ID directly, calls /snapshots/:id/restore
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    Response = curl_post(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/restore", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSession restored from snapshot\033[0m~n"),
    io:format("~s~n", [Response]);

session_command(Args) ->
    validate_session_args(Args),
    case {get_session_flag_opt("--freeze", Args), get_session_flag_opt("--unfreeze", Args)} of
        {FreezeId, _} when FreezeId =/= undefined ->
            cli_session_freeze(FreezeId);
        {_, UnfreezeId} when UnfreezeId =/= undefined ->
            cli_session_unfreeze(UnfreezeId);
        _ ->
            ApiKey = get_api_key(),
            Shell = get_shell_opt(Args, "bash"),
            Network = get_network_opt(Args),
            Vcpu = get_vcpu_opt(Args),
            NetworkJson = case Network of
                undefined -> "";
                N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\""
            end,
            VcpuJson = case Vcpu of
                undefined -> "";
                V -> ",\"vcpu\":" ++ integer_to_list(V)
            end,
            Multiplexer = get_multiplexer_opt(Args),
            MultiplexerJson = case Multiplexer of
                undefined -> "";
                Mux -> ",\"multiplexer\":\"" ++ escape_json(Mux) ++ "\""
            end,
            InputFiles = get_input_files(Args),
            InputFilesJson = build_input_files_json(InputFiles),
            Json = "{\"shell\":\"" ++ escape_json(Shell) ++ "\"" ++ NetworkJson ++ VcpuJson ++ MultiplexerJson ++ InputFilesJson ++ cli_os_json() ++ "}",
            TmpFile = write_temp_file(Json),
            Response = curl_post(ApiKey, "/sessions", TmpFile),
            file:delete(TmpFile),
            io:format("\033[33mSession created (WebSocket required)\033[0m~n"),
            io:format("~s~n", [Response])
    end.

cli_session_freeze(SessionId) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/sessions/" ++ rid(SessionId) ++ "/freeze", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSession frozen: ~s\033[0m~n", [SessionId]).

cli_session_unfreeze(SessionId) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/sessions/" ++ rid(SessionId) ++ "/unfreeze", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSession unfreezing: ~s\033[0m~n", [SessionId]).

get_session_flag_opt(_Flag, []) -> undefined;
get_session_flag_opt(Flag, [Flag, Val | _]) -> Val;
get_session_flag_opt(Flag, [_ | Rest]) -> get_session_flag_opt(Flag, Rest).

get_multiplexer_opt(Args) -> get_multiplexer_opt(Args, undefined).
get_multiplexer_opt([], Acc) -> Acc;
get_multiplexer_opt(["--tmux" | Rest], _Acc) -> get_multiplexer_opt(Rest, "tmux");
get_multiplexer_opt(["--screen" | Rest], _Acc) -> get_multiplexer_opt(Rest, "screen");
get_multiplexer_opt([_ | Rest], Acc) -> get_multiplexer_opt(Rest, Acc).

validate_session_args([]) -> ok;
validate_session_args(["--shell", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["-s", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["-f", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["-n", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--network", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["-v", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--vcpu", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["-k", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--freeze", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--freeze"]) ->
    io:format(standard_error, "\033[31mError: --freeze requires session ID\033[0m~n", []),
    halt(1);
validate_session_args(["--unfreeze", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--unfreeze"]) ->
    io:format(standard_error, "\033[31mError: --unfreeze requires session ID\033[0m~n", []),
    halt(1);
validate_session_args(["--boost", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--unboost", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--snapshot", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--restore", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--from", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--snapshot-name", _ | Rest]) -> validate_session_args(Rest);
validate_session_args(["--hot" | Rest]) -> validate_session_args(Rest);
validate_session_args(["--tmux" | Rest]) -> validate_session_args(Rest);
validate_session_args(["--screen" | Rest]) -> validate_session_args(Rest);
validate_session_args([Arg | _]) ->
    case Arg of
        [$- | _] ->
            io:format(standard_error, "Unknown option: ~s~n", [Arg]),
            io:format(standard_error, "Usage: un.erl session [options]~n", []),
            halt(1);
        _ ->
            validate_session_args([])
    end.

parse_boost_vcpu([], Default) -> Default;
parse_boost_vcpu([Flag, VcpuStr | Rest], _Default) when Flag =:= "--vcpu"; Flag =:= "-v" ->
    Vcpu = try list_to_integer(VcpuStr) catch _:_ ->
        io:format(standard_error, "\033[31mError: --vcpu must be an integer between 1 and 8\033[0m~n", []),
        halt(1)
    end,
    if
        Vcpu < 1 orelse Vcpu > 8 ->
            io:format(standard_error, "\033[31mError: --vcpu must be between 1 and 8\033[0m~n", []),
            halt(1);
        true ->
            parse_boost_vcpu(Rest, Vcpu)
    end;
parse_boost_vcpu([Flag], _Default) when Flag =:= "--vcpu"; Flag =:= "-v" ->
    io:format(standard_error, "\033[31mError: ~s requires a value (1-8)\033[0m~n", [Flag]),
    halt(1);
parse_boost_vcpu([_ | Rest], Default) ->
    parse_boost_vcpu(Rest, Default).

get_snapshot_name([]) -> undefined;
get_snapshot_name(["--snapshot-name", Name | _]) -> Name;
get_snapshot_name([_ | Rest]) -> get_snapshot_name(Rest).

get_from_snapshot([]) -> undefined;
get_from_snapshot(["--from", SnapshotId | _]) -> SnapshotId;
get_from_snapshot([_ | Rest]) -> get_from_snapshot(Rest).

has_hot_flag([]) -> false;
has_hot_flag(["--hot" | _]) -> true;
has_hot_flag([_ | Rest]) -> has_hot_flag(Rest).

build_snapshot_json(undefined, false) -> "{}";
build_snapshot_json(undefined, true) -> "{\"hot\":true}";
build_snapshot_json(Name, false) -> "{\"name\":\"" ++ escape_json(Name) ++ "\"}";
build_snapshot_json(Name, true) -> "{\"name\":\"" ++ escape_json(Name) ++ "\",\"hot\":true}".

%% Service command
service_command(["--list" | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/services"),
    io:format("~s~n", [Response]);

service_command(["--info", ServiceId | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/services/" ++ rid(ServiceId)),
    io:format("~s~n", [Response]);

service_command(["--logs", ServiceId | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/services/" ++ rid(ServiceId) ++ "/logs?all=true"),
    io:format("~s~n", [Response]);

service_command(["--logs"]) ->
    io:format(standard_error, "\033[31mError: --logs requires service ID\033[0m~n", []),
    halt(1);

service_command(["--tail", ServiceId | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/services/" ++ rid(ServiceId) ++ "/logs"),
    io:format("~s~n", [Response]);

service_command(["--tail"]) ->
    io:format(standard_error, "\033[31mError: --tail requires service ID\033[0m~n", []),
    halt(1);

service_command(["--freeze", ServiceId | _]) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/freeze", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService frozen: ~s\033[0m~n", [ServiceId]);

service_command(["--unfreeze", ServiceId | _]) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/unfreeze", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService unfreezing: ~s\033[0m~n", [ServiceId]);

service_command(["--destroy", ServiceId | _]) ->
    ApiKey = get_api_key(),
    case curl_delete_with_sudo(ApiKey, "/services/" ++ rid(ServiceId)) of
        {ok, _, _} ->
            io:format("\033[32mService destroyed: ~s\033[0m~n", [ServiceId]);
        {ok, _} ->
            io:format("\033[32mService destroyed: ~s\033[0m~n", [ServiceId]);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

service_command(["--lock", ServiceId | _]) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/lock", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService locked: ~s\033[0m~n", [ServiceId]);

service_command(["--unlock", ServiceId | _]) ->
    ApiKey = get_api_key(),
    case curl_post_with_sudo(ApiKey, "/services/" ++ rid(ServiceId) ++ "/unlock", "{}") of
        {ok, _, _} ->
            io:format("\033[32mService unlocked: ~s\033[0m~n", [ServiceId]);
        {ok, _} ->
            io:format("\033[32mService unlocked: ~s\033[0m~n", [ServiceId]);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

service_command(["--resize", ServiceId, "--vcpu", VcpuStr | _]) ->
    cli_service_resize(ServiceId, VcpuStr);

service_command(["--resize", ServiceId, "-v", VcpuStr | _]) ->
    cli_service_resize(ServiceId, VcpuStr);

service_command(["--set-unfreeze-on-demand", [First | _] = ServiceId, EnabledStr | _]) when First =/= $- ->
    cli_service_set_unfreeze_on_demand(ServiceId, EnabledStr);

service_command(["--set-unfreeze-on-demand" | _]) ->
    io:format(standard_error, "\033[31mError: --set-unfreeze-on-demand requires <service_id> <true|false>\033[0m~n", []),
    halt(1);

service_command(["--show-freeze-page", [First | _] = ServiceId | _]) when First =/= $- ->
    cli_service_set_show_freeze_page(ServiceId, "true");

service_command(["--show-freeze-page" | _]) ->
    io:format(standard_error, "\033[31mError: --show-freeze-page requires a service ID\033[0m~n", []),
    halt(1);

service_command(["--no-show-freeze-page", [First | _] = ServiceId | _]) when First =/= $- ->
    cli_service_set_show_freeze_page(ServiceId, "false");

service_command(["--no-show-freeze-page" | _]) ->
    io:format(standard_error, "\033[31mError: --no-show-freeze-page requires a service ID\033[0m~n", []),
    halt(1);

service_command(["--auto-unfreeze", [First | _] = ServiceId | _]) when First =/= $- ->
    cli_service_set_unfreeze_on_demand(ServiceId, "true");

service_command(["--auto-unfreeze" | _]) ->
    io:format(standard_error, "\033[31mError: --auto-unfreeze requires a service ID\033[0m~n", []),
    halt(1);

service_command(["--no-auto-unfreeze", [First | _] = ServiceId | _]) when First =/= $- ->
    cli_service_set_unfreeze_on_demand(ServiceId, "false");

service_command(["--no-auto-unfreeze" | _]) ->
    io:format(standard_error, "\033[31mError: --no-auto-unfreeze requires a service ID\033[0m~n", []),
    halt(1);

service_command(["--add-domain" | _] = Args) ->
    cli_service_domains_update(Args, "--add-domain", "add");

service_command(["--remove-domain" | _] = Args) ->
    cli_service_domains_update(Args, "--remove-domain", "remove");

service_command(["--set-domains" | _] = Args) ->
    cli_service_domains_update(Args, "--set-domains", "custom_domains");

service_command(["--execute", ServiceId, "--command", Command | _]) ->
    ApiKey = get_api_key(),
    Json = "{\"command\":\"" ++ escape_json(Command) ++ "\"}",
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/execute", TmpFile),
    file:delete(TmpFile),
    Result = cli_service_execute_result(Response),
    case maps:get(stdout, Result) of
        "" -> ok;
        Stdout -> io:format("\033[34m~s\033[0m", [Stdout])
    end,
    case maps:get(stderr, Result) of
        "" -> ok;
        Stderr -> io:format(standard_error, "\033[31m~s\033[0m", [Stderr])
    end,
    case maps:get(exit_code, Result) of
        0 -> ok;
        ExitCode when is_integer(ExitCode), ExitCode > 0, ExitCode < 256 -> halt(ExitCode);
        _ -> halt(1)
    end;

service_command(["--dump-bootstrap", ServiceId, "--dump-file", File | _]) ->
    case File of
        "" ->
            io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
            halt(1);
        _ ->
            dump_bootstrap_to_file(ServiceId, File)
    end;

service_command(["--dump-bootstrap", _ServiceId, "--dump-file"]) ->
    io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
    halt(1);

service_command(["--dump-file", File, "--dump-bootstrap", ServiceId | _]) ->
    case File of
        "" ->
            io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
            halt(1);
        _ ->
            dump_bootstrap_to_file(ServiceId, File)
    end;

service_command(["--dump-file"]) ->
    io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
    halt(1);

service_command(["--dump-file", [$- | _] | _]) ->
    io:format(standard_error, "\033[31mError: --dump-file requires a file path\033[0m~n", []),
    halt(1);

service_command(["--dump-file", _ | _]) ->
    io:format(standard_error, "\033[31mError: --dump-file requires --dump-bootstrap ID\033[0m~n", []),
    halt(1);

service_command(["--dump-bootstrap", ServiceId, File | _]) ->
    dump_bootstrap_to_file(ServiceId, File);

service_command(["--dump-bootstrap", ServiceId | _]) ->
    ApiKey = get_api_key(),
    io:format(standard_error, "Fetching bootstrap script from ~s...~n", [ServiceId]),
    Json = "{\"command\":\"cat /tmp/bootstrap.sh\"}",
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/execute", TmpFile),
    file:delete(TmpFile),
    case maps:get(stdout, cli_service_execute_result(Response)) of
        "" ->
            io:format(standard_error, "\033[31mError: Failed to fetch bootstrap (service not running or no bootstrap file)\033[0m~n", []),
            halt(1);
        Script ->
            io:format("~s", [Script])
    end;

%% Service snapshot commands
service_command(["--snapshot", ServiceId | Rest]) ->
    ApiKey = get_api_key(),
    Name = get_snapshot_name(Rest),
    Hot = has_hot_flag(Rest),
    Json = build_snapshot_json(Name, Hot),
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/snapshot", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSnapshot created\033[0m~n"),
    io:format("~s~n", [Response]);

service_command(["--restore", SnapshotId | _Rest]) ->
    % --restore takes snapshot ID directly, calls /snapshots/:id/restore
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    Response = curl_post(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/restore", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService restored from snapshot\033[0m~n"),
    io:format("~s~n", [Response]);

service_command(["--redeploy", ServiceId | Rest]) ->
    ApiKey = get_api_key(),
    Bootstrap = get_service_bootstrap(Rest),
    BootstrapFile = get_service_bootstrap_file(Rest),
    InputFiles = get_input_files(Rest),
    BootstrapPart = case Bootstrap of
        undefined -> [];
        B -> ["\"bootstrap\":\"" ++ escape_json(B) ++ "\""]
    end,
    BootstrapContentPart = case BootstrapFile of
        undefined -> [];
        BF ->
            case file:read_file(BF) of
                {ok, ContentBin} ->
                    Content = binary_to_list(ContentBin),
                    ["\"bootstrap_content\":\"" ++ escape_json(Content) ++ "\""];
                {error, _} ->
                    io:format(standard_error, "\033[31mError: Bootstrap file not found: ~s\033[0m~n", [BF]),
                    halt(1)
            end
    end,
    InputFilesPart = case build_input_files_json(InputFiles) of
        "" -> [];
        "," ++ IFJson -> [IFJson];
        IFJson -> [IFJson]
    end,
    Parts = BootstrapPart ++ BootstrapContentPart ++ InputFilesPart,
    Json = "{" ++ string:join(Parts, ",") ++ "}",
    TmpFile = write_temp_file(Json),
    _ = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/redeploy", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService redeploying: ~s\033[0m~n", [ServiceId]);

%% Service env vault subcommand: service env <action> <id> [options]
service_command(["env", "status", ServiceId | _]) ->
    service_env_status(ServiceId);

service_command(["env", "set", ServiceId | Rest]) ->
    EnvVars = get_env_vars(Rest),
    EnvFile = get_env_file(Rest),
    Content = build_env_content(EnvVars, EnvFile),
    case Content of
        "" ->
            io:format(standard_error, "Error: No environment variables specified. Use -e KEY=VALUE or --env-file FILE~n", []),
            halt(1);
        _ ->
            cli_service_env_set(ServiceId, Content)
    end;

service_command(["env", "export", ServiceId | _]) ->
    cli_service_env_export(ServiceId);

service_command(["env", "delete", ServiceId | _]) ->
    cli_service_env_delete(ServiceId);

service_command(["env" | _]) ->
    io:format(standard_error, "Usage: un.erl service env <status|set|export|delete> <service_id> [options]~n", []),
    halt(1);

service_command(Args) ->
    case lists:member("--add-domain", Args) of
        true -> cli_service_domains_update(Args, "--add-domain", "add");
        false ->
            case lists:member("--remove-domain", Args) of
                true -> cli_service_domains_update(Args, "--remove-domain", "remove");
                false ->
                    case lists:member("--set-domains", Args) of
                        true -> cli_service_domains_update(Args, "--set-domains", "custom_domains");
                        false ->
                            case get_service_name(Args) of
                                undefined ->
                                    io:format("Error: --name required to create service~n"),
                                    halt(1);
                                Name ->
                                    ApiKey = get_api_key(),
                                    Ports = get_service_ports(Args),
                                    Bootstrap = get_service_bootstrap(Args),
                                    BootstrapFile = get_service_bootstrap_file(Args),
                                    Network = get_network_opt(Args),
                                    Vcpu = get_vcpu_opt(Args),
                                    Type = get_service_type(Args),
                                    InputFiles = get_input_files(Args),
                                    EnvVars = get_env_vars(Args),
                                    EnvFile = get_env_file(Args),
                                    PortsJson = case Ports of
                                        undefined -> "";
                                        P -> ",\"ports\":[" ++ ports_json_list(P) ++ "]"
                                    end,
                                    BootstrapJson = case Bootstrap of
                                        undefined -> "";
                                        B -> ",\"bootstrap\":\"" ++ escape_json(B) ++ "\""
                                    end,
                                    BootstrapContentJson = case BootstrapFile of
                                        undefined -> "";
                                        BF ->
                                            case file:read_file(BF) of
                                                {ok, ContentBin} ->
                                                    Content = binary_to_list(ContentBin),
                                                    ",\"bootstrap_content\":\"" ++ escape_json(Content) ++ "\"";
                                                {error, _} ->
                                                    io:format(standard_error, "\033[31mError: Bootstrap file not found: ~s\033[0m~n", [BF]),
                                                    halt(1)
                                            end
                                    end,
                                    NetworkJson = case Network of
                                        undefined -> "";
                                        N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\""
                                    end,
                                    VcpuJson = case Vcpu of
                                        undefined -> "";
                                        V -> ",\"vcpu\":" ++ integer_to_list(V)
                                    end,
                                    TypeJson = case Type of
                                        undefined -> "";
                                        T -> ",\"service_type\":\"" ++ escape_json(T) ++ "\""
                                    end,
                                    UnfreezeOnDemandJson = case has_unfreeze_on_demand_flag(Args) of
                                        true -> ",\"unfreeze_on_demand\":true";
                                        false -> ""
                                    end,
                                    InputFilesJson = build_input_files_json(InputFiles),
                                    DomainsJson = domains_json(get_service_domains(Args)),
                                    Json = "{\"name\":\"" ++ escape_json(Name) ++ "\"" ++ PortsJson ++ BootstrapJson ++ BootstrapContentJson ++ NetworkJson ++ VcpuJson ++ TypeJson ++ UnfreezeOnDemandJson ++ InputFilesJson ++ DomainsJson ++ cli_os_json() ++ "}",
                                    TmpFile = write_temp_file(Json),
                                    Response = curl_post(ApiKey, "/services", TmpFile),
                                    file:delete(TmpFile),
                                    io:format("\033[32mService created\033[0m~n"),
                                    io:format("~s~n", [Response]),
                                    %% Auto-vault: set env vars if provided
                                    EnvContent = build_env_content(EnvVars, EnvFile),
                                    case EnvContent of
                                        "" -> ok;
                                        _ ->
                                            ServiceId = json_id_field(Response, "service_id"),
                                            case ServiceId of
                                                "" ->
                                                    io:format(standard_error, "\033[31mError: no service id in response; vault not set\033[0m~n", []),
                                                    halt(1);
                                                _ ->
                                                    io:format("Setting vault for ~s...~n", [ServiceId]),
                                                    cli_service_env_set(ServiceId, EnvContent)
                                            end
                                    end
                            end
                    end
            end
    end.

%% Snapshot command
dump_bootstrap_to_file(ServiceId, File) ->
    ApiKey = get_api_key(),
    io:format(standard_error, "Fetching bootstrap script from ~s...~n", [ServiceId]),
    Json = "{\"command\":\"cat /tmp/bootstrap.sh\"}",
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/services/" ++ rid(ServiceId) ++ "/execute", TmpFile),
    file:delete(TmpFile),
    case maps:get(stdout, cli_service_execute_result(Response)) of
        "" ->
            io:format(standard_error, "\033[31mError: Failed to fetch bootstrap (service not running or no bootstrap file)\033[0m~n", []),
            halt(1);
        Script ->
            case write_private_atomic(File, Script, 8#700) of
                ok ->
                    io:format("Bootstrap saved to ~s~n", [File]);
                {error, Why} ->
                    io:format(standard_error, "\033[31mError: cannot write ~s: ~p\033[0m~n", [File, Why]),
                    halt(1)
            end
    end.

snapshot_command(["--list" | _]) ->
    snapshot_command(["-l"]);
snapshot_command(["-l" | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/snapshots"),
    io:format("~s~n", [Response]);

snapshot_command(["--info", SnapshotId | _]) ->
    ApiKey = get_api_key(),
    Response = curl_get(ApiKey, "/snapshots/" ++ rid(SnapshotId)),
    io:format("~s~n", [Response]);

snapshot_command(["--delete", SnapshotId | _]) ->
    ApiKey = get_api_key(),
    case curl_delete_with_sudo(ApiKey, "/snapshots/" ++ rid(SnapshotId)) of
        {ok, _, _} ->
            io:format("\033[32mSnapshot deleted: ~s\033[0m~n", [SnapshotId]);
        {ok, _} ->
            io:format("\033[32mSnapshot deleted: ~s\033[0m~n", [SnapshotId]);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

snapshot_command(["--lock", SnapshotId | _]) ->
    ApiKey = get_api_key(),
    TmpFile = write_temp_file("{}"),
    _ = curl_post(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/lock", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mSnapshot locked: ~s\033[0m~n", [SnapshotId]);

snapshot_command(["--unlock", SnapshotId | _]) ->
    ApiKey = get_api_key(),
    case curl_post_with_sudo(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/unlock", "{}") of
        {ok, _, _} ->
            io:format("\033[32mSnapshot unlocked: ~s\033[0m~n", [SnapshotId]);
        {ok, _} ->
            io:format("\033[32mSnapshot unlocked: ~s\033[0m~n", [SnapshotId]);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

snapshot_command(["--restore", SnapshotId | _]) ->
    case SnapshotId of
        "" ->
            io:format(standard_error, "\033[31mError: --restore requires snapshot ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --restore requires snapshot ID\033[0m~n", []),
            halt(1);
        _ ->
            ApiKey = get_api_key(),
            TmpFile = write_temp_file("{}"),
            Response = curl_post(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/restore", TmpFile),
            file:delete(TmpFile),
            io:format("\033[32mSnapshot restored: ~s\033[0m~n", [SnapshotId]),
            io:format("~s~n", [Response])
    end;

snapshot_command(["--restore"]) ->
    io:format(standard_error, "\033[31mError: --restore requires snapshot ID\033[0m~n", []),
    halt(1);

snapshot_command(["--clone", SnapshotId | Rest]) ->
    ApiKey = get_api_key(),
    Type = get_clone_type(Rest),
    Name = get_clone_name(Rest),
    Shell = get_clone_shell(Rest),
    Ports = get_clone_ports(Rest),
    Json = build_clone_json(Type, Name, Shell, Ports),
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/snapshots/" ++ rid(SnapshotId) ++ "/clone", TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mCreated from snapshot\033[0m~n"),
    io:format("~s~n", [Response]);

snapshot_command(_) ->
    io:format(standard_error, "Error: Use --list, --info ID, --delete ID, --restore ID, --lock ID, --unlock ID, or --clone ID --type TYPE~n", []),
    halt(1).

get_clone_type([]) -> undefined;
get_clone_type(["--type", Type | _]) -> Type;
get_clone_type([_ | Rest]) -> get_clone_type(Rest).

get_clone_name([]) -> undefined;
get_clone_name(["--name", Name | _]) -> Name;
get_clone_name([_ | Rest]) -> get_clone_name(Rest).

get_clone_shell([]) -> undefined;
get_clone_shell(["--shell", Shell | _]) -> Shell;
get_clone_shell([_ | Rest]) -> get_clone_shell(Rest).

get_clone_ports([]) -> undefined;
get_clone_ports(["--ports", Ports | _]) -> Ports;
get_clone_ports([_ | Rest]) -> get_clone_ports(Rest).

build_clone_json(undefined, _, _, _) ->
    io:format(standard_error, "\033[31mError: --type required (session or service)\033[0m~n", []),
    halt(1);
build_clone_json(Type, Name, Shell, Ports) ->
    TypeJson = "{\"type\":\"" ++ escape_json(Type) ++ "\"",
    NameJson = case Name of
        undefined -> "";
        N -> ",\"name\":\"" ++ escape_json(N) ++ "\""
    end,
    ShellJson = case Shell of
        undefined -> "";
        S -> ",\"shell\":\"" ++ escape_json(S) ++ "\""
    end,
    PortsJson = case Ports of
        undefined -> "";
        P -> ",\"ports\":[" ++ ports_json_list(P) ++ "]"
    end,
    TypeJson ++ NameJson ++ ShellJson ++ PortsJson ++ "}".

%% Image command
image_command(["--list" | _]) ->
    image_command(["-l"]);
image_command(["-l" | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Result = api_request("/images", "GET", "", PublicKey, SecretKey),
    io:format("~s~n", [Result]),
    halt(0);

image_command(["--owned" | _]) ->
    image_list_filtered("owned");
image_command(["--shared" | _]) ->
    image_list_filtered("shared");
image_command(["--public" | _]) ->
    image_list_filtered("public");

image_command(["--grant", ImageId, Key | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Payload = "{\"api_key\":\"" ++ escape_json(Key) ++ "\"}",
    api_request("/images/" ++ rid(ImageId) ++ "/grant", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mImage ~s access granted to ~s\033[0m~n", [ImageId, Key]),
    halt(0);

image_command(["--revoke", ImageId, Key | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Payload = "{\"api_key\":\"" ++ escape_json(Key) ++ "\"}",
    api_request("/images/" ++ rid(ImageId) ++ "/revoke", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mImage ~s access revoked from ~s\033[0m~n", [ImageId, Key]),
    halt(0);

image_command(["--trusted", ImageId | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Result = api_request("/images/" ++ rid(ImageId) ++ "/trusted", "GET", "", PublicKey, SecretKey),
    case trusted_keys_from_response(Result) of
        [] -> io:format("No trusted API keys.~n");
        Keys -> lists:foreach(fun(K) -> io:format("~s~n", [K]) end, Keys)
    end,
    halt(0);

image_command(["--transfer", ImageId, Key | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Payload = "{\"to_api_key\":\"" ++ escape_json(Key) ++ "\"}",
    api_request("/images/" ++ rid(ImageId) ++ "/transfer", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mImage ~s transferred to ~s\033[0m~n", [ImageId, Key]),
    halt(0);

image_command(["--info", ImageId | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Result = api_request("/images/" ++ rid(ImageId), "GET", "", PublicKey, SecretKey),
    io:format("~s~n", [Result]),
    halt(0);

image_command(["--delete", ImageId | _]) ->
    ApiKey = get_api_key(),
    case curl_delete_with_sudo(ApiKey, "/images/" ++ rid(ImageId)) of
        {ok, _, _} ->
            io:format("\033[32mImage deleted: ~s\033[0m~n", [ImageId]),
            halt(0);
        {ok, _} ->
            io:format("\033[32mImage deleted: ~s\033[0m~n", [ImageId]),
            halt(0);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

image_command(["--lock", ImageId | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    api_request("/images/" ++ rid(ImageId) ++ "/lock", "POST", "", PublicKey, SecretKey),
    io:format("\033[32mImage locked: ~s\033[0m~n", [ImageId]),
    halt(0);

image_command(["--unlock", ImageId | _]) ->
    ApiKey = get_api_key(),
    case curl_post_with_sudo(ApiKey, "/images/" ++ rid(ImageId) ++ "/unlock", "{}") of
        {ok, _, _} ->
            io:format("\033[32mImage unlocked: ~s\033[0m~n", [ImageId]),
            halt(0);
        {ok, _} ->
            io:format("\033[32mImage unlocked: ~s\033[0m~n", [ImageId]),
            halt(0);
        {error, cancelled} ->
            halt(1);
        {error, Msg} ->
            io:format(standard_error, "\033[31mError: ~s\033[0m~n", [Msg]),
            halt(1)
    end;

image_command(["--publish", SourceId | Rest]) ->
    SourceType = get_image_source_type(Rest),
    case SourceType of
        undefined ->
            io:format(standard_error, "\033[31mError: --source-type required (service or snapshot)\033[0m~n", []),
            halt(1);
        _ ->
            {PublicKey, SecretKey} = get_api_keys(),
            Name = get_image_name(Rest),
            Description = get_image_description(Rest),
            Payload = build_publish_json(SourceType, SourceId, Name, Description),
            Result = api_request("/images", "POST", Payload, PublicKey, SecretKey),
            io:format("\033[32mImage published\033[0m~n"),
            io:format("~s~n", [Result]),
            halt(0)
    end;

image_command(["--visibility", ImageId, Mode | _]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Payload = "{\"visibility\":\"" ++ escape_json(Mode) ++ "\"}",
    api_request("/images/" ++ rid(ImageId) ++ "/visibility", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mImage visibility set to ~s\033[0m~n", [Mode]),
    halt(0);

image_command(["--spawn", ImageId | Rest]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Name = get_image_name(Rest),
    Ports = get_image_ports(Rest),
    Payload = build_spawn_json(Name, Ports),
    Result = api_request("/images/" ++ rid(ImageId) ++ "/spawn", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mService spawned from image\033[0m~n"),
    io:format("~s~n", [Result]),
    halt(0);

image_command(["--clone", ImageId | Rest]) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Name = get_image_name(Rest),
    Description = get_image_description(Rest),
    NameParts = case Name of
        undefined -> [];
        N -> ["\"name\":\"" ++ escape_json(N) ++ "\""]
    end,
    DescParts = case Description of
        undefined -> [];
        D -> ["\"description\":\"" ++ escape_json(D) ++ "\""]
    end,
    Payload = "{" ++ string:join(NameParts ++ DescParts, ",") ++ "}",
    Result = api_request("/images/" ++ rid(ImageId) ++ "/clone", "POST", Payload, PublicKey, SecretKey),
    io:format("\033[32mImage cloned\033[0m~n"),
    io:format("~s~n", [Result]),
    halt(0);

image_command(_) ->
    io:format(standard_error, "Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID [--description TEXT], --visibility ID MODE, --spawn ID, --clone ID [--description TEXT], --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY~n", []),
    halt(1).

image_list_filtered(Filter) ->
    {PublicKey, SecretKey} = get_api_keys(),
    Result = api_request("/images/" ++ image_filter(Filter), "GET", "", PublicKey, SecretKey),
    io:format("~s~n", [Result]),
    halt(0).

get_image_description([]) -> undefined;
get_image_description(["--description", Desc | _]) -> Desc;
get_image_description([_ | Rest]) -> get_image_description(Rest).

get_image_source_type([]) -> undefined;
get_image_source_type(["--source-type", Type | _]) -> Type;
get_image_source_type([_ | Rest]) -> get_image_source_type(Rest).

get_image_name([]) -> undefined;
get_image_name(["--name", Name | _]) -> Name;
get_image_name([_ | Rest]) -> get_image_name(Rest).

get_image_ports([]) -> undefined;
get_image_ports(["--ports", Ports | _]) -> Ports;
get_image_ports([_ | Rest]) -> get_image_ports(Rest).

build_publish_json(SourceType, SourceId, Name, Description) ->
    Base = "{\"source_type\":\"" ++ escape_json(SourceType) ++ "\",\"source_id\":\"" ++ escape_json(SourceId) ++ "\"",
    NameJson = case Name of
        undefined -> "";
        N -> ",\"name\":\"" ++ escape_json(N) ++ "\""
    end,
    DescJson = case Description of
        undefined -> "";
        D -> ",\"description\":\"" ++ escape_json(D) ++ "\""
    end,
    Base ++ NameJson ++ DescJson ++ "}".

build_spawn_json(Name, Ports) ->
    Parts = [],
    Parts1 = case Name of
        undefined -> Parts;
        N -> ["\"name\":\"" ++ escape_json(N) ++ "\"" | Parts]
    end,
    Parts2 = case Ports of
        undefined -> Parts1;
        P -> ["\"ports\":[" ++ ports_json_list(P) ++ "]" | Parts1]
    end,
    "{" ++ string:join(lists:reverse(Parts2), ",") ++ "}".


%% Get languages cache path. Without HOME the cache is disabled (undefined):
%% never fall back to a predictable shared path like /tmp/.unsandbox, which
%% another local user could pre-create or symlink.
get_languages_cache_path() ->
    case os:getenv("HOME") of
        false -> undefined;
        "" -> undefined;
        Home -> Home ++ "/.unsandbox/languages.json"
    end.

%% Load languages from cache
load_languages_cache() ->
    case get_languages_cache_path() of
        undefined -> undefined;
        CachePath -> load_languages_cache(CachePath)
    end.

load_languages_cache(CachePath) ->
    case file:read_file(CachePath) of
        {ok, Bin} ->
            Content = binary_to_list(Bin),
            Timestamp = extract_json_number(Content, "timestamp"),
            Now = erlang:system_time(second),
            if
                Timestamp > 0 andalso (Now - Timestamp) < ?LANGUAGES_CACHE_TTL ->
                    extract_json_array(Content, "languages");
                true ->
                    undefined
            end;
        {error, _} ->
            undefined
    end.

%% Save languages to cache
save_languages_cache(Languages) ->
    case get_languages_cache_path() of
        undefined -> ok;
        CachePath -> save_languages_cache(CachePath, Languages)
    end.

save_languages_cache(CachePath, Languages) ->
    CacheDir = filename:dirname(CachePath),
    filelib:ensure_dir(CachePath),
    file:make_dir(CacheDir),
    file:change_mode(CacheDir, 8#700),
    Timestamp = erlang:system_time(second),
    LanguagesJson = "[" ++ string:join(["\"" ++ escape_json(L) ++ "\"" || L <- Languages], ",") ++ "]",
    Json = "{\"languages\":" ++ LanguagesJson ++ ",\"timestamp\":" ++ integer_to_list(Timestamp) ++ "}",
    %% Refuses symlinks; random exclusive 0600 temp + rename
    write_private_atomic(CachePath, Json).

%% Extract JSON number field
extract_json_number(Json, Field) ->
    Pattern = "\"" ++ Field ++ "\":",
    case string:str(Json, Pattern) of
        0 -> 0;
        Pos ->
            Start = Pos + length(Pattern),
            Rest = lists:nthtail(Start - 1, Json),
            extract_number(Rest)
    end.

extract_number(Str) ->
    extract_number(Str, []).

extract_number([], Acc) ->
    case Acc of
        [] -> 0;
        _ -> list_to_integer(lists:reverse(Acc))
    end;
extract_number([C | Rest], Acc) when C >= $0, C =< $9 ->
    extract_number(Rest, [C | Acc]);
extract_number(_, Acc) ->
    case Acc of
        [] -> 0;
        _ -> list_to_integer(lists:reverse(Acc))
    end.

%% Languages command
languages_command(Args) ->
    JsonOutput = lists:member("--json", Args),

    %% Try to load from cache first
    Languages = case load_languages_cache() of
        undefined ->
            %% Cache miss or expired, fetch from API
            ApiKey = get_api_key(),
            Response = curl_get(ApiKey, "/languages"),
            Langs = extract_json_array(Response, "languages"),
            save_languages_cache(Langs),
            Langs;
        CachedLanguages ->
            CachedLanguages
    end,

    if
        JsonOutput ->
            %% Output raw JSON array
            case Languages of
                [] -> io:format("[]~n");
                _ -> io:format("[~s]~n", [string:join(["\"" ++ L ++ "\"" || L <- Languages], ",")])
            end;
        true ->
            %% Output one language per line
            case Languages of
                [] -> ok;
                _ -> [io:format("~s~n", [L]) || L <- Languages]
            end
    end.

%% Key command
key_command(Args) ->
    case lists:member("--rotate", Args) of
        true -> key_rotate(Args);
        false -> key_command_validate(Args)
    end.

key_command_validate(Args) ->
    {PublicKey, SecretKey} = get_api_keys(),
    case has_buy_credit_flag(Args) of
        true ->
            open_buy_credit_page(PublicKey);
        false ->
            {Code, Resp} = key_validate_post(PublicKey, SecretKey),
            display_key_result(Code, Resp, PublicKey)
    end.

%% POST /keys/validate, empty body, signed; headers go through a 0600 file.
key_validate_post(PublicKey, SecretKey) ->
    Path = "/keys/validate",
    Timestamp = integer_to_list(erlang:system_time(second)),
    SigLines = case SecretKey of
        false -> [];
        _ -> ["X-Timestamp: " ++ Timestamp,
              "X-Signature: " ++ make_signature(SecretKey, Timestamp, "POST", Path, "")]
    end,
    HeaderLines = ["Authorization: Bearer " ++ PublicKey,
                   "Content-Type: application/json"] ++ SigLines,
    HdrFile = private_temp_file("hdr", string:join([strip_header_ctl(L) || L <- HeaderLines], "\n") ++ "\n"),
    DumpFile = private_temp_file("resp", ""),
    Cmd = "curl -s --connect-timeout 30 --max-time " ++ ?CURL_MAX_TIME ++ " -X POST -w '\\n%{http_code}' -D " ++
          sh_quote(DumpFile) ++ " -H @" ++ sh_quote(HdrFile) ++
          " " ++ sh_quote(?API_BASE ++ Path),
    Output = os:cmd(Cmd),
    {_, RespHeaders} = last_response_head(file:read_file(DumpFile)),
    file:delete(HdrFile),
    file:delete(DumpFile),
    case lists:reverse(string:split(Output, "\n", all)) of
        [StatusStr | BodyRev] ->
            Code = try list_to_integer(string:trim(StatusStr)) catch _:_ -> 0 end,
            Resp = string:join(lists:reverse(BodyRev), "\n"),
            raise_if_limited(Code, Resp, RespHeaders),
            {Code, Resp};
        _ -> {0, Output}
    end.

json_int_field(Json, Field) ->
    case re:run(Json, "\"" ++ Field ++ "\"\\s*:\\s*(-?[0-9]+)", [{capture, [1], list}]) of
        {match, [V]} -> list_to_integer(V);
        nomatch -> undefined
    end.

display_key_result(Code, Resp, PublicKey) ->
    {State, Reason} =
        case Code of
            200 ->
                St = case json_string_field(Resp, "status") of
                    "" -> case string:str(Resp, "\"valid\":true") of 0 -> "invalid"; _ -> "active" end;
                    S -> S
                end,
                {St, "status " ++ St};
            401 ->
                Err = case json_string_field(Resp, "error") of "" -> "unauthorized"; E -> E end,
                St = case Err of
                    ":expired" -> "expired"; "expired" -> "expired";
                    ":suspended" -> "suspended"; "suspended" -> "suspended";
                    _ -> "invalid"
                end,
                {St, Err};
            0 ->
                io:format(standard_error, "\033[31mError: request to ~s/keys/validate failed\033[0m~n", [?API_BASE]),
                halt(1);
            _ ->
                Msg = case json_string_field(Resp, "error") of "" -> json_string_field(Resp, "message"); M -> M end,
                io:format(standard_error, "\033[31mError: HTTP ~p ~s\033[0m~n", [Code, Msg]),
                halt(4)
        end,
    case State of
        "active" ->
            Billing = key_billing(Resp),
            Concurrency = case json_int_field(Resp, "concurrency") of undefined -> "N/A"; C -> integer_to_list(C) end,
            Status = case json_string_field(Resp, "status") of "" -> "N/A"; S2 -> S2 end,
            {Expires, Remaining} =
                case json_int_field(Resp, "valid_through") of
                    undefined -> {"N/A", "N/A"};
                    Vt ->
                        Secs = Vt div 1000,
                        Exp = calendar:system_time_to_rfc3339(Secs, [{offset, "Z"}, {unit, second}]),
                        Left = Secs - erlang:system_time(second),
                        Rem = if
                            Left =< 0 -> "expired";
                            true -> lists:flatten(io_lib:format("~bd ~bh ~bm",
                                        [Left div 86400, (Left rem 86400) div 3600, (Left rem 3600) div 60]))
                        end,
                        {Exp, Rem}
                end,
            io:format("\033[32mValid\033[0m~n"),
            io:format("Public Key: ~s~n", [PublicKey]),
            io:format("Billing: ~s~n", [Billing]),
            io:format("Concurrency: ~s~n", [Concurrency]),
            case {Billing, json_string_field(Resp, "credit_balance_usd")} of
                {"credit", Usd} when Usd =/= "" -> io:format("Credit: $~s~n", [Usd]);
                _ -> ok
            end,
            io:format("Status: ~s~n", [Status]),
            io:format("Expires: ~s~n", [Expires]),
            io:format("Time Remaining: ~s~n", [Remaining]);
        "expired" ->
            io:format("\033[31mExpired\033[0m~n"),
            io:format("Public Key: ~s~n", [PublicKey]),
            io:format("\033[33mTo buy credit: Visit ~s/buy-credit?key=~s\033[0m~n", [?PORTAL_BASE, PublicKey]),
            halt(3);
        "suspended" ->
            io:format("\033[31mSuspended\033[0m~n"),
            io:format("Public Key: ~s~n", [PublicKey]),
            halt(3);
        _ ->
            io:format("\033[31mInvalid\033[0m~n"),
            io:format("Public Key: ~s~n", [PublicKey]),
            io:format("Reason: ~s~n", [Reason]),
            halt(3)
    end.

%% Billing (ticket #155): "billing" wins; else derived from deprecated "tier"
%% (-1 free, 0 demo, other credit). Tier itself is never printed.
key_billing(Resp) ->
    case json_string_field(Resp, "billing") of
        "" ->
            case json_int_field(Resp, "tier") of
                undefined -> "N/A";
                -1 -> "free";
                0 -> "demo";
                _ -> "credit"
            end;
        B -> B
    end.

%% key --buy-credit: open our portal's buy credit page.
open_buy_credit_page(PublicKey) ->
    Url = ?PORTAL_BASE ++ "/buy-credit?key=" ++ pct_encode(PublicKey),
    io:format("Opening buy credit page in browser...~n"),
    io:format("If browser doesn't open, visit: ~s~n", [Url]),
    case valid_browser_url(Url) of
        true -> launch_browser(Url);
        false ->
            io:format(standard_error, "Refusing to launch browser: URL must be http(s)://host "
                      "with no whitespace or control characters~n", [])
    end.

%% Strict check before any launch: http:// or https://, a non-empty host that
%% does not start with '-', and no whitespace / control characters anywhere.
valid_browser_url(Url) when is_list(Url) ->
    Rest = case string:lowercase(Url) of
        "https://" ++ _ -> lists:nthtail(8, Url);
        "http://" ++ _ -> lists:nthtail(7, Url);
        _ -> undefined
    end,
    is_list(Rest) andalso Rest =/= []
        andalso not lists:member(hd(Rest), "-/?#@:")
        andalso lists:all(fun(C) -> is_integer(C) andalso C > 32 andalso C =/= 127 end, Url);
valid_browser_url(_) ->
    false.

%% Spawn the platform opener directly with an argv list (no shell).
launch_browser(Url) ->
    case os:type() of
        {unix, darwin} ->
            spawn_browser(["open"], Url);
        {unix, _} ->
            spawn_browser(["xdg-open", "sensible-browser"], Url);
        {win32, _} ->
            %% No cmd.exe: spawn rundll32 directly, and only for a URL made of
            %% plain URL characters (no &, |, ^, %, quotes, spaces).
            case safe_browser_url(Url) of
                true ->
                    case os:find_executable("rundll32") of
                        false -> ok;
                        Exe ->
                            catch open_port({spawn_executable, Exe},
                                            [{args, ["url.dll,FileProtocolHandler", Url]}]),
                            ok
                    end;
                false ->
                    io:format(standard_error, "Refusing to launch browser: unsafe characters in URL~n", [])
            end
    end.

spawn_browser([], _Url) ->
    io:format(standard_error, "Could not find a browser launcher~n", []);
spawn_browser([Name | More], Url) ->
    case os:find_executable(Name) of
        false -> spawn_browser(More, Url);
        Exe ->
            catch open_port({spawn_executable, Exe}, [{args, [Url]}]),
            ok
    end.

safe_browser_url(Url) ->
    Url =/= [] andalso
        lists:all(fun(C) ->
                          (C >= $a andalso C =< $z) orelse
                          (C >= $A andalso C =< $Z) orelse
                          (C >= $0 andalso C =< $9) orelse
                          lists:member(C, ":/?=._-~")
                  end, Url).

%% Helpers

%% @doc Load credentials from a CSV file at the given path.
%% Skips blank lines and comment lines (#). Returns {ok, {PK, SK}} or error.
load_credentials_from_csv(CsvPath, AccountIndex) ->
    case file:read_file(CsvPath) of
        {ok, Bin} ->
            Lines = string:split(binary_to_list(Bin), "\n", all),
            ValidAccounts = lists:filtermap(fun(Line) ->
                Trimmed = string:trim(Line),
                case Trimmed of
                    "" -> false;
                    [$# | _] -> false;
                    _ ->
                        Parts = string:split(Trimmed, ",", all),
                        case Parts of
                            [PK, SK | _] ->
                                PKt = string:trim(PK),
                                SKt = string:trim(SK),
                                if
                                    length(PKt) > 8 andalso length(SKt) > 8 ->
                                        {true, {PKt, SKt}};
                                    true -> false
                                end;
                            _ -> false
                        end
                end
            end, Lines),
            if
                is_integer(AccountIndex), AccountIndex >= 0, AccountIndex < length(ValidAccounts) ->
                    {ok, lists:nth(AccountIndex + 1, ValidAccounts)};
                true ->
                    error
            end;
        _ ->
            error
    end.

%% @doc Resolve credentials with correct priority:
%%   1. --account N process-dict override -> accounts.csv row N
%%   2. UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY env vars
%%   3. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
%%   4. ./accounts.csv row 0
%% HOME, or undefined when unset/empty. Never fall back to "." (a
%% cwd-relative ./.unsandbox is attacker-plantable and wrong).
home_dir() ->
    case os:getenv("HOME") of
        false -> undefined;
        "" -> undefined;
        H -> H
    end.

%% ~/.unsandbox/accounts.csv, or undefined without HOME (tier 3 skipped).
home_accounts_csv() ->
    case home_dir() of
        undefined -> undefined;
        H -> filename:join([H, ".unsandbox", "accounts.csv"])
    end.

load_home_credentials(undefined, _Index) -> error;
load_home_credentials(Path, Index) -> load_credentials_from_csv(Path, Index).

parse_env_account_index() ->
    case os:getenv("UNSANDBOX_ACCOUNT") of
        false -> 0;
        IdxStr ->
            Trimmed = string:trim(IdxStr),
            case Trimmed =/= "" andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, Trimmed) of
                true ->
                    try list_to_integer(Trimmed) of
                        N when N >= 0 -> N;
                        _ -> 0
                    catch _:_ -> 0
                    end;
                false -> 0
            end
    end.

get_api_keys() ->
    HomeCsv = home_accounts_csv(),
    %% Priority 1: explicit --account N (stored in process dict by main/1)
    case erlang:get(account_index) of
        undefined ->
            %% Priority 2: environment variables
            PublicKey = os:getenv("UNSANDBOX_PUBLIC_KEY"),
            SecretKey = os:getenv("UNSANDBOX_SECRET_KEY"),
            ApiKey = os:getenv("UNSANDBOX_API_KEY"),
            if
                PublicKey =/= false andalso SecretKey =/= false ->
                    {PublicKey, SecretKey};
                ApiKey =/= false ->
                    {ApiKey, false};
                true ->
                    %% Priority 3: ~/.unsandbox/accounts.csv (or UNSANDBOX_ACCOUNT index)
                    DefaultIndex = parse_env_account_index(),
                    case load_home_credentials(HomeCsv, DefaultIndex) of
                        {ok, {PK, SK}} ->
                            {PK, SK};
                        error ->
                            %% Priority 4: ./accounts.csv
                            case load_credentials_from_csv("accounts.csv", DefaultIndex) of
                                {ok, {PK2, SK2}} ->
                                    {PK2, SK2};
                                error ->
                                    io:format("Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)~n"),
                                    halt(1)
                            end
                    end
            end;
        AccountIndex ->
            case load_home_credentials(HomeCsv, AccountIndex) of
                {ok, {PK, SK}} ->
                    {PK, SK};
                error ->
                    case load_credentials_from_csv("accounts.csv", AccountIndex) of
                        {ok, {PK2, SK2}} ->
                            {PK2, SK2};
                        error ->
                            io:format("Error: No credentials found for account index ~B in accounts.csv~n", [AccountIndex]),
                            halt(1)
                    end
            end
    end.

get_api_key() ->
    {PublicKey, _} = get_api_keys(),
    PublicKey.

%% Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash
portal_base() ->
    case os:getenv("UNSANDBOX_PORTAL_URL") of
        false -> "https://unsandbox.com";
        "" -> "https://unsandbox.com";
        Url -> string:trim(Url, trailing, "/")
    end.

%% API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
api_base() ->
    case os:getenv("UNSANDBOX_API_URL") of
        false -> "https://api.unsandbox.com";
        "" -> "https://api.unsandbox.com";
        Url -> string:trim(Url, trailing, "/")
    end.

%% The accounts.csv the credentials came from, or undefined (environment
%% variables). Mirrors get_api_keys/0 tiers.
credentials_csv_path() ->
    HomeCsv = home_accounts_csv(),
    Index = case erlang:get(account_index) of
        undefined ->
            EnvPair = os:getenv("UNSANDBOX_PUBLIC_KEY") =/= false andalso
                      os:getenv("UNSANDBOX_SECRET_KEY") =/= false,
            case EnvPair orelse os:getenv("UNSANDBOX_API_KEY") =/= false of
                true -> undefined;
                false ->
                    parse_env_account_index()
            end;
        N -> N
    end,
    case Index of
        undefined -> undefined;
        _ ->
            Found = [P || P <- [HomeCsv, "accounts.csv"], P =/= undefined,
                          load_credentials_from_csv(P, Index) =/= error],
            case Found of [First | _] -> First; [] -> undefined end
    end.

%% Replace the secret on the line whose first field equals PublicKey. Every other
%% line, field, comment and the order stay as they are. Temp file (0600) + rename.
rewrite_accounts_csv(Path, PublicKey, NewSecret) ->
    {ok, Bin} = file:read_file(Path),
    Lines = string:split(binary_to_list(Bin), "\n", all),
    {NewLines, Changed} = lists:mapfoldl(fun(Line, Done) ->
        Trimmed = string:trim(Line),
        Fields = string:split(Line, ",", all),
        IsTarget = (not Done) andalso Trimmed =/= "" andalso
                   not lists:prefix("#", Trimmed) andalso length(Fields) >= 2 andalso
                   string:trim(hd(Fields)) == PublicKey,
        case IsTarget of
            true ->
                [First, _Old | Rest] = Fields,
                {string:join([First, NewSecret | Rest], ","), true};
            false -> {Line, Done}
        end
    end, false, Lines),
    case Changed of
        false -> false;
        true ->
            ok = write_private_atomic(Path, string:join(NewLines, "\n")),
            true
    end.

stdin_is_tty() ->
    case file:read_link("/proc/self/fd/0") of
        {ok, Target} -> lists:prefix("/dev/pts/", Target) orelse lists:prefix("/dev/tty", Target);
        _ -> false
    end.

%% POST /keys/self/rotate-secret, body {}; headers go through a 0600 file, never argv.
%% Returns {Code, Body, Headers}; 402 / credit-403 / 429 are reported by
%% key_rotate after our OTP challenge file is handled.
rotate_post(PublicKey, SecretKey, Otp, Challenge) ->
    Path = "/keys/self/rotate-secret",
    Body = "{}",
    Timestamp = integer_to_list(erlang:system_time(second)),
    Signature = make_signature(SecretKey, Timestamp, "POST", Path, Body),
    SudoLines = case Otp of
        undefined -> [];
        _ -> ["X-Sudo-OTP: " ++ strip_header_ctl(Otp),
              "X-Sudo-Challenge: " ++ strip_header_ctl(Challenge)]
    end,
    HeaderLines = ["Authorization: Bearer " ++ PublicKey,
                   "X-Timestamp: " ++ Timestamp,
                   "X-Signature: " ++ Signature,
                   "Content-Type: application/json"] ++ SudoLines,
    HdrFile = private_temp_file("hdr", string:join([strip_header_ctl(L) || L <- HeaderLines], "\n") ++ "\n"),
    DumpFile = private_temp_file("resp", ""),
    Cmd = "curl -s --connect-timeout 30 --max-time " ++ ?CURL_MAX_TIME ++ " -X POST -w '\\n%{http_code}' -D " ++
          sh_quote(DumpFile) ++ " -H @" ++ sh_quote(HdrFile) ++
          " --data-raw '{}' " ++ sh_quote(?API_BASE ++ Path),
    Output = os:cmd(Cmd),
    {_, RespHeaders} = last_response_head(file:read_file(DumpFile)),
    file:delete(HdrFile),
    file:delete(DumpFile),
    case lists:reverse(string:split(Output, "\n", all)) of
        [StatusStr | BodyRev] ->
            Code = try list_to_integer(string:trim(StatusStr)) catch _:_ -> 0 end,
            Resp = string:join(lists:reverse(BodyRev), "\n"),
            {Code, Resp, RespHeaders};
        _ -> {0, Output, []}
    end.

%% Drop CR/LF and other control chars so a value cannot inject header lines.
strip_header_ctl(S) -> [C || C <- S, C >= 32, C =/= 127].

%% String field from a JSON object, escape-aware (delegates to extract_json_field/2).
json_string_field(Json, Field) ->
    extract_json_field(Json, Field).

rotate_fail(Code, Resp) ->
    Error = json_string_field(Resp, "error"),
    if
        Code == 403 andalso Error == "email_required" ->
            io:format(standard_error, "Error: this key has no email; add one or use POST /keys/recover~n", []),
            halt(3);
        Code == 401 ->
            io:format(standard_error, "Error: authentication failed~n", []),
            halt(3);
        true ->
            Msg = case {json_string_field(Resp, "message"), Error} of
                {"", ""} -> "HTTP " ++ integer_to_list(Code);
                {"", E} -> E;
                {M, _} -> M
            end,
            io:format(standard_error, "Error: ~s~n", [Msg]),
            halt(4)
    end.

get_otp_arg([]) -> undefined;
get_otp_arg(["--otp", Code | _]) -> string:trim(Code);
get_otp_arg([_ | Rest]) -> get_otp_arg(Rest).

%% un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
key_rotate(Args) ->
    {PublicKey, SecretKey} = get_api_keys(),
    case SecretKey of
        false ->
            io:format(standard_error, "Error: authentication failed~n", []),
            halt(3);
        _ -> ok
    end,
    Home = case home_dir() of
        undefined ->
            io:format(standard_error, "Error: HOME is not set; cannot store rotation challenge~n", []),
            halt(1);
        H -> H
    end,
    UnsandboxDir = filename:join([Home, ".unsandbox"]),
    Hash = lists:flatten([io_lib:format("~2.16.0b", [X]) || X <- binary_to_list(crypto:hash(sha256, PublicKey))]),
    ChallengeFile = filename:join([UnsandboxDir, "rotate-" ++ lists:sublist(Hash, 16) ++ ".challenge"]),
    {Code, Resp, RespHeaders} = case get_otp_arg(Args) of
        undefined ->
            case rotate_post(PublicKey, SecretKey, undefined, undefined) of
                {428, Body428, _} ->
                    Challenge = json_string_field(Body428, "challenge_id"),
                    case stdin_is_tty() of
                        true ->
                            io:format(standard_error, "One-time code emailed to the key owner.~n", []),
                            io:format(standard_error, "Code: ", []),
                            Otp = case io:get_line("") of
                                L when is_list(L) -> string:trim(L);
                                _ -> ""
                            end,
                            case Otp of
                                "" ->
                                    io:format(standard_error, "Error: cancelled~n", []),
                                    halt(1);
                                _ -> rotate_post(PublicKey, SecretKey, Otp, Challenge)
                            end;
                        false ->
                            ok = filelib:ensure_dir(ChallengeFile),
                            ok = file:change_mode(UnsandboxDir, 8#700),
                            ok = write_private_atomic(ChallengeFile, Challenge),
                            io:format("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE~n"),
                            halt(0)
                    end;
                Other -> Other
            end;
        OtpArg ->
            case file:read_file(ChallengeFile) of
                {ok, ChBin} ->
                    Result = rotate_post(PublicKey, SecretKey, OtpArg, string:trim(binary_to_list(ChBin))),
                    %% Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
                    %% so a mistyped code or a rate limit can be retried.
                    case element(1, Result) of
                        C when (C >= 200 andalso C < 300) orelse C == 404 orelse C == 410 ->
                            file:delete(ChallengeFile);
                        _ -> ok
                    end,
                    Result;
                _ ->
                    io:format(standard_error, "Error: no rotation in progress; run: un key --rotate~n", []),
                    halt(2)
            end
    end,
    try raise_if_limited(Code, Resp, RespHeaders)
    catch
        error:{unsandbox_api_error, ApiErr} ->
            print_api_error(ApiErr),
            halt(4)
    end,
    case Code of
        200 -> ok;
        _ -> rotate_fail(Code, Resp)
    end,
    case json_string_field(Resp, "secret") of
        "" ->
            io:format(standard_error, "Error: API returned no secret~n", []),
            halt(4);
        NewSecret ->
            CsvPath = credentials_csv_path(),
            Updated = CsvPath =/= undefined andalso rewrite_accounts_csv(CsvPath, PublicKey, NewSecret),
            case Updated of
                true ->
                    io:format("Secret rotated. Updated ~s (public key ~s).~n", [CsvPath, PublicKey]);
                false ->
                    io:format("New secret (shown once, store it now): ~s~n", [NewSecret]),
                    io:format("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.~n")
            end
    end.

hmac_sha256(Secret, Message) ->
    Mac = crypto:mac(hmac, sha256, utf8_bytes(Secret), utf8_bytes(Message)),
    string:lowercase(
        lists:flatten([io_lib:format("~2.16.0b", [X]) || X <- binary_to_list(Mac)])
    ).

%% UTF-8 bytes of a string, as a binary. Binaries are taken as already UTF-8.
%% A list whose elements are all 0..255 and that forms valid UTF-8 is already
%% encoded bytes (file:read_file + binary_to_list) and is kept byte-for-byte;
%% any other list is codepoints (argv, library callers) and is UTF-8 encoded,
%% so a codepoint >255 never badargs and 128..255 is never sent as Latin-1.
%% Errors loudly on data that cannot be encoded.
utf8_bytes(B) when is_binary(B) -> B;
utf8_bytes(L) when is_list(L) ->
    IsByte = fun(C) -> is_integer(C) andalso C >= 0 andalso C =< 255 end,
    Encoded = case lists:all(IsByte, L) of
        true ->
            Raw = list_to_binary(L),
            case unicode:characters_to_binary(Raw) of
                Raw -> Raw;
                _ -> unicode:characters_to_binary(L)
            end;
        false ->
            unicode:characters_to_binary(L)
    end,
    case Encoded of
        Bin when is_binary(Bin) -> Bin;
        Bad -> erlang:error({invalid_unicode, Bad})
    end.

make_signature(SecretKey, Timestamp, Method, Path, Body) ->
    %% Server verifies against the request path without its query string (conn.request_path)
    SignPath = lists:takewhile(fun(C) -> C =/= $? end, Path),
    Prefix = utf8_bytes(Timestamp ++ ":" ++ Method ++ ":" ++ SignPath ++ ":"),
    Message = <<Prefix/binary, (utf8_bytes(Body))/binary>>,
    hmac_sha256(SecretKey, Message).

check_clock_drift_error(Response) ->
    HasTimestamp = string:str(Response, "timestamp") > 0 orelse string:str(Response, "\"timestamp\"") > 0,
    Has401 = string:str(Response, "401") > 0,
    HasExpired = string:str(Response, "expired") > 0,
    HasInvalid = string:str(Response, "invalid") > 0,

    case HasTimestamp andalso (Has401 orelse HasExpired orelse HasInvalid) of
        true ->
            io:format(standard_error, "\033[31mError: Request timestamp expired (must be within 5 minutes of server time)\033[0m~n", []),
            io:format(standard_error, "\033[33mYour computer's clock may have drifted.\033[0m~n", []),
            io:format(standard_error, "Check your system time and sync with NTP if needed:~n", []),
            io:format(standard_error, "  Linux:   sudo ntpdate -s time.nist.gov~n", []),
            io:format(standard_error, "  macOS:   sudo sntp -sS time.apple.com~n", []),
            io:format(standard_error, "  Windows: w32tm /resync~n", []),
            halt(1);
        false ->
            ok
    end.

%% Header lines that authenticate one request (signed when a secret key is known).
auth_lines(PublicKey, false, _Method, _Path, _Body) ->
    ["Authorization: Bearer " ++ PublicKey];
auth_lines(PublicKey, SecretKey, Method, Path, Body) ->
    Timestamp = integer_to_list(erlang:system_time(second)),
    ["Authorization: Bearer " ++ PublicKey,
     "X-Timestamp: " ++ Timestamp,
     "X-Signature: " ++ make_signature(SecretKey, Timestamp, Method, Path, Body)].

%% Every authenticated request goes through here. Headers and body travel in
%% 0600 files, never argv (where `ps` shows them); --data-binary sends the body
%% byte-for-byte as signed (-d @file strips newlines); every shell word is quoted.
%% Opts: content_type, headers (extra lines), curl_args (extra curl flags),
%% check_status (default true: any non-2xx, or no HTTP response at all, raises
%% {unsandbox_api_error, ...}; false for callers that read the status themselves).
signed_curl({PublicKey, SecretKey}, Method, Endpoint, Body0, Opts) ->
    %% One UTF-8 encoding of our body: these exact bytes are signed and sent.
    Body = case Body0 of undefined -> undefined; _ -> utf8_bytes(Body0) end,
    BodyStr = case Body of undefined -> <<>>; _ -> Body end,
    TypeLines = case Body of
        undefined -> [];
        _ -> ["Content-Type: " ++ maps:get(content_type, Opts, "application/json")]
    end,
    HeaderLines = auth_lines(PublicKey, SecretKey, Method, Endpoint, BodyStr)
                  ++ maps:get(headers, Opts, []) ++ TypeLines,
    HdrFile = private_temp_file("hdr", string:join([strip_header_ctl(L) || L <- HeaderLines], "\n") ++ "\n"),
    BodyFile = case Body of undefined -> undefined; _ -> private_temp_file("body", Body) end,
    BodyArgs = case BodyFile of
        undefined -> "";
        _ -> " --data-binary @" ++ sh_quote(BodyFile)
    end,
    DumpFile = private_temp_file("resp", ""),
    Cmd = "curl -s --connect-timeout 30 --max-time " ++ ?CURL_MAX_TIME ++ " -X " ++ Method ++ " -D " ++ sh_quote(DumpFile) ++ maps:get(curl_args, Opts, "") ++
          " -H @" ++ sh_quote(HdrFile) ++ BodyArgs ++ " " ++ sh_quote(?API_BASE ++ Endpoint),
    %% Temp files are gone before any check below can raise or halt.
    {Output, Status, RespHeaders} =
        try
            Out = os:cmd(Cmd),
            {St, Hdrs} = last_response_head(file:read_file(DumpFile)),
            {Out, St, Hdrs}
        after
            file:delete(HdrFile),
            file:delete(DumpFile),
            BodyFile =/= undefined andalso file:delete(BodyFile)
        end,
    raise_if_limited(Status, Output, RespHeaders),
    case maps:get(check_status, Opts, true) of
        true -> raise_if_not_2xx(Status, Output, RespHeaders);
        false -> ok
    end,
    Output.

%% Any non-2xx (or status 0: curl failed, no response) is an error, never a
%% silent success. An expired-timestamp 401 still gets our clock-drift hint.
raise_if_not_2xx(Status, _Body, _Headers) when Status >= 200, Status < 300 ->
    ok;
raise_if_not_2xx(Status, Body, Headers) ->
    check_clock_drift_error(Body),
    raise_limited(Status, Body, Headers).

%% Status and headers (lowercased names) of our final response in a curl -D
%% dump; earlier blocks (100 Continue) are discarded.
last_response_head({ok, Bin}) ->
    Lines = string:split(binary_to_list(Bin), "\n", all),
    lists:foldl(fun(Line0, {Status, Hdrs}) ->
        Line = string:trim(Line0),
        case re:run(Line, "^HTTP/\\S+\\s+([0-9]{3})", [{capture, [1], list}]) of
            {match, [Code]} -> {list_to_integer(Code), []};
            nomatch ->
                case string:split(Line, ":") of
                    [K, V] -> {Status, [{string:lowercase(string:trim(K)), string:trim(V)} | Hdrs]};
                    _ -> {Status, Hdrs}
                end
        end
    end, {0, []}, Lines);
last_response_head(_) ->
    {0, []}.

-define(CREDIT_REQUIRED_ERRORS, ["credit_required", "out_of_credit",
                                 "payment_required", "insufficient_credit"]).

json_map(Body) ->
    case catch jdec(Body) of
        {M, _} when is_map(M) -> M;
        _ -> #{}
    end.

present_str(V) ->
    is_list(V) andalso V =/= [] andalso io_lib:printable_unicode_list(V)
        andalso string:trim(V) =/= "".

%% HTTP 402, 429, or a 403 whose body says credit is required (an error/code in
%% CREDIT_REQUIRED_ERRORS, or a buy_credit_url / fund.card_url / topup_url).
is_payment_rate(Status, _Body) when Status == 402; Status == 429 ->
    true;
is_payment_rate(403, Body) ->
    Data = json_map(Body),
    Fund = case maps:get("fund", Data, undefined) of
        F when is_map(F) -> F;
        _ -> #{}
    end,
    lists:member(maps:get("error", Data, undefined), ?CREDIT_REQUIRED_ERRORS)
        orelse lists:member(maps:get("code", Data, undefined), ?CREDIT_REQUIRED_ERRORS)
        orelse lists:any(fun present_str/1,
                         [maps:get("buy_credit_url", Data, undefined),
                          maps:get("card_url", Fund, undefined),
                          maps:get("topup_url", Data, undefined)]);
is_payment_rate(_Status, _Body) ->
    false.

%% HTTP 402 / credit-403 / 429 never pass as success: raise
%% {unsandbox_api_error, #{status, message, url, retry_after, body}} carrying
%% our API message, top-up URL, and Retry-After seconds (429 only).
raise_if_limited(Status, Body, Headers) ->
    case is_payment_rate(Status, Body) of
        true -> raise_limited(Status, Body, Headers);
        false -> ok
    end.

raise_limited(Status, Body, Headers) ->
    Data = json_map(Body),
    Present = fun present_str/1,
    First = fun(Vs) ->
        case [X || X <- Vs, Present(X)] of
            [H | _] -> H;
            [] -> undefined
        end
    end,
    Msg = case First([maps:get("message", Data, undefined), maps:get("error", Data, undefined)]) of
        undefined -> "HTTP " ++ integer_to_list(Status);
        Found -> Found
    end,
    Fund = case maps:get("fund", Data, undefined) of
        F when is_map(F) -> F;
        _ -> #{}
    end,
    Url = First([maps:get("buy_credit_url", Data, undefined),
                 maps:get("card_url", Fund, undefined),
                 maps:get("topup_url", Data, undefined)]),
    Retry = case Status of
        429 ->
            case string:to_integer(proplists:get_value("retry-after", Headers, "")) of
                {N, []} when is_integer(N), N >= 0 -> N;
                _ ->
                    case {maps:get("retry_after_s", Data, undefined),
                          maps:get("retry_after", Data, undefined)} of
                        {S, _} when is_number(S) -> ceil(S);
                        {_, S} when is_number(S) -> ceil(S);
                        _ -> undefined
                    end
            end;
        _ -> undefined
    end,
    erlang:error({unsandbox_api_error, #{status => Status, message => Msg, url => Url,
                                         retry_after => Retry, body => Body}}).

%% ============================================================================
%% paas logs CLI (mirrors the C client)
%% ============================================================================

paas_command(["logs" | Rest]) -> paas_logs_command(Rest);
paas_command([]) ->
    io:format(standard_error, "Usage: un.erl paas <command> [options]~n~nCommands:~n  logs    Fetch or stream production logs~n~nRun 'un.erl paas <command> -h' for help on a specific command.~n", []),
    halt(1);
paas_command([Cmd | _]) ->
    io:format(standard_error, "Error: Unknown paas command '~s'~nRun 'un.erl paas' for available commands.~n", [Cmd]),
    halt(1).

paas_logs_parse([], O) -> O;
paas_logs_parse(["-p", V | R], O) -> paas_logs_parse(R, O#{public_key => V});
paas_logs_parse(["-k", V | R], O) -> paas_logs_parse(R, O#{secret_key => V});
paas_logs_parse(["--source", V | R], O) -> paas_logs_parse(R, O#{source => V});
paas_logs_parse(["--all" | R], O) -> paas_logs_parse(R, O#{source => "all"});
paas_logs_parse(["--api" | R], O) -> paas_logs_parse(R, O#{source => "api"});
paas_logs_parse(["--portal" | R], O) -> paas_logs_parse(R, O#{source => "portal"});
paas_logs_parse(["--pool", V | R], O) -> paas_logs_parse(R, O#{source => "pool/" ++ V});
paas_logs_parse([F, V | R], O) when F == "--lines"; F == "-n" ->
    N = case string:to_integer(V) of {I, _} when is_integer(I) -> I; _ -> 0 end,
    paas_logs_parse(R, O#{lines => max(1, min(10000, N))});
paas_logs_parse(["--since", V | R], O) -> paas_logs_parse(R, O#{since => V});
paas_logs_parse(["--cursor-file=" ++ V | R], O) -> paas_logs_parse(R, O#{cursor_file => V});
paas_logs_parse(["--cursor-file", V | R], O) -> paas_logs_parse(R, O#{cursor_file => V});
paas_logs_parse(["--grep", V | R], O) -> paas_logs_parse(R, O#{grep => V});
paas_logs_parse([F, V | R], O) when F == "--level"; F == "-l" -> paas_logs_parse(R, O#{level => V});
paas_logs_parse([F | R], O) when F == "--follow"; F == "-f" -> paas_logs_parse(R, O#{follow => true});
paas_logs_parse(["--json" | R], O) -> paas_logs_parse(R, O#{json => true});
paas_logs_parse([F | R], O) when F == "-h"; F == "--help" -> paas_logs_parse(R, O#{help => true});
paas_logs_parse([_ | R], O) -> paas_logs_parse(R, O).

paas_logs_help() ->
    io:format(standard_error,
      "Usage: un.erl paas logs [options]~n~n"
      "Fetch or stream PaaS production logs.~n~n"
      "Sources:~n"
      "  --all              All sources (default)~n"
      "  --api              API server logs~n"
      "  --portal           Portal server logs~n"
      "  --pool NODE        Pool node logs (e.g., cammy, ai)~n"
      "  --source SOURCE    Source string (api, portal, pool/cammy, all)~n"
      "~nOptions:~n"
      "  --lines N, -n N    Number of lines (default: 100, max: 10000)~n"
      "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)~n"
      "  --grep PATTERN     Filter log lines by pattern~n"
      "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit~n"
      "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)~n"
      "  --json             Output raw JSON response~n"
      "  --cursor-file PATH Cursor file (default: ~~/.unsandbox/paas_log_cursor)~n"
      "  -p KEY             Public key~n"
      "  -k KEY             Secret key~n"
      "  -h                 Show this help~n"
      "~nPortal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)~n"
      "Requires a partner API key with log access enabled.~n", []).

paas_logs_command(Args) ->
    io:setopts(standard_io, [{encoding, unicode}]),
    io:setopts(standard_error, [{encoding, unicode}]),
    O0 = paas_logs_parse(Args, #{}),
    case maps:get(help, O0, false) of true -> paas_logs_help(), halt(0); false -> ok end,
    %% -p/-k only count as a pair; otherwise fall back to the normal credential chain
    O = case {maps:get(public_key, O0, undefined), maps:get(secret_key, O0, undefined)} of
        {P, S} when P =/= undefined, S =/= undefined -> O0;
        _ -> maps:without([public_key, secret_key], O0)
    end,
    Source = maps:get(source, O, "all"),
    Grep = maps:get(grep, O, undefined),
    Level = maps:get(level, O, undefined),
    case maps:get(follow, O, false) of
        true ->
            io:format(standard_error, "Streaming ~s logs... (Ctrl+C to stop)~n", [Source]),
            Print = fun(Src, L) -> paas_print_tagged(Src, L) end,
            case paas_stream_loop(Source, Grep, Level, Print, O, 2, false, 0) of
                {error, C} when C == 401; C == 403 ->
                    io:format(standard_error, "Error: HTTP ~B (auth failed)~n", [C]), halt(1);
                {error, C} -> io:format(standard_error, "Error: HTTP ~B~n", [C]), halt(1);
                _ -> halt(0)
            end;
        false ->
            Since = case maps:get(since, O, undefined) of
                undefined -> case paas_read_cursor(maps:get(cursor_file, O, "")) of undefined -> "5m"; Cur -> Cur end;
                Sv -> Sv
            end,
            {Code, Body} = portal_logs_get(Source, maps:get(lines, O, 100), Since, Grep, Level, O),
            if
                Code == 0 ->
                    io:format(standard_error, "Error: Network error fetching logs~n", []), halt(1);
                Code =/= 200 ->
                    Err = case catch jdec(Body) of
                        {M, _} when is_map(M) -> maps:get("error", M, undefined);
                        _ -> undefined
                    end,
                    case Err of
                        E when is_list(E), E =/= "" -> io:format(standard_error, "Error: HTTP ~B — ~ts~n", [Code, E]);
                        _ -> io:format(standard_error, "Error: HTTP ~B~n", [Code])
                    end,
                    halt(1);
                true -> ok
            end,
            paas_write_cursor(maps:get(cursor_file, O, "")),
            case maps:get(json, O, false) of
                true -> io:format("~ts~n", [list_to_binary(Body)]), halt(0);
                false -> ok
            end,
            case catch jdec(Body) of
                {#{"lines" := Lines} = M2, _} when is_list(Lines) ->
                    IsAll = maps:is_key("sources", M2),
                    lists:foreach(fun
                        (#{"line" := L} = E2) when IsAll -> paas_print_tagged(maps:get("source", E2, undefined), L);
                        (#{"line" := L}) -> io:format("~ts~n", [L]);
                        (L) when is_list(L) -> io:format("~ts~n", [L]);
                        (_) -> ok
                    end, Lines),
                    halt(0);
                _ ->
                    io:format(standard_error, "Error: Invalid response format~n", []), halt(1)
            end
    end.

paas_print_tagged(undefined, L) -> io:format("~ts~n", [L]);
paas_print_tagged(Src, L) ->
    case os:getenv("NO_COLOR") of
        false -> io:format("\033[36m~-12ts\033[0m ~ts~n", [Src, L]);
        _ -> io:format("~-12ts ~ts~n", [Src, L])
    end.

%% A fresh file only this user can read: unguessable name, created exclusively
%% (never follows a planted symlink), mode 0600 before any content lands.
private_temp_file(Kind, Data) ->
    Dir = case os:getenv("TMPDIR") of
        false -> "/tmp";
        "" -> "/tmp";
        D -> D
    end,
    Rand = lists:flatten([io_lib:format("~2.16.0b", [X]) || X <- binary_to_list(crypto:strong_rand_bytes(12))]),
    Path = filename:join(Dir, "un_erl_" ++ Kind ++ "_" ++ Rand),
    ok = file:write_file(Path, <<>>, [exclusive]),
    ok = file:change_mode(Path, 8#600),
    ok = file:write_file(Path, Data),
    Path.

%% Single-quote one shell word.
sh_quote(S) ->
    "'" ++ lists:flatten(string:replace(S, "'", "'\\''", all)) ++ "'".

%% Compound suffixes (".deno.ts", ".dotnet.cs") are checked before our
%% single extension, and need a stem: "x.deno.ts" is deno, ".deno.ts" is not.
file_to_lang(File) ->
    Base = filename:basename(File),
    case compound_ext_lang(Base, [{".deno.ts", "deno"}, {".dotnet.cs", "dotnet"}]) of
        {ok, Lang} -> {ok, Lang};
        none -> ext_to_lang(filename:extension(File))
    end.

compound_ext_lang(_Base, []) -> none;
compound_ext_lang(Base, [{Suffix, Lang} | Rest]) ->
    case length(Base) > length(Suffix) andalso lists:suffix(Suffix, Base) of
        true -> {ok, Lang};
        false -> compound_ext_lang(Base, Rest)
    end.

ext_to_lang(".py") -> {ok, "python"};
ext_to_lang(".js") -> {ok, "javascript"};
ext_to_lang(".mjs") -> {ok, "javascript"};
ext_to_lang(".cjs") -> {ok, "javascript"};
ext_to_lang(".ts") -> {ok, "typescript"};
ext_to_lang(".rb") -> {ok, "ruby"};
ext_to_lang(".php") -> {ok, "php"};
ext_to_lang(".pl") -> {ok, "perl"};
ext_to_lang(".pm") -> {ok, "perl"};
ext_to_lang(".raku") -> {ok, "raku"};
ext_to_lang(".rakumod") -> {ok, "raku"};
ext_to_lang(".p6") -> {ok, "raku"};
ext_to_lang(".pl6") -> {ok, "raku"};
ext_to_lang(".sh") -> {ok, "bash"};
ext_to_lang(".bash") -> {ok, "bash"};
ext_to_lang(".r") -> {ok, "r"};
ext_to_lang(".R") -> {ok, "r"};
ext_to_lang(".lua") -> {ok, "lua"};
ext_to_lang(".go") -> {ok, "go"};
ext_to_lang(".rs") -> {ok, "rust"};
ext_to_lang(".c") -> {ok, "c"};
ext_to_lang(".cpp") -> {ok, "cpp"};
ext_to_lang(".cc") -> {ok, "cpp"};
ext_to_lang(".cxx") -> {ok, "cpp"};
ext_to_lang(".java") -> {ok, "java"};
ext_to_lang(".kt") -> {ok, "kotlin"};
ext_to_lang(".kts") -> {ok, "kotlin"};
ext_to_lang(".m") -> {ok, "objc"};
ext_to_lang(".cs") -> {ok, "csharp"};
ext_to_lang(".fs") -> {ok, "fsharp"};
ext_to_lang(".fsx") -> {ok, "fsharp"};
ext_to_lang(".hs") -> {ok, "haskell"};
ext_to_lang(".ml") -> {ok, "ocaml"};
ext_to_lang(".clj") -> {ok, "clojure"};
ext_to_lang(".scm") -> {ok, "scheme"};
ext_to_lang(".ss") -> {ok, "scheme"};
ext_to_lang(".erl") -> {ok, "erlang"};
ext_to_lang(".ex") -> {ok, "elixir"};
ext_to_lang(".exs") -> {ok, "elixir"};
ext_to_lang(".jl") -> {ok, "julia"};
ext_to_lang(".d") -> {ok, "d"};
ext_to_lang(".nim") -> {ok, "nim"};
ext_to_lang(".zig") -> {ok, "zig"};
ext_to_lang(".v") -> {ok, "v"};
ext_to_lang(".cr") -> {ok, "crystal"};
ext_to_lang(".dart") -> {ok, "dart"};
ext_to_lang(".groovy") -> {ok, "groovy"};
ext_to_lang(".f") -> {ok, "fortran"};
ext_to_lang(".f90") -> {ok, "fortran"};
ext_to_lang(".f95") -> {ok, "fortran"};
ext_to_lang(".f03") -> {ok, "fortran"};
ext_to_lang(".f08") -> {ok, "fortran"};
ext_to_lang(".lisp") -> {ok, "commonlisp"};
ext_to_lang(".cl") -> {ok, "commonlisp"};
ext_to_lang(".lsp") -> {ok, "lumbda"};
ext_to_lang(".cob") -> {ok, "cobol"};
ext_to_lang(".cbl") -> {ok, "cobol"};
ext_to_lang(".tcl") -> {ok, "tcl"};
ext_to_lang(".awk") -> {ok, "awk"};
ext_to_lang(".pro") -> {ok, "prolog"};
ext_to_lang(".p") -> {ok, "prolog"};
ext_to_lang(".4th") -> {ok, "forth"};
ext_to_lang(".forth") -> {ok, "forth"};
ext_to_lang(".fth") -> {ok, "forth"};
ext_to_lang(".ps1") -> {ok, "powershell"};
ext_to_lang(Ext) -> {error, Ext}.

escape_json(Str) when is_binary(Str) ->
    escape_json(binary_to_list(Str), []);
escape_json(Str) ->
    escape_json(Str, []).

%% Ports go into JSON unquoted, so every CSV token must be an integer 1..65535.
ports_json_list(Ports) when is_binary(Ports) ->
    ports_json_list(binary_to_list(Ports));
ports_json_list(Ports) ->
    Tokens = [string:trim(T) || T <- string:split(Ports, ",", all)],
    case Tokens =/= [] andalso lists:all(fun valid_port_token/1, Tokens) of
        true -> string:join([integer_to_list(list_to_integer(T)) || T <- Tokens], ",");
        false ->
            io:format(standard_error, "\033[31mError: invalid --ports value (expected comma-separated integers 1-65535)\033[0m~n", []),
            halt(1)
    end.

valid_port_token(T) ->
    length(T) >= 1 andalso length(T) =< 5
        andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, T)
        andalso list_to_integer(T) >= 1 andalso list_to_integer(T) =< 65535.

escape_json([], Acc) ->
    lists:reverse(Acc);
escape_json([$\\ | Rest], Acc) ->
    escape_json(Rest, [$\\, $\\ | Acc]);
escape_json([$\" | Rest], Acc) ->
    escape_json(Rest, [$\", $\\ | Acc]);
escape_json([$\n | Rest], Acc) ->
    escape_json(Rest, [$n, $\\ | Acc]);
escape_json([$\r | Rest], Acc) ->
    escape_json(Rest, [$r, $\\ | Acc]);
escape_json([$\t | Rest], Acc) ->
    escape_json(Rest, [$t, $\\ | Acc]);
escape_json([$\b | Rest], Acc) ->
    escape_json(Rest, [$b, $\\ | Acc]);
escape_json([$\f | Rest], Acc) ->
    escape_json(Rest, [$f, $\\ | Acc]);
escape_json([C | Rest], Acc) when is_integer(C), C < 16#20 ->
    escape_json(Rest, lists:reverse(lists:flatten(io_lib:format("\\u~4.16.0b", [C]))) ++ Acc);
escape_json([C | Rest], Acc) ->
    escape_json(Rest, [C | Acc]).

build_json(Language, Code) ->
    build_json(Language, Code, false).

build_json(Language, Code, WantArtifacts) ->
    build_json(Language, Code, WantArtifacts, #{}).

%% Opts carries CLI -e/-f/-F/-n/-v: env [{K,V}], input_files [{Path, KeepPath}],
%% network "zerotrust"|"semitrusted", vcpu 1..8.
build_json(Language, Code, WantArtifacts, Opts) ->
    Artifact = case WantArtifacts of true -> ",\"return_artifact\":true"; false -> "" end,
    EnvJson = case maps:get(env, Opts, []) of
        [] -> "";
        Env -> ",\"env\":{" ++ string:join([
                   "\"" ++ escape_json(K) ++ "\":\"" ++ escape_json(V) ++ "\"" || {K, V} <- Env], ",") ++ "}"
    end,
    FilesJson = exec_input_files_json(maps:get(input_files, Opts, [])),
    NetworkJson = case maps:get(network, Opts, undefined) of
        undefined -> "";
        N -> ",\"network_mode\":\"" ++ escape_json(N) ++ "\""
    end,
    VcpuJson = case maps:get(vcpu, Opts, undefined) of
        undefined -> "";
        V -> ",\"vcpu\":" ++ integer_to_list(V)
    end,
    "{\"language\":\"" ++ escape_json(Language) ++ "\",\"code\":\"" ++ escape_json(Code) ++ "\""
        ++ EnvJson ++ FilesJson ++ NetworkJson ++ VcpuJson ++ Artifact ++ cli_os_json() ++ "}".

%% -f keeps only our basename (lands in /tmp/), -F keeps our relative path.
%% An unreadable input file is a hard error, never a silently empty upload.
exec_input_files_json([]) -> "";
exec_input_files_json(Files) ->
    FileJsons = lists:map(fun({Path, KeepPath}) ->
        case file:read_file(Path) of
            {ok, Content} ->
                Name = case KeepPath of true -> Path; false -> filename:basename(Path) end,
                "{\"filename\":\"" ++ escape_json(Name) ++ "\",\"content\":\""
                    ++ base64:encode_to_string(Content) ++ "\"}";
            {error, Reason} ->
                io:format(standard_error, "Error: Failed to read input file '~ts': ~p~n", [Path, Reason]),
                halt(1)
        end
    end, Files),
    ",\"input_files\":[" ++ string:join(FileJsons, ",") ++ "]".

read_and_base64(Filepath) ->
    case file:read_file(Filepath) of
        {ok, Content} ->
            base64:encode_to_string(Content);
        {error, _} ->
            ""
    end.

build_input_files_json([]) -> "";
build_input_files_json(Files) ->
    FileJsons = lists:map(fun(F) ->
        B64 = read_and_base64(F),
        Basename = filename:basename(F),
        "{\"filename\":\"" ++ escape_json(Basename) ++ "\",\"content\":\"" ++ B64 ++ "\"}"
    end, Files),
    ",\"input_files\":[" ++ string:join(FileJsons, ",") ++ "]".

write_temp_file(Data) ->
    %% UTF-8 bytes on disk, so a codepoint >255 (argv --command) never badargs
    private_temp_file("body", utf8_bytes(Data)).

curl_post(ApiKey, Endpoint, TmpFile) ->
    {ok, Body} = file:read_file(TmpFile),
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "POST", Endpoint, binary_to_list(Body), #{}),
    check_clock_drift_error(Result),
    Result.

curl_get(ApiKey, Endpoint) ->
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "GET", Endpoint, undefined, #{}),
    check_clock_drift_error(Result),
    Result.

curl_delete(ApiKey, Endpoint) ->
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "DELETE", Endpoint, undefined, #{}),
    check_clock_drift_error(Result),
    Result.

%% Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
handle_sudo_challenge(Response, Method, Endpoint, Body) ->
    handle_sudo_challenge(Response, Method, Endpoint, Body, get_api_keys()).

handle_sudo_challenge(Response, Method, Endpoint, Body, Keys) ->
    ChallengeId = extract_json_field(Response, "challenge_id"),
    case stdin_is_tty() of
        true -> ok;
        false ->
            io:format(standard_error, "\033[31mError: confirmation required but stdin is not a terminal; re-run interactively\033[0m~n", []),
            halt(1)
    end,
    io:format(standard_error, "\033[33mConfirmation required. Check your email for a one-time code.\033[0m~n", []),
    io:format(standard_error, "Enter OTP: ", []),
    case io:get_line("") of
        eof ->
            io:format(standard_error, "Error: Failed to read OTP~n", []),
            {error, cancelled};
        OtpRaw ->
            Otp = string:trim(OtpRaw),
            case Otp of
                "" ->
                    io:format(standard_error, "Error: Operation cancelled~n", []),
                    {error, cancelled};
                _ ->
                    %% Retry the same request: same body, fresh signature, sudo headers.
                    ChallengeLines = case ChallengeId of
                        "" -> [];
                        _ -> ["X-Sudo-Challenge: " ++ ChallengeId]
                    end,
                    RetryBody = case Body of "" -> undefined; _ -> Body end,
                    RetryResult = signed_curl(Keys, Method, Endpoint, RetryBody,
                                              #{headers => ["X-Sudo-OTP: " ++ Otp] ++ ChallengeLines,
                                                curl_args => " -w '\\n%{http_code}'",
                                                check_status => false}),
                    case split_status(RetryResult) of
                        {RetryBodyOut, RetryStatus} when RetryStatus >= 200, RetryStatus < 300 ->
                            {ok, RetryBodyOut};
                        {RetryBodyOut, _} ->
                            {error, RetryBodyOut}
                    end
            end
    end.

%% Curl with 428 handling for destructive operations
curl_delete_with_sudo(ApiKey, Endpoint) ->
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "DELETE", Endpoint, undefined,
                         #{curl_args => " -w '\\n%{http_code}'", check_status => false}),
    sudo_response(Result, "DELETE", Endpoint, "").

curl_post_with_sudo(ApiKey, Endpoint, Json) ->
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "POST", Endpoint, Json,
                         #{curl_args => " -w '\\n%{http_code}'", check_status => false}),
    sudo_response(Result, "POST", Endpoint, Json).

%% Library destructive calls: a 428 asks for the emailed OTP and retries
%% with the caller's own keys.
api_delete_with_sudo(Endpoint, Opts) ->
    Keys = get_api_keys_from_opts(Opts),
    Result = signed_curl(Keys, "DELETE", Endpoint, undefined,
                         #{curl_args => " -w '\\n%{http_code}'", check_status => false}),
    sudo_response(Result, "DELETE", Endpoint, "", Keys).

api_post_with_sudo(Endpoint, Json, Opts) ->
    Keys = get_api_keys_from_opts(Opts),
    Result = signed_curl(Keys, "POST", Endpoint, Json,
                         #{curl_args => " -w '\\n%{http_code}'", check_status => false}),
    sudo_response(Result, "POST", Endpoint, Json, Keys).

sudo_ok({ok, _Body, StatusCode}) when StatusCode >= 200, StatusCode < 300 -> true;
sudo_ok({ok, _Body}) -> true;
sudo_ok(_) -> false.

%% Split curl's trailing -w status line off: {Body, Status} (0 if unparseable).
split_status(Result) ->
    case lists:reverse(string:split(Result, "\n", all)) of
        [StatusCodeStr | BodyLinesRev] ->
            Body = string:join(lists:reverse(BodyLinesRev), "\n"),
            case string:to_integer(string:trim(StatusCodeStr)) of
                {StatusCode, _} when is_integer(StatusCode) -> {Body, StatusCode};
                _ -> {Result, 0}
            end;
        _ ->
            {Result, 0}
    end.

%% A 428 asks for the emailed OTP and retries; any other non-2xx is an error.
sudo_response(Result, Method, Endpoint, Json) ->
    sudo_response(Result, Method, Endpoint, Json, get_api_keys()).

sudo_response(Result, Method, Endpoint, Json, Keys) ->
    {Body, StatusCode} = split_status(Result),
    check_clock_drift_error(Body),
    if
        StatusCode =:= 428 -> handle_sudo_challenge(Body, Method, Endpoint, Json, Keys);
        StatusCode >= 200, StatusCode < 300 -> {ok, Body, StatusCode};
        true -> {error, "HTTP " ++ integer_to_list(StatusCode) ++ ": " ++ string:trim(Body)}
    end.

curl_patch(ApiKey, Endpoint, TmpFile) ->
    {ok, Body} = file:read_file(TmpFile),
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "PATCH", Endpoint, binary_to_list(Body), #{}),
    check_clock_drift_error(Result),
    Result.

curl_put(ApiKey, Endpoint, TmpFile) ->
    {ok, Body} = file:read_file(TmpFile),
    {_, SecretKey} = get_api_keys(),
    Result = signed_curl({ApiKey, SecretKey}, "PUT", Endpoint, binary_to_list(Body), #{}),
    check_clock_drift_error(Result),
    Result.

curl_put_text(Endpoint, Content) ->
    Result = signed_curl(get_api_keys(), "PUT", Endpoint, Content,
                         #{content_type => "text/plain", curl_args => " -w '\\n%{http_code}'",
                           check_status => false}),
    {Body, StatusCode} = split_status(Result),
    check_clock_drift_error(Body),
    case StatusCode >= 200 andalso StatusCode < 300 of
        true -> Body;
        false -> raise_limited(StatusCode, Body, [])
    end.

build_env_content(EnvVars, EnvFile) ->
    % Build env content from list of env vars and env file
    VarLines = EnvVars,
    FileLines = case EnvFile of
        undefined -> [];
        "" -> [];
        _ ->
            case file:read_file(EnvFile) of
                {ok, Bin} ->
                    Lines = string:split(binary_to_list(Bin), "\n", all),
                    [L || L <- Lines,
                          length(string:trim(L)) > 0,
                          not lists:prefix("#", string:trim(L))];
                {error, _} -> []
            end
    end,
    string:join(VarLines ++ FileLines, "\n").

service_env_status(ServiceId) ->
    ApiKey = get_api_key(),
    Endpoint = "/services/" ++ rid(ServiceId) ++ "/env",
    Response = curl_get(ApiKey, Endpoint),
    io:format("~s~n", [Response]).

cli_service_env_set(ServiceId, Content) ->
    Endpoint = "/services/" ++ rid(ServiceId) ++ "/env",
    Response = curl_put_text(Endpoint, Content),
    io:format("~s~n", [Response]).

cli_service_env_export(ServiceId) ->
    ApiKey = get_api_key(),
    Endpoint = "/services/" ++ rid(ServiceId) ++ "/env/export",
    TmpFile = write_temp_file("{}"),
    Response = curl_post(ApiKey, Endpoint, TmpFile),
    file:delete(TmpFile),
    EnvStr = case extract_json_field(Response, "env") of
        "" -> extract_json_field(Response, "content");
        E -> E
    end,
    case EnvStr of
        "" -> io:format("~s~n", [Response]);
        ContentStr -> io:format("~s", [ContentStr])
    end.

cli_service_env_delete(ServiceId) ->
    ApiKey = get_api_key(),
    _ = curl_delete(ApiKey, "/services/" ++ rid(ServiceId) ++ "/env"),
    io:format("\033[32mVault deleted: ~s\033[0m~n", [ServiceId]).

cli_service_resize(ServiceId, VcpuStr) ->
    Vcpu = try list_to_integer(VcpuStr) catch _:_ ->
        io:format(standard_error, "\033[31mError: --vcpu must be an integer between 1 and 8\033[0m~n", []),
        halt(1)
    end,
    if
        Vcpu < 1 orelse Vcpu > 8 ->
            io:format(standard_error, "\033[31mError: --vcpu must be between 1 and 8\033[0m~n", []),
            halt(1);
        true -> ok
    end,
    ApiKey = get_api_key(),
    Json = "{\"vcpu\":" ++ integer_to_list(Vcpu) ++ "}",
    TmpFile = write_temp_file(Json),
    _ = curl_patch(ApiKey, "/services/" ++ rid(ServiceId), TmpFile),
    file:delete(TmpFile),
    Ram = Vcpu * 2,
    io:format("\033[32mService resized to ~B vCPU, ~B GB RAM\033[0m~n", [Vcpu, Ram]).

cli_service_set_unfreeze_on_demand(ServiceId, EnabledStr) ->
    Enabled = case string:lowercase(EnabledStr) of
        "true" -> "true";
        "1" -> "true";
        "false" -> "false";
        "0" -> "false";
        _ ->
            io:format(standard_error, "\033[31mError: --set-unfreeze-on-demand requires true or false, got: ~s\033[0m~n", [EnabledStr]),
            halt(1)
    end,
    ApiKey = get_api_key(),
    Json = "{\"unfreeze_on_demand\":" ++ Enabled ++ "}",
    TmpFile = write_temp_file(Json),
    _ = curl_patch(ApiKey, "/services/" ++ rid(ServiceId), TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService unfreeze_on_demand set to ~s: ~s\033[0m~n", [Enabled, ServiceId]).

cli_service_set_show_freeze_page(ServiceId, Enabled) ->
    ApiKey = get_api_key(),
    Json = "{\"show_freeze_page\":" ++ Enabled ++ "}",
    TmpFile = write_temp_file(Json),
    _ = curl_patch(ApiKey, "/services/" ++ rid(ServiceId), TmpFile),
    file:delete(TmpFile),
    io:format("\033[32mService show_freeze_page set to ~s: ~s\033[0m~n", [Enabled, ServiceId]).

cli_service_fork(Args) ->
    Opts = parse_service_fork_args(Args, #{
        fork_id => undefined,
        name => undefined,
        ports => undefined,
        vcpu => undefined,
        network => undefined,
        no_start => false,
        json => false
    }),
    ServiceId = maps:get(fork_id, Opts),
    case ServiceId of
        undefined ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        "" ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        _ -> ok
    end,
    Sid = rid(ServiceId),
    Parts0 = [],
    Parts1 = case maps:get(name, Opts) of
        undefined -> Parts0;
        "" -> Parts0;
        Name -> Parts0 ++ ["\"name\":\"" ++ escape_json(Name) ++ "\""]
    end,
    Parts2 = case maps:get(ports, Opts) of
        undefined -> Parts1;
        Ports -> Parts1 ++ ["\"ports\":[" ++ ports_json_list(Ports) ++ "]"]
    end,
    Parts3 = case maps:get(vcpu, Opts) of
        undefined -> Parts2;
        VcpuStr ->
            case string:to_integer(VcpuStr) of
                {N, ""} when N >= 1, N =< 8 -> Parts2 ++ ["\"vcpu\":" ++ integer_to_list(N)];
                _ ->
                    io:format(standard_error, "\033[31mError: invalid --vcpu '~s' (expected integer 1-8)\033[0m~n", [VcpuStr]),
                    halt(1)
            end
    end,
    Parts4 = case maps:get(network, Opts) of
        undefined -> Parts3;
        "" -> Parts3;
        "zerotrust" -> Parts3 ++ ["\"network_mode\":\"zerotrust\""];
        "semitrusted" -> Parts3 ++ ["\"network_mode\":\"semitrusted\""];
        BadNet ->
            io:format(standard_error, "\033[31mError: invalid --network '~s' (expected zerotrust or semitrusted)\033[0m~n", [BadNet]),
            halt(1)
    end,
    Parts5 = case maps:get(no_start, Opts) of
        true -> Parts4 ++ ["\"start\":false"];
        false -> Parts4
    end,
    Json = "{" ++ string:join(Parts5, ",") ++ "}",
    ApiKey = get_api_key(),
    TmpFile = write_temp_file(Json),
    Response = curl_post(ApiKey, "/services/" ++ Sid ++ "/fork", TmpFile),
    file:delete(TmpFile),
    case maps:get(json, Opts) of
        true ->
            io:format("~s~n", [Response]);
        false ->
            NewId0 = extract_json_field(Response, "id"),
            NewId = case NewId0 of "" -> extract_json_field(Response, "service_id"); _ -> NewId0 end,
            io:format("\033[32mService forked: ~s\033[0m~n", [NewId]),
            case extract_json_field(Response, "name") of "" -> ok; NVal -> io:format("Name: ~s~n", [NVal]) end,
            case extract_json_field(Response, "forked_from") of "" -> ok; FVal -> io:format("Forked from: ~s~n", [FVal]) end,
            case extract_json_field(Response, "url") of "" -> ok; UVal -> io:format("URL: ~s~n", [UVal]) end,
            case extract_json_field(Response, "status") of "" -> ok; SVal -> io:format("Status: ~s~n", [SVal]) end
    end.

parse_service_fork_args([], Acc) ->
    Acc;
parse_service_fork_args(["--fork", Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_fork_args(Rest, Acc#{fork_id => Id})
    end;
parse_service_fork_args(["--fork"], _Acc) ->
    io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
    halt(1);
parse_service_fork_args(["--fork=" ++ Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --fork requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_fork_args(Rest, Acc#{fork_id => Id})
    end;
parse_service_fork_args(["--name", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{name => Val});
parse_service_fork_args(["--name=" ++ Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{name => Val});
parse_service_fork_args(["--ports", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{ports => Val});
parse_service_fork_args(["--ports=" ++ Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{ports => Val});
parse_service_fork_args(["-v", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{vcpu => Val});
parse_service_fork_args(["--vcpu", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{vcpu => Val});
parse_service_fork_args(["--vcpu=" ++ Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{vcpu => Val});
parse_service_fork_args(["-n", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{network => Val});
parse_service_fork_args(["--network", Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{network => Val});
parse_service_fork_args(["--network=" ++ Val | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{network => Val});
parse_service_fork_args(["--no-start" | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{no_start => true});
parse_service_fork_args(["--json" | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc#{json => true});
parse_service_fork_args([_ | Rest], Acc) ->
    parse_service_fork_args(Rest, Acc).

scan_service_fork_cron_flags([], Acc) -> Acc;
scan_service_fork_cron_flags(["--" | _], Acc) -> Acc;
scan_service_fork_cron_flags(["--fork" | Rest], Acc) ->
    Next = case Rest of [_ | Tail] -> Tail; [] -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{fork => maps:get(fork, Acc) + 1});
scan_service_fork_cron_flags(["--fork=" ++ _ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{fork => maps:get(fork, Acc) + 1});
scan_service_fork_cron_flags(["--no-start" | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{no_start => true});
scan_service_fork_cron_flags(["--cron" | Rest], Acc) ->
    Next = case Rest of [_ | Tail] -> Tail; [] -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{cron => maps:get(cron, Acc) + 1});
scan_service_fork_cron_flags(["--cron=" ++ _ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{cron => maps:get(cron, Acc) + 1});
scan_service_fork_cron_flags(["--cron-set" | Rest], Acc) ->
    Next = case Rest of [_, _, _ | Tail] -> Tail; _ -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{cron_set => maps:get(cron_set, Acc) + 1});
scan_service_fork_cron_flags(["--cron-set=" ++ _ | Rest], Acc) ->
    Next = case Rest of [_, _ | Tail] -> Tail; _ -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{cron_set => maps:get(cron_set, Acc) + 1});
scan_service_fork_cron_flags(["--cron-sync" | Rest], Acc) ->
    Next = case Rest of [_ | Tail] -> Tail; [] -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{cron_sync => maps:get(cron_sync, Acc) + 1});
scan_service_fork_cron_flags(["--cron-sync=" ++ _ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{cron_sync => maps:get(cron_sync, Acc) + 1});
scan_service_fork_cron_flags(["--cron-clear" | Rest], Acc) ->
    Next = case Rest of [_ | Tail] -> Tail; [] -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{cron_clear => maps:get(cron_clear, Acc) + 1});
scan_service_fork_cron_flags(["--cron-clear=" ++ _ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{cron_clear => maps:get(cron_clear, Acc) + 1});
scan_service_fork_cron_flags(["--max-unattended" | Rest], Acc) ->
    Next = case Rest of [_ | Tail] -> Tail; [] -> [] end,
    scan_service_fork_cron_flags(Next, Acc#{max_unattended => true});
scan_service_fork_cron_flags(["--max-unattended=" ++ _ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc#{max_unattended => true});
scan_service_fork_cron_flags([_ | Rest], Acc) ->
    scan_service_fork_cron_flags(Rest, Acc).

cli_service_cron(Args) ->
    Opts = parse_service_cron_args(Args, #{
        action => undefined,
        service_id => undefined,
        schedule => undefined,
        command => undefined,
        max_unattended => undefined,
        json => false
    }),
    ServiceId = maps:get(service_id, Opts),
    Sid = rid(ServiceId),
    MuPart = case maps:get(max_unattended, Opts) of
        undefined -> "";
        N -> ",\"max_unattended\":" ++ integer_to_list(N)
    end,
    JsonOut = maps:get(json, Opts),
    case maps:get(action, Opts) of
        cron ->
            ApiKey = get_api_key(),
            Response = curl_get(ApiKey, "/services/" ++ Sid ++ "/cron"),
            case JsonOut of
                true -> io:format("~s~n", [Response]);
                false -> print_cron_state(Response, ServiceId)
            end;
        cron_set ->
            Sched = maps:get(schedule, Opts),
            Cmd = maps:get(command, Opts),
            case Sched =:= undefined orelse Sched =:= "" orelse Cmd =:= undefined orelse Cmd =:= "" of
                true ->
                    io:format(standard_error, "\033[31mError: --cron-set needs a non-empty schedule and command\033[0m~n", []),
                    halt(1);
                false -> ok
            end,
            Json = "{\"entries\":[{\"schedule\":\"" ++ escape_json(Sched) ++
                   "\",\"command\":\"" ++ escape_json(Cmd) ++ "\"}]" ++ MuPart ++ "}",
            ApiKey = get_api_key(),
            TmpFile = write_temp_file(Json),
            Response = curl_put(ApiKey, "/services/" ++ Sid ++ "/cron", TmpFile),
            file:delete(TmpFile),
            case JsonOut of
                true -> io:format("~s~n", [Response]);
                false ->
                    io:format("\033[32mCron updated\033[0m~n"),
                    print_cron_state(Response, ServiceId)
            end;
        cron_sync ->
            Json = "{\"sync_crontab\":true" ++ MuPart ++ "}",
            ApiKey = get_api_key(),
            TmpFile = write_temp_file(Json),
            Response = curl_put(ApiKey, "/services/" ++ Sid ++ "/cron", TmpFile),
            file:delete(TmpFile),
            case JsonOut of
                true -> io:format("~s~n", [Response]);
                false ->
                    io:format("\033[32mCron updated\033[0m~n"),
                    print_cron_state(Response, ServiceId)
            end;
        cron_clear ->
            ApiKey = get_api_key(),
            Response = curl_delete(ApiKey, "/services/" ++ Sid ++ "/cron"),
            case JsonOut of
                true -> io:format("~s~n", [Response]);
                false -> io:format("\033[32mCron cleared for ~s\033[0m~n", [ServiceId])
            end
    end.

parse_cli_max_unattended(Raw) ->
    AllDigits = Raw =/= "" andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, Raw),
    case AllDigits of
        true ->
            N = list_to_integer(Raw),
            if
                N >= 1, N =< 100 -> N;
                true ->
                    io:format(standard_error, "\033[31mError: --max-unattended must be an integer between 1 and 100 (got '~s')\033[0m~n", [Raw]),
                    halt(1)
            end;
        false ->
            io:format(standard_error, "\033[31mError: --max-unattended must be an integer between 1 and 100 (got '~s')\033[0m~n", [Raw]),
            halt(1)
    end.

parse_service_cron_args([], Acc) ->
    Acc;
parse_service_cron_args(["--cron", Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron, service_id => Id})
    end;
parse_service_cron_args(["--cron"], _Acc) ->
    io:format(standard_error, "\033[31mError: --cron requires a service ID\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--cron=" ++ Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron, service_id => Id})
    end;
parse_service_cron_args(["--cron-set", Id, Sched, Cmd | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_set, service_id => Id, schedule => Sched, command => Cmd})
    end;
parse_service_cron_args(["--cron-set" | _], _Acc) ->
    io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--cron-set=" ++ Id, Sched, Cmd | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_set, service_id => Id, schedule => Sched, command => Cmd})
    end;
parse_service_cron_args(["--cron-set=" ++ _ | _], _Acc) ->
    io:format(standard_error, "\033[31mError: --cron-set requires ID, SCHEDULE, and COMMAND\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--cron-sync", Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-sync requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-sync requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_sync, service_id => Id})
    end;
parse_service_cron_args(["--cron-sync"], _Acc) ->
    io:format(standard_error, "\033[31mError: --cron-sync requires a service ID\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--cron-sync=" ++ Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-sync requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-sync requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_sync, service_id => Id})
    end;
parse_service_cron_args(["--cron-clear", Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-clear requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-clear requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_clear, service_id => Id})
    end;
parse_service_cron_args(["--cron-clear"], _Acc) ->
    io:format(standard_error, "\033[31mError: --cron-clear requires a service ID\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--cron-clear=" ++ Id | Rest], Acc) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: --cron-clear requires a service ID\033[0m~n", []),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: --cron-clear requires a service ID\033[0m~n", []),
            halt(1);
        _ ->
            parse_service_cron_args(Rest, Acc#{action => cron_clear, service_id => Id})
    end;
parse_service_cron_args(["--max-unattended", Raw | Rest], Acc) ->
    N = parse_cli_max_unattended(Raw),
    parse_service_cron_args(Rest, Acc#{max_unattended => N});
parse_service_cron_args(["--max-unattended"], _Acc) ->
    io:format(standard_error, "\033[31mError: --max-unattended requires an integer between 1 and 100\033[0m~n", []),
    halt(1);
parse_service_cron_args(["--max-unattended=" ++ Raw | Rest], Acc) ->
    N = parse_cli_max_unattended(Raw),
    parse_service_cron_args(Rest, Acc#{max_unattended => N});
parse_service_cron_args(["--json" | Rest], Acc) ->
    parse_service_cron_args(Rest, Acc#{json => true});
parse_service_cron_args([_ | Rest], Acc) ->
    parse_service_cron_args(Rest, Acc).

print_cron_state(Response, ServiceId) ->
    io:format("Cron for ~s~n", [ServiceId]),
    case re:run(Response, "\"paused\"\\s*:\\s*(true|false)", [{capture, [1], list}]) of
        {match, ["true"]} ->
            Why0 = extract_json_field(Response, "pause_reason"),
            Why = case Why0 of "" -> extract_json_field(Response, "paused_reason"); _ -> Why0 end,
            case Why of
                "" -> io:format("  Paused: yes~n");
                _ -> io:format("  Paused: yes (~s)~n", [Why])
            end;
        {match, ["false"]} ->
            io:format("  Paused: no~n");
        nomatch ->
            ok
    end,
    RunsMatch = re:run(Response, "\"unattended_runs\"\\s*:\\s*([0-9]+)", [{capture, [1], list}]),
    MaxMatch = re:run(Response, "\"max_unattended\"\\s*:\\s*([0-9]+)", [{capture, [1], list}]),
    case {RunsMatch, MaxMatch} of
        {nomatch, nomatch} -> ok;
        _ ->
            RunsStr = case RunsMatch of {match, [R]} -> R; nomatch -> "0" end,
            MaxStr = case MaxMatch of {match, [M]} -> M; nomatch -> "N/A" end,
            io:format("  Unattended runs: ~s/~s~n", [RunsStr, MaxStr])
    end,
    Next0 = extract_json_field(Response, "next_run_at"),
    Next = case Next0 of "" -> extract_json_field(Response, "next_run"); _ -> Next0 end,
    io:format("  Next run: ~s~n", [case Next of "" -> "N/A"; _ -> Next end]),
    case re:run(Response, "\\{[^{}]*\"schedule\"\\s*:\\s*\"(?:[^\"\\\\]|\\\\.)*\"[^{}]*\\}", [global, {capture, all, list}]) of
        {match, Matches} ->
            io:format("  Entries:~n"),
            lists:foreach(fun([Obj]) ->
                Sched0 = extract_json_field(Obj, "schedule"),
                Sched = case Sched0 of "" -> "?"; _ -> Sched0 end,
                Cmd = extract_json_field(Obj, "command"),
                io:format("    ~-16s ~s~n", [Sched, Cmd])
            end, Matches);
        nomatch ->
            io:format("  Entries: none~n")
    end.

cli_service_domains_update(Args, Flag, WireKey) ->
    {ServiceId, HasDomains, DomainsRaw} = parse_service_domains_args(Args, Flag, undefined, false, ""),
    case ServiceId of
        undefined ->
            io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
            halt(1);
        "" ->
            io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
            halt(1);
        _ -> ok
    end,
    case HasDomains of
        false ->
            io:format(standard_error, "\033[31mError: --domains required with ~s\033[0m~n", [Flag]),
            halt(1);
        true -> ok
    end,
    Tokens = [string:trim(T) || T <- string:split(DomainsRaw, ",", all)],
    Ds = [T || T <- Tokens, T =/= ""],
    case (WireKey =:= "add" orelse WireKey =:= "remove") andalso Ds =:= [] of
        true ->
            io:format(standard_error, "\033[31mError: --domains must contain at least one domain\033[0m~n", []),
            halt(1);
        false -> ok
    end,
    ApiKey = get_api_key(),
    Json = "{\"" ++ WireKey ++ "\":[" ++ string:join(["\"" ++ escape_json(D) ++ "\"" || D <- Ds], ",") ++ "]}",
    TmpFile = write_temp_file(Json),
    Response = curl_put(ApiKey, "/services/" ++ rid(ServiceId) ++ "/domains", TmpFile),
    file:delete(TmpFile),
    io:format("~s~n", [Response]).

parse_service_domains_args([], _Flag, ServiceId, HasDomains, DomainsRaw) ->
    {ServiceId, HasDomains, DomainsRaw};
parse_service_domains_args([Flag, Id | Rest], Flag, _ServiceId, HasDomains, DomainsRaw) ->
    case Id of
        "" ->
            io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
            halt(1);
        [$- | _] ->
            io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
            halt(1);
        _ ->
            parse_service_domains_args(Rest, Flag, Id, HasDomains, DomainsRaw)
    end;
parse_service_domains_args([Flag], Flag, _ServiceId, _HasDomains, _DomainsRaw) ->
    io:format(standard_error, "\033[31mError: ~s requires a service ID\033[0m~n", [Flag]),
    halt(1);
parse_service_domains_args(["--domains", Val | Rest], Flag, ServiceId, _HasDomains, _DomainsRaw) ->
    parse_service_domains_args(Rest, Flag, ServiceId, true, Val);
parse_service_domains_args(["--domains"], _Flag, _ServiceId, _HasDomains, _DomainsRaw) ->
    io:format(standard_error, "\033[31mError: --domains requires a value\033[0m~n", []),
    halt(1);
parse_service_domains_args([_Other | Rest], Flag, ServiceId, HasDomains, DomainsRaw) ->
    parse_service_domains_args(Rest, Flag, ServiceId, HasDomains, DomainsRaw).

%% Argument parsing
parse_exec_args([], Opts) ->
    {maps:get(file, Opts), Opts};
parse_exec_args(["-s", Language, Code | Rest], Opts) ->
    parse_exec_args(Rest, Opts#{inline => {Language, Code}});
parse_exec_args([Flag | Rest], Opts) when Flag == "-a"; Flag == "--artifacts" ->
    parse_exec_args(Rest, Opts#{artifacts => true});
parse_exec_args([Flag, Dir | Rest], Opts) when (Flag == "-o" orelse Flag == "--output"), Dir =/= "" ->
    parse_exec_args(Rest, Opts#{artifacts => true, out_dir => Dir});
parse_exec_args(["--output=" ++ Dir | Rest], Opts) when Dir =/= "" ->
    parse_exec_args(Rest, Opts#{artifacts => true, out_dir => Dir});
parse_exec_args([Flag | _], _Opts) when Flag == "-o"; Flag == "--output"; Flag == "--output=" ->
    io:format(standard_error, "Error: ~s requires a directory~n", [Flag]),
    halt(2);
parse_exec_args([Flag, Val | Rest], Opts) when (Flag == "-e" orelse Flag == "--env") ->
    case string:split(Val, "=") of
        [K, V] when K =/= "" ->
            parse_exec_args(Rest, Opts#{env => maps:get(env, Opts, []) ++ [{K, V}]});
        _ ->
            io:format(standard_error, "Error: Invalid env format '~ts' (expected KEY=VAL)~n", [Val]),
            halt(2)
    end;
parse_exec_args([Flag, Path | Rest], Opts) when (Flag == "-f" orelse Flag == "--file") ->
    parse_exec_args(Rest, Opts#{input_files => maps:get(input_files, Opts, []) ++ [{Path, false}]});
parse_exec_args([Flag, Path | Rest], Opts) when (Flag == "-F" orelse Flag == "--file-path") ->
    parse_exec_args(Rest, Opts#{input_files => maps:get(input_files, Opts, []) ++ [{Path, true}]});
parse_exec_args([Flag, Mode | Rest], Opts) when (Flag == "-n" orelse Flag == "--network") ->
    case Mode of
        M when M == "zerotrust"; M == "semitrusted" ->
            parse_exec_args(Rest, Opts#{network => M});
        _ ->
            io:format(standard_error, "Error: ~s must be zerotrust or semitrusted~n", [Flag]),
            halt(2)
    end;
parse_exec_args([Flag, VcpuStr | Rest], Opts) when (Flag == "-v" orelse Flag == "--vcpu") ->
    case catch list_to_integer(VcpuStr) of
        N when is_integer(N), N >= 1, N =< 8 ->
            parse_exec_args(Rest, Opts#{vcpu => N});
        _ ->
            io:format(standard_error, "Error: ~s must be an integer between 1 and 8~n", [Flag]),
            halt(2)
    end;
parse_exec_args([Flag], _Opts) when Flag == "-e"; Flag == "--env"; Flag == "-f"; Flag == "--file";
                                    Flag == "-F"; Flag == "--file-path"; Flag == "-n"; Flag == "--network";
                                    Flag == "-v"; Flag == "--vcpu" ->
    io:format(standard_error, "Error: ~s requires a value~n", [Flag]),
    halt(2);
parse_exec_args([Arg | Rest], Opts) ->
    case Arg of
        "-" ++ _ -> parse_exec_args(Rest, Opts);
        _ ->
            case maps:get(file, Opts) of
                undefined -> parse_exec_args(Rest, Opts#{file => Arg});
                _ -> parse_exec_args(Rest, Opts)
            end
    end.

get_shell_opt([], Default) -> Default;
get_shell_opt(["--shell", Shell | _], _) -> Shell;
get_shell_opt(["-s", Shell | _], _) -> Shell;
get_shell_opt([_ | Rest], Default) -> get_shell_opt(Rest, Default).

get_network_opt([]) -> undefined;
get_network_opt(["--network", Network | _]) -> Network;
get_network_opt(["-n", Network | _]) -> Network;
get_network_opt([_ | Rest]) -> get_network_opt(Rest).

get_vcpu_opt([]) -> undefined;
get_vcpu_opt([Flag, VcpuStr | _]) when Flag =:= "--vcpu"; Flag =:= "-v" ->
    Vcpu = try list_to_integer(VcpuStr) catch _:_ ->
        io:format(standard_error, "\033[31mError: --vcpu must be an integer between 1 and 8\033[0m~n", []),
        halt(1)
    end,
    if
        Vcpu < 1 orelse Vcpu > 8 ->
            io:format(standard_error, "\033[31mError: --vcpu must be between 1 and 8\033[0m~n", []),
            halt(1);
        true ->
            Vcpu
    end;
get_vcpu_opt([Flag]) when Flag =:= "--vcpu"; Flag =:= "-v" ->
    io:format(standard_error, "\033[31mError: ~s requires a value (1-8)\033[0m~n", [Flag]),
    halt(1);
get_vcpu_opt([_ | Rest]) -> get_vcpu_opt(Rest).

get_service_name([]) -> undefined;
get_service_name(["--name", Name | _]) -> Name;
get_service_name([_ | Rest]) -> get_service_name(Rest).

get_service_ports([]) -> undefined;
get_service_ports(["--ports", Ports | _]) -> Ports;
get_service_ports([_ | Rest]) -> get_service_ports(Rest).

get_service_bootstrap([]) -> undefined;
get_service_bootstrap(["--bootstrap", Bootstrap | _]) -> Bootstrap;
get_service_bootstrap([_ | Rest]) -> get_service_bootstrap(Rest).

get_service_bootstrap_file([]) -> undefined;
get_service_bootstrap_file(["--bootstrap-file", BootstrapFile | _]) -> BootstrapFile;
get_service_bootstrap_file([_ | Rest]) -> get_service_bootstrap_file(Rest).

get_service_domains([]) -> undefined;
get_service_domains(["--domains", Domains | _]) -> Domains;
get_service_domains([_ | Rest]) -> get_service_domains(Rest).

%% --domains a.com,b.com -> ,"custom_domains":["a.com","b.com"]
domains_json(undefined) -> "";
domains_json(Domains) when is_binary(Domains) -> domains_json(binary_to_list(Domains));
domains_json(Domains) ->
    Tokens = [string:trim(T) || T <- string:split(Domains, ",", all)],
    case [T || T <- Tokens, T =/= ""] of
        [] -> "";
        Ds -> ",\"custom_domains\":[" ++ string:join(["\"" ++ escape_json(D) ++ "\"" || D <- Ds], ",") ++ "]"
    end.

get_service_type([]) -> undefined;
get_service_type(["--type", Type | _]) -> Type;
get_service_type([_ | Rest]) -> get_service_type(Rest).

has_unfreeze_on_demand_flag([]) -> false;
has_unfreeze_on_demand_flag(["--unfreeze-on-demand" | _]) -> true;
has_unfreeze_on_demand_flag([_ | Rest]) -> has_unfreeze_on_demand_flag(Rest).

get_input_files(Args) -> get_input_files(Args, []).

get_input_files([], Acc) -> lists:reverse(Acc);
get_input_files(["-f", File | Rest], Acc) -> get_input_files(Rest, [File | Acc]);
get_input_files([_ | Rest], Acc) -> get_input_files(Rest, Acc).

has_buy_credit_flag([]) -> false;
has_buy_credit_flag(["--buy-credit" | _]) -> true;
has_buy_credit_flag([_ | Rest]) -> has_buy_credit_flag(Rest).

get_env_vars(Args) -> get_env_vars(Args, []).

get_env_vars([], Acc) -> lists:reverse(Acc);
get_env_vars(["-e", EnvVar | Rest], Acc) -> get_env_vars(Rest, [EnvVar | Acc]);
get_env_vars(["--env", EnvVar | Rest], Acc) -> get_env_vars(Rest, [EnvVar | Acc]);
get_env_vars([_ | Rest], Acc) -> get_env_vars(Rest, Acc).

get_env_file([]) -> undefined;
get_env_file(["--env-file", EnvFile | _]) -> EnvFile;
get_env_file([_ | Rest]) -> get_env_file(Rest).

%% ID from a create response: our primary field (session_id, service_id,
%% job_id), falling back to "id" for older responses.
json_id_field(Json, Primary) ->
    case extract_json_field(Json, Primary) of
        "" -> extract_json_field(Json, "id");
        Id -> Id
    end.

%% String value of Field: walked with our JSON parser (jstr/jval) so escapes
%% decode and only real string values match, checking our top level first and
%% then a nested "result" object; falls back to an escape-aware scan when our
%% body is not a complete JSON object. Returns UTF-8 bytes, or "" when absent.
extract_json_field(Json, Field) when is_binary(Json) ->
    extract_json_field(binary_to_list(Json), Field);
extract_json_field(Json, Field) when is_list(Json) ->
    case catch jfields(jws(Json)) of
        {Fields, _} when is_list(Fields) ->
            case jfield_lookup(Field, Fields) of
                {str, S} -> json_str_bytes(S);
                _ ->
                    Nested = case jfield_lookup("result", Fields) of
                        {obj, RF} ->
                            case jfield_lookup(Field, RF) of
                                {str, S2} -> json_str_bytes(S2);
                                _ -> ""
                            end;
                        _ -> ""
                    end,
                    %% Deeper nesting: first string match anywhere, as before
                    case Nested of
                        "" -> scan_json_string_field(Json, "\"" ++ Field ++ "\"");
                        _ -> Nested
                    end
            end;
        _ ->
            scan_json_string_field(Json, "\"" ++ Field ++ "\"")
    end;
extract_json_field(_, _) ->
    "".

%% Ordered [{Key, Tagged}] for a JSON object, Tagged = {str, S} | {obj, Fields}
%% | {other, V}; crashes (caught by our caller) on malformed input.
jfields([${ | R]) -> jfields_body(jws(R), []).
jfields_body([$} | R], Acc) -> {lists:reverse(Acc), R};
jfields_body([$, | R], Acc) -> jfields_body(jws(R), Acc);
jfields_body([$" | R], Acc) ->
    {K, R1} = jstr(R, []),
    [$: | R2] = jws(R1),
    {V, R3} = jtagged(jws(R2)),
    jfields_body(jws(R3), [{K, V} | Acc]).
jtagged([$" | R]) -> {S, R1} = jstr(R, []), {{str, S}, R1};
jtagged([${ | _] = S) -> {F, R} = jfields(S), {{obj, F}, R};
jtagged(S) -> {V, R} = jval(S), {{other, V}, R}.

jfield_lookup(Field, Fields) ->
    case lists:keyfind(Field, 1, Fields) of
        {_, V} -> V;
        false -> undefined
    end.

%% Decoded codepoint list -> UTF-8 byte list (what io:format ~s and file
%% writes expect); left as-is if not valid unicode.
json_str_bytes(S) when is_list(S) ->
    case catch unicode:characters_to_binary(S) of
        B when is_binary(B) -> binary_to_list(B);
        _ -> S
    end;
json_str_bytes(_) ->
    "".

%% Fallback: find "Field" <ws> : <ws> " and decode our string value.
scan_json_string_field(Json, Pat) ->
    case string:str(Json, Pat) of
        0 -> "";
        Pos ->
            After = lists:nthtail(Pos - 1 + length(Pat), Json),
            case jws(After) of
                [$: | R1] ->
                    case jws(R1) of
                        [$" | R2] -> extract_until_quote(R2);
                        _ -> scan_json_string_field(After, Pat)
                    end;
                _ -> scan_json_string_field(After, Pat)
            end
    end.

%% Decode a JSON string body up to its closing quote: \\ \" \/ \n \r \t \b \f
%% and \uXXXX (surrogate pairs combined) -> UTF-8 bytes.
extract_until_quote(Str) ->
    {Value, _Rest} = json_unescape_until_quote(Str, []),
    Value.

json_unescape_until_quote([], Acc) ->
    {lists:reverse(Acc), []};
json_unescape_until_quote([$\" | Rest], Acc) ->
    {lists:reverse(Acc), Rest};
json_unescape_until_quote([$\\, $u, H1, H2, H3, H4, $\\, $u, L1, L2, L3, L4 | Rest] = All, Acc) ->
    case {hex4([H1, H2, H3, H4]), hex4([L1, L2, L3, L4])} of
        {Hi, Lo} when is_integer(Hi), is_integer(Lo), Hi >= 16#D800, Hi =< 16#DBFF,
                      Lo >= 16#DC00, Lo =< 16#DFFF ->
            Cp = 16#10000 + ((Hi - 16#D800) bsl 10) + (Lo - 16#DC00),
            json_unescape_until_quote(Rest, lists:reverse(cp_to_utf8_bytes(Cp)) ++ Acc);
        _ ->
            json_unescape_u(lists:nthtail(2, All), Acc)
    end;
json_unescape_until_quote([$\\, $u | Rest], Acc) ->
    json_unescape_u(Rest, Acc);
json_unescape_until_quote([$\\, C | Rest], Acc) ->
    Ch = case C of
        $n -> $\n;
        $r -> $\r;
        $t -> $\t;
        $b -> $\b;
        $f -> $\f;
        _ -> C   %% \\ \" \/ and anything else: our literal character
    end,
    json_unescape_until_quote(Rest, [Ch | Acc]);
json_unescape_until_quote([C | Rest], Acc) ->
    json_unescape_until_quote(Rest, [C | Acc]).

%% Single \uXXXX (Rest starts after "\u"); a malformed escape is kept literally.
json_unescape_u([H1, H2, H3, H4 | Rest] = All, Acc) ->
    case hex4([H1, H2, H3, H4]) of
        Cp when is_integer(Cp) ->
            json_unescape_until_quote(Rest, lists:reverse(cp_to_utf8_bytes(Cp)) ++ Acc);
        _ ->
            json_unescape_until_quote(All, [$u, $\\ | Acc])
    end;
json_unescape_u(Rest, Acc) ->
    json_unescape_until_quote(Rest, [$u, $\\ | Acc]).

hex4(Hex) ->
    case catch list_to_integer(Hex, 16) of
        N when is_integer(N) -> N;
        _ -> undefined
    end.

%% UTF-8 bytes for a codepoint; a lone surrogate becomes U+FFFD.
cp_to_utf8_bytes(Cp) ->
    case catch unicode:characters_to_binary([Cp]) of
        B when is_binary(B) -> binary_to_list(B);
        _ -> [16#EF, 16#BF, 16#BD]
    end.

%% Extract JSON array of strings from a field like "languages":["python","javascript",...]
extract_json_array(Json, Field) ->
    Pattern = "\"" ++ Field ++ "\":[",
    case string:str(Json, Pattern) of
        0 -> [];
        Pos ->
            Start = Pos + length(Pattern),
            Rest = lists:nthtail(Start - 1, Json),
            extract_array_elements(Rest, [])
    end.

extract_array_elements([], Acc) ->
    lists:reverse(Acc);
extract_array_elements([$] | _], Acc) ->
    lists:reverse(Acc);
extract_array_elements([$\" | Rest], Acc) ->
    {Elem, Remainder} = extract_until_quote_with_rest(Rest),
    extract_array_elements(Remainder, [Elem | Acc]);
extract_array_elements([_ | Rest], Acc) ->
    extract_array_elements(Rest, Acc).

extract_until_quote_with_rest(Str) ->
    json_unescape_until_quote(Str, []).
