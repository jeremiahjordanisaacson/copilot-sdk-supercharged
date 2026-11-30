// client.zig -- CopilotClient: the primary entry point for the Zig SDK.
//
// Spawns (or connects to) the Copilot CLI server, manages the JSON-RPC
// transport, and creates / resumes sessions.

const std = @import("std");
const builtin = @import("builtin");
const types = @import("types.zig");
const jsonrpc = @import("jsonrpc.zig");
const session_mod = @import("session.zig");
const tools_mod = @import("tools.zig");
const session_params = @import("session_params.zig");

const Allocator = std.mem.Allocator;
const JsonValue = types.JsonValue;
const SdkError = types.SdkError;
const log = std.log.scoped(.copilot_sdk);

pub const ClientOptions = types.ClientOptions;
pub const SessionConfig = types.SessionConfig;
pub const ConnectionState = types.ConnectionState;
pub const ServerStatus = types.ServerStatus;
pub const AuthStatus = types.AuthStatus;
pub const SessionMetadata = types.SessionMetadata;
pub const SessionEvent = types.SessionEvent;
pub const CopilotSession = session_mod.CopilotSession;

// ---------------------------------------------------------------------------
// Lifecycle callback
// ---------------------------------------------------------------------------

pub const LifecycleCallback = *const fn (state: ConnectionState) void;

// ---------------------------------------------------------------------------
// CopilotClient
// ---------------------------------------------------------------------------

pub const CopilotClient = struct {
    allocator: Allocator,
    options: ClientOptions,
    state: ConnectionState = .disconnected,
    transport: ?jsonrpc.JsonRpcTransport = null,
    process: ?std.process.Child = null,
    sessions: std.StringHashMap(*CopilotSession),
    lifecycle_callbacks: std.ArrayList(LifecycleCallback),
    /// GitHub token providers keyed by registration ID (owned keys).
    github_token_providers: std.StringHashMap(types.GitHubTokenProvider),
    /// Sessions superseded by a resume of the same session ID; freed when the client stops.
    replaced_sessions: std.ArrayList(*CopilotSession),
    /// Host policy pre-checks by session ID (owned keys); routes `hostPolicy.preCheck`.
    host_policy_pre_checks: std.StringHashMap(HostPolicyEntry),
    /// `COPILOT_CLI_PATH`, read when `cli_path` is not set (owned).
    env_cli_path: ?[]u8 = null,

    // Pipes to the CLI process. The transport points at these, so the client
    // must not be moved after `start`.
    stdin_writer: std.fs.File.Writer = undefined,
    stdout_reader: std.fs.File.Reader = undefined,

    // Buffers owned by the client for process I/O
    stdout_buf: ?[]u8 = null,
    stderr_buf: ?[]u8 = null,

    const HostPolicyEntry = struct {
        options: types.HostPolicyPreCheckOptions,
        /// The session that registered it; null while the session is being opened.
        owner: ?*CopilotSession = null,
    };

    /// Create a new client with the given options.
    pub fn init(allocator: Allocator, options: ClientOptions) CopilotClient {
        return .{
            .allocator = allocator,
            .options = options,
            .sessions = std.StringHashMap(*CopilotSession).init(allocator),
            .lifecycle_callbacks = std.ArrayList(LifecycleCallback).init(allocator),
            .github_token_providers = std.StringHashMap(types.GitHubTokenProvider).init(allocator),
            .replaced_sessions = std.ArrayList(*CopilotSession).init(allocator),
            .host_policy_pre_checks = std.StringHashMap(HostPolicyEntry).init(allocator),
        };
    }

    pub fn deinit(self: *CopilotClient) void {
        self.stopInternal(false);
        self.sessions.deinit();
        self.replaced_sessions.deinit();
        self.lifecycle_callbacks.deinit();
        var it = self.github_token_providers.keyIterator();
        while (it.next()) |key| self.allocator.free(key.*);
        self.github_token_providers.deinit();
        var pre_checks = self.host_policy_pre_checks.keyIterator();
        while (pre_checks.next()) |key| self.allocator.free(key.*);
        self.host_policy_pre_checks.deinit();
        if (self.env_cli_path) |path| self.allocator.free(path);
    }

    // -------------------------------------------------------------------
    // Connection lifecycle
    // -------------------------------------------------------------------

    /// Start the client: spawn the CLI process (or connect to an external
    /// server), send the `connect` handshake when `client_info` is set, verify
    /// the SDK protocol version (4; requires Copilot CLI 1.0.113 or newer), and
    /// register network callbacks.
    pub fn start(self: *CopilotClient) SdkError!void {
        self.setState(.connecting);
        errdefer self.setState(.error_state);

        if (self.options.cli_url) |_| {
            // External server -- not yet implemented in this minimal SDK.
            // A full implementation would open a TCP connection here.
            return SdkError.NotConnected;
        }

        try self.spawnCliProcess();
        if (self.transport) |*t| {
            t.handler_ctx = self;
            t.server_request_fn = handleServerRequest;
            t.notification_fn = handleNotification;
        }
        try self.sendConnectHandshake();
        try self.verifyProtocol();
        try self.registerNetworkProvider();

        // Set up session filesystem provider if configured
        if (self.options.session_fs) |fs| {
            var params = std.json.ObjectMap.init(self.allocator);
            defer params.deinit();
            params.put("initialCwd", .{ .string = fs.initial_cwd }) catch return SdkError.AllocationFailed;
            params.put("sessionStatePath", .{ .string = fs.session_state_path }) catch return SdkError.AllocationFailed;
            params.put("conventions", .{ .string = fs.conventions }) catch return SdkError.AllocationFailed;
            _ = try self.transport.?.sendRequest("sessionFs.setProvider", .{ .object = params });
        }

        self.setState(.connected);
    }

    /// Graceful stop: detach all sessions, then kill the process.
    pub fn stop(self: *CopilotClient) SdkError!void {
        self.stopInternal(true);
    }

    /// Force-stop without graceful session teardown.
    pub fn forceStop(self: *CopilotClient) void {
        self.stopInternal(false);
    }

    fn stopInternal(self: *CopilotClient, graceful: bool) void {
        var it = self.sessions.iterator();
        while (it.next()) |entry| {
            if (graceful) entry.value_ptr.*.detach() catch {};
            entry.value_ptr.*.deinit();
            self.allocator.destroy(entry.value_ptr.*);
        }
        self.sessions.clearAndFree();

        // Replaced sessions share their ID with a live one, so they are only freed.
        for (self.replaced_sessions.items) |sess| {
            sess.deinit();
            self.allocator.destroy(sess);
        }
        self.replaced_sessions.clearAndFree();

        if (self.transport) |*t| {
            t.deinit();
            self.transport = null;
        }

        if (self.process) |*proc| {
            _ = proc.kill() catch {};
            _ = proc.wait() catch {};
            self.process = null;
        }

        self.setState(.disconnected);
    }

    // -------------------------------------------------------------------
    // Session management
    // -------------------------------------------------------------------

    /// Create a new conversation session.
    pub fn createSession(self: *CopilotClient, config: SessionConfig) SdkError!*CopilotSession {
        return self.openSession(null, config);
    }

    /// Resume a previously created session by ID. When this client still tracks a
    /// session with the same ID, the resumed session replaces it for event routing
    /// (the previous `*CopilotSession` stays allocated until the client stops).
    pub fn resumeSession(self: *CopilotClient, session_id: []const u8, config: SessionConfig) SdkError!*CopilotSession {
        return self.openSession(session_id, config);
    }

    /// Shared session.create / session.resume flow: builds the flat options, adds the
    /// GitHub token provider registration, converts them to the grouped SDK protocol 4
    /// payload (`session_params.groupSessionParams`), sends the request, and then enables
    /// the host policy pre-check when one is configured and the runtime supports it.
    fn openSession(self: *CopilotClient, resume_session_id: ?[]const u8, config: SessionConfig) SdkError!*CopilotSession {
        const sess = try self.requestSession(resume_session_id, config);
        self.finishSessionOpen(sess, config) catch |err| {
            self.discardSession(sess);
            return err;
        };
        return sess;
    }

    fn requestSession(self: *CopilotClient, resume_session_id: ?[]const u8, config: SessionConfig) SdkError!*CopilotSession {
        if (self.state != .connected) return SdkError.NotConnected;
        if (self.sessionConfigError(config)) |message| {
            log.err("{s}", .{message});
            return SdkError.InvalidConfig;
        }
        const is_resume = resume_session_id != null;

        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        const a = arena.allocator();

        var flat = std.json.ObjectMap.init(a);
        if (resume_session_id) |sid| try putValue(&flat, "sessionId", .{ .string = sid });
        try self.buildSessionParams(a, &flat, config);

        // A client-chosen session ID routes a `hostPolicy.preCheck` request that arrives
        // while the session is being created.
        var pre_check_id: ?[]const u8 = null;
        var replaced_pre_check: ?HostPolicyEntry = null;
        if (config.host_policy_pre_check) |options| {
            const id = resume_session_id orelse blk: {
                const generated = newRegistrationId(a) catch return SdkError.AllocationFailed;
                try putValue(&flat, "sessionId", .{ .string = generated });
                break :blk generated;
            };
            replaced_pre_check = try self.registerHostPolicyPreCheck(id, options);
            pre_check_id = id;
        }
        errdefer if (pre_check_id) |id| self.restoreHostPolicyPreCheck(id, replaced_pre_check);

        // Registered before sending: the runtime may request a token while the
        // session is being created.
        var registration_id: ?[]const u8 = null;
        if (config.github_token_provider) |provider| {
            const id = try self.registerTokenProvider(provider);
            putValue(&flat, "gitHubTokenProviderRegistrationId", .{ .string = id }) catch |err| {
                self.unregisterTokenProvider(id);
                return err;
            };
            registration_id = id;
        }
        errdefer if (registration_id) |id| self.unregisterTokenProvider(id);

        var params = session_params.groupSessionParams(a, flat, is_resume) catch return SdkError.AllocationFailed;
        if (self.options.mode == .empty) {
            session_params.applyEmptyModeDefaults(a, &params.object) catch return SdkError.AllocationFailed;
        }

        const method = if (is_resume) "session.resume" else "session.create";
        const result = try self.transport.?.sendRequest(method, params);
        const sess = try self.sessionFromResult(result, config, resume_session_id, registration_id);

        // The session now owns the pre-check; a resume without the option drops it.
        if (config.host_policy_pre_check) |options| {
            if (!std.mem.eql(u8, pre_check_id.?, sess.session_id)) {
                self.removeHostPolicyPreCheck(pre_check_id.?);
                _ = self.registerHostPolicyPreCheck(sess.session_id, options) catch null;
            }
            if (self.host_policy_pre_checks.getPtr(sess.session_id)) |entry| entry.owner = sess;
        } else if (is_resume) {
            self.removeHostPolicyPreCheck(sess.session_id);
        }
        return sess;
    }

    /// Enables the host policy pre-check when it is configured and the runtime supports it:
    /// `session.permissions.getCapabilities`, then `session.permissions.configure` only
    /// when the capability is `true`. Errors are session-creation errors.
    fn finishSessionOpen(self: *CopilotClient, sess: *CopilotSession, config: SessionConfig) SdkError!void {
        _ = self;
        const options = config.host_policy_pre_check orelse return;
        const capabilities = try sess.getPermissionCapabilities();
        if (!(capabilities.host_policy_pre_check orelse false)) return;
        _ = try sess.configurePermissions(.{ .host_policy_pre_check = .{
            .enabled = true,
            .policy_revision = options.policy_revision,
        } });
    }

    /// Releases a session whose opening failed after the runtime created it.
    fn discardSession(self: *CopilotClient, sess: *CopilotSession) void {
        sess.detach() catch {};
        if (self.sessions.get(sess.session_id)) |current| {
            if (current == sess) _ = self.sessions.remove(sess.session_id);
        }
        sess.deinit();
        self.allocator.destroy(sess);
    }

    /// Describes why `config` cannot be used with this client, or null when it is valid.
    fn sessionConfigError(self: *const CopilotClient, config: SessionConfig) ?[]const u8 {
        if (config.github_token != null and config.github_token_provider != null) {
            return "github_token and github_token_provider are mutually exclusive";
        }
        if (self.options.mode == .empty and config.available_tools == null) {
            return "available_tools is required for every session when the client mode is \"empty\"";
        }
        return null;
    }

    /// Delete a session on the server side. A tracked session with this ID is freed.
    pub fn deleteSession(self: *CopilotClient, session_id: []const u8) SdkError!void {
        if (self.state != .connected) return SdkError.NotConnected;

        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        params.put("sessionId", .{ .string = session_id }) catch return SdkError.AllocationFailed;
        const result = try self.transport.?.sendRequest("session.delete", .{ .object = params });
        try expectSuccess(result);

        if (self.sessions.fetchRemove(session_id)) |kv| {
            kv.value.deinit();
            self.allocator.destroy(kv.value);
        }
    }

    /// List all session IDs known to the server.
    pub fn listSessions(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("session.list", null);
    }

    // -------------------------------------------------------------------
    // Utility RPCs
    // -------------------------------------------------------------------

    /// Ping the server; returns the echoed message.
    pub fn ping(self: *CopilotClient, message: []const u8) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        params.put("message", .{ .string = message }) catch return SdkError.AllocationFailed;
        return try self.transport.?.sendRequest("ping", .{ .object = params });
    }

    /// Get server version and protocol information.
    pub fn getStatus(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("status.get", null);
    }

    /// Get authentication status.
    pub fn getAuthStatus(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("auth.getStatus", null);
    }

    /// List available models.
    pub fn listModels(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("models.list", null);
    }

    /// Get session metadata by session ID.
    pub fn getSessionMetadata(self: *CopilotClient, session_id: []const u8) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        params.put("sessionId", .{ .string = session_id }) catch return SdkError.AllocationFailed;
        return try self.transport.?.sendRequest("session.getMetadata", .{ .object = params });
    }

    /// Get the foreground session ID.
    pub fn getForegroundSessionId(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("session.getForeground", .{ .object = std.json.ObjectMap.init(self.allocator) });
    }

    /// Set the foreground session ID. Failures surface as `SdkError.JsonRpcError`
    /// (SDK protocol 4) or `SdkError.RequestFailed` (`success: false`).
    pub fn setForegroundSessionId(self: *CopilotClient, session_id: []const u8) SdkError!void {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        params.put("sessionId", .{ .string = session_id }) catch return SdkError.AllocationFailed;
        const result = try self.transport.?.sendRequest("session.setForeground", .{ .object = params });
        try expectSuccess(result);
    }

    /// Get the last session ID.
    pub fn getLastSessionId(self: *CopilotClient) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        return try self.transport.?.sendRequest("session.getLastId", .{ .object = std.json.ObjectMap.init(self.allocator) });
    }

    /// Clear the runtime's cached managed settings (`managedSettings.clearCache`), so the
    /// next session fetches them again.
    pub fn clearManagedSettingsCache(self: *CopilotClient) SdkError!void {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        _ = try self.transport.?.sendRequest("managedSettings.clearCache", .{ .object = params });
    }

    // -------------------------------------------------------------------
    // MCP secret store and plugin extension approvals (Copilot CLI 1.0.116+)
    // Older CLIs fail these with `SdkError.JsonRpcError` (method not found).
    // -------------------------------------------------------------------

    /// Save a legacy MCP configuration credential in the runtime-owned secret store
    /// (`mcp.secrets.save`). `value` is a credential and is never logged. `config_dir`
    /// selects the configuration directory (null for the runtime's default).
    /// `used_keychain` is true when the OS keychain stored it, false for the file backend.
    pub fn mcpSecretsSave(self: *CopilotClient, secret_id: []const u8, value: []const u8, config_dir: ?[]const u8) SdkError!types.McpSecretsSaveResult {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        try putValue(&params, "secretId", .{ .string = secret_id });
        try putValue(&params, "value", .{ .string = value });
        if (config_dir) |dir| try putValue(&params, "configDir", .{ .string = dir });
        const result = try self.transport.?.sendRequest("mcp.secrets.save", .{ .object = params });
        return types.McpSecretsSaveResult.fromJson(result);
    }

    /// Delete a legacy MCP configuration credential from the runtime-owned secret store
    /// (`mcp.secrets.delete`).
    pub fn mcpSecretsDelete(self: *CopilotClient, secret_id: []const u8, config_dir: ?[]const u8) SdkError!void {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        try putValue(&params, "secretId", .{ .string = secret_id });
        if (config_dir) |dir| try putValue(&params, "configDir", .{ .string = dir });
        _ = try self.transport.?.sendRequest("mcp.secrets.delete", .{ .object = params });
    }

    /// Delete the legacy credentials indexed for an MCP server (`mcp.secrets.deleteServer`).
    pub fn mcpSecretsDeleteServer(self: *CopilotClient, server_name: []const u8, config_dir: ?[]const u8) SdkError!void {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        try putValue(&params, "serverName", .{ .string = server_name });
        if (config_dir) |dir| try putValue(&params, "configDir", .{ .string = dir });
        _ = try self.transport.?.sendRequest("mcp.secrets.deleteServer", .{ .object = params });
    }

    /// Persist a pending plugin extension permission request as a user-scoped approval,
    /// before the host answers that request normally (`permissions.extensionApprovals.grant`).
    /// The returned approval is allocated from `arena`.
    pub fn extensionApprovalsGrant(self: *CopilotClient, arena: Allocator, session_id: []const u8, request_id: []const u8) SdkError!types.PermissionsExtensionApprovalsGrantResult {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        try putValue(&params, "sessionId", .{ .string = session_id });
        try putValue(&params, "requestId", .{ .string = request_id });
        const result = try self.transport.?.sendRequest("permissions.extensionApprovals.grant", .{ .object = params });
        return types.PermissionsExtensionApprovalsGrantResult.fromJson(arena, result) catch SdkError.AllocationFailed;
    }

    /// List the user-scoped plugin extension approvals (`permissions.extensionApprovals.list`).
    /// `session_id` selects an attached session whose configuration profile to list. The
    /// approvals are allocated from `arena`, so they outlive later requests.
    pub fn extensionApprovalsList(self: *CopilotClient, arena: Allocator, session_id: ?[]const u8) SdkError!types.PermissionsExtensionApprovalsListResult {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        if (session_id) |sid| try putValue(&params, "sessionId", .{ .string = sid });
        const result = try self.transport.?.sendRequest("permissions.extensionApprovals.list", .{ .object = params });
        return types.PermissionsExtensionApprovalsListResult.fromJson(arena, result) catch SdkError.AllocationFailed;
    }

    /// Revoke one user-scoped plugin extension approval (`permissions.extensionApprovals.revoke`).
    /// Pass the approval's `extension_name` and `installation_key` unchanged; `session_id`
    /// selects an attached session whose configuration profile to use.
    pub fn extensionApprovalsRevoke(self: *CopilotClient, extension_name: []const u8, installation_key: []const u8, session_id: ?[]const u8) SdkError!types.PermissionsExtensionApprovalsRevokeResult {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        try putValue(&params, "extensionName", .{ .string = extension_name });
        try putValue(&params, "installationKey", .{ .string = installation_key });
        if (session_id) |sid| try putValue(&params, "sessionId", .{ .string = sid });
        const result = try self.transport.?.sendRequest("permissions.extensionApprovals.revoke", .{ .object = params });
        return types.PermissionsExtensionApprovalsRevokeResult.fromJson(result);
    }

    /// JSON-RPC error of the most recent request that failed with `SdkError.JsonRpcError`.
    /// Valid until the next request.
    pub fn lastRpcError(self: *const CopilotClient) ?jsonrpc.RpcErrorInfo {
        if (self.transport) |*t| return t.lastError();
        return null;
    }

    /// Experimental: the runtime's slash command catalog (`commands.list`), a CommandList
    /// `{commands: [{name, description, kind, allowDuringAgentExecution, ...}]}`. Each option
    /// is sent only when set (`.{}` sends `{}`). This is the server-scoped catalog, not the
    /// session-scoped `session.commands.list`. The result is valid until the next request.
    pub fn listCommands(self: *CopilotClient, options: types.CommandListOptions) SdkError!JsonValue {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        if (options.include_unavailable) |v| try putValue(&params, "includeUnavailable", .{ .bool = v });
        if (options.forge_agent_enabled) |v| try putValue(&params, "forgeAgentEnabled", .{ .bool = v });
        return try self.transport.?.sendRequest("commands.list", .{ .object = params });
    }

    /// Experimental: the runtime-owned instructions for an agent that consolidates a
    /// session context board (`contextBoard.getConsolidationPrompt`). Valid until the next
    /// request.
    pub fn getContextBoardConsolidationPrompt(self: *CopilotClient) SdkError![]const u8 {
        if (self.state != .connected) return SdkError.NotConnected;
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        const result = try self.transport.?.sendRequest("contextBoard.getConsolidationPrompt", .{ .object = params });
        if (result == .object) {
            if (result.object.get("prompt")) |prompt| {
                if (prompt == .string) return prompt.string;
            }
        }
        return SdkError.InvalidResponse;
    }

    /// Policy Helper failure carried in the error data (`error.data.policyHelperFailure`) of
    /// the most recent failed request, for example a session.create or session.resume that
    /// managed policy blocked. The result is allocated from `arena`.
    pub fn lastPolicyHelperFailure(self: *const CopilotClient, arena: Allocator) ?types.PolicyHelperFailure {
        const info = self.lastRpcError() orelse return null;
        const data_json = info.data_json orelse return null;
        const data = std.json.parseFromSliceLeaky(JsonValue, arena, data_json, .{ .allocate = .alloc_always }) catch return null;
        return types.PolicyHelperFailure.fromJson(data);
    }

    /// Get the current connection state.
    pub fn getState(self: *const CopilotClient) ConnectionState {
        return self.state;
    }

    /// Subscribe to lifecycle state changes.
    pub fn onLifecycle(self: *CopilotClient, callback: LifecycleCallback) void {
        self.lifecycle_callbacks.append(callback) catch {};
    }

    // -------------------------------------------------------------------
    // Internal helpers
    // -------------------------------------------------------------------

    fn setState(self: *CopilotClient, new_state: ConnectionState) void {
        self.state = new_state;
        for (self.lifecycle_callbacks.items) |cb| {
            cb(new_state);
        }
    }

    fn spawnCliProcess(self: *CopilotClient) SdkError!void {
        const cli_path = self.options.cli_path orelse self.envCliPath() orelse "copilot";

        var argv = std.ArrayList([]const u8).init(self.allocator);
        defer argv.deinit();

        // JavaScript entry points (for example @github/copilot/npm-loader.js) run under
        // node; any other path (such as the node_modules/.bin/copilot shim) runs directly.
        if (std.mem.endsWith(u8, cli_path, ".js")) {
            argv.append("node") catch return SdkError.AllocationFailed;
        }
        argv.append(cli_path) catch return SdkError.AllocationFailed;
        argv.append("--headless") catch return SdkError.AllocationFailed;
        argv.append("--no-auto-update") catch return SdkError.AllocationFailed;
        argv.append("--log-level") catch return SdkError.AllocationFailed;
        argv.append(self.options.log_level) catch return SdkError.AllocationFailed;

        if (self.options.use_stdio) {
            argv.append("--stdio") catch return SdkError.AllocationFailed;
        }

        if (self.options.cli_args) |extra| {
            for (extra) |arg| {
                argv.append(arg) catch return SdkError.AllocationFailed;
            }
        }

        var child = std.process.Child.init(argv.items, self.allocator);
        child.stdin_behavior = .Pipe;
        child.stdout_behavior = .Pipe;
        // Inherited so CLI diagnostics stay visible and an undrained pipe cannot block it.
        child.stderr_behavior = .Inherit;
        child.cwd = self.options.cwd;

        child.spawn() catch return SdkError.ProcessSpawn;

        self.process = child;

        // The transport talks to the child through client-owned File wrappers.
        self.stdin_writer = self.process.?.stdin.?.writer();
        self.stdout_reader = self.process.?.stdout.?.reader();
        self.transport = jsonrpc.JsonRpcTransport.init(self.allocator, self.stdin_writer.any(), self.stdout_reader.any());
    }

    /// The `COPILOT_CLI_PATH` environment variable, read once; null when unset or empty.
    fn envCliPath(self: *CopilotClient) ?[]const u8 {
        if (self.env_cli_path == null) {
            self.env_cli_path = std.process.getEnvVarOwned(self.allocator, "COPILOT_CLI_PATH") catch null;
        }
        const path = self.env_cli_path orelse return null;
        return if (path.len > 0) path else null;
    }

    /// Declares the integrating application (`clientInfo`) with `connect` before the
    /// ping handshake. Skipped when no client_info field is set; CLIs that do not
    /// implement `connect` are handled by the ping handshake alone.
    fn sendConnectHandshake(self: *CopilotClient) SdkError!void {
        const info = self.options.client_info orelse return;

        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        const a = arena.allocator();

        var client_info = std.json.ObjectMap.init(a);
        try putNonEmpty(&client_info, "editorName", info.editor_name);
        try putNonEmpty(&client_info, "editorVersion", info.editor_version);
        try putNonEmpty(&client_info, "extensionName", info.extension_name);
        try putNonEmpty(&client_info, "extensionVersion", info.extension_version);
        if (client_info.count() == 0) return;

        var params = std.json.ObjectMap.init(a);
        try putValue(&params, "clientInfo", .{ .object = client_info });
        if (self.transport.?.sendRequest("connect", .{ .object = params })) |_| {} else |err| {
            if (err != SdkError.JsonRpcError or !self.transport.?.lastErrorIsMethodNotFound()) return err;
        }
    }

    /// Checks that the server speaks SDK protocol 4 (Copilot CLI 1.0.113 or newer).
    fn verifyProtocol(self: *CopilotClient) SdkError!void {
        var params = std.json.ObjectMap.init(self.allocator);
        defer params.deinit();
        params.put("message", .{ .string = "sdk-init" }) catch return SdkError.AllocationFailed;
        const result = try self.transport.?.sendRequest("ping", .{ .object = params });

        const reported: ?i64 = blk: {
            if (result != .object) break :blk null;
            const pv = result.object.get("protocolVersion") orelse break :blk null;
            break :blk switch (pv) {
                .integer => |i| i,
                .float => |f| @as(i64, @intFromFloat(f)),
                else => null,
            };
        };
        const server_version = reported orelse {
            log.err("SDK protocol version mismatch: SDK supports version {d}, but server does not report a protocol version. Please update your SDK or server to ensure compatibility.", .{types.PROTOCOL_VERSION});
            return SdkError.ProtocolMismatch;
        };
        if (server_version != types.PROTOCOL_VERSION) {
            log.err("SDK protocol version mismatch: SDK supports version {d}, but server reports version {d}. Please update your SDK or server to ensure compatibility.", .{ types.PROTOCOL_VERSION, server_version });
            return SdkError.ProtocolMismatch;
        }
    }

    /// Registers the configured network callbacks with `network.setProvider`; each
    /// present member (an empty object) marks one registered callback.
    fn registerNetworkProvider(self: *CopilotClient) SdkError!void {
        const network = self.options.network orelse return;
        if (network.resolve_proxy == null and network.authenticate_negotiate == null and network.authenticate_basic == null) return;

        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        const a = arena.allocator();

        var params = std.json.ObjectMap.init(a);
        if (network.scope) |scope| try putValue(&params, "scope", .{ .string = scope });
        if (network.resolve_proxy != null) try putValue(&params, "resolveProxy", .{ .object = std.json.ObjectMap.init(a) });
        if (network.authenticate_negotiate != null) try putValue(&params, "authenticateNegotiate", .{ .object = std.json.ObjectMap.init(a) });
        if (network.authenticate_basic != null) try putValue(&params, "authenticateBasic", .{ .object = std.json.ObjectMap.init(a) });
        _ = try self.transport.?.sendRequest("network.setProvider", .{ .object = params });
    }

    /// Builds the flat session options (the SDK's long-standing option names);
    /// `openSession` groups them for SDK protocol 4 before sending.
    fn buildSessionParams(self: *CopilotClient, a: Allocator, params: *std.json.ObjectMap, config: SessionConfig) SdkError!void {
        if (config.model) |m| try putValue(params, "model", .{ .string = m });
        if (config.system_prompt) |sp| {
            var system_message = std.json.ObjectMap.init(a);
            try putValue(&system_message, "mode", .{ .string = "append" });
            try putValue(&system_message, "content", .{ .string = sp });
            try putValue(params, "systemMessage", .{ .object = system_message });
        }
        try putValue(params, "streaming", .{ .bool = config.streaming });
        if (config.tools) |defs| try putValue(params, "tools", try toolDefinitionsJson(a, defs));
        if (config.skill_directories) |v| try putValue(params, "skillDirectories", try stringArray(a, v));
        if (config.disabled_skills) |v| try putValue(params, "disabledSkills", try stringArray(a, v));
        if (config.excluded_tools) |v| try putValue(params, "excludedTools", try stringArray(a, v));
        if (config.include_sub_agent_streaming_events) |v| try putValue(params, "includeSubAgentStreamingEvents", .{ .bool = v });
        if (config.provider) |p| try putValue(params, "provider", try legacyProviderJson(a, p));
        if (config.enable_config_discovery) |v| try putValue(params, "enableConfigDiscovery", .{ .bool = v });
        if (try modelCapabilitiesJson(a, config)) |caps| try putValue(params, "modelCapabilities", caps);
        if (try mcpServersJson(a, config)) |servers| try putValue(params, "mcpServers", servers);
        if (config.commands) |defs| {
            try putValue(params, "commands", try commandsJson(a, defs));
        } else if (config.commands_json) |text| {
            try putValue(params, "commands", try parseJsonOption(a, text));
        }
        if (config.github_token) |token| try putValue(params, "gitHubToken", .{ .string = token });
        if (config.instruction_directories) |v| try putValue(params, "instructionDirectories", try stringArray(a, v));

        // --- Upstream-sync session options (parity with @github/copilot-sdk) ---
        if (config.enable_citations) |v| try putValue(params, "enableCitations", .{ .bool = v });
        if (config.excluded_builtin_agents) |v| try putValue(params, "excludedBuiltinAgents", try stringArray(a, v));
        if (config.session_limits) |sl| {
            var limits = std.json.ObjectMap.init(a);
            if (sl.max_ai_credits) |credits| try putValue(&limits, "maxAiCredits", .{ .float = credits });
            try putValue(params, "sessionLimits", .{ .object = limits });
        }
        if (config.memory) |mem| {
            var memory = std.json.ObjectMap.init(a);
            if (mem.enabled) |enabled| try putValue(&memory, "enabled", .{ .bool = enabled });
            try putValue(params, "memory", .{ .object = memory });
        }
        if (config.otlp_protocol) |v| try putValue(params, "otlpProtocol", .{ .string = v });
        if (config.exp_assignments_json) |text| try putValue(params, "expAssignments", try parseJsonOption(a, text));
        if (config.mcp_auth_handler) try putValue(params, "mcpAuthHandler", .{ .bool = true });

        // --- 2026-08 upstream-sync session options ---
        if (config.rewind_enabled) |v| try putValue(params, "rewindEnabled", .{ .bool = v });
        if (config.additional_directories) |v| try putValue(params, "additionalDirectories", try stringArray(a, v));
        if (config.disabled_mcp_servers) |v| try putValue(params, "disabledMcpServers", try stringArray(a, v));
        if (config.github_mcp_tool_config_json) |text| try putValue(params, "githubMcpToolConfig", try parseJsonOption(a, text));
        if (config.canvas_provider_json) |text| try putValue(params, "canvasProvider", try parseJsonOption(a, text));
        if (config.custom_agents_local_only) |v| try putValue(params, "customAgentsLocalOnly", .{ .bool = v });
        if (config.reasoning_effort) |v| try putValue(params, "reasoningEffort", .{ .string = v });
        if (config.tool_search_json) |text| try putValue(params, "toolSearch", try parseJsonOption(a, text));
        if (config.experimental_mode) |v| try putValue(params, "enableExperimentalMode", .{ .bool = v });
        if (config.content_exclusion) |v| try putValue(params, "contentExclusion", .{ .bool = v });
        if (config.args_schema_json) |text| try putValue(params, "argsSchema", try parseJsonOption(a, text));

        // --- v2.6.0 session options ---
        if (config.name) |v| try putValue(params, "name", .{ .string = v });
        if (config.working_directory) |v| try putValue(params, "workingDirectory", .{ .string = v });
        if (config.available_tools) |v| try putValue(params, "availableTools", try stringArray(a, v));
        if (config.ask_user_variant) |v| try putValue(params, "askUserVariant", .{ .string = v });
        if (config.sandbox_config) |sc| try putValue(params, "sandboxConfig", try sandboxConfigJson(a, sc));
        if (config.feature_flags_json) |text| try putValue(params, "featureFlags", try parseJsonOption(a, text));
        if (config.allowed_models) |v| try putValue(params, "allowedModels", try stringArray(a, v));
        if (config.auth_client_id_metadata_url) |v| try putValue(params, "authClientIdMetadataUrl", .{ .string = v });
        if (config.agent_directories) |v| try putValue(params, "agentDirectories", try stringArray(a, v));
        if (config.hook_directories) |v| try putValue(params, "hookDirectories", try stringArray(a, v));
        if (config.interactive_user) |v| try putValue(params, "interactiveUser", .{ .bool = v });
        if (config.excluded_managed_settings) |v| try putValue(params, "excludedManagedSettings", try stringArray(a, v));
        if (config.enforce_managed_model_defaults) |v| try putValue(params, "enforceManagedModelDefaults", .{ .bool = v });
        if (config.trust_working_directory) |v| try putValue(params, "trustWorkingDirectory", .{ .string = v });
        if (config.refresh_custom_instructions) |v| try putValue(params, "refreshCustomInstructions", .{ .bool = v });
        if (config.allow_transcript_recovery) |v| try putValue(params, "allowTranscriptRecovery", .{ .bool = v });
        if (config.image_generation) |ig| {
            var image_generation = std.json.ObjectMap.init(a);
            if (ig.enabled) |v| try putValue(&image_generation, "enabled", .{ .bool = v });
            if (ig.watermark) |v| try putValue(&image_generation, "watermark", .{ .bool = v });
            if (ig.save_to_disk) |v| try putValue(&image_generation, "saveToDisk", .{ .bool = v });
            try putValue(params, "imageGeneration", .{ .object = image_generation });
        }
        if (config.autopilot) |ap| {
            var autopilot = std.json.ObjectMap.init(a);
            if (ap.continuation_enabled) |v| try putValue(&autopilot, "continuationEnabled", .{ .bool = v });
            if (ap.max_continues) |v| try putValue(&autopilot, "maxContinues", .{ .integer = v });
            try putValue(params, "autopilot", .{ .object = autopilot });
        }
        if (config.on_hook != null) try putValue(params, "hooks", .{ .bool = true });

        // --- v3.0.0 session options ---
        if (config.suppress_resume_event) |v| try putValue(params, "suppressResumeEvent", .{ .bool = v });
        if (config.providers) |list| try putValue(params, "providers", try namedProvidersJson(a, list));
        if (config.models) |list| try putValue(params, "models", try providerModelsJson(a, list));
        if (config.default_provider) |v| {
            try putValue(params, "defaultProvider", .{ .string = v });
        } else if (config.clear_default_provider) {
            // An explicit null clears the default provider (session.resume only).
            try putValue(params, "defaultProvider", .null);
        }
        if (try capiJson(a, config)) |capi| try putValue(params, "capi", capi);
        if (config.permission_mode) |v| try putValue(params, "permissionMode", .{ .string = v });
        if (config.on_shell_authentication != null) try putValue(params, "requestShellAuthentication", .{ .bool = true });
        if (config.on_memory_store != null) try putValue(params, "hasMemoryStore", .{ .bool = true });

        // --- v3.1.0 session options ---
        if (config.on_user_input != null) try putValue(params, "requestUserInput", .{ .bool = true });

        // --- v3.2.0 session options ---
        if (config.on_permission_request != null) try putValue(params, "requestPermission", .{ .bool = true });
        if (config.on_elicitation_request != null) try putValue(params, "requestElicitation", .{ .bool = true });
        if (config.on_exit_plan_mode != null) try putValue(params, "requestExitPlanMode", .{ .bool = true });
        if (config.extension_sources) |sources| {
            var obj = std.json.ObjectMap.init(a);
            if (sources.user) |v| try putValue(&obj, "user", .{ .bool = v });
            if (sources.project) |v| try putValue(&obj, "project", .{ .bool = v });
            if (sources.plugins) |v| try putValue(&obj, "plugins", .{ .bool = v });
            try putValue(params, "extensionSources", .{ .object = obj });
        }
        // Sent whenever supplied: an empty list removes previously supplied paths on resume.
        if (config.extension_paths) |paths| try putValue(params, "extensionPaths", try stringArray(a, paths));

        // W3C trace context for distributed tracing
        if (self.options.on_get_trace_context) |provider| {
            const trace = provider();
            if (trace.traceparent) |tp| try putValue(params, "traceparent", .{ .string = tp });
            if (trace.tracestate) |ts| try putValue(params, "tracestate", .{ .string = ts });
        }
    }

    fn sessionFromResult(
        self: *CopilotClient,
        result: JsonValue,
        config: SessionConfig,
        resume_session_id: ?[]const u8,
        registration_id: ?[]const u8,
    ) SdkError!*CopilotSession {
        var sid: []const u8 = resume_session_id orelse "";
        var wpath: ?[]const u8 = null;
        if (result == .object) {
            if (result.object.get("sessionId")) |sv| {
                if (sv == .string) sid = sv.string;
            }
            if (result.object.get("workspacePath")) |wp| {
                if (wp == .string) wpath = wp.string;
            }
        }
        if (sid.len == 0) return SdkError.InvalidResponse;

        // Reserve map space first so nothing can fail once the session exists.
        self.sessions.ensureUnusedCapacity(1) catch return SdkError.AllocationFailed;
        self.replaced_sessions.ensureUnusedCapacity(1) catch return SdkError.AllocationFailed;

        // The result lives in the transport's arena, so the session keeps its own copies.
        const owned_sid = self.allocator.dupe(u8, sid) catch return SdkError.AllocationFailed;
        errdefer self.allocator.free(owned_sid);
        var owned_wpath: ?[]const u8 = null;
        if (wpath) |wp| owned_wpath = self.allocator.dupe(u8, wp) catch return SdkError.AllocationFailed;
        errdefer if (owned_wpath) |wp| self.allocator.free(wp);

        const sess = self.allocator.create(CopilotSession) catch return SdkError.AllocationFailed;
        sess.* = CopilotSession.init(self.allocator, owned_sid, owned_wpath, &self.transport.?, self.options.on_get_trace_context);
        registerConfigHandlers(sess, config) catch {
            sess.deinit();
            self.allocator.destroy(sess);
            return SdkError.AllocationFailed;
        };
        sess.owns_strings = true;
        sess.hook_handler = config.on_hook;
        sess.shell_authentication_handler = config.on_shell_authentication;
        sess.memory_store_handler = config.on_memory_store;
        sess.user_input_handler = config.on_user_input;
        sess.permission_handler = config.on_permission_request;
        sess.elicitation_handler = config.on_elicitation_request;
        sess.exit_plan_mode_handler = config.on_exit_plan_mode;
        if (registration_id) |id| sess.github_token_registration_id = id;
        sess.close_hook = .{ .ctx = self, .func = releaseSession };

        if (self.sessions.fetchRemove(owned_sid)) |old| self.replaced_sessions.appendAssumeCapacity(old.value);
        self.sessions.putAssumeCapacity(owned_sid, sess);
        return sess;
    }

    /// Registers the tool handlers (`ToolDefinition.handler`) and slash command handlers of
    /// the session configuration.
    fn registerConfigHandlers(sess: *CopilotSession, config: SessionConfig) !void {
        if (config.tools) |defs| {
            for (defs) |def| {
                if (def.handler) |handler| try sess.registerTool(def, handler);
            }
        }
        if (config.commands) |defs| try sess.registerCommands(defs);
    }

    // -------------------------------------------------------------------
    // Host policy pre-check routing
    // -------------------------------------------------------------------

    /// Routes `hostPolicy.preCheck` for `session_id` to `options`; returns the entry it replaced.
    fn registerHostPolicyPreCheck(self: *CopilotClient, session_id: []const u8, options: types.HostPolicyPreCheckOptions) SdkError!?HostPolicyEntry {
        const gop = self.host_policy_pre_checks.getOrPut(session_id) catch return SdkError.AllocationFailed;
        if (gop.found_existing) {
            const replaced = gop.value_ptr.*;
            gop.value_ptr.* = .{ .options = options };
            return replaced;
        }
        gop.key_ptr.* = self.allocator.dupe(u8, session_id) catch {
            self.host_policy_pre_checks.removeByPtr(gop.key_ptr);
            return SdkError.AllocationFailed;
        };
        gop.value_ptr.* = .{ .options = options };
        return null;
    }

    /// Undoes `registerHostPolicyPreCheck` after a failed create or resume.
    fn restoreHostPolicyPreCheck(self: *CopilotClient, session_id: []const u8, replaced: ?HostPolicyEntry) void {
        if (replaced) |entry| {
            if (self.host_policy_pre_checks.getPtr(session_id)) |value| value.* = entry;
        } else {
            self.removeHostPolicyPreCheck(session_id);
        }
    }

    fn removeHostPolicyPreCheck(self: *CopilotClient, session_id: []const u8) void {
        if (self.host_policy_pre_checks.fetchRemove(session_id)) |kv| self.allocator.free(kv.key);
    }

    // -------------------------------------------------------------------
    // GitHub token providers
    // -------------------------------------------------------------------

    /// Registers a GitHub token provider under a fresh UUID; returns the client-owned ID.
    fn registerTokenProvider(self: *CopilotClient, provider: types.GitHubTokenProvider) SdkError![]const u8 {
        const id = newRegistrationId(self.allocator) catch return SdkError.AllocationFailed;
        self.github_token_providers.put(id, provider) catch {
            self.allocator.free(id);
            return SdkError.AllocationFailed;
        };
        return id;
    }

    fn unregisterTokenProvider(self: *CopilotClient, id: []const u8) void {
        if (self.github_token_providers.fetchRemove(id)) |kv| self.allocator.free(kv.key);
    }

    /// Session close hook: drops the session's GitHub token provider registration and the
    /// host policy pre-check it registered.
    fn releaseSession(ctx: *anyopaque, sess: *CopilotSession) void {
        const self: *CopilotClient = @ptrCast(@alignCast(ctx));
        if (sess.github_token_registration_id) |id| {
            sess.github_token_registration_id = null;
            self.unregisterTokenProvider(id);
        }
        if (self.host_policy_pre_checks.get(sess.session_id)) |entry| {
            if (entry.owner) |owner| {
                if (owner == sess) self.removeHostPolicyPreCheck(sess.session_id);
            }
        }
    }

    // -------------------------------------------------------------------
    // Server-to-client requests and notifications
    // -------------------------------------------------------------------

    /// Answers server requests. Runs while the transport waits for a response
    /// (any request, or `CopilotSession.sendAndWait`).
    fn handleServerRequest(ctx: *anyopaque, arena: Allocator, method: []const u8, params: ?JsonValue) jsonrpc.ServerReply {
        const self: *CopilotClient = @ptrCast(@alignCast(ctx));
        const p: std.json.ObjectMap = blk: {
            if (params) |value| {
                if (value == .object) break :blk value.object;
            }
            break :blk std.json.ObjectMap.init(arena);
        };
        return self.dispatchServerRequest(arena, method, p) catch |err| replyError(@errorName(err));
    }

    fn dispatchServerRequest(self: *CopilotClient, arena: Allocator, method: []const u8, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        if (std.mem.eql(u8, method, "gitHubToken.getToken")) return self.answerGitHubToken(arena, params);
        if (std.mem.eql(u8, method, "shellAuthentication.request")) return self.answerShellAuthentication(arena, params);
        if (std.mem.eql(u8, method, "shellAuthentication.cancel")) {
            // Requests are answered synchronously, so none is pending any more.
            return .{ .result = .{ .object = std.json.ObjectMap.init(arena) } };
        }
        if (std.mem.eql(u8, method, "memoryStore.store")) return self.answerMemoryStore(params);
        if (std.mem.eql(u8, method, "userInput.request")) return self.answerUserInput(arena, params);
        if (std.mem.eql(u8, method, "exitPlanMode.request")) return self.answerExitPlanMode(arena, params);
        if (std.mem.eql(u8, method, "hostPolicy.preCheck")) return self.answerHostPolicyPreCheck(arena, params);
        if (std.mem.eql(u8, method, "hooks.invoke")) return self.answerHook(arena, params);
        if (std.mem.eql(u8, method, "network.resolveProxy")) return self.answerResolveProxy(arena, params);
        if (std.mem.eql(u8, method, "network.authenticateNegotiate")) return self.answerAuthenticateNegotiate(arena, params);
        if (std.mem.eql(u8, method, "network.authenticateBasic")) return self.answerAuthenticateBasic(arena, params);
        return .{ .failure = .{ .code = jsonrpc.METHOD_NOT_FOUND, .message = "Method not found" } };
    }

    /// `gitHubToken.getToken` {registrationId, host, sessionId?, reason} ->
    /// {kind: "token", accessToken, tokenType?, expiresIn} or {kind: "cancelled"}.
    fn answerGitHubToken(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const registration_id = stringField(params, "registrationId") orelse return replyError("Invalid gitHubToken.getToken payload");
        const provider = self.github_token_providers.get(registration_id) orelse return replyError("GitHub token provider is unavailable");
        const outcome = try provider(arena, .{
            .host = stringField(params, "host") orelse "",
            .session_id = stringField(params, "sessionId"),
            .reason = stringField(params, "reason") orelse "initial",
        });

        var reply = std.json.ObjectMap.init(arena);
        switch (outcome) {
            .token => |token| {
                try reply.put("kind", .{ .string = "token" });
                try reply.put("accessToken", .{ .string = token.access_token });
                if (token.token_type) |token_type| try reply.put("tokenType", .{ .string = token_type });
                try reply.put("expiresIn", .{ .integer = token.expires_in });
            },
            .cancelled => try reply.put("kind", .{ .string = "cancelled" }),
        }
        return .{ .result = .{ .object = reply } };
    }

    /// `shellAuthentication.request` -> {action: "accept", value} or {action: "cancel"}.
    /// Without a handler (or when it fails) the request is cancelled. Answers are never logged.
    fn answerShellAuthentication(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse "";
        var response: types.ShellAuthenticationResponse = .cancel;
        if (self.sessions.get(session_id)) |sess| {
            if (sess.shell_authentication_handler) |handler| {
                response = handler(arena, .{
                    .session_id = session_id,
                    .request_id = stringField(params, "requestId") orelse "",
                    .program = stringField(params, "program") orelse "",
                    .prompt = stringField(params, "prompt") orelse "",
                    .input_kind = stringField(params, "inputKind") orelse types.ShellAuthenticationInputKind.secret,
                    .command = stringField(params, "command") orelse "",
                    .cwd = stringField(params, "cwd") orelse "",
                }) catch .cancel;
            }
        }

        var reply = std.json.ObjectMap.init(arena);
        switch (response) {
            .accept => |value| {
                try reply.put("action", .{ .string = "accept" });
                try reply.put("value", .{ .string = value });
            },
            .cancel => try reply.put("action", .{ .string = "cancel" }),
        }
        return .{ .result = .{ .object = reply } };
    }

    /// `memoryStore.store` {sessionId, subject, fact, citations, reason} -> null.
    fn answerMemoryStore(self: *CopilotClient, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse "";
        const sess = self.sessions.get(session_id) orelse return replyError("Memory store owner is unavailable");
        const handler = sess.memory_store_handler orelse return replyError("Memory store owner is unavailable");
        try handler(.{
            .session_id = session_id,
            .subject = stringField(params, "subject") orelse "",
            .fact = stringField(params, "fact") orelse "",
            .citations = stringField(params, "citations") orelse "",
            .reason = stringField(params, "reason") orelse "",
        });
        return .{ .result = .null };
    }

    /// `userInput.request` {sessionId, question, choices?, allowFreeform?, requestId?,
    /// imageAttachmentConstraints?, _meta?} -> {answer, wasFreeform, attachments?}.
    /// Attachments are sent only when the handler sets them.
    fn answerUserInput(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse return replyError("Invalid user input request payload");
        const sess = self.sessions.get(session_id) orelse return replyError("Session not found");
        const handler = sess.user_input_handler orelse return replyError("No user input handler registered");

        var request = types.UserInputRequest{
            .question = stringField(params, "question") orelse "",
            .request_id = stringField(params, "requestId"),
        };
        if (params.get("choices")) |choices| {
            if (choices == .array) {
                var options = std.ArrayList([]const u8).init(arena);
                for (choices.array.items) |choice| {
                    if (choice == .string) try options.append(choice.string);
                }
                request.options = options.items;
            }
        }
        if (params.get("allowFreeform")) |v| {
            if (v == .bool) request.allow_freeform = v.bool;
        }
        if (params.get("imageAttachmentConstraints")) |v| {
            request.image_attachment_constraints = try types.UserInputImageAttachmentConstraints.fromJson(arena, v);
        }
        if (params.get("_meta")) |v| {
            if (v == .object) request.meta = v;
        }

        const response = try handler(request, session_id);
        return .{ .result = try response.toJson(arena) };
    }

    /// `exitPlanMode.request` {sessionId, summary, planContent?, actions, recommendedAction}
    /// -> {approved, selectedAction?, feedback?}. Approves when the session has no handler.
    fn answerExitPlanMode(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse return replyError("Invalid exit plan mode request payload");
        const sess = self.sessions.get(session_id) orelse return replyError("Session not found");

        var request = types.ExitPlanModeRequest{
            .session_id = session_id,
            .summary = stringField(params, "summary") orelse "",
            .plan_content = stringField(params, "planContent"),
            .recommended_action = stringField(params, "recommendedAction") orelse "",
        };
        if (params.get("actions")) |actions| {
            if (actions == .array) {
                var list = std.ArrayList([]const u8).init(arena);
                for (actions.array.items) |action| {
                    if (action == .string) try list.append(action.string);
                }
                request.actions = list.items;
            }
        }

        const response = try sess.handleExitPlanMode(request);
        var reply = std.json.ObjectMap.init(arena);
        try reply.put("approved", .{ .bool = response.approved });
        if (response.selected_action) |v| try reply.put("selectedAction", .{ .string = v });
        if (response.feedback) |v| try reply.put("feedback", .{ .string = v });
        return .{ .result = .{ .object = reply } };
    }

    /// Experimental `hostPolicy.preCheck` {sessionId, requestId, permissionRequest,
    /// promptRequest, agentMode?, policyRevision} -> {decision, policyRevision}. Routed by
    /// session ID; without a registered pre-check the request fails with -32600.
    fn answerHostPolicyPreCheck(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse "";
        const entry = self.host_policy_pre_checks.get(session_id) orelse
            return .{ .failure = .{ .code = INVALID_REQUEST, .message = "Host policy pre-check owner is unavailable" } };
        const policy_revision: i64 = if (params.get("policyRevision")) |v| switch (v) {
            .integer => |i| i,
            .float => |f| @intFromFloat(f),
            else => 0,
        } else 0;
        const result = try entry.options.on_request(.{
            .session_id = session_id,
            .request_id = stringField(params, "requestId") orelse "",
            .permission_request = params.get("permissionRequest") orelse .null,
            .prompt_request = params.get("promptRequest") orelse .null,
            .agent_mode = stringField(params, "agentMode"),
            .policy_revision = policy_revision,
        });
        var reply = std.json.ObjectMap.init(arena);
        try reply.put("decision", .{ .string = @tagName(result.decision) });
        try reply.put("policyRevision", .{ .integer = result.policy_revision });
        return .{ .result = .{ .object = reply } };
    }

    /// `hooks.invoke` {sessionId, hookType, input} -> {output?}, including the
    /// `subagentStart` and `subagentStop` hooks.
    fn answerHook(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        const session_id = stringField(params, "sessionId") orelse return replyError("Invalid hooks invoke payload");
        const hook_type = stringField(params, "hookType") orelse return replyError("Invalid hooks invoke payload");
        const sess = self.sessions.get(session_id) orelse return replyError("Session not found");

        var reply = std.json.ObjectMap.init(arena);
        if (sess.hook_handler) |handler| {
            if (try handler(arena, hook_type, params.get("input") orelse .null, session_id)) |output| {
                try reply.put("output", output);
            }
        }
        return .{ .result = .{ .object = reply } };
    }

    /// `network.resolveProxy` {url} -> {proxy?}.
    fn answerResolveProxy(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        var reply = std.json.ObjectMap.init(arena);
        const network = self.options.network orelse types.NetworkOptions{};
        if (network.resolve_proxy) |resolve| {
            if (try resolve(arena, stringField(params, "url") orelse "")) |proxy| {
                try reply.put("proxy", .{ .string = proxy });
            }
        }
        return .{ .result = .{ .object = reply } };
    }

    /// `network.authenticateNegotiate` {spn} -> {token?}.
    fn answerAuthenticateNegotiate(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        var reply = std.json.ObjectMap.init(arena);
        const network = self.options.network orelse types.NetworkOptions{};
        if (network.authenticate_negotiate) |authenticate| {
            if (try authenticate(arena, stringField(params, "spn") orelse "")) |token| {
                try reply.put("token", .{ .string = token });
            }
        }
        return .{ .result = .{ .object = reply } };
    }

    /// `network.authenticateBasic` {proxy, realm?, previousRejected} -> {username?, password?}.
    fn answerAuthenticateBasic(self: *CopilotClient, arena: Allocator, params: std.json.ObjectMap) anyerror!jsonrpc.ServerReply {
        var reply = std.json.ObjectMap.init(arena);
        const network = self.options.network orelse types.NetworkOptions{};
        if (network.authenticate_basic) |authenticate| {
            var request = types.NetworkBasicAuthRequest{
                .proxy = stringField(params, "proxy") orelse "",
                .realm = stringField(params, "realm"),
            };
            if (params.get("previousRejected")) |v| {
                if (v == .bool) request.previous_rejected = v.bool;
            }
            const credentials = try authenticate(arena, request);
            if (credentials.username) |username| {
                try reply.put("username", .{ .string = username });
                if (credentials.password) |password| try reply.put("password", .{ .string = password });
            }
        }
        return .{ .result = .{ .object = reply } };
    }

    /// Routes `session.event` notifications to the owning session.
    fn handleNotification(ctx: *anyopaque, method: []const u8, params: ?JsonValue) void {
        const self: *CopilotClient = @ptrCast(@alignCast(ctx));
        if (!std.mem.eql(u8, method, "session.event")) return;
        const p = params orelse return;
        if (p != .object) return;
        const session_id = stringField(p.object, "sessionId") orelse return;
        const event_value = p.object.get("event") orelse return;
        if (event_value != .object) return;
        const sess = self.sessions.get(session_id) orelse return;

        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        const event = sessionEventFromJson(arena.allocator(), session_id, event_value);
        sess.emitEvent(event);

        // Protocol 4 sends tool calls, permission prompts, elicitations and slash commands as
        // broadcast events; the owning session answers them with session RPCs. Listeners may
        // have removed the session, so look it up again.
        const owner = self.sessions.get(session_id) orelse return;
        const data = event_value.object.get("data") orelse .null;
        const a = arena.allocator();
        if (std.mem.eql(u8, event.event_type, "external_tool.requested")) {
            owner.handleExternalToolRequest(a, data);
        } else if (std.mem.eql(u8, event.event_type, "external_tool.completed")) {
            owner.handleExternalToolCompleted(data);
        } else if (std.mem.eql(u8, event.event_type, "permission.requested")) {
            owner.handlePermissionRequested(a, data);
        } else if (std.mem.eql(u8, event.event_type, "elicitation.requested")) {
            owner.handleElicitationRequested(a, data);
        } else if (std.mem.eql(u8, event.event_type, "command.execute")) {
            owner.handleCommandExecute(a, data);
        }
    }
};

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/// JSON-RPC "internal error" code used when a client callback fails.
const INTERNAL_ERROR: i64 = -32603;

/// JSON-RPC "invalid request" code (`hostPolicy.preCheck` without an owner).
const INVALID_REQUEST: i64 = -32600;

fn replyError(message: []const u8) jsonrpc.ServerReply {
    return .{ .failure = .{ .code = INTERNAL_ERROR, .message = message } };
}

fn stringField(obj: std.json.ObjectMap, key: []const u8) ?[]const u8 {
    const value = obj.get(key) orelse return null;
    return if (value == .string) value.string else null;
}

fn putValue(obj: *std.json.ObjectMap, key: []const u8, value: JsonValue) SdkError!void {
    obj.put(key, value) catch return SdkError.AllocationFailed;
}

fn putNonEmpty(obj: *std.json.ObjectMap, key: []const u8, value: ?[]const u8) SdkError!void {
    const v = value orelse return;
    if (v.len > 0) try putValue(obj, key, .{ .string = v });
}

/// Parses an option supplied as a JSON string (for example `mcp_servers_json`).
fn parseJsonOption(a: Allocator, text: []const u8) SdkError!JsonValue {
    return std.json.parseFromSliceLeaky(JsonValue, a, text, .{}) catch |err| switch (err) {
        error.OutOfMemory => SdkError.AllocationFailed,
        else => SdkError.InvalidConfig,
    };
}

fn stringArray(a: Allocator, items: []const []const u8) SdkError!JsonValue {
    var arr = std.json.Array.initCapacity(a, items.len) catch return SdkError.AllocationFailed;
    for (items) |item| arr.appendAssumeCapacity(.{ .string = item });
    return .{ .array = arr };
}

/// Tool definitions sent as `tools.definitions`, including the `idempotent` flag and
/// `hasHandler: true` for definitions with a handler.
fn toolDefinitionsJson(a: Allocator, defs: []const types.ToolDefinition) SdkError!JsonValue {
    var arr = std.json.Array.init(a);
    for (defs) |def| {
        var obj = std.json.ObjectMap.init(a);
        try putValue(&obj, "name", .{ .string = def.name });
        if (def.description) |d| try putValue(&obj, "description", .{ .string = d });
        if (def.parameters_json) |text| try putValue(&obj, "parameters", try parseJsonOption(a, text));
        if (def.idempotent) |v| try putValue(&obj, "idempotent", .{ .bool = v });
        if (def.handler != null) try putValue(&obj, "hasHandler", .{ .bool = true });
        arr.append(.{ .object = obj }) catch return SdkError.AllocationFailed;
    }
    return .{ .array = arr };
}

/// Slash commands sent as `interaction.commands` (`{name, description}`).
fn commandsJson(a: Allocator, defs: []const types.CommandDefinition) SdkError!JsonValue {
    var arr = std.json.Array.init(a);
    for (defs) |def| {
        var obj = std.json.ObjectMap.init(a);
        try putValue(&obj, "name", .{ .string = def.name });
        try putValue(&obj, "description", .{ .string = def.description orelse "" });
        arr.append(.{ .object = obj }) catch return SdkError.AllocationFailed;
    }
    return .{ .array = arr };
}

/// MCP servers (`mcp.servers`): `mcp_servers_json` plus the typed `mcp_servers`; null when
/// neither is set.
fn mcpServersJson(a: Allocator, config: SessionConfig) SdkError!?JsonValue {
    var servers: JsonValue = if (config.mcp_servers_json) |text|
        try parseJsonOption(a, text)
    else if (config.mcp_servers != null)
        .{ .object = std.json.ObjectMap.init(a) }
    else
        return null;
    const typed = config.mcp_servers orelse return servers;
    if (servers != .object) return SdkError.InvalidConfig;
    for (typed) |server| {
        var obj = std.json.ObjectMap.init(a);
        switch (server.config) {
            .local => |local| {
                try putValue(&obj, "type", .{ .string = "local" });
                try putValue(&obj, "command", .{ .string = local.command });
                try putValue(&obj, "args", try stringArray(a, local.args));
                if (local.env_json) |text| try putValue(&obj, "env", try parseJsonOption(a, text));
                if (local.working_directory) |v| try putValue(&obj, "cwd", .{ .string = v });
                if (local.tools) |v| try putValue(&obj, "tools", try stringArray(a, v));
                if (local.timeout_ms) |v| try putValue(&obj, "timeout", .{ .integer = v });
                if (local.defer_tools) |v| try putValue(&obj, "deferTools", .{ .string = @tagName(v) });
            },
            .remote => |remote| {
                try putValue(&obj, "type", .{ .string = remote.transport });
                try putValue(&obj, "url", .{ .string = remote.url });
                if (remote.headers_json) |text| try putValue(&obj, "headers", try parseJsonOption(a, text));
                if (remote.tools) |v| try putValue(&obj, "tools", try stringArray(a, v));
                if (remote.timeout_ms) |v| try putValue(&obj, "timeout", .{ .integer = v });
                if (remote.defer_tools) |v| try putValue(&obj, "deferTools", .{ .string = @tagName(v) });
            },
        }
        try putValue(&servers.object, server.name, .{ .object = obj });
    }
    return servers;
}

/// The legacy single provider; `session_params` translates it to a named provider.
fn legacyProviderJson(a: Allocator, p: types.ProviderConfig) SdkError!JsonValue {
    var obj = std.json.ObjectMap.init(a);
    try putValue(&obj, "type", .{ .string = p.type_name });
    if (p.base_url) |v| try putValue(&obj, "baseUrl", .{ .string = v });
    if (p.api_key) |v| try putValue(&obj, "apiKey", .{ .string = v });
    if (p.api_key_command) |v| try putValue(&obj, "apiKeyCommand", .{ .string = v });
    if (p.bearer_token) |v| try putValue(&obj, "bearerToken", .{ .string = v });
    if (p.wire_api) |v| try putValue(&obj, "wireApi", .{ .string = v });
    return .{ .object = obj };
}

fn namedProvidersJson(a: Allocator, list: []const types.NamedProviderConfig) SdkError!JsonValue {
    var arr = std.json.Array.init(a);
    for (list) |p| {
        var obj = std.json.ObjectMap.init(a);
        try putValue(&obj, "name", .{ .string = p.name });
        if (p.type_name) |v| try putValue(&obj, "type", .{ .string = v });
        try putValue(&obj, "baseUrl", .{ .string = p.base_url });
        if (p.api_key) |v| try putValue(&obj, "apiKey", .{ .string = v });
        if (p.api_key_command) |v| try putValue(&obj, "apiKeyCommand", .{ .string = v });
        if (p.bearer_token) |v| try putValue(&obj, "bearerToken", .{ .string = v });
        if (p.wire_api) |v| try putValue(&obj, "wireApi", .{ .string = v });
        if (p.transport) |v| try putValue(&obj, "transport", .{ .string = v });
        if (p.azure_api_version) |v| {
            var azure = std.json.ObjectMap.init(a);
            try putValue(&azure, "apiVersion", .{ .string = v });
            try putValue(&obj, "azure", .{ .object = azure });
        }
        if (p.headers_json) |text| try putValue(&obj, "headers", try parseJsonOption(a, text));
        if (p.model_provider) |v| try putValue(&obj, "modelProvider", .{ .string = v });
        arr.append(.{ .object = obj }) catch return SdkError.AllocationFailed;
    }
    return .{ .array = arr };
}

fn providerModelsJson(a: Allocator, list: []const types.ProviderModelConfig) SdkError!JsonValue {
    var arr = std.json.Array.init(a);
    for (list) |m| {
        var obj = std.json.ObjectMap.init(a);
        try putValue(&obj, "provider", .{ .string = m.provider });
        try putValue(&obj, "id", .{ .string = m.id });
        if (m.model_id) |v| try putValue(&obj, "modelId", .{ .string = v });
        if (m.wire_model) |v| try putValue(&obj, "wireModel", .{ .string = v });
        if (m.name) |v| try putValue(&obj, "name", .{ .string = v });
        if (m.max_prompt_tokens) |v| try putValue(&obj, "maxPromptTokens", .{ .integer = v });
        if (m.max_context_window_tokens) |v| try putValue(&obj, "maxContextWindowTokens", .{ .integer = v });
        if (m.max_output_tokens) |v| try putValue(&obj, "maxOutputTokens", .{ .integer = v });
        if (m.capabilities_json) |text| try putValue(&obj, "capabilities", try parseJsonOption(a, text));
        arr.append(.{ .object = obj }) catch return SdkError.AllocationFailed;
    }
    return .{ .array = arr };
}

fn sandboxConfigJson(a: Allocator, sc: types.SandboxConfig) SdkError!JsonValue {
    var obj = std.json.ObjectMap.init(a);
    try putValue(&obj, "enabled", .{ .bool = sc.enabled });
    if (sc.user_policy_json) |text| try putValue(&obj, "userPolicy", try parseJsonOption(a, text));
    if (sc.add_current_working_directory) |v| try putValue(&obj, "addCurrentWorkingDirectory", .{ .bool = v });
    if (sc.sandbox_mcp_servers) |v| try putValue(&obj, "sandboxMcpServers", .{ .bool = v });
    if (sc.sandbox_lsp_servers) |v| try putValue(&obj, "sandboxLspServers", .{ .bool = v });
    if (sc.sandbox_extensions) |v| try putValue(&obj, "sandboxExtensions", .{ .bool = v });
    if (sc.allow_bypass) |v| try putValue(&obj, "allowBypass", .{ .bool = v });
    return .{ .object = obj };
}

/// Copilot API options (`github.capi`): `capi.enabled`, the Auto routing tier, and
/// the WebSocket Responses transport switch.
fn capiJson(a: Allocator, config: SessionConfig) SdkError!?JsonValue {
    var obj = std.json.ObjectMap.init(a);
    if (config.capi) |capi| {
        if (capi.enabled) |enabled| try putValue(&obj, "enabled", .{ .bool = enabled });
    }
    if (config.auto_tier) |tier| try putValue(&obj, "autoTier", .{ .string = tier });
    if (config.enable_web_socket_responses) |ws| try putValue(&obj, "enableWebSocketResponses", .{ .bool = ws });
    if (obj.count() == 0) return null;
    return .{ .object = obj };
}

/// Model capabilities override, with `max_output_tokens` merged into
/// `limits.max_output_tokens` (snake_case inside capabilities).
fn modelCapabilitiesJson(a: Allocator, config: SessionConfig) SdkError!?JsonValue {
    var caps: JsonValue = if (config.model_capabilities_json) |text|
        try parseJsonOption(a, text)
    else if (config.max_output_tokens != null)
        .{ .object = std.json.ObjectMap.init(a) }
    else
        return null;
    if (config.max_output_tokens) |max_tokens| {
        if (caps != .object) return SdkError.InvalidConfig;
        const limits = session_params.childObject(a, &caps.object, "limits") catch return SdkError.AllocationFailed;
        try putValue(limits, "max_output_tokens", .{ .integer = max_tokens });
    }
    return caps;
}

/// Lifecycle RPCs that still answer `{success: false}` instead of a JSON-RPC error.
fn expectSuccess(result: JsonValue) SdkError!void {
    if (result != .object) return;
    const success = result.object.get("success") orelse return;
    if (success == .bool and !success.bool) return SdkError.RequestFailed;
}

/// Random RFC 4122 version 4 UUID string (caller frees).
fn newRegistrationId(allocator: Allocator) ![]u8 {
    var bytes: [16]u8 = undefined;
    std.crypto.random.bytes(&bytes);
    bytes[6] = (bytes[6] & 0x0f) | 0x40;
    bytes[8] = (bytes[8] & 0x3f) | 0x80;
    const hex = std.fmt.bytesToHex(bytes, .lower);
    return std.fmt.allocPrint(allocator, "{s}-{s}-{s}-{s}-{s}", .{ hex[0..8], hex[8..12], hex[12..16], hex[16..20], hex[20..32] });
}

/// Builds a `SessionEvent` from a `session.event` notification's `event` object.
/// Strings reference `value`; `raw_json` is allocated from `a`.
fn sessionEventFromJson(a: Allocator, session_id: []const u8, value: JsonValue) SessionEvent {
    const obj = value.object;
    var event = SessionEvent{
        .id = stringField(obj, "id") orelse "",
        .timestamp = stringField(obj, "timestamp") orelse "",
        .parent_id = stringField(obj, "parentId"),
        .agent_id = stringField(obj, "agentId"),
        .session_id = session_id,
        .event_type = stringField(obj, "type") orelse "unknown",
        .raw_json = std.json.stringifyAlloc(a, value, .{}) catch null,
        .occurred_at = stringField(obj, "occurredAt"),
    };
    if (obj.get("ephemeral")) |v| {
        if (v == .bool) event.ephemeral = v.bool;
    }
    if (obj.get("data")) |data| {
        if (data == .object) {
            event.content = stringField(data.object, "content");
            event.delta_content = stringField(data.object, "deltaContent");
        }
        if (event.isShellOutput()) event.shell_output = types.ToolShellOutputData.fromJson(data);
        if (std.mem.eql(u8, event.event_type, types.EVENT_TOOL_EXECUTION_PROGRESS)) {
            event.tool_progress = types.ToolExecutionProgressData.fromJson(data);
        }
    }
    return event;
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

test "CopilotClient init and deinit" {
    const allocator = std.testing.allocator;
    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    try std.testing.expectEqual(ConnectionState.disconnected, client.getState());
}

test "CopilotClient default options" {
    const allocator = std.testing.allocator;
    var client = CopilotClient.init(allocator, .{
        .cli_path = "/usr/bin/copilot-cli",
    });
    defer client.deinit();
    try std.testing.expect(client.options.use_stdio);
    try std.testing.expect(client.options.auto_start);
}

test "CopilotClient lifecycle callback fires on state change" {
    const allocator = std.testing.allocator;

    const S = struct {
        var last_state: ConnectionState = .disconnected;
        fn handler(state: ConnectionState) void {
            last_state = state;
        }
    };

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();

    client.onLifecycle(S.handler);
    client.setState(.connecting);
    try std.testing.expectEqual(ConnectionState.connecting, S.last_state);
}

test "CopilotClient getState returns current state" {
    const allocator = std.testing.allocator;
    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    try std.testing.expectEqual(ConnectionState.disconnected, client.getState());
}

test "CopilotClient operations fail when not connected" {
    const allocator = std.testing.allocator;
    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();

    const result = client.createSession(.{});
    try std.testing.expectError(SdkError.NotConnected, result);
}

fn testTokenProvider(_: Allocator, args: types.GitHubTokenProviderArgs) anyerror!types.GitHubTokenResult {
    if (!std.mem.eql(u8, args.reason, "refresh")) return .cancelled;
    return .{ .token = .{ .access_token = "gho_test", .expires_in = 60 } };
}

fn testMemoryStore(_: types.StoredMemory) anyerror!void {}

fn testUserInput(_: types.UserInputRequest, _: []const u8) anyerror!types.UserInputResponse {
    return .{ .answer = "ok" };
}

/// Frames a JSON-RPC message the way the CLI sends it.
fn framed(comptime body: []const u8) []const u8 {
    return std.fmt.comptimePrint("Content-Length: {d}\r\n\r\n{s}", .{ body.len, body });
}

/// Parses the bodies of the framed messages a test transport wrote.
fn writtenMessages(a: Allocator, written: []const u8) ![]JsonValue {
    var messages = std.ArrayList(JsonValue).init(a);
    var rest = written;
    while (std.mem.indexOf(u8, rest, "\r\n\r\n")) |separator| {
        const header = rest[0..separator];
        const length = try std.fmt.parseInt(usize, std.mem.trim(u8, header["Content-Length:".len..], " "), 10);
        const body = rest[separator + 4 .. separator + 4 + length];
        try messages.append(try std.json.parseFromSliceLeaky(JsonValue, a, body, .{}));
        rest = rest[separator + 4 + length ..];
    }
    return messages.items;
}

fn jsonPath(value: JsonValue, path: []const []const u8) ?JsonValue {
    var current = value;
    for (path) |key| {
        if (current != .object) return null;
        current = current.object.get(key) orelse return null;
    }
    return current;
}

test "CopilotClient validates empty mode and token options" {
    var client = CopilotClient.init(std.testing.allocator, .{ .mode = .empty });
    defer client.deinit();

    try std.testing.expect(client.sessionConfigError(.{}) != null);
    try std.testing.expect(client.sessionConfigError(.{ .available_tools = &.{"view"} }) == null);
    try std.testing.expect(client.sessionConfigError(.{
        .available_tools = &.{"view"},
        .github_token = "gho_static",
        .github_token_provider = testTokenProvider,
    }) != null);
}

test "createSession and resumeSession send grouped protocol 4 payloads" {
    const allocator = std.testing.allocator;
    const responses = comptime framed("{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"sessionId\":\"s1\"}}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"success\":true}}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"sessionId\":\"s1\"}}");
    var input = std.io.fixedBufferStream(responses);
    const input_reader = input.reader();
    var output = std.ArrayList(u8).init(allocator);
    defer output.deinit();
    const output_writer = output.writer();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    client.state = .connected;

    const created = try client.createSession(.{
        .model = "gpt-5",
        .tools = &.{.{ .name = "lookup", .idempotent = true }},
        .trust_working_directory = types.TrustWorkingDirectory.session,
        .auto_tier = types.AutoTier.fast,
        .github_token_provider = testTokenProvider,
        .on_memory_store = testMemoryStore,
        .on_user_input = testUserInput,
        .max_output_tokens = 1000,
    });
    try std.testing.expectEqual(@as(u32, 1), client.github_token_providers.count());
    try created.detach();
    try std.testing.expectEqual(@as(u32, 0), client.github_token_providers.count());

    const resumed = try client.resumeSession("s1", .{
        .streaming = false,
        .suppress_resume_event = true,
        .trust_working_directory = types.TrustWorkingDirectory.session,
        .clear_default_provider = true,
    });
    try std.testing.expectEqualStrings("s1", resumed.getId());

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const messages = try writtenMessages(arena.allocator(), output.items);
    try std.testing.expectEqual(@as(usize, 3), messages.len);

    try std.testing.expectEqualStrings("session.create", messages[0].object.get("method").?.string);
    const create = messages[0].object.get("params").?;
    try std.testing.expect(create.object.get("streaming") == null);
    try std.testing.expect(jsonPath(create, &.{ "events", "streaming" }).?.bool);
    const definitions = jsonPath(create, &.{ "tools", "definitions" }).?.array.items;
    try std.testing.expect(definitions[0].object.get("idempotent").?.bool);
    try std.testing.expectEqualStrings("session", jsonPath(create, &.{ "filesystem", "trustWorkingDirectory" }).?.string);
    try std.testing.expectEqualStrings("fast", jsonPath(create, &.{ "github", "capi", "autoTier" }).?.string);
    try std.testing.expect(jsonPath(create, &.{ "github", "tokenProviderRegistrationId" }).? == .string);
    try std.testing.expect(jsonPath(create, &.{ "state", "hasMemoryStore" }).?.bool);
    try std.testing.expect(jsonPath(create, &.{ "interaction", "requestUserInput" }).?.bool);
    try std.testing.expectEqual(@as(i64, 1000), jsonPath(create, &.{ "inference", "capabilities", "limits", "max_output_tokens" }).?.integer);

    try std.testing.expectEqualStrings("session.detach", messages[1].object.get("method").?.string);

    try std.testing.expectEqualStrings("session.resume", messages[2].object.get("method").?.string);
    const resume_params = messages[2].object.get("params").?;
    try std.testing.expectEqualStrings("s1", resume_params.object.get("sessionId").?.string);
    try std.testing.expect(!jsonPath(resume_params, &.{ "events", "streaming" }).?.bool);
    try std.testing.expect(resume_params.object.get("suppressResumeEvent").?.bool);
    try std.testing.expect(jsonPath(resume_params, &.{ "inference", "defaultProvider" }).? == .null);
    try std.testing.expect(resume_params.object.get("filesystem") == null);
}

test "handleServerRequest answers token, shell authentication, and network requests" {
    const allocator = std.testing.allocator;
    const S = struct {
        fn shell(_: Allocator, request: types.ShellAuthenticationRequest) anyerror!types.ShellAuthenticationResponse {
            if (std.mem.eql(u8, request.input_kind, types.ShellAuthenticationInputKind.confirm)) return .{ .accept = "yes" };
            return .cancel;
        }
        fn proxy(_: Allocator, url: []const u8) anyerror!?[]const u8 {
            return if (std.mem.startsWith(u8, url, "https://")) "PROXY proxy.example:8080" else null;
        }
    };

    var input_buf: [1]u8 = undefined;
    var input = std.io.fixedBufferStream(&input_buf);
    const input_reader = input.reader();
    var output_buf: [1]u8 = undefined;
    var output = std.io.fixedBufferStream(&output_buf);
    const output_writer = output.writer();
    var transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    defer transport.deinit();

    var client = CopilotClient.init(allocator, .{ .network = .{ .resolve_proxy = S.proxy } });
    defer client.deinit();
    const registration_id = try client.registerTokenProvider(testTokenProvider);

    var session = CopilotSession.init(allocator, "s1", null, &transport, null);
    defer session.deinit();
    session.shell_authentication_handler = S.shell;
    try client.sessions.put("s1", &session);
    defer _ = client.sessions.remove("s1");

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const token_params = try std.fmt.allocPrint(a, "{{\"registrationId\":\"{s}\",\"host\":\"github.com\",\"reason\":\"refresh\"}}", .{registration_id});
    const token = CopilotClient.handleServerRequest(&client, a, "gitHubToken.getToken", try std.json.parseFromSliceLeaky(JsonValue, a, token_params, .{}));
    try std.testing.expectEqualStrings("token", token.result.object.get("kind").?.string);
    try std.testing.expectEqualStrings("gho_test", token.result.object.get("accessToken").?.string);
    try std.testing.expectEqual(@as(i64, 60), token.result.object.get("expiresIn").?.integer);

    const shell = CopilotClient.handleServerRequest(&client, a, "shellAuthentication.request", try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"sessionId":"s1","requestId":"r1","program":"sudo","prompt":"Continue?","inputKind":"confirm","command":"sudo ls","cwd":"/"}
    , .{}));
    try std.testing.expectEqualStrings("accept", shell.result.object.get("action").?.string);
    try std.testing.expectEqualStrings("yes", shell.result.object.get("value").?.string);

    const proxy = CopilotClient.handleServerRequest(&client, a, "network.resolveProxy", try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"url":"https://github.com"}
    , .{}));
    try std.testing.expectEqualStrings("PROXY proxy.example:8080", proxy.result.object.get("proxy").?.string);

    const unknown = CopilotClient.handleServerRequest(&client, a, "bogus.method", null);
    try std.testing.expectEqual(jsonrpc.METHOD_NOT_FOUND, unknown.failure.code);
}

test "session.event notifications carry tool.shell_output data" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const value = try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"id":"e1","timestamp":"t","type":"tool.shell_output","ephemeral":true,"data":{"toolCallId":"c1","text":"hi\n","sequence":3,"stream":"stderr"}}
    , .{});
    const event = sessionEventFromJson(a, "s1", value);
    try std.testing.expect(event.isShellOutput());
    try std.testing.expect(event.ephemeral);
    const data = event.shell_output.?;
    try std.testing.expectEqualStrings("c1", data.tool_call_id);
    try std.testing.expectEqualStrings("hi\n", data.text);
    try std.testing.expectEqual(@as(i64, 3), data.sequence);
    try std.testing.expectEqualStrings("stderr", data.stream.?);
}

test "MCP secret store and extension approval requests send camelCase params" {
    const allocator = std.testing.allocator;
    const responses = comptime framed("{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"usedKeychain\":true}}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":null}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"approvals\":[{\"extensionName\":\"plugin:p:e\",\"pluginName\":\"p\",\"capabilities\":[\"network\",\"fs\"],\"grantedAt\":\"2026-11-24T00:00:00Z\",\"installationKey\":\"k1\"}]}}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":4,\"result\":{\"revoked\":true}}");
    var input = std.io.fixedBufferStream(responses);
    const input_reader = input.reader();
    var output = std.ArrayList(u8).init(allocator);
    defer output.deinit();
    const output_writer = output.writer();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    client.state = .connected;

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const saved = try client.mcpSecretsSave("my-token", "test-value", "/cfg");
    try std.testing.expect(saved.used_keychain);
    try client.mcpSecretsDeleteServer("my-server", null);
    const listed = try client.extensionApprovalsList(a, "s1");
    try std.testing.expectEqual(@as(usize, 1), listed.approvals.len);
    const approval = listed.approvals[0];
    try std.testing.expectEqualStrings("fs", approval.capabilities[1]);
    try std.testing.expect(approval.installation_label == null);
    // The approval is copied into the arena, so it outlives the next request.
    const revoked = try client.extensionApprovalsRevoke(approval.extension_name, approval.installation_key, null);
    try std.testing.expect(revoked.revoked);

    const messages = try writtenMessages(a, output.items);
    try std.testing.expectEqual(@as(usize, 4), messages.len);
    try std.testing.expectEqualStrings("mcp.secrets.save", messages[0].object.get("method").?.string);
    const save_params = messages[0].object.get("params").?.object;
    try std.testing.expectEqualStrings("my-token", save_params.get("secretId").?.string);
    try std.testing.expectEqualStrings("test-value", save_params.get("value").?.string);
    try std.testing.expectEqualStrings("/cfg", save_params.get("configDir").?.string);
    try std.testing.expectEqualStrings("mcp.secrets.deleteServer", messages[1].object.get("method").?.string);
    const delete_params = messages[1].object.get("params").?.object;
    try std.testing.expectEqualStrings("my-server", delete_params.get("serverName").?.string);
    try std.testing.expect(delete_params.get("configDir") == null);
    try std.testing.expectEqualStrings("permissions.extensionApprovals.list", messages[2].object.get("method").?.string);
    try std.testing.expectEqualStrings("s1", messages[2].object.get("params").?.object.get("sessionId").?.string);
    try std.testing.expectEqualStrings("permissions.extensionApprovals.revoke", messages[3].object.get("method").?.string);
    const revoke_params = messages[3].object.get("params").?.object;
    try std.testing.expectEqualStrings("plugin:p:e", revoke_params.get("extensionName").?.string);
    try std.testing.expectEqualStrings("k1", revoke_params.get("installationKey").?.string);
    try std.testing.expect(revoke_params.get("sessionId") == null);
}

test "userInput.request passes image constraints through and sends attachments only when set" {
    const allocator = std.testing.allocator;
    const S = struct {
        fn answer(request: types.UserInputRequest, _: []const u8) anyerror!types.UserInputResponse {
            const constraints = request.image_attachment_constraints orelse return .{ .answer = "typed answer" };
            try std.testing.expectEqualStrings("image/png", constraints.allowed_mime_types[0]);
            try std.testing.expectEqual(@as(i64, 1048576), constraints.max_bytes_per_image);
            try std.testing.expectEqual(@as(i64, 2), constraints.max_count);
            try std.testing.expectEqualStrings("ui-1", request.request_id.?);
            try std.testing.expect(request.meta.? == .object);
            return .{ .answer = "", .attachments = &.{.{ .data = "aGVsbG8=", .mime_type = "image/png", .display_name = "shot.png" }} };
        }
    };

    var input_buf: [1]u8 = undefined;
    var input = std.io.fixedBufferStream(&input_buf);
    const input_reader = input.reader();
    var output_buf: [1]u8 = undefined;
    var output = std.io.fixedBufferStream(&output_buf);
    const output_writer = output.writer();
    var transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    defer transport.deinit();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();

    var session = CopilotSession.init(allocator, "s1", null, &transport, null);
    defer session.deinit();
    session.registerUserInputHandler(S.answer);
    try client.sessions.put("s1", &session);
    defer _ = client.sessions.remove("s1");

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const with_images = CopilotClient.handleServerRequest(&client, a, "userInput.request", try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"sessionId":"s1","question":"Attach a screenshot?","requestId":"ui-1","imageAttachmentConstraints":{"allowedMimeTypes":["image/png"],"maxBytesPerImage":1048576,"maxCount":2},"_meta":{"ext":{"a":1}}}
    , .{}));
    const reply = with_images.result.object;
    try std.testing.expectEqualStrings("", reply.get("answer").?.string);
    try std.testing.expect(reply.get("wasFreeform").?.bool);
    const image = reply.get("attachments").?.array.items[0].object;
    try std.testing.expectEqualStrings("image", image.get("type").?.string);
    try std.testing.expectEqualStrings("aGVsbG8=", image.get("data").?.string);
    try std.testing.expectEqualStrings("image/png", image.get("mimeType").?.string);
    try std.testing.expectEqualStrings("shot.png", image.get("displayName").?.string);
    try std.testing.expect(image.get("description") == null);

    const plain = CopilotClient.handleServerRequest(&client, a, "userInput.request", try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"sessionId":"s1","question":"Continue?","choices":["yes","no"]}
    , .{}));
    try std.testing.expectEqualStrings("typed answer", plain.result.object.get("answer").?.string);
    try std.testing.expect(plain.result.object.get("attachments") == null);
}

// ---------------------------------------------------------------------------
// Protocol 4 event dispatch and v3.2 tests
// ---------------------------------------------------------------------------

/// A `session.event` notification for session s1, framed like the CLI sends it.
fn sessionEventFrame(comptime event_type: []const u8, comptime data: []const u8) []const u8 {
    return framed("{\"jsonrpc\":\"2.0\",\"method\":\"session.event\",\"params\":{\"sessionId\":\"s1\",\"event\":{\"type\":\"" ++ event_type ++ "\",\"data\":" ++ data ++ "}}}");
}

/// A framed JSON-RPC result for request `id`.
fn resultFrame(comptime id: []const u8, comptime result: []const u8) []const u8 {
    return framed("{\"jsonrpc\":\"2.0\",\"id\":" ++ id ++ ",\"result\":" ++ result ++ "}");
}

/// The written messages calling `method`.
fn callsTo(a: Allocator, messages: []const JsonValue, method: []const u8) ![]const JsonValue {
    var found = std.ArrayList(JsonValue).init(a);
    for (messages) |message| {
        const value = message.object.get("method") orelse continue;
        if (value == .string and std.mem.eql(u8, value.string, method)) try found.append(message.object.get("params").?);
    }
    return found.items;
}

/// Routes server requests and notifications to `client`, as `start` does.
fn routeToClient(client: *CopilotClient) void {
    const t = &client.transport.?;
    t.handler_ctx = client;
    t.server_request_fn = CopilotClient.handleServerRequest;
    t.notification_fn = CopilotClient.handleNotification;
}

/// Processes every queued message, as the transport does while it waits for a response.
fn drainMessages(client: *CopilotClient) void {
    while (true) client.transport.?.processOneMessage() catch break;
}

const EventPathTest = struct {
    fn encrypt(invocation: types.ToolInvocation) anyerror!types.ToolResult {
        try std.testing.expectEqualStrings("encrypt_string", invocation.name);
        try std.testing.expectEqualStrings("s1", invocation.session_id);
        try std.testing.expect(std.mem.indexOf(u8, invocation.arguments_json, "\"input\":\"Hello\"") != null);
        try std.testing.expect(invocation.request_id.len > 0);
        // Best-effort: a runtime that lacks the method must not fail the call.
        invocation.reportProgress("encrypting");
        return .{ .text_result_for_llm = "HELLO" };
    }
    fn permission(req: types.PermissionRequest, session_id: []const u8) anyerror!types.PermissionResult {
        try std.testing.expectEqualStrings("s1", session_id);
        try std.testing.expectEqualStrings("custom-tool", req.kind_name);
        try std.testing.expectEqualStrings("r4", req.request_id);
        try std.testing.expectEqualStrings("tc4", req.tool_call_id.?);
        try std.testing.expect(req.prompt_request_json != null);
        return .{ .kind = .denied_interactively_by_user };
    }
    fn elicitation(req: types.ElicitationRequest, _: []const u8) anyerror!types.ElicitationResult {
        try std.testing.expectEqualStrings("Your name?", req.message);
        try std.testing.expectEqualStrings("r6", req.request_id);
        return .{ .action = "accept", .content_json = "{\"name\":\"Mona\"}" };
    }
    fn deploy(ctx: types.CommandContext) anyerror!void {
        if (std.mem.eql(u8, ctx.args, "broken")) return error.DeployFailed;
    }
};

test "protocol 4 event path answers tools, permissions, elicitations and commands" {
    const allocator = std.testing.allocator;
    const responses = comptime resultFrame("1", "{\"sessionId\":\"s1\"}") ++
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r1\",\"sessionId\":\"s1\",\"toolCallId\":\"tc1\",\"toolName\":\"encrypt_string\",\"arguments\":{\"input\":\"Hello\"}}") ++
        framed("{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32601,\"message\":\"Unhandled method session.tools.reportProgress\"}}") ++
        resultFrame("3", "{\"success\":true}") ++
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r2\",\"toolCallId\":\"tc2\",\"toolName\":\"another_clients_tool\",\"arguments\":{}}") ++
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r3\",\"toolCallId\":\"tc3\",\"toolName\":\"encrypt_string\",\"arguments\":{\"input\":\"Hello\"},\"hasHandler\":false}") ++
        sessionEventFrame("permission.requested", "{\"requestId\":\"r4\",\"permissionRequest\":{\"kind\":\"custom-tool\",\"toolCallId\":\"tc4\",\"toolName\":\"encrypt_string\",\"args\":{}},\"promptRequest\":{\"kind\":\"custom-tool\"}}") ++
        resultFrame("4", "{\"success\":false}") ++
        sessionEventFrame("permission.requested", "{\"requestId\":\"r5\",\"resolvedByHook\":true,\"permissionRequest\":{\"kind\":\"read\",\"path\":\"/x\"}}") ++
        sessionEventFrame("elicitation.requested", "{\"requestId\":\"r6\",\"message\":\"Your name?\",\"mode\":\"form\",\"requestedSchema\":{\"type\":\"object\"}}") ++
        resultFrame("5", "{\"success\":true}") ++
        sessionEventFrame("command.execute", "{\"requestId\":\"r7\",\"command\":\"/deploy prod\",\"commandName\":\"deploy\",\"args\":\"prod\"}") ++
        resultFrame("6", "{\"success\":true}") ++
        sessionEventFrame("command.execute", "{\"requestId\":\"r8\",\"command\":\"/deploy broken\",\"commandName\":\"deploy\",\"args\":\"broken\"}") ++
        resultFrame("7", "{\"success\":true}") ++
        sessionEventFrame("command.execute", "{\"requestId\":\"r9\",\"command\":\"/missing\",\"commandName\":\"missing\",\"args\":\"\"}") ++
        resultFrame("8", "{\"success\":true}");
    var input = std.io.fixedBufferStream(responses);
    const input_reader = input.reader();
    var output = std.ArrayList(u8).init(allocator);
    defer output.deinit();
    const output_writer = output.writer();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    client.state = .connected;
    routeToClient(&client);

    _ = try client.createSession(.{
        .tools = &.{
            .{ .name = "encrypt_string", .description = "Encrypts a string", .parameters_json = "{\"type\":\"object\",\"properties\":{\"input\":{\"type\":\"string\"}}}", .handler = EventPathTest.encrypt },
            .{ .name = "declared_only" },
        },
        .on_permission_request = EventPathTest.permission,
        .on_elicitation_request = EventPathTest.elicitation,
        .commands = &.{.{ .name = "deploy", .description = "Deploy the app", .handler = EventPathTest.deploy }},
    });
    drainMessages(&client);

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const messages = try writtenMessages(a, output.items);

    const create = (try callsTo(a, messages, "session.create"))[0];
    const definitions = jsonPath(create, &.{ "tools", "definitions" }).?.array.items;
    try std.testing.expect(definitions[0].object.get("hasHandler").?.bool);
    try std.testing.expect(definitions[1].object.get("hasHandler") == null);
    try std.testing.expect(jsonPath(create, &.{ "permissions", "request" }).?.bool);
    try std.testing.expect(jsonPath(create, &.{ "interaction", "requestElicitation" }).?.bool);
    try std.testing.expectEqualStrings("deploy", jsonPath(create, &.{ "interaction", "commands" }).?.array.items[0].object.get("name").?.string);

    const progress = try callsTo(a, messages, "session.tools.reportProgress");
    try std.testing.expectEqual(@as(usize, 1), progress.len);
    try std.testing.expectEqualStrings("s1", progress[0].object.get("sessionId").?.string);
    try std.testing.expectEqualStrings("r1", progress[0].object.get("requestId").?.string);
    try std.testing.expectEqualStrings("encrypting", progress[0].object.get("message").?.string);

    // Only r1 is answered: r2 belongs to another client and r3 was declared without a handler.
    const tool_answers = try callsTo(a, messages, "session.tools.handlePendingToolCall");
    try std.testing.expectEqual(@as(usize, 1), tool_answers.len);
    try std.testing.expectEqualStrings("s1", tool_answers[0].object.get("sessionId").?.string);
    try std.testing.expectEqualStrings("r1", tool_answers[0].object.get("requestId").?.string);
    try std.testing.expectEqualStrings("HELLO", jsonPath(tool_answers[0], &.{ "result", "textResultForLlm" }).?.string);
    try std.testing.expectEqualStrings("success", jsonPath(tool_answers[0], &.{ "result", "resultType" }).?.string);

    // The legacy denial is sent as "reject"; the hook-resolved r5 is not answered.
    const permission_answers = try callsTo(a, messages, "session.permissions.handlePendingPermissionRequest");
    try std.testing.expectEqual(@as(usize, 1), permission_answers.len);
    try std.testing.expectEqualStrings("r4", permission_answers[0].object.get("requestId").?.string);
    try std.testing.expectEqualStrings("reject", jsonPath(permission_answers[0], &.{ "result", "kind" }).?.string);

    const elicitation_answers = try callsTo(a, messages, "session.ui.handlePendingElicitation");
    try std.testing.expectEqual(@as(usize, 1), elicitation_answers.len);
    try std.testing.expectEqualStrings("r6", elicitation_answers[0].object.get("requestId").?.string);
    try std.testing.expectEqualStrings("accept", jsonPath(elicitation_answers[0], &.{ "result", "action" }).?.string);
    try std.testing.expectEqualStrings("Mona", jsonPath(elicitation_answers[0], &.{ "result", "content", "name" }).?.string);

    const command_answers = try callsTo(a, messages, "session.commands.handlePendingCommand");
    try std.testing.expectEqual(@as(usize, 3), command_answers.len);
    try std.testing.expectEqualStrings("r7", command_answers[0].object.get("requestId").?.string);
    try std.testing.expect(command_answers[0].object.get("error") == null);
    try std.testing.expectEqualStrings("DeployFailed", command_answers[1].object.get("error").?.string);
    try std.testing.expectEqualStrings("Unknown command: missing", command_answers[2].object.get("error").?.string);
}

const ClaimTest = struct {
    var kept: ?types.ToolInvocation = null;
    fn encrypt(invocation: types.ToolInvocation) anyerror!types.ToolResult {
        // The progress RPC lets the transport read the events queued behind it.
        invocation.reportProgress("encrypting");
        kept = invocation;
        return .{ .text_result_for_llm = "HELLO" };
    }
    fn fail(_: types.ToolInvocation) anyerror!types.ToolResult {
        return error.EncryptionFailed;
    }
    fn permission(_: types.PermissionRequest, _: []const u8) anyerror!types.PermissionResult {
        return error.HandlerFailed;
    }
};

test "external_tool.completed only cancels unclaimed calls; handler failures answer with errors" {
    const allocator = std.testing.allocator;
    const responses = comptime resultFrame("1", "{\"sessionId\":\"s1\"}") ++
        // r1 completes while its answer is in flight: the answer stands.
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r1\",\"toolCallId\":\"tc1\",\"toolName\":\"encrypt_string\",\"arguments\":{\"input\":\"Hello\"}}") ++
        resultFrame("2", "{}") ++
        sessionEventFrame("external_tool.completed", "{\"requestId\":\"r1\"}") ++
        resultFrame("3", "{\"success\":true}") ++
        // r2 completes elsewhere while its handler runs: no answer.
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r2\",\"toolCallId\":\"tc2\",\"toolName\":\"encrypt_string\",\"arguments\":{\"input\":\"Hello\"}}") ++
        sessionEventFrame("external_tool.completed", "{\"requestId\":\"r2\"}") ++
        resultFrame("4", "{}") ++
        // A failing handler answers with error.
        sessionEventFrame("external_tool.requested", "{\"requestId\":\"r3\",\"toolCallId\":\"tc3\",\"toolName\":\"failing_tool\",\"arguments\":{}}") ++
        resultFrame("5", "{\"success\":true}") ++
        // A failing permission handler answers user-not-available.
        sessionEventFrame("permission.requested", "{\"requestId\":\"r4\",\"permissionRequest\":{\"kind\":\"shell\",\"fullCommandText\":\"ls\"}}") ++
        resultFrame("6", "{\"success\":true}");
    var input = std.io.fixedBufferStream(responses);
    const input_reader = input.reader();
    var output = std.ArrayList(u8).init(allocator);
    defer output.deinit();
    const output_writer = output.writer();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    client.state = .connected;
    routeToClient(&client);

    _ = try client.createSession(.{
        .tools = &.{
            .{ .name = "encrypt_string", .handler = ClaimTest.encrypt },
            .{ .name = "failing_tool", .handler = ClaimTest.fail },
        },
        .on_permission_request = ClaimTest.permission,
    });
    drainMessages(&client);
    // A retained invocation reports nothing once its handler has returned.
    ClaimTest.kept.?.reportProgress("after return");

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const messages = try writtenMessages(a, output.items);

    try std.testing.expectEqual(@as(usize, 2), (try callsTo(a, messages, "session.tools.reportProgress")).len);
    const tool_answers = try callsTo(a, messages, "session.tools.handlePendingToolCall");
    try std.testing.expectEqual(@as(usize, 2), tool_answers.len);
    try std.testing.expectEqualStrings("r1", tool_answers[0].object.get("requestId").?.string);
    try std.testing.expect(tool_answers[0].object.get("result") != null);
    try std.testing.expectEqualStrings("r3", tool_answers[1].object.get("requestId").?.string);
    try std.testing.expectEqualStrings("EncryptionFailed", tool_answers[1].object.get("error").?.string);
    try std.testing.expect(tool_answers[1].object.get("result") == null);

    const permission_answers = try callsTo(a, messages, "session.permissions.handlePendingPermissionRequest");
    try std.testing.expectEqual(@as(usize, 1), permission_answers.len);
    try std.testing.expectEqualStrings("user-not-available", jsonPath(permission_answers[0], &.{ "result", "kind" }).?.string);
}

const HostPolicyTest = struct {
    fn approve(req: types.HostPolicyPreCheckRequest) anyerror!types.HostPolicyPreCheckResult {
        try std.testing.expectEqualStrings("p1", req.request_id);
        try std.testing.expectEqualStrings("interactive", req.agent_mode.?);
        try std.testing.expect(req.permission_request == .object);
        return .{ .decision = .approve, .policy_revision = req.policy_revision };
    }
    fn deferDecision(req: types.HostPolicyPreCheckRequest) anyerror!types.HostPolicyPreCheckResult {
        return .{ .decision = .@"defer", .policy_revision = req.policy_revision };
    }
};

test "host policy pre-check: capabilities, configure and hostPolicy.preCheck routing" {
    const allocator = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();

    {
        const responses = comptime resultFrame("1", "{\"sessionId\":\"s9\"}") ++
            resultFrame("2", "{\"assistedApproval\":true,\"bypassPermissions\":false,\"hostPolicyPreCheck\":true}") ++
            resultFrame("3", "{\"success\":true}") ++
            resultFrame("4", "{\"success\":true}");
        var input = std.io.fixedBufferStream(responses);
        const input_reader = input.reader();
        var output = std.ArrayList(u8).init(allocator);
        defer output.deinit();
        const output_writer = output.writer();

        var client = CopilotClient.init(allocator, .{});
        defer client.deinit();
        client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
        client.state = .connected;

        const resumed = try client.resumeSession("s9", .{ .host_policy_pre_check = .{ .policy_revision = 7, .on_request = HostPolicyTest.approve } });

        const approved = CopilotClient.handleServerRequest(&client, a, "hostPolicy.preCheck", try std.json.parseFromSliceLeaky(JsonValue, a,
            \\{"sessionId":"s9","requestId":"p1","permissionRequest":{"kind":"shell"},"promptRequest":{"kind":"shell"},"agentMode":"interactive","policyRevision":7}
        , .{}));
        try std.testing.expectEqualStrings("approve", approved.result.object.get("decision").?.string);
        try std.testing.expectEqual(@as(i64, 7), approved.result.object.get("policyRevision").?.integer);

        const unknown = CopilotClient.handleServerRequest(&client, a, "hostPolicy.preCheck", try std.json.parseFromSliceLeaky(JsonValue, a,
            \\{"sessionId":"other","requestId":"p2","permissionRequest":{},"promptRequest":{},"policyRevision":7}
        , .{}));
        try std.testing.expectEqual(@as(i64, -32600), unknown.failure.code);
        try std.testing.expectEqualStrings("Host policy pre-check owner is unavailable", unknown.failure.message);

        try resumed.detach();
        const after_detach = CopilotClient.handleServerRequest(&client, a, "hostPolicy.preCheck", try std.json.parseFromSliceLeaky(JsonValue, a,
            \\{"sessionId":"s9","requestId":"p3","permissionRequest":{},"promptRequest":{},"policyRevision":7}
        , .{}));
        try std.testing.expectEqual(@as(i64, -32600), after_detach.failure.code);

        const messages = try writtenMessages(a, output.items);
        try std.testing.expectEqual(@as(usize, 4), messages.len);
        try std.testing.expectEqualStrings("session.resume", messages[0].object.get("method").?.string);
        const resume_json = try std.json.stringifyAlloc(a, messages[0], .{});
        try std.testing.expect(std.mem.indexOf(u8, resume_json, "hostPolicyPreCheck") == null);
        try std.testing.expectEqualStrings("session.permissions.getCapabilities", messages[1].object.get("method").?.string);
        try std.testing.expectEqualStrings("session.permissions.configure", messages[2].object.get("method").?.string);
        const configure = messages[2].object.get("params").?;
        try std.testing.expectEqualStrings("s9", configure.object.get("sessionId").?.string);
        try std.testing.expect(jsonPath(configure, &.{ "hostPolicyPreCheck", "enabled" }).?.bool);
        try std.testing.expectEqual(@as(i64, 7), jsonPath(configure, &.{ "hostPolicyPreCheck", "policyRevision" }).?.integer);
        try std.testing.expectEqualStrings("session.detach", messages[3].object.get("method").?.string);
    }

    {
        // A runtime without the capability: no session.permissions.configure.
        const responses = comptime resultFrame("1", "{\"sessionId\":\"s1\"}") ++
            resultFrame("2", "{\"assistedApproval\":true,\"bypassPermissions\":true}");
        var input = std.io.fixedBufferStream(responses);
        const input_reader = input.reader();
        var output = std.ArrayList(u8).init(allocator);
        defer output.deinit();
        const output_writer = output.writer();

        var client = CopilotClient.init(allocator, .{});
        defer client.deinit();
        client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
        client.state = .connected;

        _ = try client.createSession(.{ .host_policy_pre_check = .{ .policy_revision = 1, .on_request = HostPolicyTest.deferDecision } });
        const deferred = CopilotClient.handleServerRequest(&client, a, "hostPolicy.preCheck", try std.json.parseFromSliceLeaky(JsonValue, a,
            \\{"sessionId":"s1","requestId":"p1","permissionRequest":{},"promptRequest":{},"policyRevision":1}
        , .{}));
        try std.testing.expectEqualStrings("defer", deferred.result.object.get("decision").?.string);

        const messages = try writtenMessages(a, output.items);
        try std.testing.expectEqual(@as(usize, 2), messages.len);
        // The client chooses the session ID so a pre-check during creation can be routed.
        try std.testing.expectEqual(@as(usize, 36), jsonPath(messages[0], &.{ "params", "sessionId" }).?.string.len);
        try std.testing.expectEqualStrings("session.permissions.getCapabilities", messages[1].object.get("method").?.string);
    }
}

const ExitPlanTest = struct {
    fn exitPlan(req: types.ExitPlanModeRequest, _: []const u8) anyerror!types.ExitPlanModeResponse {
        try std.testing.expectEqualStrings("Ship it", req.summary);
        try std.testing.expectEqualStrings("autopilot", req.actions.?[1]);
        return .{ .approved = false, .selected_action = "interactive", .feedback = "not yet" };
    }
};

test "v3.2 session options, exitPlanMode.request, commands.list and the context board prompt" {
    const allocator = std.testing.allocator;
    const responses = comptime resultFrame("1", "{\"sessionId\":\"s1\"}") ++
        resultFrame("2", "{\"sessionId\":\"s1\"}") ++
        resultFrame("3", "{\"commands\":[{\"name\":\"help\",\"description\":\"Show help\",\"kind\":\"runtime\",\"allowDuringAgentExecution\":true}]}") ++
        resultFrame("4", "{\"commands\":[]}") ++
        resultFrame("5", "{\"prompt\":\"Consolidate the board\"}");
    var input = std.io.fixedBufferStream(responses);
    const input_reader = input.reader();
    var output = std.ArrayList(u8).init(allocator);
    defer output.deinit();
    const output_writer = output.writer();

    var client = CopilotClient.init(allocator, .{});
    defer client.deinit();
    client.transport = jsonrpc.JsonRpcTransport.init(allocator, output_writer.any(), input_reader.any());
    client.state = .connected;

    _ = try client.createSession(.{
        .extension_sources = .{ .plugins = false },
        .extension_paths = &.{"./extensions/audit/extension.mjs"},
        .mcp_servers_json = "{\"raw\":{\"command\":\"raw-server\"}}",
        .mcp_servers = &.{
            .{ .name = "local", .config = .{ .local = .{ .command = "srv", .args = &.{"--stdio"}, .defer_tools = .never } } },
            .{ .name = "remote", .config = .{ .remote = .{ .url = "https://example.test/mcp", .defer_tools = .auto } } },
            .{ .name = "plain", .config = .{ .remote = .{ .url = "https://example.test/plain", .transport = "sse" } } },
        },
        .on_exit_plan_mode = ExitPlanTest.exitPlan,
    });

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const exit_plan = CopilotClient.handleServerRequest(&client, a, "exitPlanMode.request", try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"sessionId":"s1","summary":"Ship it","actions":["interactive","autopilot"],"recommendedAction":"autopilot"}
    , .{}));
    try std.testing.expect(!exit_plan.result.object.get("approved").?.bool);
    try std.testing.expectEqualStrings("interactive", exit_plan.result.object.get("selectedAction").?.string);
    try std.testing.expectEqualStrings("not yet", exit_plan.result.object.get("feedback").?.string);

    _ = try client.resumeSession("s1", .{ .extension_paths = &.{} });

    const catalog = try client.listCommands(.{ .include_unavailable = true });
    try std.testing.expectEqualStrings("help", jsonPath(catalog, &.{"commands"}).?.array.items[0].object.get("name").?.string);
    _ = try client.listCommands(.{});
    try std.testing.expectEqualStrings("Consolidate the board", try client.getContextBoardConsolidationPrompt());

    const messages = try writtenMessages(a, output.items);
    try std.testing.expectEqual(@as(usize, 5), messages.len);
    const create = messages[0].object.get("params").?;
    try std.testing.expect(!jsonPath(create, &.{ "extensionSources", "plugins" }).?.bool);
    try std.testing.expectEqual(@as(usize, 1), jsonPath(create, &.{"extensionSources"}).?.object.count());
    try std.testing.expectEqualStrings("./extensions/audit/extension.mjs", jsonPath(create, &.{"extensionPaths"}).?.array.items[0].string);
    try std.testing.expect(jsonPath(create, &.{ "interaction", "requestExitPlanMode" }).?.bool);
    try std.testing.expectEqualStrings("raw-server", jsonPath(create, &.{ "mcp", "servers", "raw", "command" }).?.string);
    try std.testing.expectEqualStrings("local", jsonPath(create, &.{ "mcp", "servers", "local", "type" }).?.string);
    try std.testing.expectEqualStrings("never", jsonPath(create, &.{ "mcp", "servers", "local", "deferTools" }).?.string);
    try std.testing.expectEqualStrings("auto", jsonPath(create, &.{ "mcp", "servers", "remote", "deferTools" }).?.string);
    try std.testing.expectEqualStrings("http", jsonPath(create, &.{ "mcp", "servers", "remote", "type" }).?.string);
    try std.testing.expect(jsonPath(create, &.{ "mcp", "servers", "plain", "deferTools" }) == null);

    const resume_params = messages[1].object.get("params").?;
    try std.testing.expectEqual(@as(usize, 0), jsonPath(resume_params, &.{"extensionPaths"}).?.array.items.len);
    try std.testing.expect(resume_params.object.get("extensionSources") == null);

    try std.testing.expectEqualStrings("commands.list", messages[2].object.get("method").?.string);
    try std.testing.expect(jsonPath(messages[2], &.{ "params", "includeUnavailable" }).?.bool);
    try std.testing.expectEqual(@as(usize, 0), jsonPath(messages[3], &.{"params"}).?.object.count());
    try std.testing.expectEqualStrings("contextBoard.getConsolidationPrompt", messages[4].object.get("method").?.string);
}

test "session.event notifications carry occurredAt and tool.execution_progress data" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const value = try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"id":"e1","timestamp":"2026-11-25T22:00:55.000Z","occurredAt":"2026-11-25T22:00:54.368Z","type":"tool.execution_progress","data":{"toolCallId":"tc1","progressMessage":"encrypting"}}
    , .{});
    const event = sessionEventFromJson(a, "s1", value);
    try std.testing.expectEqualStrings("2026-11-25T22:00:54.368Z", event.occurred_at.?);
    try std.testing.expectEqualStrings("tc1", event.tool_progress.?.tool_call_id);
    try std.testing.expectEqualStrings("encrypting", event.tool_progress.?.progress_message);

    const plain = try std.json.parseFromSliceLeaky(JsonValue, a,
        \\{"id":"e2","timestamp":"t","type":"assistant.message","data":{"content":"hi"}}
    , .{});
    const message = sessionEventFromJson(a, "s1", plain);
    try std.testing.expect(message.occurred_at == null);
    try std.testing.expect(message.tool_progress == null);
}
