/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import java.util.List;
import java.util.Map;

/**
 * Options for creating a CopilotClient.
 *
 * <p>{@link #cliPath(String)} selects the CLI to spawn; when it is not set, the
 * {@code COPILOT_CLI_PATH} environment variable (read from {@link #env(Map)} when set, else from
 * this process) is used, and then {@code copilot} on the PATH.
 *
 * <p>Not implemented by this SDK (accepted for source compatibility, no effect):
 * {@link #autoRestart(boolean)}, {@link #requestHandler(Types.CopilotRequestHandler)},
 * {@link #bearerTokenProvider(Types.BearerTokenProvider)} and {@link #inProcess(boolean)}.
 */
public class CopilotClientOptions {
    private String cliPath;
    private String[] cliArgs;
    private String cwd;
    private int port;
    private Boolean useStdio;
    private String cliUrl;
    private String logLevel;
    private Boolean autoStart;
    private Boolean autoRestart;
    private Map<String, String> env;
    private String githubToken;
    private Boolean useLoggedInUser;
    /** Server-wide idle timeout for sessions in seconds. Sessions without activity for this duration are automatically cleaned up. */
    private Integer sessionIdleTimeoutSeconds;
    /** Custom session filesystem configuration. */
    private Types.SessionFsConfig sessionFs;
    /** Configurable data directory, passed to a spawned CLI as the COPILOT_HOME env var. */
    private String copilotHome;
    /** Auth token for TCP server connections: sent on the {@code connect} handshake and to a spawned TCP CLI. */
    private String tcpConnectionToken;
    /** Intercepts outbound LLM inference HTTP/WebSocket requests. */
    private Types.CopilotRequestHandler requestHandler;
    /** BYOK provider that supplies per-session bearer tokens. */
    private Types.BearerTokenProvider bearerTokenProvider;
    /** Directories to load built-in plugins from (registered with {@code plugins.builtin.set} after connecting). */
    private List<String> builtinPluginDirectories;
    /** Use the in-process (FFI) transport instead of a subprocess. */
    private Boolean inProcess;
    /** Identity of the integrating application, sent on the {@code connect} handshake. */
    private Types.ClientInfo clientInfo;
    /** Client mode: {@code "coding-agent"} (default) or {@code "empty"} (see {@link Types.ClientMode}). */
    private String mode;
    /** Network callbacks (proxy resolution and proxy authentication). */
    private Types.NetworkConfig network;
    /** OTLP export protocol for a spawned CLI ({@code OTEL_EXPORTER_OTLP_PROTOCOL}). */
    private String otlpProtocol;

    public CopilotClientOptions() {}

    // Builder-style setters
    public CopilotClientOptions cliPath(String cliPath) { this.cliPath = cliPath; return this; }
    public CopilotClientOptions cliArgs(String[] args) { this.cliArgs = args; return this; }
    public CopilotClientOptions cwd(String cwd) { this.cwd = cwd; return this; }
    public CopilotClientOptions port(int port) { this.port = port; return this; }
    public CopilotClientOptions useStdio(boolean useStdio) { this.useStdio = useStdio; return this; }
    public CopilotClientOptions cliUrl(String cliUrl) { this.cliUrl = cliUrl; return this; }
    public CopilotClientOptions logLevel(String logLevel) { this.logLevel = logLevel; return this; }
    public CopilotClientOptions autoStart(boolean autoStart) { this.autoStart = autoStart; return this; }
    public CopilotClientOptions autoRestart(boolean autoRestart) { this.autoRestart = autoRestart; return this; }
    public CopilotClientOptions env(Map<String, String> env) { this.env = env; return this; }
    public CopilotClientOptions githubToken(String token) { this.githubToken = token; return this; }
    public CopilotClientOptions useLoggedInUser(boolean use) { this.useLoggedInUser = use; return this; }
    public CopilotClientOptions sessionIdleTimeoutSeconds(int seconds) { this.sessionIdleTimeoutSeconds = seconds; return this; }
    public CopilotClientOptions sessionFs(Types.SessionFsConfig sessionFs) { this.sessionFs = sessionFs; return this; }
    public CopilotClientOptions copilotHome(String copilotHome) { this.copilotHome = copilotHome; return this; }
    public CopilotClientOptions tcpConnectionToken(String tcpConnectionToken) { this.tcpConnectionToken = tcpConnectionToken; return this; }
    public CopilotClientOptions requestHandler(Types.CopilotRequestHandler handler) { this.requestHandler = handler; return this; }
    public CopilotClientOptions bearerTokenProvider(Types.BearerTokenProvider provider) { this.bearerTokenProvider = provider; return this; }
    public CopilotClientOptions builtinPluginDirectories(List<String> dirs) { this.builtinPluginDirectories = dirs; return this; }
    public CopilotClientOptions inProcess(boolean inProcess) { this.inProcess = inProcess; return this; }
    public CopilotClientOptions clientInfo(Types.ClientInfo clientInfo) { this.clientInfo = clientInfo; return this; }
    public CopilotClientOptions mode(String mode) { this.mode = mode; return this; }
    public CopilotClientOptions network(Types.NetworkConfig network) { this.network = network; return this; }

    /**
     * Sets the OTLP telemetry export protocol of a spawned CLI (passed as
     * {@code OTEL_EXPORTER_OTLP_PROTOCOL}), for example {@code "http/protobuf"} or {@code "http/json"}.
     * Has no effect with {@link #cliUrl(String)}.
     *
     * @param protocol the OTLP protocol
     * @return these options
     */
    public CopilotClientOptions otlpProtocol(String protocol) { this.otlpProtocol = protocol; return this; }

    // Getters
    public String getCliPath() { return cliPath; }
    public String[] getCliArgs() { return cliArgs; }
    public String getCwd() { return cwd; }
    public int getPort() { return port; }
    public Boolean getUseStdio() { return useStdio; }
    public String getCliUrl() { return cliUrl; }
    public String getLogLevel() { return logLevel; }
    public Boolean getAutoStart() { return autoStart; }
    public Boolean getAutoRestart() { return autoRestart; }
    public Map<String, String> getEnv() { return env; }
    public String getGithubToken() { return githubToken; }
    public Boolean getUseLoggedInUser() { return useLoggedInUser; }
    public Integer getSessionIdleTimeoutSeconds() { return sessionIdleTimeoutSeconds; }
    public Types.SessionFsConfig getSessionFs() { return sessionFs; }
    public String getCopilotHome() { return copilotHome; }
    public String getTcpConnectionToken() { return tcpConnectionToken; }
    public Types.CopilotRequestHandler getRequestHandler() { return requestHandler; }
    public Types.BearerTokenProvider getBearerTokenProvider() { return bearerTokenProvider; }
    public List<String> getBuiltinPluginDirectories() { return builtinPluginDirectories; }
    public Boolean getInProcess() { return inProcess; }
    public Types.ClientInfo getClientInfo() { return clientInfo; }
    public String getMode() { return mode; }
    public Types.NetworkConfig getNetwork() { return network; }
    public String getOtlpProtocol() { return otlpProtocol; }
}
