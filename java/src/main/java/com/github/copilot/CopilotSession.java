/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.github.copilot.Types.*;
import com.github.copilot.internal.JsonRpcClient;

import java.util.*;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Represents a single conversation session with the Copilot CLI.
 *
 * <p>A session maintains conversation state, handles events, and manages tool execution.
 * Sessions are created via {@link CopilotClient#createSession} or resumed via
 * {@link CopilotClient#resumeSession}.
 *
 * <pre>{@code
 * CopilotSession session = client.createSession(new SessionConfig().model("gpt-4"));
 *
 * session.on(event -> {
 *     if ("assistant.message".equals(event.type)) {
 *         System.out.println(event.data.get("content"));
 *     }
 * });
 *
 * session.sendAndWait(new MessageOptions("Hello, world!"));
 * session.destroy();
 * }</pre>
 */
public class CopilotSession {
    private static final ObjectMapper MAPPER = new ObjectMapper();
    /** Runs host-owned external tool handlers off the JSON-RPC reader thread. */
    private static final ExecutorService EXTERNAL_TOOL_EXECUTOR = Executors.newCachedThreadPool(r -> {
        Thread t = new Thread(r, "copilot-external-tool");
        t.setDaemon(true);
        return t;
    });
    /** Runs cancellable host callbacks (shell authentication prompts) so a cancel can release the waiting request. */
    private static final ExecutorService CALLBACK_EXECUTOR = Executors.newCachedThreadPool(r -> {
        Thread t = new Thread(r, "copilot-callback");
        t.setDaemon(true);
        return t;
    });
    private static final Set<String> SHELL_AUTH_INPUT_KINDS = Set.of("secret", "text", "confirm");

    /** Session ID; set once more only when a resume resolves the requested ID to another one. */
    private volatile String sessionId;
    private final JsonRpcClient client;
    private volatile String workspacePath;
    private final CopyOnWriteArrayList<SessionEventHandler> eventHandlers = new CopyOnWriteArrayList<>();
    private final ConcurrentHashMap<String, CopyOnWriteArrayList<SessionEventHandler>> typedEventHandlers = new ConcurrentHashMap<>();
    private final ConcurrentHashMap<String, ToolHandler> toolHandlers = new ConcurrentHashMap<>();
    /** In-flight external tool calls keyed by request ID, cancelled on {@code external_tool.completed}. */
    private final ConcurrentHashMap<String, PendingExternalTool> pendingExternalTools = new ConcurrentHashMap<>();
    private volatile PermissionHandler permissionHandler;
    private volatile UserInputHandler userInputHandler;
    private volatile SessionHooks hooks;
    private volatile ExitPlanModeHandler exitPlanModeHandler;
    private volatile ShellAuthenticationHandler shellAuthenticationHandler;
    private volatile MemoryStoreHandler memoryStoreHandler;
    private volatile ElicitationHandler elicitationHandler;
    private volatile McpAuthHandler mcpAuthHandler;
    private volatile HostPolicyPreCheckHandler hostPolicyPreCheckHandler;
    private volatile SessionFsProvider sessionFsProvider;
    /** Session-level request headers merged under each message's own headers. */
    private volatile Map<String, String> defaultRequestHeaders;
    private final ConcurrentHashMap<String, CommandHandler> commandHandlers = new ConcurrentHashMap<>();
    /** In-flight shell authentication prompts keyed by request ID, cancelled on {@code shellAuthentication.cancel}. */
    private final ConcurrentHashMap<String, PendingShellAuthentication> pendingShellAuthentications = new ConcurrentHashMap<>();
    /** In-flight host policy pre-checks, cancelled when the session disconnects. */
    private final Set<Future<?>> pendingHostPolicyPreChecks = ConcurrentHashMap.newKeySet();
    private volatile Runnable onDestroyed;
    /** Set once the session is destroyed or its client disconnects; event-path answers stop. */
    private volatile boolean disconnected;

    CopilotSession(String sessionId, JsonRpcClient client, String workspacePath) {
        this.sessionId = sessionId;
        this.client = client;
        this.workspacePath = workspacePath;
    }

    /** Gets the unique session identifier. */
    public String getSessionId() { return sessionId; }

    /** Gets the workspace path (for infinite sessions). */
    public String getWorkspacePath() { return workspacePath; }

    void setWorkspacePath(String workspacePath) { this.workspacePath = workspacePath; }

    void setSessionId(String sessionId) { this.sessionId = sessionId; }

    /**
     * Sends a message to this session.
     *
     * @param options the message options
     * @return the message ID
     */
    @SuppressWarnings("unchecked")
    public String send(MessageOptions options) throws Exception {
        Map<String, Object> params = CopilotClient.buildSendPayload(sessionId, options);
        Map<String, String> defaults = defaultRequestHeaders;
        if (defaults != null && !defaults.isEmpty()) {
            Map<String, String> headers = new HashMap<>(defaults);
            if (options.getRequestHeaders() != null) headers.putAll(options.getRequestHeaders());
            params.put("requestHeaders", headers);
        }
        Map<String, Object> response = client.request("session.send", params);
        return (String) response.get("messageId");
    }

    /**
     * Sends a message and waits until the session becomes idle.
     *
     * @param options the message options
     * @return the final assistant message event, or null
     */
    public SessionEvent sendAndWait(MessageOptions options) throws Exception {
        return sendAndWait(options, 60_000);
    }

    /**
     * Sends a message and waits until the session becomes idle with a custom timeout.
     *
     * @param options the message options
     * @param timeoutMs timeout in milliseconds
     * @return the final assistant message event, or null
     */
    public SessionEvent sendAndWait(MessageOptions options, long timeoutMs) throws Exception {
        CountDownLatch latch = new CountDownLatch(1);
        AtomicReference<SessionEvent> lastAssistantMessage = new AtomicReference<>();
        AtomicReference<Exception> sessionError = new AtomicReference<>();

        Runnable unsubscribe = on(event -> {
            if ("assistant.message".equals(event.type)) {
                lastAssistantMessage.set(event);
            } else if ("session.idle".equals(event.type)) {
                latch.countDown();
            } else if ("session.error".equals(event.type)) {
                String msg = event.data != null ? String.valueOf(event.data.get("message")) : "Unknown error";
                sessionError.set(new RuntimeException(msg));
                latch.countDown();
            }
        });

        try {
            send(options);
            if (!latch.await(timeoutMs, TimeUnit.MILLISECONDS)) {
                throw new RuntimeException("Timeout after " + timeoutMs + "ms waiting for session.idle");
            }
            if (sessionError.get() != null) {
                throw sessionError.get();
            }
            return lastAssistantMessage.get();
        } finally {
            unsubscribe.run();
        }
    }

    /**
     * Sends a prompt requesting structured output and returns the parsed JSON response
     * (default 60s timeout).
     *
     * @param prompt the message prompt
     * @param schema the JSON Schema the response must satisfy
     * @return the final assistant content parsed as JSON
     * @throws Exception if the request fails, times out, or no structured content is returned
     */
    public JsonNode sendAndWaitStructured(String prompt, Map<String, Object> schema) throws Exception {
        return sendAndWaitStructured(new MessageOptions(prompt), schema, 60_000);
    }

    /**
     * Sends a prompt requesting structured output and returns the parsed JSON response.
     *
     * @param prompt the message prompt
     * @param schema the JSON Schema the response must satisfy
     * @param timeoutMs timeout in milliseconds
     * @return the final assistant content parsed as JSON
     * @throws Exception if the request fails, times out, or no structured content is returned
     */
    public JsonNode sendAndWaitStructured(String prompt, Map<String, Object> schema, long timeoutMs) throws Exception {
        return sendAndWaitStructured(new MessageOptions(prompt), schema, timeoutMs);
    }

    /**
     * Sends a message requesting structured output and returns the parsed JSON response
     * (default 60s timeout).
     *
     * @param options the message options
     * @param schema the JSON Schema the response must satisfy
     * @return the final assistant content parsed as JSON
     * @throws Exception if the request fails, times out, or no structured content is returned
     */
    public JsonNode sendAndWaitStructured(MessageOptions options, Map<String, Object> schema) throws Exception {
        return sendAndWaitStructured(options, schema, 60_000);
    }

    /**
     * Sends a message with {@code responseSchema} set to {@code schema}, waits via
     * {@link #sendAndWait(MessageOptions, long)}, and returns the final assistant content parsed as JSON.
     * The caller's options are not modified.
     *
     * @param options the message options
     * @param schema the JSON Schema the response must satisfy
     * @param timeoutMs timeout in milliseconds
     * @return the final assistant content parsed as JSON
     * @throws Exception if the request fails, times out, or no structured content is returned
     */
    public JsonNode sendAndWaitStructured(MessageOptions options, Map<String, Object> schema, long timeoutMs) throws Exception {
        if (schema == null) throw new IllegalArgumentException("schema is required");
        SessionEvent response = sendAndWait(new MessageOptions(options).responseSchema(schema), timeoutMs);
        Object content = response != null && response.data != null ? response.data.get("content") : null;
        if (!(content instanceof String) || ((String) content).trim().isEmpty()) {
            throw new IllegalStateException("The requested run completed without a structured assistant response.");
        }
        return MAPPER.readTree((String) content);
    }

    /**
     * Subscribes to all events from this session.
     *
     * @param handler the event handler
     * @return a Runnable that unsubscribes the handler when called
     */
    public Runnable on(SessionEventHandler handler) {
        eventHandlers.add(handler);
        return () -> eventHandlers.remove(handler);
    }

    /**
     * Subscribes to a specific event type.
     *
     * @param eventType the event type (e.g., "assistant.message")
     * @param handler the event handler
     * @return a Runnable that unsubscribes the handler when called
     */
    public Runnable on(String eventType, SessionEventHandler handler) {
        typedEventHandlers.computeIfAbsent(eventType, k -> new CopyOnWriteArrayList<>()).add(handler);
        return () -> {
            CopyOnWriteArrayList<SessionEventHandler> handlers = typedEventHandlers.get(eventType);
            if (handlers != null) handlers.remove(handler);
        };
    }

    /**
     * Retrieves all events and messages from this session's history.
     */
    @SuppressWarnings("unchecked")
    public List<SessionEvent> getMessages() throws Exception {
        Map<String, Object> response = client.request("session.getMessages", Map.of("sessionId", sessionId));
        List<Map<String, Object>> events = (List<Map<String, Object>>) response.get("events");
        if (events == null) return List.of();

        List<SessionEvent> result = new ArrayList<>();
        for (Map<String, Object> eventMap : events) {
            result.add(SessionEvent.fromMap(eventMap));
        }
        return result;
    }

    /**
     * Retrieves metadata for this session.
     *
     * @return a map containing the session metadata
     */
    @SuppressWarnings("unchecked")
    public Map<String, Object> getMetadata() throws Exception {
        return client.request("session.getMetadata", Map.of("sessionId", sessionId));
    }

    /**
     * Destroys this session and releases resources. Sends {@code session.detach} (falling back to
     * {@code session.destroy} on older runtimes); on-disk session state is preserved for resume.
     */
    public void destroy() throws Exception {
        Map<String, Object> params = Map.of("sessionId", sessionId);
        try {
            Map<String, Object> result = client.request("session.detach", params);
            if (Boolean.FALSE.equals(result.get("success"))) {
                throw new RuntimeException("Failed to disconnect session " + sessionId + ": "
                    + result.getOrDefault("error", "Unknown error"));
            }
        } catch (Exception e) {
            if (!JsonRpcClient.isMethodNotFound(e, "session.detach")) throw e;
            client.request("session.destroy", params);
        }
        markDisconnected();
        Runnable callback = onDestroyed;
        onDestroyed = null;
        if (callback != null) callback.run();
    }

    /**
     * Stops answering the runtime for this session: cancels in-flight tool calls, shell
     * authentication prompts and host policy pre-checks, and clears every handler. Used when the
     * session is destroyed and when its client disconnects.
     */
    void markDisconnected() {
        disconnected = true;
        cancelPendingExternalTools();
        cancelPendingShellAuthentications();
        cancelPendingHostPolicyPreChecks();
        eventHandlers.clear();
        typedEventHandlers.clear();
        toolHandlers.clear();
        commandHandlers.clear();
        permissionHandler = null;
        userInputHandler = null;
        exitPlanModeHandler = null;
        shellAuthenticationHandler = null;
        memoryStoreHandler = null;
        elicitationHandler = null;
        mcpAuthHandler = null;
        hostPolicyPreCheckHandler = null;
        sessionFsProvider = null;
    }

    boolean isDisconnected() {
        return disconnected;
    }

    /** Aborts the currently processing message. */
    public void abort() throws Exception {
        client.request("session.abort", Map.of("sessionId", sessionId));
    }

    /**
     * Changes the Auto routing preference without changing the selected model (experimental).
     * The runtime commits it on a later turn that uses the {@code auto} model.
     *
     * @param autoTier the routing preference (see {@link Types.AutoTier}), or null to return to default routing
     * @return the acknowledgement ({@code status}, {@code effectiveAutoTier}, {@code pendingAutoTier},
     *         {@code activatingAutoTier}, {@code supersededAutoTier})
     * @throws Exception if the request fails
     */
    public Map<String, Object> setAutoTier(String autoTier) throws Exception {
        Map<String, Object> params = new HashMap<>();
        params.put("sessionId", sessionId);
        params.put("autoTier", autoTier);
        return client.request("session.model.switchAutoTier", params);
    }

    /**
     * Returns the session's effective enterprise managed settings snapshot.
     *
     * @return the managed settings snapshot
     * @throws Exception if the request fails
     */
    public Map<String, Object> getManagedSettings() throws Exception {
        return client.request("session.managedSettings.get", Map.of("sessionId", sessionId));
    }

    /**
     * Runs a fresh Policy Helper evaluation and returns the resulting managed settings snapshot.
     *
     * @return the managed settings snapshot after the recheck settles
     * @throws Exception if the request fails
     */
    public Map<String, Object> recheckPolicyHelper() throws Exception {
        return client.request("session.managedSettings.recheckPolicyHelper", Map.of("sessionId", sessionId));
    }

    /**
     * Changes the session's permission mode. A refused change reports {@code success == false} with
     * the authoritative mode and, when known, a {@code reason} such as
     * {@link Types.PermissionModeRefusalReason#MANAGED_POLICY}.
     *
     * @param mode the permission mode (see {@link Types.PermissionMode})
     * @return the result of the change
     * @throws Exception if the request fails
     */
    public PermissionModeResult setPermissionMode(String mode) throws Exception {
        Map<String, Object> params = new HashMap<>();
        params.put("sessionId", sessionId);
        params.put("mode", mode);
        return PermissionModeResult.fromMap(client.request("session.permissions.setMode", params));
    }

    /**
     * Returns the session's permission capabilities ({@code session.permissions.getCapabilities},
     * experimental), including whether the runtime supports the host policy pre-check.
     *
     * @return the capabilities
     * @throws Exception if the request fails
     */
    public PermissionsCapabilities getPermissionCapabilities() throws Exception {
        Map<String, Object> params = new HashMap<>();
        params.put("sessionId", sessionId);
        return PermissionsCapabilities.fromMap(client.request("session.permissions.getCapabilities", params));
    }

    /**
     * Applies a patch of permission policy fields ({@code session.permissions.configure},
     * experimental). Unset fields are omitted and left unchanged.
     *
     * @param configuration the fields to change
     * @return whether the runtime applied the configuration
     * @throws Exception if the request fails
     */
    public boolean configurePermissions(PermissionsConfigureParams configuration) throws Exception {
        return configurePermissions(configuration != null ? configuration.toMap() : new HashMap<>());
    }

    /**
     * Applies a raw patch of permission policy fields ({@code session.permissions.configure},
     * experimental), for fields that {@link PermissionsConfigureParams} does not model.
     *
     * @param configuration the wire fields to change (the session ID is added)
     * @return whether the runtime applied the configuration
     * @throws Exception if the request fails
     */
    public boolean configurePermissions(Map<String, Object> configuration) throws Exception {
        Map<String, Object> params = new HashMap<>();
        if (configuration != null) params.putAll(configuration);
        params.put("sessionId", sessionId);
        return Boolean.TRUE.equals(client.request("session.permissions.configure", params).get("success"));
    }

    // --- Internal methods ---

    void registerTools(List<Tool> tools) {
        toolHandlers.clear();
        if (tools != null) {
            for (Tool tool : tools) {
                // Declaration-only tools (no handler) are answered by their owner, never by this SDK.
                if (tool != null && tool.name != null && tool.handler != null) toolHandlers.put(tool.name, tool.handler);
            }
        }
    }

    void registerCommands(List<CommandDefinition> commands) {
        commandHandlers.clear();
        if (commands != null) {
            for (CommandDefinition command : commands) {
                if (command != null && command.name != null && command.handler != null) {
                    commandHandlers.put(command.name, command.handler);
                }
            }
        }
    }

    void registerElicitationHandler(ElicitationHandler handler) {
        this.elicitationHandler = handler;
    }

    void registerMcpAuthHandler(McpAuthHandler handler) {
        this.mcpAuthHandler = handler;
    }

    void registerHostPolicyPreCheck(HostPolicyPreCheckHandler handler) {
        this.hostPolicyPreCheckHandler = handler;
    }

    void registerSessionFsProvider(SessionFsProvider provider) {
        this.sessionFsProvider = provider;
    }

    void registerDefaultRequestHeaders(Map<String, String> headers) {
        this.defaultRequestHeaders = headers != null ? new HashMap<>(headers) : null;
    }

    SessionFsProvider getSessionFsProvider() {
        return sessionFsProvider;
    }

    void registerPermissionHandler(PermissionHandler handler) {
        this.permissionHandler = handler;
    }

    void registerUserInputHandler(UserInputHandler handler) {
        this.userInputHandler = handler;
    }

    void registerHooks(SessionHooks hooks) {
        this.hooks = hooks;
    }

    void registerExitPlanModeHandler(ExitPlanModeHandler handler) {
        this.exitPlanModeHandler = handler;
    }

    void registerShellAuthenticationHandler(ShellAuthenticationHandler handler) {
        this.shellAuthenticationHandler = handler;
    }

    void registerMemoryStore(MemoryStoreHandler handler) {
        this.memoryStoreHandler = handler;
    }

    /**
     * Answers a {@code shellAuthentication.request}: runs the handler off the request thread so a
     * {@code shellAuthentication.cancel} can release it, and answers {@code cancel} for invalid
     * requests, missing handlers, failures, and cancelled prompts. Never logs the answer.
     */
    Map<String, Object> handleShellAuthenticationRequest(Map<String, Object> params) {
        ShellAuthenticationHandler handler = shellAuthenticationHandler;
        Object requestId = params.get("requestId");
        Object program = params.get("program");
        Object prompt = params.get("prompt");
        Object inputKind = params.get("inputKind");
        if (handler == null || !(requestId instanceof String) || !(program instanceof String)
            || !(prompt instanceof String) || !SHELL_AUTH_INPUT_KINDS.contains(inputKind)) {
            return shellAuthenticationCancel();
        }
        ShellAuthenticationRequest request = new ShellAuthenticationRequest();
        request.requestId = (String) requestId;
        request.program = (String) program;
        request.prompt = (String) prompt;
        request.inputKind = (String) inputKind;
        request.command = params.get("command") instanceof String ? (String) params.get("command") : "";
        request.cwd = params.get("cwd") instanceof String ? (String) params.get("cwd") : "";

        PendingShellAuthentication pending = new PendingShellAuthentication();
        if (pendingShellAuthentications.putIfAbsent(request.requestId, pending) != null) {
            return shellAuthenticationCancel();
        }
        try {
            pending.task = CALLBACK_EXECUTOR.submit(() -> {
                try {
                    pending.result.complete(handler.handle(request, sessionId));
                } catch (Throwable t) {
                    pending.result.completeExceptionally(t);
                }
            });
            // A cancel that raced the submit must still interrupt the handler.
            if (pending.result.isCancelled()) pending.cancel();
            ShellAuthenticationResult result = pending.result.get();
            if (result == null || !"accept".equals(result.action) || result.value == null) {
                return shellAuthenticationCancel();
            }
            Map<String, Object> answer = new HashMap<>();
            answer.put("action", "accept");
            answer.put("value", result.value);
            return answer;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return shellAuthenticationCancel();
        } catch (Exception e) {
            // Cancelled, rejected, or the handler failed; the error could contain the answer, so it is not reported.
            return shellAuthenticationCancel();
        } finally {
            pendingShellAuthentications.remove(request.requestId, pending);
        }
    }

    /** Cancels a pending shell authentication prompt ({@code shellAuthentication.cancel}). */
    void cancelShellAuthentication(String requestId) {
        if (requestId == null) return;
        PendingShellAuthentication pending = pendingShellAuthentications.remove(requestId);
        if (pending != null) pending.cancel();
    }

    private void cancelPendingShellAuthentications() {
        for (String requestId : new ArrayList<>(pendingShellAuthentications.keySet())) {
            cancelShellAuthentication(requestId);
        }
    }

    private static Map<String, Object> shellAuthenticationCancel() {
        Map<String, Object> answer = new HashMap<>();
        answer.put("action", "cancel");
        return answer;
    }

    /** A shell authentication prompt whose handler can be cancelled by request ID. */
    private static final class PendingShellAuthentication {
        final CompletableFuture<ShellAuthenticationResult> result = new CompletableFuture<>();
        volatile Future<?> task;

        void cancel() {
            result.cancel(true);
            Future<?> running = task;
            if (running != null) running.cancel(true);
        }
    }

    /** Invokes the registered memory store callback for a {@code memoryStore.store} request. */
    void handleMemoryStore(Map<String, Object> params) throws Exception {
        MemoryStoreHandler handler = memoryStoreHandler;
        if (handler == null) throw new IllegalStateException("No memory store is registered");
        StoredMemory memory = new StoredMemory();
        memory.sessionId = params.get("sessionId") instanceof String ? (String) params.get("sessionId") : sessionId;
        memory.subject = params.get("subject") instanceof String ? (String) params.get("subject") : "";
        memory.fact = params.get("fact") instanceof String ? (String) params.get("fact") : "";
        memory.citations = params.get("citations") instanceof String ? (String) params.get("citations") : "";
        memory.reason = params.get("reason") instanceof String ? (String) params.get("reason") : "";
        try {
            handler.store(memory);
        } catch (Exception e) {
            throw new RuntimeException("Memory store callback failed", e);
        }
    }

    /** Registers a callback run once after this session is successfully destroyed. */
    void registerOnDestroyed(Runnable callback) {
        this.onDestroyed = callback;
    }

    ExitPlanModeResponse handleExitPlanModeRequest(Map<String, Object> params) throws Exception {
        ExitPlanModeHandler handler = exitPlanModeHandler;
        if (handler == null) {
            return new ExitPlanModeResponse(true);
        }
        ExitPlanModeRequest req = new ExitPlanModeRequest();
        req.sessionId = params.get("sessionId") instanceof String ? (String) params.get("sessionId") : sessionId;
        req.summary = stringOrNull(params.get("summary"));
        req.planContent = stringOrNull(params.get("planContent"));
        req.actions = stringList(params.get("actions"));
        req.recommendedAction = stringOrNull(params.get("recommendedAction"));
        return handler.handle(req);
    }

    /**
     * Answers a {@code hostPolicy.preCheck} request with the registered pre-check handler. The
     * handler runs on the callback executor so destroying the session cancels it.
     */
    Map<String, Object> handleHostPolicyPreCheck(Map<String, Object> params) throws Exception {
        HostPolicyPreCheckHandler handler = hostPolicyPreCheckHandler;
        if (handler == null || disconnected) {
            throw new JsonRpcClient.RequestErrorException(-32600, CopilotClient.HOST_POLICY_PRE_CHECK_UNAVAILABLE);
        }
        HostPolicyPreCheckRequest request = HostPolicyPreCheckRequest.fromMap(params);
        Future<HostPolicyPreCheckResult> task = CALLBACK_EXECUTOR.submit(() -> handler.handle(request));
        pendingHostPolicyPreChecks.add(task);
        try {
            // Checked after registering so a disconnect that raced the submit still cancels it.
            if (disconnected) task.cancel(true);
            HostPolicyPreCheckResult result = task.get();
            if (result == null) throw new IllegalStateException("Host policy pre-check handler returned no result");
            if (result.decision == null) throw new IllegalStateException("Host policy pre-check handler returned no decision");
            return result.toMap();
        } catch (java.util.concurrent.CancellationException e) {
            throw new IllegalStateException("Host policy pre-check cancelled because the session disconnected");
        } catch (java.util.concurrent.ExecutionException e) {
            Throwable cause = e.getCause() != null ? e.getCause() : e;
            if (cause instanceof Exception) throw (Exception) cause;
            throw new RuntimeException(cause);
        } finally {
            pendingHostPolicyPreChecks.remove(task);
        }
    }

    private void cancelPendingHostPolicyPreChecks() {
        for (Future<?> task : new ArrayList<>(pendingHostPolicyPreChecks)) task.cancel(true);
        pendingHostPolicyPreChecks.clear();
    }

    void dispatchEvent(SessionEvent event) {
        // Typed handlers
        CopyOnWriteArrayList<SessionEventHandler> typed = typedEventHandlers.get(event.type);
        if (typed != null) {
            for (SessionEventHandler handler : typed) {
                try { handler.handle(event); } catch (Exception ignored) {}
            }
        }
        // Wildcard handlers
        for (SessionEventHandler handler : eventHandlers) {
            try { handler.handle(event); } catch (Exception ignored) {}
        }
    }

    void dispatchEvent(Map<String, Object> eventMap) {
        SessionEvent event = SessionEvent.fromMap(eventMap);
        handleBroadcastEvent(event);
        dispatchEvent(event);
    }

    /**
     * Services the protocol 4 broadcast requests addressed to this session's handlers. Each runs off
     * the JSON-RPC reader thread (the handlers' answers are RPCs read by that thread) and is
     * answered with a session RPC:
     * <ul>
     *   <li>{@code external_tool.requested}: {@code session.tools.handlePendingToolCall}
     *       ({@code external_tool.completed} cancels a call that is still running);</li>
     *   <li>{@code permission.requested}: {@code session.permissions.handlePendingPermissionRequest};</li>
     *   <li>{@code elicitation.requested}: {@code session.ui.handlePendingElicitation};</li>
     *   <li>{@code command.execute}: {@code session.commands.handlePendingCommand};</li>
     *   <li>{@code mcp.oauth_required}: {@code session.mcp.oauth.handlePendingRequest}.</li>
     * </ul>
     * Requests for tools or handlers this session does not own are left for their owner. A
     * {@code {"success": false}} answer means another connection answered first and is not an error.
     */
    private void handleBroadcastEvent(SessionEvent event) {
        if (disconnected || event.type == null || event.data == null) return;
        switch (event.type) {
            case "external_tool.requested":
                onExternalToolRequested(event);
                break;
            case "external_tool.completed": {
                Object requestId = event.data.get("requestId");
                if (requestId instanceof String) cancelExternalTool((String) requestId);
                break;
            }
            case "permission.requested":
                onPermissionRequested(event.data);
                break;
            case "elicitation.requested":
                onElicitationRequested(event.data);
                break;
            case "command.execute":
                onCommandExecute(event.data);
                break;
            case "mcp.oauth_required":
                onMcpOAuthRequired(event.data);
                break;
            default:
                break;
        }
    }

    private void onExternalToolRequested(SessionEvent event) {
        Map<String, Object> data = event.data;
        // Another connection owns a tool declared without a handler here.
        if (Boolean.FALSE.equals(data.get("hasHandler"))) return;
        Object requestId = data.get("requestId");
        Object toolName = data.get("toolName");
        if (!(requestId instanceof String) || !(toolName instanceof String)) return;
        ToolHandler handler = toolHandlers.get((String) toolName);
        if (handler == null) return;
        ToolInvocation invocation = new ToolInvocation(sessionId, stringOrNull(data.get("toolCallId")),
            (String) toolName, data.get("arguments"));
        invocation.requestId = (String) requestId;
        invocation.traceparent = stringOrNull(data.get("traceparent"));
        invocation.tracestate = stringOrNull(data.get("tracestate"));
        invocation.agentId = event.agentId;
        startExternalTool(invocation, handler);
    }

    private void onPermissionRequested(Map<String, Object> data) {
        Object requestId = data.get("requestId");
        PermissionHandler handler = permissionHandler;
        // Requests a permissionRequest hook already resolved need no answer.
        if (!(requestId instanceof String) || Boolean.TRUE.equals(data.get("resolvedByHook")) || handler == null) return;
        PermissionRequest request = toPermissionRequest((String) requestId, data);
        submitCallback(() -> respondToPermissionRequest(handler, request));
    }

    @SuppressWarnings("unchecked")
    private static PermissionRequest toPermissionRequest(String requestId, Map<String, Object> data) {
        PermissionRequest request = new PermissionRequest();
        request.requestId = requestId;
        Object details = data.get("permissionRequest");
        if (details instanceof Map) {
            Map<String, Object> map = (Map<String, Object>) details;
            request.details = map;
            request.kind = stringOrNull(map.get("kind"));
            request.toolCallId = stringOrNull(map.get("toolCallId"));
            request.toolName = stringOrNull(map.get("toolName"));
        }
        if (data.get("promptRequest") instanceof Map) request.promptRequest = (Map<String, Object>) data.get("promptRequest");
        if (data.get("assistedApprovalAssessment") instanceof Map) {
            request.assistedApprovalAssessment = (Map<String, Object>) data.get("assistedApprovalAssessment");
        }
        request.agentMode = stringOrNull(data.get("agentMode"));
        request.permissionMode = stringOrNull(data.get("permissionMode"));
        request.ownerSessionId = stringOrNull(data.get("ownerSessionId"));
        request.programToolCallId = stringOrNull(data.get("programToolCallId"));
        return request;
    }

    /**
     * Answers a {@code permission.requested} event: the handler's decision is mapped onto the
     * protocol 4 kinds (legacy {@code approved} becomes {@code approve-once}, denied variants become
     * {@code reject}), {@code no-result} sends nothing, and a failing handler or a failed delivery
     * answers {@code user-not-available}.
     */
    private void respondToPermissionRequest(PermissionHandler handler, PermissionRequest request) {
        try {
            PermissionRequestResult result = handler.handle(request, sessionId);
            if (result != null && PermissionDecisionKind.NO_RESULT.equals(result.kind)) return;
            if (disconnected) return;
            Map<String, Object> params = sessionRequest(request.requestId);
            params.put("result", toWirePermissionDecision(result));
            if (result != null && result.decisionContext != null) params.put("decisionContext", result.decisionContext);
            client.request("session.permissions.handlePendingPermissionRequest", params);
        } catch (Throwable error) {
            if (disconnected) return;
            Map<String, Object> params = sessionRequest(request.requestId);
            params.put("result", Map.of("kind", PermissionDecisionKind.USER_NOT_AVAILABLE));
            sendQuietly("session.permissions.handlePendingPermissionRequest", params);
        }
    }

    /** Builds the wire decision for a permission handler result (null answers {@code user-not-available}). */
    static Map<String, Object> toWirePermissionDecision(PermissionRequestResult result) {
        Map<String, Object> decision = new HashMap<>();
        if (result == null) {
            decision.put("kind", PermissionDecisionKind.USER_NOT_AVAILABLE);
            return decision;
        }
        decision.put("kind", PermissionRequestResult.toWireKind(result.kind));
        if (result.feedback != null) decision.put("feedback", result.feedback);
        if (result.approval != null) decision.put("approval", result.approval);
        if (result.locationKey != null) decision.put("locationKey", result.locationKey);
        if (result.rules != null) decision.put("rules", result.rules);
        return decision;
    }

    @SuppressWarnings("unchecked")
    private void onElicitationRequested(Map<String, Object> data) {
        ElicitationHandler handler = elicitationHandler;
        Object requestId = data.get("requestId");
        if (handler == null || !(requestId instanceof String)) return;
        ElicitationContext context = new ElicitationContext();
        context.sessionId = sessionId;
        context.requestId = (String) requestId;
        context.message = stringOrNull(data.get("message"));
        context.requestedSchema = data.get("requestedSchema") instanceof Map ? (Map<String, Object>) data.get("requestedSchema") : null;
        context.mode = stringOrNull(data.get("mode"));
        context.elicitationSource = stringOrNull(data.get("elicitationSource"));
        context.url = stringOrNull(data.get("url"));
        context.meta = data.get("_meta") instanceof Map ? (Map<String, Object>) data.get("_meta") : null;
        submitCallback(() -> respondToElicitation(handler, context));
    }

    /** Answers an {@code elicitation.requested} event; a failing handler or delivery answers {@code cancel}. */
    private void respondToElicitation(ElicitationHandler handler, ElicitationContext context) {
        try {
            ElicitationResult result = handler.handle(context);
            if (disconnected) return;
            Map<String, Object> answer = new HashMap<>();
            answer.put("action", result != null && result.action != null ? result.action : "cancel");
            if (result != null && result.content != null) answer.put("content", result.content);
            if (result != null && result.meta != null) answer.put("_meta", result.meta);
            Map<String, Object> params = sessionRequest(context.requestId);
            params.put("result", answer);
            client.request("session.ui.handlePendingElicitation", params);
        } catch (Throwable error) {
            if (disconnected) return;
            Map<String, Object> params = sessionRequest(context.requestId);
            params.put("result", Map.of("action", "cancel"));
            sendQuietly("session.ui.handlePendingElicitation", params);
        }
    }

    private void onCommandExecute(Map<String, Object> data) {
        Object requestId = data.get("requestId");
        if (!(requestId instanceof String)) return;
        String commandName = stringOrNull(data.get("commandName"));
        String command = stringOrNull(data.get("command"));
        String args = stringOrNull(data.get("args"));
        submitCallback(() -> executeCommand((String) requestId, commandName, command, args));
    }

    /**
     * Answers a {@code command.execute} event: {@code {sessionId, requestId}} on success, with
     * {@code error} when the handler fails, and {@code "Unknown command: <name>"} when no handler is
     * registered for the command name.
     */
    private void executeCommand(String requestId, String commandName, String command, String args) {
        CommandHandler handler = commandName != null ? commandHandlers.get(commandName) : null;
        Map<String, Object> params = sessionRequest(requestId);
        if (handler == null) {
            params.put("error", "Unknown command: " + commandName);
            sendQuietly("session.commands.handlePendingCommand", params);
            return;
        }
        try {
            handler.handle(new CommandContext(sessionId, command, commandName, args));
        } catch (Throwable error) {
            params.put("error", errorMessage(error));
        }
        if (disconnected) return;
        sendQuietly("session.commands.handlePendingCommand", params);
    }

    private void onMcpOAuthRequired(Map<String, Object> data) {
        McpAuthHandler handler = mcpAuthHandler;
        Object requestId = data.get("requestId");
        if (handler == null || !(requestId instanceof String)) return;
        Map<String, Object> request = new HashMap<>(data);
        submitCallback(() -> respondToMcpOAuth(handler, (String) requestId, request));
    }

    /** Answers an {@code mcp.oauth_required} event with the handler's token, or {@code cancelled}. */
    private void respondToMcpOAuth(McpAuthHandler handler, String requestId, Map<String, Object> request) {
        Map<String, Object> answer = new HashMap<>();
        try {
            String token = handler.handle(request, sessionId);
            if (token != null && !token.isEmpty()) {
                answer.put("kind", "token");
                answer.put("accessToken", token);
            } else {
                answer.put("kind", "cancelled");
            }
        } catch (Throwable error) {
            answer.clear();
            answer.put("kind", "cancelled");
        }
        if (disconnected) return;
        Map<String, Object> params = sessionRequest(requestId);
        params.put("result", answer);
        if (sendQuietly("session.mcp.oauth.handlePendingRequest", params) || "cancelled".equals(answer.get("kind"))) return;
        params.put("result", Map.of("kind", "cancelled"));
        sendQuietly("session.mcp.oauth.handlePendingRequest", params);
    }

    private void startExternalTool(ToolInvocation invocation, ToolHandler handler) {
        String requestId = invocation.requestId;
        PendingExternalTool pending = new PendingExternalTool();
        // A request already in flight is a duplicate.
        if (pendingExternalTools.putIfAbsent(requestId, pending) != null) return;
        try {
            pending.future = EXTERNAL_TOOL_EXECUTOR.submit(() -> runExternalTool(invocation, handler, pending));
            // A completion that raced the submit must still interrupt the handler.
            if (pending.cancelled) pending.cancel();
        } catch (RejectedExecutionException e) {
            pendingExternalTools.remove(requestId, pending);
        }
    }

    /**
     * Runs a tool handler and answers {@code session.tools.handlePendingToolCall}. The request is
     * claimed before the answer is sent, so an {@code external_tool.completed} that arrives before
     * the answer's response cannot cancel it. A handler failure answers {@code error} (retried once
     * if its delivery fails); a result whose delivery fails is answered once with the failure.
     */
    private void runExternalTool(ToolInvocation invocation, ToolHandler handler, PendingExternalTool pending) {
        String requestId = invocation.requestId;
        boolean claimed = false;
        try {
            if (pending.cancelled || disconnected) return;
            invocation.setProgressReporter(message -> reportToolProgress(requestId, message));
            Object rawResult;
            try {
                rawResult = handler.handle(invocation.arguments, invocation);
            } finally {
                // A handler can retain its invocation; reports after it finishes do nothing.
                invocation.setProgressReporter(null);
            }
            Object result = toExternalToolResult(rawResult);
            if (!claimExternalTool(requestId, pending)) return;
            claimed = true;
            Map<String, Object> params = sessionRequest(requestId);
            params.put("result", result);
            client.request("session.tools.handlePendingToolCall", params);
        } catch (Throwable error) {
            if (claimed) {
                if (disconnected) return;
            } else if (!claimExternalTool(requestId, pending)) {
                return;
            }
            String message = errorMessage(error);
            for (int attempt = 0; attempt < (claimed ? 1 : 2); attempt++) {
                Map<String, Object> params = sessionRequest(requestId);
                params.put("error", message);
                try {
                    client.request("session.tools.handlePendingToolCall", params);
                    return;
                } catch (Exception rpcError) {
                    if (claimed || attempt > 0 || disconnected) return;
                    message = errorMessage(rpcError);
                }
            }
        } finally {
            pendingExternalTools.remove(requestId, pending);
        }
    }

    /** Sends {@code session.tools.reportProgress}; best-effort, so every failure is swallowed. */
    private void reportToolProgress(String requestId, String message) {
        if (disconnected) return;
        Map<String, Object> params = sessionRequest(requestId);
        params.put("message", message);
        sendQuietly("session.tools.reportProgress", params);
    }

    /** Claims the right to answer a request; fails once the call was cancelled or completed elsewhere. */
    private boolean claimExternalTool(String requestId, PendingExternalTool pending) {
        return !pending.cancelled && !disconnected && pendingExternalTools.remove(requestId, pending);
    }

    private void cancelExternalTool(String requestId) {
        PendingExternalTool pending = pendingExternalTools.remove(requestId);
        if (pending != null) pending.cancel();
    }

    private void cancelPendingExternalTools() {
        for (String requestId : new ArrayList<>(pendingExternalTools.keySet())) {
            cancelExternalTool(requestId);
        }
    }

    @SuppressWarnings("unchecked")
    private static Object toExternalToolResult(Object result) throws Exception {
        if (result == null) return "";
        if (result instanceof String) return result;
        if (result instanceof Map && ((Map<?, ?>) result).containsKey("textResultForLlm")) return result;
        if (result instanceof ToolResultObject) {
            Map<String, Object> wire = MAPPER.convertValue(result, Map.class);
            wire.values().removeIf(Objects::isNull);
            return wire;
        }
        return MAPPER.writeValueAsString(result);
    }

    /** An in-flight external tool call that can be cancelled by request ID. */
    private static final class PendingExternalTool {
        volatile Future<?> future;
        volatile boolean cancelled;

        void cancel() {
            cancelled = true;
            Future<?> running = future;
            if (running != null) running.cancel(true);
        }
    }

    /** Runs an event-path callback off the JSON-RPC reader thread. */
    private void submitCallback(Runnable callback) {
        try {
            CALLBACK_EXECUTOR.submit(callback);
        } catch (RejectedExecutionException ignored) {
            // The executor only rejects work while the JVM shuts down.
        }
    }

    private Map<String, Object> sessionRequest(String requestId) {
        Map<String, Object> params = new HashMap<>();
        params.put("sessionId", sessionId);
        params.put("requestId", requestId);
        return params;
    }

    /**
     * Sends an answer, swallowing failures: a lost connection leaves nothing to report and a
     * {@code {"success": false}} result (another connection answered first) is not an error.
     *
     * @return whether the request completed without an exception
     */
    private boolean sendQuietly(String method, Map<String, Object> params) {
        try {
            client.request(method, params);
            return true;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return false;
        } catch (Exception e) {
            return false;
        }
    }

    /** A non-empty message for an error (an empty error reads as success). */
    private static String errorMessage(Throwable error) {
        String message = error.getMessage();
        if (message == null || message.isEmpty()) message = error.getClass().getSimpleName();
        return message == null || message.isEmpty() ? "Error" : message;
    }

    private static String stringOrNull(Object value) {
        return value instanceof String ? (String) value : null;
    }

    private static List<String> stringList(Object value) {
        if (!(value instanceof List)) return null;
        List<String> strings = new ArrayList<>();
        for (Object item : (List<?>) value) {
            if (item instanceof String) strings.add((String) item);
        }
        return strings;
    }

    @SuppressWarnings("unchecked")
    UserInputResponse handleUserInputRequest(Map<String, Object> params) throws Exception {
        if (userInputHandler == null) {
            throw new RuntimeException("User input requested but no handler registered");
        }
        UserInputRequest req = new UserInputRequest();
        req.question = (String) params.get("question");
        req.choices = params.containsKey("choices") ? (List<String>) params.get("choices") : null;
        req.allowFreeform = (Boolean) params.get("allowFreeform");
        req.requestId = params.get("requestId") instanceof String ? (String) params.get("requestId") : null;
        req.imageAttachmentConstraints = UserInputImageAttachmentConstraints.fromMap(params.get("imageAttachmentConstraints"));
        req.meta = params.get("_meta") instanceof Map ? (Map<String, Object>) params.get("_meta") : null;
        return userInputHandler.handle(req, sessionId);
    }

    @SuppressWarnings("unchecked")
    Map<String, Object> handleHooksInvoke(String hookType, Object input) throws Exception {
        if (hooks == null) return null;
        SessionHooks.HookHandler handler = hooks.getHandler(hookType);
        if (handler == null) return null;
        Map<String, Object> inputMap = input instanceof Map ? (Map<String, Object>) input : Map.of();
        return handler.handle(inputMap, sessionId);
    }
}
