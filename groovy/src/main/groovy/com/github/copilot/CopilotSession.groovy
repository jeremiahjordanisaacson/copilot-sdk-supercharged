/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot

import com.github.copilot.Types.*
import groovy.json.JsonOutput
import groovy.transform.CompileStatic
import groovy.transform.PackageScope

import java.util.concurrent.CancellationException
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.CountDownLatch
import java.util.concurrent.ExecutionException
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors
import java.util.concurrent.Future
import java.util.concurrent.RejectedExecutionException
import java.util.concurrent.ThreadFactory
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReference

/**
 * Represents a single conversation session with the Copilot CLI.
 *
 * <p>A session maintains conversation state, handles events, and manages tool execution.
 * Sessions are created via {@link CopilotClient#createSession} or resumed via
 * {@link CopilotClient#resumeSession}.
 *
 * <pre>
 * def session = client.createSession(model: 'gpt-4')
 *
 * session.on { event ->
 *     if (event.type == 'assistant.message') {
 *         println event.data.content
 *     }
 * }
 *
 * session.sendAndWait('Hello, world!')
 * session.destroy()
 * </pre>
 */
@CompileStatic
class CopilotSession {
    private static final Set<String> SHELL_AUTH_INPUT_KINDS = Collections.unmodifiableSet(['secret', 'text', 'confirm'] as Set<String>)

    /**
     * Runs callbacks that answer the runtime with another RPC (external tools, permissions,
     * commands, elicitation, shell authentication) off the JSON-RPC reader thread.
     */
    private static final ExecutorService CALLBACK_EXECUTOR = Executors.newCachedThreadPool({ Runnable r ->
        Thread t = new Thread(r, 'copilot-session-callback')
        t.daemon = true
        t
    } as ThreadFactory)

    private final String sessionId
    private final JsonRpcClient client
    private final String workspacePath
    private final CopyOnWriteArrayList<Closure> eventHandlers = new CopyOnWriteArrayList<>()
    private final ConcurrentHashMap<String, CopyOnWriteArrayList<Closure>> typedEventHandlers = new ConcurrentHashMap<>()
    private final ConcurrentHashMap<String, Closure> toolHandlers = new ConcurrentHashMap<>()
    private volatile Closure permissionHandler
    private volatile Closure userInputHandler
    private volatile Closure elicitationHandler
    private volatile Closure exitPlanModeHandler
    private volatile Closure shellAuthenticationHandler
    private volatile Closure memoryStoreHandler
    private volatile Closure mcpAuthHandler
    private volatile Closure hostPolicyPreCheckHandler
    private volatile Map<String, Object> hooks
    private volatile Runnable onDestroyed
    /** Set once the session is destroyed or released; broadcast requests and tool progress are then ignored. */
    private volatile boolean disconnected
    private final ConcurrentHashMap<String, CommandDefinition> commandHandlers = new ConcurrentHashMap<>()
    /** In-flight shell authentication prompts keyed by request ID. */
    private final ConcurrentHashMap<String, PendingCallback> pendingShellAuthentications = new ConcurrentHashMap<>()
    /** In-flight external tool calls keyed by request ID, cancelled on {@code external_tool.completed}. */
    private final ConcurrentHashMap<String, PendingCallback> pendingExternalTools = new ConcurrentHashMap<>()
    /** In-flight host policy pre-checks, cancelled when the session disconnects. */
    private final Set<PendingCallback> pendingHostPolicyPreChecks =
        Collections.newSetFromMap(new ConcurrentHashMap<PendingCallback, Boolean>())

    CopilotSession(String sessionId, JsonRpcClient client, String workspacePath) {
        this.sessionId = sessionId
        this.client = client
        this.workspacePath = workspacePath
    }

    /** Gets the unique session identifier. */
    String getSessionId() { sessionId }

    /** Gets the workspace path (for infinite sessions). */
    String getWorkspacePath() { workspacePath }

    /**
     * Sends a message to this session.
     *
     * @param prompt the message text (convenience overload)
     * @return the message ID
     */
    String send(String prompt) throws Exception {
        send(prompt: prompt)
    }

    /**
     * Sends a message with full options.
     *
     * @param options map with keys: prompt, attachments, mode, imageOptions, requestHeaders,
     *                agentMode, displayPrompt, source ({@link MessageSource}), clientTurnId (opaque
     *                ID echoed on the turn's events), and responseSchema (a JSON schema map for
     *                structured output, sent as a {@code json_schema} response format)
     * @return the message ID
     */
    @SuppressWarnings('unchecked')
    String send(Map<String, Object> options) throws Exception {
        Map<String, Object> params = CopilotClient.buildSendPayload(sessionId, options)

        Map<String, Object> response = client.request('session.send', params)
        (String) response.messageId
    }

    /**
     * Sends a message and waits until the session becomes idle (default 60s timeout).
     *
     * @param prompt the message text
     * @return the final assistant message event, or null
     */
    SessionEvent sendAndWait(String prompt) throws Exception {
        sendAndWait(prompt: prompt)
    }

    /**
     * Sends a message with options and waits until the session becomes idle.
     *
     * @param options map with keys: prompt, attachments, mode, timeoutMs
     * @return the final assistant message event, or null
     */
    SessionEvent sendAndWait(Map<String, Object> options) throws Exception {
        long timeoutMs = (options.timeoutMs as Long) ?: 60_000L
        CountDownLatch latch = new CountDownLatch(1)
        AtomicReference<SessionEvent> lastMessage = new AtomicReference<>()
        AtomicReference<Exception> sessionError = new AtomicReference<>()

        Runnable unsubscribe = on { SessionEvent event ->
            switch (event.type) {
                case 'assistant.message':
                    lastMessage.set(event)
                    break
                case 'session.idle':
                    latch.countDown()
                    break
                case 'session.error':
                    String msg = event.data?.message?.toString() ?: 'Unknown error'
                    sessionError.set(new RuntimeException(msg))
                    latch.countDown()
                    break
            }
        }

        try {
            send(options)
            if (!latch.await(timeoutMs, TimeUnit.MILLISECONDS)) {
                throw new RuntimeException("Timeout after ${timeoutMs}ms waiting for session.idle")
            }
            if (sessionError.get() != null) {
                throw sessionError.get()
            }
            lastMessage.get()
        } finally {
            unsubscribe.run()
        }
    }

    /**
     * Subscribes to all events from this session.
     *
     * @param handler closure receiving (SessionEvent event)
     * @return a Runnable that unsubscribes the handler when called
     */
    Runnable on(Closure handler) {
        eventHandlers.add(handler)
        return { eventHandlers.remove(handler) } as Runnable
    }

    /**
     * Subscribes to a specific event type.
     *
     * @param eventType the event type (e.g., 'assistant.message')
     * @param handler closure receiving (SessionEvent event)
     * @return a Runnable that unsubscribes the handler when called
     */
    Runnable on(String eventType, Closure handler) {
        typedEventHandlers.computeIfAbsent(eventType) { new CopyOnWriteArrayList<Closure>() }.add(handler)
        return {
            CopyOnWriteArrayList<Closure> handlers = typedEventHandlers.get(eventType)
            handlers?.remove(handler)
        } as Runnable
    }

    /** Retrieves all events and messages from this session's history. */
    @SuppressWarnings('unchecked')
    List<SessionEvent> getMessages() throws Exception {
        Map<String, Object> response = client.request('session.getMessages', [sessionId: sessionId])
        List<Map<String, Object>> events = (List<Map<String, Object>>) response?.events
        if (!events) return []

        events.collect { Map<String, Object> eventMap ->
            new SessionEvent().with {
                type = (String) eventMap.type
                data = eventMap
                it
            }
        }
    }

    /** Retrieves metadata for this session. */
    Map<String, Object> getMetadata() throws Exception {
        client.request('session.getMetadata', [sessionId: sessionId])
    }

    /**
     * Destroys this session and releases resources. Sends {@code session.detach} (falling back to
     * {@code session.destroy} on older runtimes), so on-disk session state is kept for a later resume.
     */
    void destroy() throws Exception {
        Map<String, Object> params = [sessionId: sessionId] as Map<String, Object>
        try {
            Map<String, Object> result = client.request('session.detach', params)
            if (result?.success == false) {
                throw new RuntimeException("Failed to detach session ${sessionId}: ${result.error ?: 'Unknown error'}")
            }
        } catch (Exception e) {
            if (!JsonRpcClient.isMethodNotFound(e, 'session.detach')) throw e
            client.request('session.destroy', params)
        }
        markDisconnected()
    }

    /**
     * Releases this session's local state without an RPC: cancels pending callbacks, clears every
     * handler (so later broadcast requests and tool progress reports are ignored), and runs the
     * destroy callback. Internal; called by {@link #destroy} and by the client.
     */
    void markDisconnected() {
        disconnected = true
        cancelPending(pendingShellAuthentications)
        cancelPending(pendingExternalTools)
        for (PendingCallback pending : new ArrayList<PendingCallback>(pendingHostPolicyPreChecks)) {
            pending.cancel()
        }
        eventHandlers.clear()
        typedEventHandlers.clear()
        toolHandlers.clear()
        commandHandlers.clear()
        permissionHandler = null
        elicitationHandler = null
        exitPlanModeHandler = null
        shellAuthenticationHandler = null
        memoryStoreHandler = null
        mcpAuthHandler = null
        hostPolicyPreCheckHandler = null
        hooks = null
        Runnable callback = onDestroyed
        onDestroyed = null
        callback?.run()
    }

    /** Whether the session was destroyed or released. */
    boolean isDisconnected() { disconnected }

    /** Aborts the currently processing message. */
    void abort() throws Exception {
        client.request('session.abort', [sessionId: sessionId])
    }

    /**
     * Changes the Auto routing preference without changing the selected model (experimental).
     * Sends {@code session.model.switchAutoTier}; the runtime commits it on a later turn that uses
     * the {@code auto} model.
     *
     * @param autoTier the routing preference (see {@link AutoTier}), or null to return to default routing
     * @return the acknowledgement ({@code status}, {@code effectiveAutoTier}, {@code pendingAutoTier}, ...)
     */
    Map<String, Object> setAutoTier(String autoTier) throws Exception {
        client.request('session.model.switchAutoTier', [sessionId: sessionId, autoTier: autoTier] as Map<String, Object>)
    }

    /**
     * Returns the session's effective enterprise managed settings snapshot. Parse its
     * {@code policyHelperFailure} member with {@link PolicyHelperFailure#fromMap}.
     *
     * @return the managed settings snapshot
     */
    Map<String, Object> getManagedSettings() throws Exception {
        client.request('session.managedSettings.get', [sessionId: sessionId] as Map<String, Object>)
    }

    /**
     * Runs a fresh Policy Helper evaluation and returns the resulting managed settings snapshot.
     *
     * @return the managed settings snapshot after the recheck settles
     */
    Map<String, Object> recheckPolicyHelper() throws Exception {
        client.request('session.managedSettings.recheckPolicyHelper', [sessionId: sessionId] as Map<String, Object>)
    }

    /**
     * Changes the session's permission mode. A refused change reports {@code success == false} with
     * the authoritative mode and, when known, a {@code reason} such as
     * {@link PermissionModeRefusalReason#MANAGED_POLICY}.
     *
     * @param mode the permission mode (see {@link PermissionMode})
     * @return the result of the change
     */
    PermissionModeResult setPermissionMode(String mode) throws Exception {
        PermissionModeResult.fromMap(client.request('session.permissions.setMode',
            [sessionId: sessionId, mode: mode] as Map<String, Object>))
    }

    /**
     * Returns the session's permission capabilities ({@code session.permissions.getCapabilities},
     * experimental).
     *
     * @return the capabilities; {@code hostPolicyPreCheck} is null on runtimes without the pre-check
     */
    PermissionsCapabilities getPermissionCapabilities() throws Exception {
        PermissionsCapabilities.fromMap(client.request('session.permissions.getCapabilities',
            [sessionId: sessionId] as Map<String, Object>))
    }

    /**
     * Configures the session's permissions ({@code session.permissions.configure}, experimental).
     *
     * @param params a {@link PermissionsConfigureParams} or a map of the wire fields (for example
     *               {@code [hostPolicyPreCheck: [enabled: true, policyRevision: 1]]}); null values are not sent
     * @return the raw result ({@code success})
     */
    @SuppressWarnings('unchecked')
    Map<String, Object> configurePermissions(Object params) throws Exception {
        Map<String, Object> wire = [sessionId: sessionId] as Map<String, Object>
        Map<String, Object> fields = params instanceof PermissionsConfigureParams
            ? ((PermissionsConfigureParams) params).toMap()
            : (Map<String, Object>) params
        fields?.each { String key, Object value -> if (value != null && key != 'sessionId') wire.put(key, value) }
        client.request('session.permissions.configure', wire)
    }

    /**
     * Sends {@code session.tools.reportProgress} for a pending external tool call (experimental raw
     * wrapper). Unlike {@link ToolInvocation#reportProgress}, which tool handlers should use, it
     * throws on RPC errors; runtimes without the method (CLI 1.0.113) answer method-not-found.
     *
     * @param requestId the pending request ID ({@link ToolInvocation#requestId})
     * @param message the progress message
     */
    void reportToolProgress(String requestId, String message) throws Exception {
        client.request('session.tools.reportProgress',
            [sessionId: sessionId, requestId: requestId, message: message] as Map<String, Object>)
    }

    // --- Internal methods ---

    void registerTools(List<Tool> tools) {
        toolHandlers.clear()
        tools?.each { Tool tool ->
            // Declaration-only tools (no handler) are sent with hasHandler: false and left to other connections.
            if (tool.handler != null) toolHandlers.put(tool.name, tool.handler)
        }
    }

    void registerPermissionHandler(Closure handler) {
        this.permissionHandler = handler
    }

    void registerUserInputHandler(Closure handler) {
        this.userInputHandler = handler
    }

    void registerElicitationHandler(Closure handler) {
        this.elicitationHandler = handler
    }

    void registerExitPlanModeHandler(Closure handler) {
        this.exitPlanModeHandler = handler
    }

    void registerCommands(List<CommandDefinition> commands) {
        commandHandlers.clear()
        commands?.each { CommandDefinition cmd ->
            commandHandlers.put(cmd.name, cmd)
        }
    }

    /** Registers the hook closures ({@code onPreToolUse}, {@code onSubagentStart}, ...) served via {@code hooks.invoke}. */
    void registerHooks(Map<String, Object> hooks) {
        this.hooks = hooks
    }

    void registerShellAuthenticationHandler(Closure handler) {
        this.shellAuthenticationHandler = handler
    }

    void registerMemoryStore(Closure handler) {
        this.memoryStoreHandler = handler
    }

    /** Registers the MCP OAuth closure answering {@code mcp.oauth_required} events. */
    void registerMcpAuthHandler(Closure handler) {
        this.mcpAuthHandler = handler
    }

    /** Registers the host policy pre-check closure ({@link HostPolicyPreCheckOptions#onRequest}). */
    void registerHostPolicyPreCheck(Closure handler) {
        this.hostPolicyPreCheckHandler = handler
    }

    /** Whether a host policy pre-check closure is registered. */
    boolean hasHostPolicyPreCheck() {
        hostPolicyPreCheckHandler != null
    }

    /**
     * Answers a {@code hostPolicy.preCheck} request with the registered closure. The closure runs on
     * a callback thread that is interrupted when the session disconnects, which answers the request
     * with an error.
     *
     * @return the wire result ({@code decision}, {@code policyRevision})
     */
    @SuppressWarnings('unchecked')
    Map<String, Object> handleHostPolicyPreCheck(Map<String, Object> params) throws Exception {
        Closure handler = hostPolicyPreCheckHandler
        if (handler == null) {
            throw new JsonRpcClient.ResponseError(-32600, 'Host policy pre-check owner is unavailable')
        }
        PendingCallback pending = new PendingCallback()
        pendingHostPolicyPreChecks.add(pending)
        try {
            pending.task = CALLBACK_EXECUTOR.submit({
                try {
                    pending.result.complete(runHostPolicyPreCheck(handler, params))
                } catch (Throwable t) {
                    pending.result.completeExceptionally(t)
                }
            } as Runnable)
            // A disconnect that raced the submit must still cancel the call.
            if (disconnected) pending.cancel()
            return (Map<String, Object>) pending.result.get()
        } catch (CancellationException ignored) {
            throw new IllegalStateException('Host policy pre-check cancelled: the session disconnected')
        } catch (ExecutionException e) {
            Throwable cause = e.cause ?: e
            if (cause instanceof Exception) throw (Exception) cause
            throw new RuntimeException(cause.message ?: cause.class.name, cause)
        } finally {
            pendingHostPolicyPreChecks.remove(pending)
        }
    }

    /** Runs a pre-check closure and converts its answer to the wire result. Internal. */
    @PackageScope
    @SuppressWarnings('unchecked')
    static Map<String, Object> runHostPolicyPreCheck(Closure handler, Map<String, Object> params) throws Exception {
        HostPolicyPreCheckRequest request = HostPolicyPreCheckRequest.fromMap(params)
        Object answer = handler.call(request)
        String decision
        Object revision = null
        if (answer instanceof HostPolicyPreCheckResult) {
            decision = ((HostPolicyPreCheckResult) answer).decision
            revision = ((HostPolicyPreCheckResult) answer).policyRevision
        } else if (answer instanceof Map) {
            decision = ((Map<String, Object>) answer).get('decision')?.toString()
            revision = ((Map<String, Object>) answer).get('policyRevision')
        } else {
            decision = answer?.toString()
        }
        if (decision != HostPolicyPreCheckDecision.APPROVE && decision != HostPolicyPreCheckDecision.DEFER) {
            throw new IllegalStateException("Invalid host policy pre-check decision: ${decision} (expected 'approve' or 'defer')")
        }
        long policyRevision = revision instanceof Number ? ((Number) revision).longValue() : request.policyRevision
        new HostPolicyPreCheckResult(decision, policyRevision).toMap()
    }

    /** Registers a callback run once after this session is successfully destroyed. */
    void registerOnDestroyed(Runnable callback) {
        this.onDestroyed = callback
    }

    /**
     * Invokes the hook closure for {@code hookType} (for example {@code subagentStart} runs
     * {@code onSubagentStart}). Closures receive {@code (input, sessionId)}.
     *
     * @return the hook output map, or null when no hook is registered or it returned no map
     */
    Object handleHooksInvoke(String hookType, Object input) throws Exception {
        Map<String, Object> registered = hooks
        if (registered == null || !hookType) return null
        Object handler = registered.get('on' + hookType.substring(0, 1).toUpperCase() + hookType.substring(1))
        if (!(handler instanceof Closure)) return null
        Closure closure = (Closure) handler
        Object output = closure.maximumNumberOfParameters >= 2 ? closure.call(input, sessionId) : closure.call(input)
        output instanceof Map ? output : null
    }

    /**
     * Answers a {@code shellAuthentication.request}: runs the handler off the request thread so a
     * {@code shellAuthentication.cancel} can release it, and answers {@code cancel} for invalid
     * requests, missing handlers, failures, and cancelled prompts. Never logs the answer.
     */
    @SuppressWarnings('unchecked')
    Map<String, Object> handleShellAuthenticationRequest(Map<String, Object> params) {
        Closure handler = shellAuthenticationHandler
        Object requestId = params.get('requestId')
        Object program = params.get('program')
        Object prompt = params.get('prompt')
        Object inputKind = params.get('inputKind')
        if (handler == null || !(requestId instanceof String) || !(program instanceof String)
                || !(prompt instanceof String) || !SHELL_AUTH_INPUT_KINDS.contains(inputKind)) {
            return shellAuthenticationCancel()
        }
        ShellAuthenticationRequest request = new ShellAuthenticationRequest()
        request.requestId = (String) requestId
        request.program = (String) program
        request.prompt = (String) prompt
        request.inputKind = (String) inputKind
        Object command = params.get('command')
        Object cwd = params.get('cwd')
        request.command = command instanceof String ? (String) command : ''
        request.cwd = cwd instanceof String ? (String) cwd : ''

        PendingCallback pending = new PendingCallback()
        if (pendingShellAuthentications.putIfAbsent(request.requestId, pending) != null) {
            return shellAuthenticationCancel()
        }
        try {
            pending.task = CALLBACK_EXECUTOR.submit({
                try {
                    Object reply = handler.maximumNumberOfParameters >= 2 ? handler.call(request, sessionId) : handler.call(request)
                    pending.result.complete(reply)
                } catch (Throwable t) {
                    pending.result.completeExceptionally(t)
                }
            } as Runnable)
            // A cancel that raced the submit must still interrupt the handler.
            if (pending.cancelled) pending.cancel()
            Object answer = pending.result.get()
            String action = null
            Object value = null
            if (answer instanceof ShellAuthenticationResult) {
                action = ((ShellAuthenticationResult) answer).action
                value = ((ShellAuthenticationResult) answer).value
            } else if (answer instanceof Map) {
                Map<String, Object> map = (Map<String, Object>) answer
                action = map.get('action')?.toString()
                value = map.get('value')
            }
            if (action != 'accept' || value == null) return shellAuthenticationCancel()
            return [action: 'accept', value: value.toString()] as Map<String, Object>
        } catch (Exception ignored) {
            // Cancelled, interrupted, or the handler failed; the error could contain the answer, so it is not reported.
            return shellAuthenticationCancel()
        } finally {
            pendingShellAuthentications.remove(request.requestId, pending)
        }
    }

    /** Cancels a pending shell authentication prompt ({@code shellAuthentication.cancel}). */
    void cancelShellAuthentication(String requestId) {
        if (requestId == null) return
        PendingCallback pending = pendingShellAuthentications.remove(requestId)
        pending?.cancel()
    }

    private static Map<String, Object> shellAuthenticationCancel() {
        [action: 'cancel'] as Map<String, Object>
    }

    /** Invokes the registered memory store closure for a {@code memoryStore.store} request. */
    void handleMemoryStore(Map<String, Object> params) throws Exception {
        Closure handler = memoryStoreHandler
        if (handler == null) throw new IllegalStateException('No memory store is registered')
        StoredMemory memory = new StoredMemory()
        Object owner = params.get('sessionId')
        memory.sessionId = owner instanceof String ? (String) owner : sessionId
        memory.subject = stringOrEmpty(params.get('subject'))
        memory.fact = stringOrEmpty(params.get('fact'))
        memory.citations = stringOrEmpty(params.get('citations'))
        memory.reason = stringOrEmpty(params.get('reason'))
        try {
            handler.call(memory)
        } catch (Exception e) {
            throw new RuntimeException('Memory store callback failed', e)
        }
    }

    private static String stringOrEmpty(Object value) {
        value instanceof String ? (String) value : ''
    }

    private static void cancelPending(ConcurrentHashMap<String, PendingCallback> pending) {
        for (String requestId : new ArrayList<String>(pending.keySet())) {
            PendingCallback callback = pending.remove(requestId)
            callback?.cancel()
        }
    }

    /** An in-flight callback that a cancel or completion notice can interrupt. */
    private static final class PendingCallback {
        public final CompletableFuture<Object> result = new CompletableFuture<Object>()
        public volatile Future<?> task
        public volatile boolean cancelled

        void cancel() {
            cancelled = true
            result.cancel(true)
            Future<?> running = task
            if (running != null) running.cancel(true)
        }
    }

    Closure getToolHandler(String name) {
        toolHandlers.get(name)
    }

    void dispatchEvent(SessionEvent event) {
        // Typed handlers
        CopyOnWriteArrayList<Closure> typed = typedEventHandlers.get(event.type)
        typed?.each { Closure handler ->
            try { handler.call(event) } catch (Exception ignored) {}
        }
        // Wildcard handlers
        eventHandlers.each { Closure handler ->
            try { handler.call(event) } catch (Exception ignored) {}
        }
    }

    @SuppressWarnings('unchecked')
    void dispatchEvent(Map<String, Object> eventMap) {
        String eventType = (String) eventMap.type
        Map<String, Object> eventData = eventMap.data instanceof Map ? (Map<String, Object>) eventMap.data : [:] as Map<String, Object>

        // Broadcast requests are answered off the reader thread: each answer is another RPC.
        handleBroadcastEvent(eventType, eventData)

        SessionEvent event = new SessionEvent()
        event.type = eventType
        event.data = eventData
        event.id = eventMap.id as String
        event.timestamp = eventMap.timestamp as String
        event.parentId = eventMap.parentId as String
        event.agentId = eventMap.agentId as String
        Object ephemeral = eventMap.ephemeral
        event.ephemeral = ephemeral instanceof Boolean ? (Boolean) ephemeral : null
        event.occurredAt = eventMap.occurredAt as String
        dispatchEvent(event)
    }

    private static void submitCallback(Closure work) {
        try {
            CALLBACK_EXECUTOR.submit(work as Runnable)
        } catch (RejectedExecutionException ignored) {
            // The executor only rejects work while the JVM shuts down.
        }
    }

    private static String errorMessage(Throwable t) {
        t.message ?: t.class.name
    }

    /**
     * Services the protocol 4 broadcast requests. Each handler runs on a callback thread and is
     * answered with a session RPC: {@code external_tool.requested} with
     * {@code session.tools.handlePendingToolCall} ({@code external_tool.completed} stops tracking a
     * call that was not answered yet), {@code permission.requested} with
     * {@code session.permissions.handlePendingPermissionRequest}, {@code elicitation.requested} with
     * {@code session.ui.handlePendingElicitation}, {@code command.execute} with
     * {@code session.commands.handlePendingCommand}, and {@code mcp.oauth_required} with
     * {@code session.mcp.oauth.handlePendingRequest}. Requests this session cannot answer (a tool
     * it does not own, no handler registered) are left to the other connections.
     */
    @SuppressWarnings('unchecked')
    private void handleBroadcastEvent(String eventType, Map<String, Object> data) {
        Object rawRequestId = data.get('requestId')
        if (disconnected || !(rawRequestId instanceof String)) return
        String requestId = (String) rawRequestId
        if (eventType == 'external_tool.requested') {
            Object toolName = data.get('toolName')
            if (!(toolName instanceof String) || data.get('hasHandler') == false) return
            Closure handler = toolHandlers.get((String) toolName)
            if (handler != null) startExternalTool(requestId, data, handler)
        } else if (eventType == 'external_tool.completed') {
            PendingCallback pending = pendingExternalTools.remove(requestId)
            pending?.cancel()
        } else if (eventType == 'permission.requested') {
            Closure handler = permissionHandler
            if (handler == null || data.get('resolvedByHook') == true) return
            submitCallback { respondToPermissionRequest(requestId, data, handler) }
        } else if (eventType == 'elicitation.requested') {
            Closure handler = elicitationHandler
            if (handler == null) return
            submitCallback { handleElicitationRequest(requestId, data, handler) }
        } else if (eventType == 'command.execute') {
            submitCallback {
                handleCommandExecute(requestId, data.get('commandName') as String, data.get('command') as String,
                    data.get('args') as String)
            }
        } else if (eventType == 'mcp.oauth_required') {
            Closure handler = mcpAuthHandler
            if (handler == null) return
            submitCallback { respondToMcpAuthRequest(requestId, data, handler) }
        }
    }

    private void startExternalTool(String requestId, Map<String, Object> data, Closure handler) {
        PendingCallback pending = new PendingCallback()
        if (pendingExternalTools.putIfAbsent(requestId, pending) != null) return
        try {
            pending.task = CALLBACK_EXECUTOR.submit({
                runExternalTool(requestId, data, handler, pending)
            } as Runnable)
            // A completion that raced the submit must still interrupt the handler.
            if (pending.cancelled) pending.cancel()
        } catch (RejectedExecutionException ignored) {
            pendingExternalTools.remove(requestId, pending)
        }
    }

    /**
     * Runs a tool handler and answers with {@code session.tools.handlePendingToolCall}. The call is
     * claimed before the answer is sent, so an {@code external_tool.completed} that arrives before
     * the answer's response does not cancel it; a call completed elsewhere first is not answered.
     */
    private void runExternalTool(String requestId, Map<String, Object> data, Closure handler, PendingCallback pending) {
        try {
            if (pending.cancelled) return
            Object toolCallId = data.get('toolCallId')
            ToolInvocation invocation = new ToolInvocation(sessionId, toolCallId instanceof String ? (String) toolCallId : null,
                data.get('toolName') as String, data.get('arguments'))
            invocation.requestId = requestId
            invocation.bindProgressReporter { String message ->
                if (!disconnected) reportToolProgress(requestId, message)
            }
            Map<String, Object> answer = [sessionId: sessionId, requestId: requestId] as Map<String, Object>
            try {
                Object result
                try {
                    result = handler.maximumNumberOfParameters >= 2
                        ? handler.call(invocation.arguments, invocation)
                        : handler.call(invocation.arguments)
                } finally {
                    // A handler can keep its invocation; progress ends with the call.
                    invocation.releaseProgressReporter()
                }
                Object wire = toExternalToolResult(result)
                // A result that cannot be encoded as JSON would never reach the runtime and leave
                // the call unanswered, so answer with the error instead.
                JsonOutput.toJson(wire)
                answer.result = wire
            } catch (Throwable t) {
                answer.error = errorMessage(t)
            }
            if (!claimExternalTool(requestId, pending)) return
            try {
                client.request('session.tools.handlePendingToolCall', answer)
            } catch (Exception ignored) {
                // Connection lost or RPC error; a {success: false} answer is not an error either.
            }
        } finally {
            pendingExternalTools.remove(requestId, pending)
        }
    }

    /** Claims the right to answer a request; fails once the call was cancelled or completed elsewhere. */
    private boolean claimExternalTool(String requestId, PendingCallback pending) {
        !disconnected && !pending.cancelled && pendingExternalTools.remove(requestId, pending)
    }

    @SuppressWarnings('unchecked')
    private static Object toExternalToolResult(Object result) {
        if (result == null) return ''
        if (result instanceof CharSequence) return result.toString()
        if (result instanceof Map && ((Map) result).containsKey('textResultForLlm')) return result
        if (result instanceof ToolResultObject) {
            ToolResultObject r = (ToolResultObject) result
            Map<String, Object> wire = [textResultForLlm: r.textResultForLlm ?: '', resultType: r.resultType ?: 'success'] as Map<String, Object>
            if (r.error != null) wire.error = r.error
            if (r.sessionLog != null) wire.sessionLog = r.sessionLog
            if (r.toolTelemetry) wire.toolTelemetry = r.toolTelemetry
            return wire
        }
        JsonOutput.toJson(result)
    }

    /**
     * Runs the permission handler for a {@code permission.requested} event and answers with
     * {@code session.permissions.handlePendingPermissionRequest} ({@code user-not-available} when
     * the handler throws; no answer for {@code no-result}).
     */
    @SuppressWarnings('unchecked')
    private void respondToPermissionRequest(String requestId, Map<String, Object> data, Closure handler) {
        Map<String, Object> answer = [sessionId: sessionId, requestId: requestId] as Map<String, Object>
        try {
            PermissionRequest request = toPermissionRequest(data.get('permissionRequest'))
            request.requestId = requestId
            if (data.get('promptRequest') instanceof Map) request.promptRequest = (Map<String, Object>) data.get('promptRequest')
            request.agentMode = data.get('agentMode') as String
            request.permissionMode = data.get('permissionMode') as String
            request.ownerSessionId = data.get('ownerSessionId') as String
            if (data.get('assistedApprovalAssessment') instanceof Map) {
                request.assistedApprovalAssessment = (Map<String, Object>) data.get('assistedApprovalAssessment')
            }
            request.programToolCallId = data.get('programToolCallId') as String
            Object result = handler.maximumNumberOfParameters >= 2 ? handler.call(request, sessionId) : handler.call(request)
            Map<String, Object> decision = toPermissionDecision(result)
            if (decision == null) return
            answer.result = decision
            Object context = result instanceof PermissionRequestResult
                ? ((PermissionRequestResult) result).decisionContext
                : (result instanceof Map ? ((Map) result).get('decisionContext') : null)
            if (context != null) answer.decisionContext = context
        } catch (Throwable ignored) {
            answer.remove('decisionContext')
            answer.result = [kind: PermissionResultKind.USER_NOT_AVAILABLE] as Map<String, Object>
        }
        if (disconnected) return
        try {
            client.request('session.permissions.handlePendingPermissionRequest', answer)
        } catch (Exception ignored) {
            // Connection lost or RPC error; a {success: false} answer is not an error either.
        }
    }

    @SuppressWarnings('unchecked')
    private static PermissionRequest toPermissionRequest(Object request) {
        PermissionRequest req = new PermissionRequest()
        if (request instanceof Map) {
            Map<String, Object> map = (Map<String, Object>) request
            req.kind = map.get('kind') as String
            req.toolCallId = map.get('toolCallId') as String
            req.details = map
        }
        req
    }

    /** Legacy permission result kinds sent as {@code approve-once}; every {@code denied-...} kind is sent as {@code reject}. */
    private static final Set<String> LEGACY_APPROVED_KINDS = Collections.unmodifiableSet(['approved'] as Set<String>)

    /**
     * The protocol 4 decision for a permission handler result, or null for {@code no-result}.
     * Legacy kinds map to {@code approve-once} / {@code reject}; a map result keeps its other wire
     * fields (for example {@code approval} and {@code locationKey} of {@code approve-for-location}).
     */
    @SuppressWarnings('unchecked')
    private static Map<String, Object> toPermissionDecision(Object result) {
        String kind
        String feedback = null
        Map<String, Object> fields = [:]
        if (result instanceof PermissionRequestResult) {
            kind = ((PermissionRequestResult) result).kind
            feedback = ((PermissionRequestResult) result).feedback
        } else if (result instanceof Map) {
            Map<Object, Object> map = (Map<Object, Object>) result
            kind = map.get('kind')?.toString()
            Object text = map.get('feedback')
            feedback = text instanceof CharSequence ? text.toString() : null
            map.each { Object key, Object value ->
                String name = String.valueOf(key)
                if (value != null && name != 'kind' && name != 'decisionContext') fields.put(name, value)
            }
        } else {
            kind = result?.toString()
        }
        if (kind == PermissionResultKind.NO_RESULT) return null
        if (kind == null) return [kind: PermissionResultKind.USER_NOT_AVAILABLE] as Map<String, Object>
        if (LEGACY_APPROVED_KINDS.contains(kind)) return [kind: PermissionResultKind.APPROVE_ONCE] as Map<String, Object>
        if (kind == PermissionResultKind.REJECT || kind.startsWith('denied')) {
            Map<String, Object> reject = [kind: PermissionResultKind.REJECT] as Map<String, Object>
            if (feedback != null) reject.feedback = feedback
            return reject
        }
        Map<String, Object> decision = [kind: kind] as Map<String, Object>
        decision.putAll(fields)
        decision
    }

    /**
     * Runs the command handler for a {@code command.execute} event and answers with
     * {@code session.commands.handlePendingCommand}: an {@code error} when the handler throws, and
     * {@code Unknown command: <name>} when no handler is registered for the command.
     */
    private void handleCommandExecute(String requestId, String commandName, String command, String args) {
        CommandDefinition cmd = commandName != null ? commandHandlers.get(commandName) : null
        Map<String, Object> answer = [sessionId: sessionId, requestId: requestId] as Map<String, Object>
        if (cmd == null || cmd.handler == null) {
            answer.error = "Unknown command: ${commandName}".toString()
        } else {
            try {
                CommandContext ctx = new CommandContext()
                ctx.sessionId = this.sessionId
                ctx.command = command
                ctx.commandName = commandName
                ctx.args = args
                cmd.handler.call(ctx)
            } catch (Throwable t) {
                answer.error = errorMessage(t)
            }
            if (disconnected) return
        }
        try {
            client.request('session.commands.handlePendingCommand', answer)
        } catch (Exception ignored) {
            // Connection lost or RPC error: nothing more to report.
        }
    }

    /**
     * Runs the elicitation handler for an {@code elicitation.requested} event and answers with
     * {@code session.ui.handlePendingElicitation} ({@code cancel} when the handler throws).
     */
    @SuppressWarnings('unchecked')
    private void handleElicitationRequest(String requestId, Map<String, Object> data, Closure handler) {
        Map<String, Object> resultMap
        try {
            ElicitationContext ctx = new ElicitationContext()
            ctx.sessionId = this.sessionId
            ctx.message = data.get('message') as String
            ctx.requestedSchema = data.get('requestedSchema')
            ctx.mode = data.get('mode') as String
            ctx.elicitationSource = data.get('elicitationSource') as String
            ctx.url = data.get('url') as String
            ctx.requestId = requestId
            ctx.meta = data.get('_meta') instanceof Map ? (Map<String, Object>) data.get('_meta') : null
            Object result = handler.call(ctx)
            if (result instanceof ElicitationResult) {
                ElicitationResult er = (ElicitationResult) result
                resultMap = [action: er.action ?: 'cancel'] as Map<String, Object>
                if (er.content != null) resultMap.content = er.content
                if (er.meta != null) resultMap._meta = er.meta
            } else if (result instanceof Map && ((Map) result).get('action') != null) {
                resultMap = (Map<String, Object>) result
            } else {
                resultMap = [action: 'cancel'] as Map<String, Object>
            }
        } catch (Throwable ignored) {
            resultMap = [action: 'cancel'] as Map<String, Object>
        }
        if (disconnected) return
        try {
            client.request('session.ui.handlePendingElicitation',
                [sessionId: sessionId, requestId: requestId, result: resultMap] as Map<String, Object>)
        } catch (Exception ignored) {
            // Connection lost or RPC error: nothing more to report.
        }
    }

    /**
     * Runs the MCP OAuth closure for an {@code mcp.oauth_required} event and answers with
     * {@code session.mcp.oauth.handlePendingRequest} ({@code cancelled} when it throws or returns
     * no token).
     */
    private void respondToMcpAuthRequest(String requestId, Map<String, Object> data, Closure handler) {
        Map<String, Object> result
        try {
            Object answer = handler.maximumNumberOfParameters >= 2 ? handler.call(data, sessionId) : handler.call(data)
            result = toMcpAuthResult(answer, data.get('runtimeRefreshSupported') == true)
        } catch (Throwable ignored) {
            result = [kind: 'cancelled'] as Map<String, Object>
        }
        if (disconnected) return
        try {
            client.request('session.mcp.oauth.handlePendingRequest',
                [sessionId: sessionId, requestId: requestId, result: result] as Map<String, Object>)
        } catch (Exception ignored) {
            // Connection lost or RPC error: nothing more to report.
        }
    }

    @SuppressWarnings('unchecked')
    private static Map<String, Object> toMcpAuthResult(Object answer, boolean runtimeRefreshSupported) {
        if (!(answer instanceof Map)) return [kind: 'cancelled'] as Map<String, Object>
        Map<String, Object> map = (Map<String, Object>) answer
        Object kind = map.get('kind')
        Object token = map.get('accessToken')
        if (kind == 'cancelled') return [kind: 'cancelled'] as Map<String, Object>
        if (token instanceof CharSequence && token.toString()) {
            Map<String, Object> wire = [kind: 'token', accessToken: token.toString()] as Map<String, Object>
            if (map.get('tokenType') != null) wire.tokenType = map.get('tokenType').toString()
            if (map.get('expiresIn') instanceof Number) wire.expiresIn = map.get('expiresIn')
            return wire
        }
        if (kind == 'runtimeRefresh' && runtimeRefreshSupported) return [kind: 'runtimeRefresh'] as Map<String, Object>
        [kind: 'cancelled'] as Map<String, Object>
    }

    @SuppressWarnings('unchecked')
    PermissionRequestResult handlePermissionRequest(Object request) throws Exception {
        if (permissionHandler == null) {
            return new PermissionRequestResult('denied-no-approval-rule-and-could-not-request-from-user')
        }
        PermissionRequest req = toPermissionRequest(request)
        Object result = permissionHandler.call(req, sessionId)
        if (result instanceof Map) {
            Map<String, Object> map = (Map<String, Object>) result
            PermissionRequestResult converted = new PermissionRequestResult(map.get('kind') as String)
            converted.rules = (List<Object>) map.get('rules')
            converted.decisionContext = (Map<String, Object>) map.get('decisionContext')
            converted.feedback = map.get('feedback') as String
            return converted
        }
        if (result instanceof CharSequence) return new PermissionRequestResult(result.toString())
        (PermissionRequestResult) result
    }

    ExitPlanModeResponse handleExitPlanModeRequest(Map<String, Object> params) throws Exception {
        if (exitPlanModeHandler == null) {
            return new ExitPlanModeResponse(true)
        }
        ExitPlanModeRequest req = new ExitPlanModeRequest()
        req.sessionId = (String) params.get('sessionId')
        (ExitPlanModeResponse) exitPlanModeHandler.call(req)
    }

    @SuppressWarnings('unchecked')
    UserInputResponse handleUserInputRequest(Map<String, Object> params) throws Exception {
        if (userInputHandler == null) {
            throw new RuntimeException('User input requested but no handler registered')
        }
        UserInputRequest req = new UserInputRequest().with {
            question = (String) params.question
            choices = params.containsKey('choices') ? (List<String>) params.choices : null
            allowFreeform = (Boolean) params.allowFreeform
            requestId = params.requestId instanceof String ? (String) params.requestId : null
            imageAttachmentConstraints = UserInputImageAttachmentConstraints.fromMap(params.imageAttachmentConstraints)
            meta = params._meta instanceof Map ? (Map<String, Object>) params._meta : null
            it
        }
        (UserInputResponse) userInputHandler.call(req, sessionId)
    }
}
