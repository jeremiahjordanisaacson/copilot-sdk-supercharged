/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

package com.github.copilot

import kotlinx.coroutines.*
import kotlinx.serialization.json.*
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList

/**
 * Represents a single conversation session with the Copilot CLI.
 *
 * A session maintains conversation state, handles events, and manages tool execution.
 * Sessions are created via [CopilotClient.createSession] or resumed via
 * [CopilotClient.resumeSession].
 *
 * Example:
 * ```kotlin
 * val session = client.createSession(SessionConfig(model = "gpt-4"))
 *
 * session.on { event ->
 *     if (event.type == "assistant.message") {
 *         println(event.data)
 *     }
 * }
 *
 * val response = session.sendAndWait(MessageOptions(prompt = "Hello, world!"))
 * println(response?.data)
 *
 * session.destroy()
 * ```
 */
class CopilotSession internal constructor(
    /** The unique identifier for this session. */
    val sessionId: String,
    private val client: JsonRpcClient,
    private val scope: CoroutineScope,
    workspacePath: String? = null
) {
    /**
     * Path to the session workspace directory when infinite sessions are enabled.
     * Contains checkpoints/, plan.md, and files/ subdirectories.
     * Null if infinite sessions are disabled.
     */
    @Volatile
    var workspacePath: String? = workspacePath
        internal set

    private val json = Json {
        ignoreUnknownKeys = true
        encodeDefaults = false
    }

    private val eventHandlers = CopyOnWriteArrayList<SessionEventHandler>()
    private val typedEventHandlers = ConcurrentHashMap<String, CopyOnWriteArrayList<SessionEventHandler>>()
    private val toolHandlers = ConcurrentHashMap<String, ToolHandler>()
    private val commandHandlers = ConcurrentHashMap<String, CommandHandler>()

    /** Set once the session is destroyed or its client stops; broadcast requests are then ignored. */
    @Volatile
    private var disconnected = false

    @Volatile
    private var permissionHandler: PermissionHandler? = null

    @Volatile
    private var userInputHandler: UserInputHandler? = null

    @Volatile
    private var hooks: SessionHooks? = null

    @Volatile
    private var elicitationHandler: ElicitationHandler? = null

    @Volatile
    private var exitPlanModeHandler: ExitPlanModeHandler? = null

    @Volatile
    private var shellAuthenticationHandler: ShellAuthenticationHandler? = null

    @Volatile
    private var memoryStoreHandler: MemoryStoreHandler? = null

    @Volatile
    private var mcpAuthHandler: McpAuthHandler? = null

    @Volatile
    private var hostPolicyPreCheckHandler: HostPolicyPreCheckHandler? = null

    /** In-flight shell authentication prompts keyed by request ID, cancelled on `shellAuthentication.cancel`. */
    private val pendingShellAuthentications = ConcurrentHashMap<String, Deferred<ShellAuthenticationResult?>>()

    /** In-flight external tool calls keyed by request ID, cancelled on `external_tool.completed`. */
    private val pendingExternalTools = ConcurrentHashMap<String, Job>()

    @Volatile
    private var onDestroyed: (() -> Unit)? = null

    /**
     * Sends a message to this session.
     *
     * The message is processed asynchronously. Subscribe to events via [on]
     * to receive streaming responses and other session events.
     *
     * @param options The message options including the prompt and optional attachments
     * @return The message ID
     */
    suspend fun send(options: MessageOptions): String {
        val params = buildSendPayload(sessionId, options, json)
        val response = client.request("session.send", params)
        return response.jsonObject["messageId"]!!.jsonPrimitive.content
    }

    /**
     * Sends a message and waits until the session becomes idle.
     *
     * This is a convenience method that combines [send] with waiting for
     * the `session.idle` event. Events are still delivered to handlers
     * registered via [on] while waiting.
     *
     * @param options The message options
     * @param timeoutMs Timeout in milliseconds (default: 60000). Controls how long to wait.
     * @return The final assistant message event, or null if no assistant message was received
     * @throws RuntimeException If the timeout is reached or a session error occurs
     */
    suspend fun sendAndWait(
        options: MessageOptions,
        timeoutMs: Long = 60_000L
    ): SessionEvent? {
        val idleDeferred = CompletableDeferred<Unit>()
        var lastAssistantMessage: SessionEvent? = null
        var sessionError: Exception? = null

        // Register event handler BEFORE calling send to avoid race conditions
        val unsubscribe = on { event ->
            when (event.type) {
                "assistant.message" -> lastAssistantMessage = event
                "session.idle" -> idleDeferred.complete(Unit)
                "session.error" -> {
                    val msg = event.data?.get("message")?.jsonPrimitive?.contentOrNull ?: "Unknown error"
                    sessionError = RuntimeException(msg)
                    idleDeferred.complete(Unit)
                }
            }
        }

        try {
            send(options)

            withTimeout(timeoutMs) {
                idleDeferred.await()
            }

            sessionError?.let { throw it }
            return lastAssistantMessage
        } finally {
            unsubscribe()
        }
    }

    /**
     * Sends a message with [MessageOptions.responseSchema] set to [schema], waits via [sendAndWait],
     * and returns the final assistant content parsed as JSON. The caller's options are not modified.
     *
     * @param options The message options
     * @param schema JSON Schema the response must satisfy
     * @param timeoutMs Timeout in milliseconds (default: 60000)
     * @return The structured response parsed as a [JsonElement]
     * @throws IllegalStateException If the run completes without assistant content
     */
    suspend fun sendAndWaitStructured(
        options: MessageOptions,
        schema: Map<String, Any?>,
        timeoutMs: Long = 60_000L
    ): JsonElement {
        val response = sendAndWait(options.copy(responseSchema = schema), timeoutMs)
        val content = response?.data?.get("content")?.jsonPrimitive?.contentOrNull
        if (content.isNullOrBlank()) {
            throw IllegalStateException("The requested run completed without a structured assistant response.")
        }
        return json.parseToJsonElement(content)
    }

    /**
     * Sends [prompt] requesting structured output and returns the parsed JSON response.
     *
     * @param prompt The message prompt
     * @param schema JSON Schema the response must satisfy
     * @param timeoutMs Timeout in milliseconds (default: 60000)
     * @return The structured response parsed as a [JsonElement]
     */
    suspend fun sendAndWaitStructured(
        prompt: String,
        schema: Map<String, Any?>,
        timeoutMs: Long = 60_000L
    ): JsonElement = sendAndWaitStructured(MessageOptions(prompt = prompt), schema, timeoutMs)

    /**
     * Subscribes to all events from this session.
     *
     * @param handler A callback function that receives all session events
     * @return A function that, when called, unsubscribes the handler
     */
    fun on(handler: SessionEventHandler): () -> Unit {
        eventHandlers.add(handler)
        return { eventHandlers.remove(handler) }
    }

    /**
     * Subscribes to a specific event type from this session.
     *
     * @param eventType The event type to listen for (e.g., "assistant.message", "session.idle")
     * @param handler A callback function that receives events of the specified type
     * @return A function that, when called, unsubscribes the handler
     */
    fun on(eventType: String, handler: SessionEventHandler): () -> Unit {
        typedEventHandlers.computeIfAbsent(eventType) { CopyOnWriteArrayList() }.add(handler)
        return {
            typedEventHandlers[eventType]?.remove(handler)
        }
    }

    /**
     * Retrieves metadata for this session.
     *
     * @return The session metadata as a JsonElement
     */
    suspend fun getMetadata(): JsonElement {
        return client.request("session.getMetadata", buildJsonObject {
            put("sessionId", sessionId)
        })
    }

    /**
     * Retrieves all events and messages from this session's history.
     */
    suspend fun getMessages(): List<SessionEvent> {
        val response = client.request("session.getMessages", buildJsonObject {
            put("sessionId", sessionId)
        })
        val events = response.jsonObject["events"]?.jsonArray ?: return emptyList()
        return events.mapNotNull { (it as? JsonObject)?.let(::parseSessionEvent) }
    }

    /**
     * Detaches this session and releases all associated resources.
     *
     * Sends `session.detach` (falling back to `session.destroy` on older runtimes); on-disk session
     * state is preserved. After calling this method, the session can no longer be used.
     * To continue the conversation, use [CopilotClient.resumeSession].
     */
    suspend fun destroy() {
        val params = buildJsonObject {
            put("sessionId", sessionId)
        }
        try {
            val result = client.request("session.detach", params)
            val success = ((result as? JsonObject)?.get("success") as? JsonPrimitive)?.booleanOrNull
            if (success == false) {
                val error = ((result as? JsonObject)?.get("error") as? JsonPrimitive)?.contentOrNull ?: "Unknown error"
                throw RuntimeException("Failed to disconnect session $sessionId: $error")
            }
        } catch (e: JsonRpcException) {
            if (!isMethodNotFound(e, "session.detach")) throw e
            client.request("session.destroy", params)
        }
        markDisconnected()
        eventHandlers.clear()
        typedEventHandlers.clear()
        toolHandlers.clear()
        commandHandlers.clear()
        permissionHandler = null
        userInputHandler = null
        elicitationHandler = null
        exitPlanModeHandler = null
        shellAuthenticationHandler = null
        memoryStoreHandler = null
        mcpAuthHandler = null
        hostPolicyPreCheckHandler = null
        hooks = null
        val callback = onDestroyed
        onDestroyed = null
        callback?.invoke()
    }

    /**
     * Marks the session disconnected: pending broadcast requests are released, tool progress
     * reporters stop sending, and later broadcast requests are ignored.
     * @suppress
     */
    internal fun markDisconnected() {
        disconnected = true
        cancelPendingShellAuthentications()
        pendingExternalTools.keys.toList().forEach { pendingExternalTools.remove(it)?.cancel() }
        hostPolicyPreCheckHandler = null
    }

    /**
     * Aborts the currently processing message in this session.
     *
     * The session remains valid and can continue to be used for new messages.
     */
    suspend fun abort() {
        client.request("session.abort", buildJsonObject {
            put("sessionId", sessionId)
        })
    }

    /**
     * Changes the Auto routing preference without changing the selected model (experimental).
     * The runtime commits it on a later turn that uses the `auto` model.
     *
     * @param autoTier Routing preference (see [AutoTier]), or null to return to default routing
     * @return The acknowledgement (`status`, `effectiveAutoTier`, `pendingAutoTier`,
     *   `activatingAutoTier`, `supersededAutoTier`)
     */
    suspend fun setAutoTier(autoTier: String?): JsonObject {
        val result = client.request("session.model.switchAutoTier", buildJsonObject {
            put("sessionId", sessionId)
            put("autoTier", autoTier)
        })
        return result as? JsonObject ?: JsonObject(emptyMap())
    }

    /**
     * Returns the session's effective enterprise managed settings snapshot.
     */
    suspend fun getManagedSettings(): JsonObject {
        val result = client.request("session.managedSettings.get", buildJsonObject {
            put("sessionId", sessionId)
        })
        return result as? JsonObject ?: JsonObject(emptyMap())
    }

    /**
     * Runs a fresh Policy Helper evaluation and returns the resulting managed settings snapshot.
     */
    suspend fun recheckPolicyHelper(): JsonObject {
        val result = client.request("session.managedSettings.recheckPolicyHelper", buildJsonObject {
            put("sessionId", sessionId)
        })
        return result as? JsonObject ?: JsonObject(emptyMap())
    }

    /**
     * Changes the session's permission mode. A refused change reports `success == false` with the
     * authoritative mode and, when known, a `reason` such as [PermissionModeRefusalReason.MANAGED_POLICY].
     *
     * @param mode The permission mode (see [PermissionMode])
     */
    suspend fun setPermissionMode(mode: String): PermissionModeResult {
        val result = client.request("session.permissions.setMode", buildJsonObject {
            put("sessionId", sessionId)
            put("mode", mode)
        }) as? JsonObject ?: JsonObject(emptyMap())
        return PermissionModeResult(
            success = (result["success"] as? JsonPrimitive)?.booleanOrNull ?: false,
            mode = (result["mode"] as? JsonPrimitive)?.contentOrNull,
            reason = (result["reason"] as? JsonPrimitive)?.contentOrNull
        )
    }

    /**
     * Reads the session's permission capabilities (`session.permissions.getCapabilities`,
     * experimental), including whether the runtime supports the host policy pre-check.
     */
    suspend fun getPermissionCapabilities(): PermissionsCapabilities {
        val result = client.request("session.permissions.getCapabilities", buildJsonObject {
            put("sessionId", sessionId)
        })
        return PermissionsCapabilities.fromJson(result)
    }

    /**
     * Patches the session's permission policy (`session.permissions.configure`, experimental).
     * Only the set fields are sent; omitted fields stay unchanged.
     *
     * @return Whether the runtime applied the patch (`success`)
     */
    suspend fun configurePermissions(params: PermissionsConfigureParams): Boolean =
        configurePermissions(params.toJson())

    /**
     * Patches the session's permission policy with raw `PermissionsConfigureParams` members
     * (`session.permissions.configure`, experimental). `sessionId` is added by the SDK.
     *
     * @return Whether the runtime applied the patch (`success`)
     */
    suspend fun configurePermissions(params: JsonObject): Boolean {
        val result = client.request("session.permissions.configure", JsonObject(params + ("sessionId" to JsonPrimitive(sessionId))))
        return ((result as? JsonObject)?.get("success") as? JsonPrimitive)?.booleanOrNull ?: false
    }

    // ========================================================================
    // Internal Methods
    // ========================================================================

    /**
     * Registers custom tool handlers for this session.
     * @suppress
     */
    internal fun registerTools(tools: List<Tool>?) {
        toolHandlers.clear()
        tools?.forEach { tool ->
            toolHandlers[tool.name] = tool.handler
        }
    }

    /**
     * Retrieves a registered tool handler by name.
     * @suppress
     */
    internal fun getToolHandler(name: String): ToolHandler? = toolHandlers[name]

    /**
     * Registers a handler for permission requests.
     * @suppress
     */
    internal fun registerPermissionHandler(handler: PermissionHandler?) {
        this.permissionHandler = handler
    }

    /**
     * Registers a user input handler.
     * @suppress
     */
    internal fun registerUserInputHandler(handler: UserInputHandler?) {
        this.userInputHandler = handler
    }

    /**
     * Registers hook handlers.
     * @suppress
     */
    internal fun registerHooks(hooks: SessionHooks?) {
        this.hooks = hooks
    }

    /**
     * Registers an elicitation handler.
     * @suppress
     */
    internal fun registerElicitationHandler(handler: ElicitationHandler?) {
        this.elicitationHandler = handler
    }

    /**
     * Registers an exit plan mode handler.
     * @suppress
     */
    internal fun registerExitPlanModeHandler(handler: ExitPlanModeHandler?) {
        this.exitPlanModeHandler = handler
    }

    /**
     * Registers a callback run once after this session is successfully destroyed.
     * @suppress
     */
    internal fun registerOnDestroyed(callback: () -> Unit) {
        this.onDestroyed = callback
    }

    /**
     * Registers a shell authentication handler.
     * @suppress
     */
    internal fun registerShellAuthenticationHandler(handler: ShellAuthenticationHandler?) {
        this.shellAuthenticationHandler = handler
    }

    /**
     * Registers the memory store callback.
     * @suppress
     */
    internal fun registerMemoryStore(handler: MemoryStoreHandler?) {
        this.memoryStoreHandler = handler
    }

    /**
     * Registers slash command handlers, keyed by command name.
     * @suppress
     */
    internal fun registerCommands(commands: List<CommandDefinition>?) {
        commandHandlers.clear()
        commands?.forEach { commandHandlers[it.name] = it.handler }
    }

    /**
     * Registers the MCP OAuth handler served through `mcp.oauth_required` events.
     * @suppress
     */
    internal fun registerMcpAuthHandler(handler: McpAuthHandler?) {
        this.mcpAuthHandler = handler
    }

    /**
     * Registers the host policy pre-check callback (`hostPolicy.preCheck`).
     * @suppress
     */
    internal fun registerHostPolicyPreCheck(handler: HostPolicyPreCheckHandler?) {
        this.hostPolicyPreCheckHandler = handler
    }

    /**
     * Answers a `hostPolicy.preCheck` request with the registered callback. A session without a
     * callback answers JSON-RPC error -32600; a failing callback fails the request.
     * @suppress
     */
    internal suspend fun handleHostPolicyPreCheck(params: JsonObject): JsonObject {
        val handler = hostPolicyPreCheckHandler
        if (handler == null || disconnected) throw hostPolicyPreCheckUnavailable()
        val request = HostPolicyPreCheckRequest(
            sessionId = params.stringMember("sessionId") ?: sessionId,
            requestId = params.stringMember("requestId") ?: "",
            permissionRequest = params["permissionRequest"] ?: JsonNull,
            promptRequest = params["promptRequest"] ?: JsonNull,
            agentMode = params.stringMember("agentMode"),
            policyRevision = (params["policyRevision"] as? JsonPrimitive)?.longOrNull ?: 0L
        )
        val result = handler(request)
        return buildJsonObject {
            put("decision", result.decision)
            put("policyRevision", result.policyRevision)
        }
    }

    /**
     * Answers a `shellAuthentication.request`: runs the handler as a cancellable child job so a
     * `shellAuthentication.cancel` can release it, and answers `cancel` for invalid requests,
     * missing handlers, failures, and cancelled prompts. Never logs the answer.
     * @suppress
     */
    internal suspend fun handleShellAuthenticationRequest(params: JsonObject): JsonObject {
        val handler = shellAuthenticationHandler ?: return shellAuthenticationCancel()
        val requestId = params.stringMember("requestId")
        val program = params.stringMember("program")
        val prompt = params.stringMember("prompt")
        val inputKind = params.stringMember("inputKind")
        if (requestId == null || program == null || prompt == null || inputKind == null ||
            inputKind !in SHELL_AUTH_INPUT_KINDS
        ) {
            return shellAuthenticationCancel()
        }
        val request = ShellAuthenticationRequest(
            requestId = requestId,
            program = program,
            prompt = prompt,
            inputKind = inputKind,
            command = params.stringMember("command") ?: "",
            cwd = params.stringMember("cwd") ?: ""
        )
        val pending = scope.async(start = CoroutineStart.LAZY) { handler(request, sessionId) }
        if (pendingShellAuthentications.putIfAbsent(requestId, pending) != null) {
            pending.cancel()
            return shellAuthenticationCancel()
        }
        return try {
            pending.start()
            when (val result = pending.await()) {
                is ShellAuthenticationResult.Accept -> buildJsonObject {
                    put("action", "accept")
                    put("value", result.value)
                }
                else -> shellAuthenticationCancel()
            }
        } catch (e: CancellationException) {
            // Rethrow only when this request itself is being cancelled; a cancelled prompt answers "cancel".
            currentCoroutineContext().ensureActive()
            shellAuthenticationCancel()
        } catch (_: Exception) {
            // The handler failed; its error could contain the answer, so it is not reported.
            shellAuthenticationCancel()
        } finally {
            pendingShellAuthentications.remove(requestId, pending)
        }
    }

    /**
     * Cancels a pending shell authentication prompt (`shellAuthentication.cancel`).
     * @suppress
     */
    internal fun cancelShellAuthentication(requestId: String) {
        pendingShellAuthentications.remove(requestId)?.cancel()
    }

    private fun cancelPendingShellAuthentications() {
        for (requestId in pendingShellAuthentications.keys.toList()) {
            cancelShellAuthentication(requestId)
        }
    }

    private fun shellAuthenticationCancel(): JsonObject = buildJsonObject { put("action", "cancel") }

    /**
     * Invokes the memory store callback for a `memoryStore.store` request.
     * @suppress
     */
    internal suspend fun handleMemoryStore(params: JsonObject) {
        val handler = memoryStoreHandler ?: throw IllegalStateException("No memory store is registered")
        val memory = StoredMemory(
            sessionId = params.stringMember("sessionId") ?: sessionId,
            subject = params.stringMember("subject") ?: "",
            fact = params.stringMember("fact") ?: "",
            citations = params.stringMember("citations") ?: "",
            reason = params.stringMember("reason") ?: ""
        )
        try {
            handler(memory)
        } catch (e: CancellationException) {
            throw e
        } catch (_: Exception) {
            throw RuntimeException("Memory store callback failed")
        }
    }

    private fun JsonObject.stringMember(key: String): String? =
        (this[key] as? JsonPrimitive)?.takeIf { it.isString }?.content

    private companion object {
        val SHELL_AUTH_INPUT_KINDS = setOf("secret", "text", "confirm")
    }

    /**
     * Dispatches a session event to all registered handlers.
     * @suppress
     */
    internal fun dispatchEvent(event: SessionEvent) {
        handleBroadcastEvent(event)

        // Typed handlers
        typedEventHandlers[event.type]?.forEach { handler ->
            try {
                handler(event)
            } catch (_: Exception) {
                // Ignore handler errors
            }
        }

        // Wildcard handlers
        eventHandlers.forEach { handler ->
            try {
                handler(event)
            } catch (_: Exception) {
                // Ignore handler errors
            }
        }
    }

    /**
     * Services the protocol 4 broadcast requests. Each handler runs in its own coroutine (never on
     * the transport's reader thread) and is answered with the matching session RPC:
     * `external_tool.requested` with `session.tools.handlePendingToolCall` (`external_tool.completed`
     * cancels an unclaimed call), `permission.requested` with
     * `session.permissions.handlePendingPermissionRequest`, `elicitation.requested` with
     * `session.ui.handlePendingElicitation`, `command.execute` with
     * `session.commands.handlePendingCommand`, and `mcp.oauth_required` with
     * `session.mcp.oauth.handlePendingRequest`. A `{ "success": false }` answer (another client
     * answered first) is not an error.
     */
    private fun handleBroadcastEvent(event: SessionEvent) {
        if (disconnected) return
        val data = event.data ?: return
        when (event.type) {
            "external_tool.requested" -> {
                val requestId = data.stringMember("requestId") ?: return
                val toolName = data.stringMember("toolName") ?: return
                // Never answer for a tool this session does not own: another connection may own it.
                if ((data["hasHandler"] as? JsonPrimitive)?.booleanOrNull == false) return
                val handler = toolHandlers[toolName] ?: return
                val invocation = ToolInvocation(
                    sessionId = sessionId,
                    toolCallId = data.stringMember("toolCallId") ?: "",
                    toolName = toolName,
                    arguments = data["arguments"],
                    requestId = requestId,
                    agentId = event.agentId?.takeIf { it.isNotEmpty() },
                    traceparent = data.stringMember("traceparent"),
                    tracestate = data.stringMember("tracestate")
                )
                val job = scope.launch(start = CoroutineStart.LAZY) { runExternalTool(requestId, invocation, handler) }
                if (pendingExternalTools.putIfAbsent(requestId, job) == null) job.start() else job.cancel()
            }
            "external_tool.completed" -> {
                val requestId = data.stringMember("requestId") ?: return
                pendingExternalTools.remove(requestId)?.cancel()
            }
            "permission.requested" -> {
                val requestId = data.stringMember("requestId") ?: return
                if ((data["resolvedByHook"] as? JsonPrimitive)?.booleanOrNull == true) return
                val handler = permissionHandler ?: return
                val raw = data["permissionRequest"] as? JsonObject ?: JsonObject(emptyMap())
                val request = PermissionRequest(
                    kind = raw.stringMember("kind") ?: "",
                    toolCallId = raw.stringMember("toolCallId"),
                    requestId = requestId,
                    extra = raw,
                    promptRequest = data["promptRequest"]?.takeUnless { it is JsonNull },
                    agentMode = data.stringMember("agentMode"),
                    permissionMode = data.stringMember("permissionMode"),
                    ownerSessionId = data.stringMember("ownerSessionId"),
                    assistedApprovalAssessment = data["assistedApprovalAssessment"]?.takeUnless { it is JsonNull },
                    programToolCallId = data.stringMember("programToolCallId")
                )
                scope.launch { respondToPermissionRequest(requestId, request, handler) }
            }
            "elicitation.requested" -> {
                val handler = elicitationHandler ?: return
                val requestId = data.stringMember("requestId") ?: return
                val context = ElicitationContext(
                    sessionId = sessionId,
                    message = data.stringMember("message") ?: "",
                    requestedSchema = (data["requestedSchema"] as? JsonObject)?.toAnyMap(),
                    mode = data.stringMember("mode"),
                    elicitationSource = data.stringMember("elicitationSource"),
                    url = data.stringMember("url"),
                    requestId = requestId,
                    meta = data["_meta"] as? JsonObject
                )
                scope.launch { respondToElicitation(requestId, context, handler) }
            }
            "command.execute" -> {
                val requestId = data.stringMember("requestId") ?: return
                val context = CommandContext(
                    sessionId = sessionId,
                    command = data.stringMember("command") ?: "",
                    commandName = data.stringMember("commandName") ?: "",
                    args = data.stringMember("args") ?: ""
                )
                scope.launch { respondToCommand(requestId, context) }
            }
            "mcp.oauth_required" -> {
                val requestId = data.stringMember("requestId") ?: return
                val handler = mcpAuthHandler ?: return
                scope.launch { respondToMcpAuth(requestId, data, handler) }
            }
        }
    }

    private suspend fun runExternalTool(requestId: String, invocation: ToolInvocation, handler: ToolHandler) {
        val self = currentCoroutineContext().job
        invocation.progressReporter = { message -> reportToolProgress(requestId, message) }
        val response = try {
            val result = try {
                handler(invocation.arguments, invocation)
            } finally {
                // A handler can retain its invocation; reports after it finishes do nothing.
                invocation.progressReporter = null
            }
            val wireResult = externalToolResult(result)
            // Claim the request before answering: `external_tool.completed` can arrive before the
            // answer's response and must not cancel this call's own answer.
            if (!pendingExternalTools.remove(requestId, self)) return
            buildJsonObject {
                put("sessionId", sessionId)
                put("requestId", requestId)
                put("result", wireResult)
            }
        } catch (e: CancellationException) {
            if (!currentCoroutineContext().isActive) {
                // Cancelled by `external_tool.completed` or a disconnect: the call is not answered.
                pendingExternalTools.remove(requestId, self)
                throw e
            }
            // The handler threw a cancellation of its own (for example a withTimeout): a failure.
            if (!pendingExternalTools.remove(requestId, self)) return
            toolErrorResponse(requestId, e)
        } catch (e: Exception) {
            if (!pendingExternalTools.remove(requestId, self)) return
            toolErrorResponse(requestId, e)
        }
        if (disconnected) return
        sendQuietly("session.tools.handlePendingToolCall", response)
    }

    private fun toolErrorResponse(requestId: String, error: Throwable): JsonObject = buildJsonObject {
        put("sessionId", sessionId)
        put("requestId", requestId)
        put("error", errorMessage(error))
    }

    /** Sends a tool progress report; best-effort, so every failure is ignored. */
    private suspend fun reportToolProgress(requestId: String, message: String) {
        if (disconnected) return
        sendQuietly("session.tools.reportProgress", buildJsonObject {
            put("sessionId", sessionId)
            put("requestId", requestId)
            put("message", message)
        })
    }

    private fun externalToolResult(result: Any?): JsonElement = when (result) {
        null -> JsonPrimitive("")
        is String -> JsonPrimitive(result)
        is JsonObject -> if (result.containsKey("textResultForLlm")) result else JsonPrimitive(result.toString())
        is ToolResultObject -> json.encodeToJsonElement(ToolResultObject.serializer(), result)
        is JsonElement -> JsonPrimitive(result.toString())
        else -> JsonPrimitive(result.toString())
    }

    private suspend fun respondToPermissionRequest(
        requestId: String,
        request: PermissionRequest,
        handler: PermissionHandler
    ) {
        val result = try {
            handler(request, sessionId)
        } catch (e: CancellationException) {
            if (!currentCoroutineContext().isActive) throw e
            null
        } catch (_: Exception) {
            null
        }
        if (result?.kind == PermissionDecisionKind.NO_RESULT || disconnected) return
        val decision = if (result == null) {
            buildJsonObject { put("kind", PermissionDecisionKind.USER_NOT_AVAILABLE) }
        } else {
            buildJsonObject {
                put("kind", toProtocolPermissionKind(result.kind))
                result.feedback?.let { put("feedback", it) }
                result.approval?.let { put("approval", it) }
                result.domain?.let { put("domain", it) }
                result.locationKey?.let { put("locationKey", it) }
            }
        }
        sendQuietly("session.permissions.handlePendingPermissionRequest", buildJsonObject {
            put("sessionId", sessionId)
            put("requestId", requestId)
            put("result", decision)
            result?.decisionContext?.let { put("decisionContext", JsonObject(it)) }
        })
    }

    private suspend fun respondToElicitation(requestId: String, context: ElicitationContext, handler: ElicitationHandler) {
        val result = try {
            handler(context)
        } catch (e: CancellationException) {
            if (!currentCoroutineContext().isActive) throw e
            null
        } catch (_: Exception) {
            null
        }
        if (disconnected) return
        val answer = if (result == null) {
            buildJsonObject { put("action", "cancel") }
        } else {
            buildJsonObject {
                put("action", result.action)
                result.content?.let { put("content", anyToJson(it)) }
                result.meta?.let { put("_meta", it) }
            }
        }
        sendQuietly("session.ui.handlePendingElicitation", buildJsonObject {
            put("sessionId", sessionId)
            put("requestId", requestId)
            put("result", answer)
        })
    }

    private suspend fun respondToCommand(requestId: String, context: CommandContext) {
        val handler = commandHandlers[context.commandName]
        val error: String? = if (handler == null) {
            "Unknown command: ${context.commandName}"
        } else {
            try {
                handler(context)
                null
            } catch (e: CancellationException) {
                if (!currentCoroutineContext().isActive) throw e
                errorMessage(e)
            } catch (e: Exception) {
                errorMessage(e)
            }
        }
        if (disconnected) return
        sendQuietly("session.commands.handlePendingCommand", buildJsonObject {
            put("sessionId", sessionId)
            put("requestId", requestId)
            error?.let { put("error", it) }
        })
    }

    private suspend fun respondToMcpAuth(requestId: String, request: JsonObject, handler: McpAuthHandler) {
        val token = try {
            handler(request.toAnyMap(), sessionId)
        } catch (e: CancellationException) {
            if (!currentCoroutineContext().isActive) throw e
            null
        } catch (_: Exception) {
            null
        }
        if (disconnected) return
        sendQuietly("session.mcp.oauth.handlePendingRequest", buildJsonObject {
            put("sessionId", sessionId)
            put("requestId", requestId)
            put("result", buildJsonObject {
                if (token.isNullOrEmpty()) {
                    put("kind", "cancelled")
                } else {
                    put("kind", "token")
                    put("accessToken", token)
                }
            })
        })
    }

    /**
     * Sends a session RPC whose failure there is nobody to report to: a lost connection, an RPC
     * error, or a `{ "success": false }` answer (another client answered first) is ignored.
     */
    private suspend fun sendQuietly(method: String, params: JsonObject) {
        try {
            client.request(method, params)
        } catch (e: CancellationException) {
            // A request timeout is a failed delivery; a cancelled caller is still cancelled.
            currentCoroutineContext().ensureActive()
        } catch (_: Exception) {
            // Nothing more to report.
        }
    }

    private fun errorMessage(error: Throwable): String = error.message?.takeIf { it.isNotEmpty() } ?: error.toString()

    private fun JsonObject.toAnyMap(): Map<String, Any?> = mapValues { (_, value) -> jsonElementToAny(value) }

    /**
     * Handles a user input request from the server.
     * @suppress
     */
    internal suspend fun handleUserInputRequest(request: UserInputRequest): UserInputResponse {
        val handler = userInputHandler
            ?: throw RuntimeException("User input requested but no handler registered")
        return handler(request, sessionId)
    }

    /**
     * Handles an exit plan mode request from the server.
     * @suppress
     */
    internal suspend fun handleExitPlanModeRequest(request: ExitPlanModeRequest): ExitPlanModeResponse {
        val handler = exitPlanModeHandler
            ?: return ExitPlanModeResponse(approved = true)
        return try {
            handler(request)
        } catch (_: Exception) {
            ExitPlanModeResponse(approved = true)
        }
    }

    /**
     * Handles a hooks invocation from the server.
     * @suppress
     */
    @Suppress("UNCHECKED_CAST")
    internal suspend fun handleHooksInvoke(hookType: String, input: JsonElement?): Map<String, Any?>? {
        val currentHooks = hooks ?: return null
        val handler = currentHooks.getHandler(hookType) ?: return null

        val inputMap: Map<String, Any?> = if (input is JsonObject) {
            input.toMap().mapValues { (_, v) -> jsonElementToAny(v) }
        } else {
            emptyMap()
        }

        return try {
            handler(inputMap, sessionId)
        } catch (_: Exception) {
            null
        }
    }

    /**
     * Converts a JsonElement to a Kotlin Any? value for hook input.
     */
    private fun jsonElementToAny(element: JsonElement): Any? = when (element) {
        is JsonNull -> null
        is JsonPrimitive -> when {
            element.isString -> element.content
            element.booleanOrNull != null -> element.boolean
            element.intOrNull != null -> element.int
            element.longOrNull != null -> element.long
            element.doubleOrNull != null -> element.double
            else -> element.content
        }
        is JsonArray -> element.map { jsonElementToAny(it) }
        is JsonObject -> element.toMap().mapValues { (_, v) -> jsonElementToAny(v) }
    }
}

/** The JSON-RPC error answered for a `hostPolicy.preCheck` that no session callback can serve. */
internal fun hostPolicyPreCheckUnavailable(): JsonRpcException =
    JsonRpcException(-32600, "Host policy pre-check owner is unavailable")

/**
 * Parses a session event envelope (`id`, `timestamp`, `parentId`, `agentId`, `ephemeral`,
 * `occurredAt`, `type`, `data`), or returns null when it has no `type`.
 */
internal fun parseSessionEvent(obj: JsonObject): SessionEvent? {
    fun string(key: String): String? = (obj[key] as? JsonPrimitive)?.takeIf { it.isString }?.content
    return SessionEvent(
        type = string("type") ?: return null,
        id = string("id") ?: "",
        timestamp = string("timestamp") ?: "",
        parentId = string("parentId"),
        agentId = string("agentId"),
        ephemeral = (obj["ephemeral"] as? JsonPrimitive)?.booleanOrNull,
        data = obj["data"] as? JsonObject,
        occurredAt = string("occurredAt")
    )
}
