/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

package com.github.copilot.conformance

import com.github.copilot.CopilotClient
import com.github.copilot.CopilotClientOptions
import com.github.copilot.MessageOptions
import com.github.copilot.PermissionDecisionKind
import com.github.copilot.PermissionRequestResult
import com.github.copilot.SessionConfig
import com.github.copilot.Tool
import com.github.copilot.UserInputResponse
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeoutOrNull
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.buildJsonObject
import kotlinx.serialization.json.put
import java.util.Collections
import java.util.concurrent.atomic.AtomicBoolean
import kotlin.system.exitProcess

// Real-CLI conformance client for the Kotlin SDK, written against the SDK's public API only.
// The scenarios and the result line are specified in test/conformance/README.md.

private const val MODEL = "claude-sonnet-4.5"
private const val TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello"
private const val ASK_USER_PROMPT =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
private val SCENARIOS = listOf("tools", "permission-reject", "tool-progress", "ask-user")

/** What a scenario observed, printed as the `CONFORMANCE_RESULT` line. */
private class Observations(val scenario: String) {
    val toolCalls: MutableList<JsonObject> = Collections.synchronizedList(mutableListOf())
    val permissionRequests: MutableList<JsonObject> = Collections.synchronizedList(mutableListOf())
    val progressMessages: MutableList<String> = Collections.synchronizedList(mutableListOf())
    val userInputRequests: MutableList<JsonObject> = Collections.synchronizedList(mutableListOf())

    @Volatile
    var finalMessage = ""

    @Volatile
    var error: String? = null

    fun toJson(): JsonObject = buildJsonObject {
        put("scenario", scenario)
        put("toolCalls", JsonArray(synchronized(toolCalls) { toolCalls.toList() }))
        put("permissionRequests", JsonArray(synchronized(permissionRequests) { permissionRequests.toList() }))
        put("progressMessages", JsonArray(synchronized(progressMessages) { progressMessages.map { JsonPrimitive(it) } }))
        put("userInputRequests", JsonArray(synchronized(userInputRequests) { userInputRequests.toList() }))
        put("finalMessage", finalMessage)
        put("error", error)
    }
}

fun main() {
    val scenario = System.getenv("CONFORMANCE_SCENARIO") ?: ""
    val result = Observations(scenario)
    if (scenario !in SCENARIOS) {
        result.error = "unknown scenario \"$scenario\"; expected one of ${SCENARIOS.joinToString()}"
    } else {
        try {
            runBlocking { runScenario(scenario, result) }
        } catch (e: Throwable) {
            e.printStackTrace()
            if (result.error == null) result.error = "${e::class.simpleName}: ${e.message}"
        }
    }
    println("CONFORMANCE_RESULT ${result.toJson()}")
    System.out.flush()
    exitProcess(0)
}

private suspend fun runScenario(scenario: String, result: Observations) {
    val workDir = System.getenv("CONFORMANCE_WORK_DIR") ?: throw IllegalStateException("CONFORMANCE_WORK_DIR is not set")
    // Report a timeout ourselves before the runner's per-scenario limit kills the process.
    val limitSeconds = System.getenv("CONFORMANCE_TIMEOUT_SECONDS")?.toDoubleOrNull() ?: 180.0
    val waitMillis = (maxOf(10.0, limitSeconds - 20.0) * 1000).toLong()

    val encryptString = Tool(
        name = "encrypt_string",
        description = "Encrypts a string",
        parameters = mapOf(
            "type" to "object",
            "properties" to mapOf("input" to mapOf("type" to "string", "description" to "String to encrypt")),
            "required" to listOf("input")
        ),
        handler = { args, invocation ->
            result.toolCalls.add(buildJsonObject {
                put("name", invocation.toolName)
                put("arguments", args as? JsonObject ?: JsonObject(emptyMap()))
            })
            // Best-effort by contract: never throws, also on runtimes without the method.
            if (scenario == "tool-progress") invocation.reportProgress("encrypting")
            "HELLO"
        }
    )

    // The SDK spawns the CLI at COPILOT_CLI_PATH over stdio; the CLI inherits this process's
    // environment (the runner's proxy settings, fake token and isolated COPILOT_HOME).
    val client = CopilotClient(CopilotClientOptions(cwd = workDir))
    try {
        log("starting the client")
        client.start()
        log("creating the session")
        val session = client.createSession(SessionConfig(
            model = MODEL,
            workingDirectory = workDir,
            tools = if (scenario == "ask-user") null else listOf(encryptString),
            onPermissionRequest = { request, _ ->
                result.permissionRequests.add(buildJsonObject { put("kind", request.kind) })
                val decision = if (scenario == "permission-reject") PermissionDecisionKind.REJECT else PermissionDecisionKind.APPROVE_ONCE
                PermissionRequestResult(kind = decision)
            },
            onUserInputRequest = if (scenario != "ask-user") null else { request, _ ->
                result.userInputRequests.add(buildJsonObject { put("question", request.question) })
                UserInputResponse(answer = "Option A", wasFreeform = false)
            }
        ))

        val sent = AtomicBoolean(false)
        val idle = CompletableDeferred<Unit>()
        session.on { event ->
            // Sub-agent events never end the main turn.
            if (!event.agentId.isNullOrEmpty()) return@on
            val data = event.data
            when (event.type) {
                "assistant.message" -> result.finalMessage = data?.string("content") ?: ""
                "tool.execution_progress" -> data?.string("progressMessage")?.let { result.progressMessages.add(it) }
                "session.error" -> if (result.error == null) result.error = "session.error: ${data?.string("message")}"
                "session.idle" -> if (sent.get()) idle.complete(Unit)
            }
        }

        sent.set(true)
        log("sending the prompt")
        session.send(MessageOptions(prompt = if (scenario == "ask-user") ASK_USER_PROMPT else TOOL_PROMPT))
        if (withTimeoutOrNull(waitMillis) { idle.await() } == null && result.error == null) {
            result.error = "timed out after ${waitMillis / 1000}s waiting for session.idle"
        }
        log("stopping")
        session.destroy()
    } finally {
        client.stop()
    }
}

private fun log(message: String) = System.err.println("[conformance] $message")

private fun JsonObject.string(key: String): String? = (this[key] as? JsonPrimitive)?.takeIf { it.isString }?.content
