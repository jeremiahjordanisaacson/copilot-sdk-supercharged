/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

package com.github.copilot

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.awaitCancellation
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.buildJsonArray
import kotlinx.serialization.json.buildJsonObject
import kotlinx.serialization.json.put
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertFalse
import org.junit.jupiter.api.Assertions.assertNotNull
import org.junit.jupiter.api.Assertions.assertNull
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Test
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.atomic.AtomicReference
import kotlin.coroutines.cancellation.CancellationException

/**
 * Protocol 4 dispatch tests against a scripted CLI ([FakeCli]): custom tools, permissions,
 * elicitation and slash commands arrive as session events and are answered with session RPCs,
 * plus the v3.2 options and RPCs.
 */
class EventDispatchTest {
    private val fake = FakeCli()
    private val client = CopilotClient(CopilotClientOptions(cliUrl = "127.0.0.1:${fake.port}"))

    @AfterEach
    fun tearDown() {
        client.forceStop()
        fake.close()
    }

    private fun encryptTool(handler: ToolHandler) = Tool(
        name = "encrypt_string",
        description = "Encrypts a string",
        parameters = mapOf("type" to "object", "properties" to mapOf("input" to mapOf("type" to "string"))),
        handler = handler
    )

    private suspend fun openSession(config: SessionConfig): CopilotSession {
        client.start()
        return client.createSession(config)
    }

    private fun toolRequest(sessionId: String, requestId: String, toolName: String = "encrypt_string", extra: Map<String, Any?> = emptyMap()) =
        buildJsonObject {
            put("requestId", requestId)
            put("sessionId", sessionId)
            put("toolCallId", "call-$requestId")
            put("toolName", toolName)
            put("arguments", buildJsonObject { put("input", "Hello") })
            for ((key, value) in extra) put(key, anyToJson(value))
        }

    @Test
    fun `external tool request runs the handler and answers handlePendingToolCall`() {
        runBlocking {
            val invocations = CopyOnWriteArrayList<ToolInvocation>()
            val session = openSession(SessionConfig(
                tools = listOf(encryptTool { _, invocation -> invocations.add(invocation); "HELLO" }),
                onPermissionRequest = { _, _ -> PermissionRequestResult(kind = PermissionDecisionKind.APPROVE_ONCE) }
            ))

            val create = fake.awaitRequest("session.create")
            assertEquals(session.sessionId, create.str("sessionId"))
            val definition = create.obj("tools").arr("definitions")[0] as JsonObject
            assertEquals("encrypt_string", definition.str("name"))
            assertEquals(true, definition.bool("hasHandler"))
            assertEquals(true, create.obj("permissions").bool("request"))

            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1")) {
                put("agentId", "agent-7")
            }
            val answer = fake.awaitRequest("session.tools.handlePendingToolCall")
            assertEquals(session.sessionId, answer.str("sessionId"))
            assertEquals("req-1", answer.str("requestId"))
            assertEquals("HELLO", answer.str("result"))
            assertNull(answer["error"])

            val invocation = invocations.single()
            assertEquals("req-1", invocation.requestId)
            assertEquals("call-req-1", invocation.toolCallId)
            assertEquals("agent-7", invocation.agentId)
            assertEquals(JsonPrimitive("Hello"), (invocation.arguments as JsonObject)["input"])
        }
    }

    @Test
    fun `a throwing tool handler answers with an error`() {
        runBlocking {
            val session = openSession(SessionConfig(tools = listOf(encryptTool { _, _ -> throw IllegalStateException("boom") })))
            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
            val answer = fake.awaitRequest("session.tools.handlePendingToolCall")
            assertEquals("req-1", answer.str("requestId"))
            assertEquals("boom", answer.str("error"))
            assertNull(answer["result"])
        }
    }

    @Test
    fun `tool requests this session does not own get no answer`() {
        runBlocking {
            val session = openSession(SessionConfig(tools = listOf(encryptTool { _, _ -> "HELLO" })))
            assertNull(fake.awaitRequest("session.create")["permissions"], "no permission handler, no permissions.request")

            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "unknown", toolName = "other_tool"))
            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "no-handler", extra = mapOf("hasHandler" to false)))
            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "owned"))

            assertEquals("owned", fake.awaitRequest("session.tools.handlePendingToolCall").str("requestId"))
            Thread.sleep(300)
            assertEquals(listOf("owned"), fake.requests("session.tools.handlePendingToolCall").map { it.str("requestId") })
        }
    }

    @Test
    fun `completed before the answer response and success false do not break the answer`() {
        runBlocking {
            val calls = AtomicInteger()
            val session = openSession(SessionConfig(tools = listOf(encryptTool { _, _ -> calls.incrementAndGet(); "HELLO" })))
            fake.on("session.tools.handlePendingToolCall") { params ->
                fake.event(session.sessionId, "external_tool.completed", buildJsonObject { put("requestId", params.str("requestId")) })
                buildJsonObject { put("success", false) }
            }

            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
            assertEquals("HELLO", fake.awaitRequest("session.tools.handlePendingToolCall") { it.str("requestId") == "req-1" }.str("result"))
            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-2"))
            assertEquals("HELLO", fake.awaitRequest("session.tools.handlePendingToolCall") { it.str("requestId") == "req-2" }.str("result"))

            Thread.sleep(200)
            assertEquals(2, fake.requests("session.tools.handlePendingToolCall").size)
            assertEquals(2, calls.get())
        }
    }

    @Test
    fun `completed while the handler runs cancels it without an answer`() {
        runBlocking {
            val started = CompletableDeferred<Unit>()
            val cancelled = CompletableDeferred<Unit>()
            val session = openSession(SessionConfig(tools = listOf(encryptTool { _, _ ->
                started.complete(Unit)
                try {
                    awaitCancellation()
                } catch (e: CancellationException) {
                    cancelled.complete(Unit)
                    throw e
                }
            })))

            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
            withTimeout(30_000) { started.await() }
            fake.event(session.sessionId, "external_tool.completed", buildJsonObject { put("requestId", "req-1") })
            withTimeout(30_000) { cancelled.await() }
            Thread.sleep(300)
            assertTrue(fake.requests("session.tools.handlePendingToolCall").isEmpty())
        }
    }

    @Test
    fun `tool progress is reported best-effort and stops when the handler returns`() {
        runBlocking {
            fake.on("session.tools.reportProgress") { throw FakeCli.RpcError(-32601, "Unhandled method session.tools.reportProgress") }
            val retained = AtomicReference<ToolInvocation>()
            val session = openSession(SessionConfig(tools = listOf(encryptTool { _, invocation ->
                invocation.reportProgress("encrypting")
                retained.set(invocation)
                "HELLO"
            })))

            fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
            val progress = fake.awaitRequest("session.tools.reportProgress")
            assertEquals(session.sessionId, progress.str("sessionId"))
            assertEquals("req-1", progress.str("requestId"))
            assertEquals("encrypting", progress.str("message"))
            assertEquals("HELLO", fake.awaitRequest("session.tools.handlePendingToolCall").str("result"))

            retained.get().reportProgress("too late")
            Thread.sleep(200)
            assertEquals(1, fake.requests("session.tools.reportProgress").size)
        }
    }

    @Test
    fun `permission requests are answered with protocol 4 decision kinds`() {
        runBlocking {
            val decisions = mapOf(
                "p-approved" to "approved",
                "p-denied" to "denied-interactively-by-user",
                "p-rules" to "denied-by-rules",
                "p-session" to PermissionDecisionKind.APPROVE_FOR_SESSION,
                "p-reject" to PermissionDecisionKind.REJECT,
                "p-none" to PermissionDecisionKind.NO_RESULT,
                "p-throw" to "throw"
            )
            val seen = CopyOnWriteArrayList<PermissionRequest>()
            val session = openSession(SessionConfig(onPermissionRequest = { request, _ ->
                seen.add(request)
                when (val kind = decisions.getValue(request.requestId!!)) {
                    "throw" -> throw IllegalStateException("handler failed")
                    PermissionDecisionKind.REJECT -> PermissionRequestResult(kind = kind, feedback = "not now")
                    else -> PermissionRequestResult(kind = kind)
                }
            }))
            for (requestId in decisions.keys + "p-hook") {
                fake.event(session.sessionId, "permission.requested", buildJsonObject {
                    put("requestId", requestId)
                    put("permissionRequest", buildJsonObject {
                        put("kind", "custom-tool")
                        put("toolCallId", "call-1")
                        put("toolName", "encrypt_string")
                    })
                    put("promptRequest", buildJsonObject { put("kind", "custom-tool") })
                    put("agentMode", "interactive")
                    put("permissionMode", "manual")
                    if (requestId == "p-hook") put("resolvedByHook", true)
                })
            }

            val answers = fake.awaitRequests("session.permissions.handlePendingPermissionRequest", 6)
                .associate { it.str("requestId")!! to it.obj("result") }
            assertEquals("approve-once", answers.getValue("p-approved").str("kind"))
            assertEquals("reject", answers.getValue("p-denied").str("kind"))
            assertEquals("reject", answers.getValue("p-rules").str("kind"))
            assertEquals("approve-for-session", answers.getValue("p-session").str("kind"))
            assertEquals("reject", answers.getValue("p-reject").str("kind"))
            assertEquals("not now", answers.getValue("p-reject").str("feedback"))
            assertEquals("user-not-available", answers.getValue("p-throw").str("kind"))
            Thread.sleep(300)
            val answered = fake.requests("session.permissions.handlePendingPermissionRequest").map { it.str("requestId") }
            assertFalse("p-none" in answered)
            assertFalse("p-hook" in answered)
            assertEquals(session.sessionId, fake.requests("session.permissions.handlePendingPermissionRequest")[0].str("sessionId"))

            val request = seen.first { it.requestId == "p-approved" }
            assertEquals("custom-tool", request.kind)
            assertEquals("call-1", request.toolCallId)
            assertEquals("encrypt_string", request.extra?.str("toolName"))
            assertEquals("interactive", request.agentMode)
            assertEquals("manual", request.permissionMode)
            assertNotNull(request.promptRequest)
            assertFalse(seen.any { it.requestId == "p-hook" })
        }
    }

    @Test
    fun `elicitation requests are answered through handlePendingElicitation`() {
        runBlocking {
            val contexts = CopyOnWriteArrayList<ElicitationContext>()
            val session = openSession(SessionConfig(onElicitationRequest = { context ->
                contexts.add(context)
                if (context.requestId == "e-fail") throw IllegalStateException("no form")
                ElicitationResult(action = "accept", content = mapOf("name" to "Mona", "count" to 2))
            }))
            assertEquals(true, fake.awaitRequest("session.create").obj("interaction").bool("requestElicitation"))

            fake.event(session.sessionId, "elicitation.requested", buildJsonObject {
                put("requestId", "e-1")
                put("message", "Your name?")
                put("mode", "form")
                put("requestedSchema", buildJsonObject {
                    put("type", "object")
                    put("properties", buildJsonObject { put("name", buildJsonObject { put("type", "string") }) })
                    put("required", buildJsonArray { add(JsonPrimitive("name")) })
                })
                put("_meta", buildJsonObject { put("trace", "t-1") })
            })
            fake.event(session.sessionId, "elicitation.requested", buildJsonObject {
                put("requestId", "e-fail")
                put("message", "Broken")
            })

            val answers = fake.awaitRequests("session.ui.handlePendingElicitation", 2).associateBy { it.str("requestId") }
            val accepted = answers.getValue("e-1")
            assertEquals(session.sessionId, accepted.str("sessionId"))
            assertEquals(buildJsonObject {
                put("action", "accept")
                put("content", buildJsonObject {
                    put("name", "Mona")
                    put("count", 2)
                })
            }, accepted.obj("result"))
            assertEquals(buildJsonObject { put("action", "cancel") }, answers.getValue("e-fail").obj("result"))

            val context = contexts.first { it.requestId == "e-1" }
            assertEquals("Your name?", context.message)
            assertEquals("form", context.mode)
            assertEquals("object", context.requestedSchema?.get("type"))
            assertEquals(listOf("name"), context.requestedSchema?.get("required"))
            assertEquals("t-1", context.meta?.str("trace"))
        }
    }

    @Test
    fun `slash commands are dispatched and answered through handlePendingCommand`() {
        runBlocking {
            val seen = CopyOnWriteArrayList<CommandContext>()
            val session = openSession(SessionConfig(commands = listOf(
                CommandDefinition("deploy", "Deploy the app") { context -> seen.add(context) },
                CommandDefinition("fail") { throw IllegalStateException("deploy failed") }
            )))
            val declared = fake.awaitRequest("session.create").obj("interaction").arr("commands")
            assertEquals(listOf("deploy", "fail"), declared.map { (it as JsonObject).str("name") })

            for ((requestId, name) in listOf("c-1" to "deploy", "c-2" to "fail", "c-3" to "unknown")) {
                fake.event(session.sessionId, "command.execute", buildJsonObject {
                    put("requestId", requestId)
                    put("command", "/$name prod")
                    put("commandName", name)
                    put("args", "prod")
                })
            }

            val answers = fake.awaitRequests("session.commands.handlePendingCommand", 3).associateBy { it.str("requestId") }
            assertEquals(buildJsonObject {
                put("sessionId", session.sessionId)
                put("requestId", "c-1")
            }, answers.getValue("c-1"))
            assertEquals("deploy failed", answers.getValue("c-2").str("error"))
            assertEquals("Unknown command: unknown", answers.getValue("c-3").str("error"))
            assertEquals(CommandContext(session.sessionId, "/deploy prod", "deploy", "prod"), seen.single())
        }
    }

    @Test
    fun `MCP OAuth requests are answered through handlePendingRequest on create and resume`() {
        runBlocking {
            val seen = CopyOnWriteArrayList<Map<String, Any?>>()
            val handler: McpAuthHandler = { request, _ ->
                seen.add(request)
                if (request["serverName"] == "github") "token-1" else ""
            }
            val session = openSession(SessionConfig(onMcpAuthRequest = handler))
            assertFalse(fake.awaitRequest("session.create").containsKey("mcpAuthHandler"))
            assertEquals(buildJsonObject {
                put("sessionId", session.sessionId)
                put("eventType", "mcp.oauth_required")
            }, fake.awaitRequest("session.eventLog.registerInterest"))

            for ((requestId, server) in listOf("o-1" to "github", "o-2" to "other")) {
                fake.event(session.sessionId, "mcp.oauth_required", buildJsonObject {
                    put("requestId", requestId)
                    put("serverName", server)
                    put("serverUrl", "https://example.com/mcp")
                })
            }
            val answers = fake.awaitRequests("session.mcp.oauth.handlePendingRequest", 2).associateBy { it.str("requestId") }
            assertEquals(buildJsonObject {
                put("kind", "token")
                put("accessToken", "token-1")
            }, answers.getValue("o-1").obj("result"))
            assertEquals(buildJsonObject { put("kind", "cancelled") }, answers.getValue("o-2").obj("result"))
            assertEquals(session.sessionId, answers.getValue("o-1").str("sessionId"))
            assertEquals("https://example.com/mcp", seen.first()["serverUrl"])

            client.resumeSession(session.sessionId, ResumeSessionConfig(onMcpAuthRequest = handler))
            assertEquals(2, fake.awaitRequests("session.eventLog.registerInterest", 2).size)
        }
    }

    @Test
    fun `create and resume payloads carry extension options and MCP deferTools`() {
        runBlocking {
            val session = openSession(SessionConfig(
                extensionSources = ExtensionSources(plugins = false),
                extensionPaths = listOf("./ext/extension.mjs"),
                mcpServers = mapOf(
                    "local" to MCPServerConfig(tools = listOf("*"), command = "node", args = listOf("server.js"), deferTools = ToolDefer.NEVER),
                    "remote" to MCPServerConfig(tools = listOf("*"), type = "http", url = "https://example.com/mcp", deferTools = ToolDefer.AUTO),
                    "plain" to MCPServerConfig(tools = listOf("*"), command = "node")
                )
            ))
            val create = fake.awaitRequest("session.create")
            assertEquals(buildJsonObject { put("plugins", false) }, create["extensionSources"])
            assertEquals(buildJsonArray { add(JsonPrimitive("./ext/extension.mjs")) }, create["extensionPaths"])
            val servers = create.obj("mcp").obj("servers")
            assertEquals("never", servers.obj("local").str("deferTools"))
            assertEquals("auto", servers.obj("remote").str("deferTools"))
            assertFalse(servers.obj("plain").containsKey("deferTools"))

            client.resumeSession(session.sessionId, ResumeSessionConfig(extensionPaths = emptyList()))
            val resume = fake.awaitRequest("session.resume")
            assertEquals(JsonArray(emptyList()), resume["extensionPaths"])
            assertFalse(resume.containsKey("extensionSources"))

            client.resumeSession(session.sessionId, ResumeSessionConfig())
            val plainResume = fake.awaitRequests("session.resume", 2)[1]
            assertFalse(plainResume.containsKey("extensionPaths"))
        }
    }

    @Test
    fun `host policy pre-check is declared only when supported and routed to its session`() {
        runBlocking {
            fake.on("session.permissions.getCapabilities") {
                buildJsonObject {
                    put("assistedApproval", true)
                    put("bypassPermissions", false)
                    put("hostPolicyPreCheck", true)
                }
            }
            val requests = CopyOnWriteArrayList<HostPolicyPreCheckRequest>()
            val session = openSession(SessionConfig(hostPolicyPreCheck = HostPolicyPreCheckOptions(policyRevision = 7) { request ->
                requests.add(request)
                HostPolicyPreCheckResult(HostPolicyPreCheckDecision.APPROVE, request.policyRevision)
            }))
            val create = fake.awaitRequest("session.create")
            assertFalse(create.containsKey("hostPolicyPreCheck"))
            assertEquals(session.sessionId, fake.awaitRequest("session.permissions.getCapabilities").str("sessionId"))
            val configure = fake.awaitRequest("session.permissions.configure")
            assertEquals(buildJsonObject {
                put("hostPolicyPreCheck", buildJsonObject {
                    put("enabled", true)
                    put("policyRevision", 7)
                })
                put("sessionId", session.sessionId)
            }, configure)

            val params = buildJsonObject {
                put("sessionId", session.sessionId)
                put("requestId", "h-1")
                put("permissionRequest", buildJsonObject { put("kind", "read") })
                put("promptRequest", buildJsonObject { put("kind", "read") })
                put("agentMode", "autopilot")
                put("policyRevision", 7)
            }
            val approved = fake.request("hostPolicy.preCheck", params)
            assertEquals(buildJsonObject {
                put("decision", "approve")
                put("policyRevision", 7)
            }, approved["result"])
            assertEquals("h-1", requests.single().requestId)
            assertEquals("autopilot", requests.single().agentMode)

            val unknown = fake.request("hostPolicy.preCheck", JsonObject(params + ("sessionId" to JsonPrimitive("missing"))))
            assertEquals(JsonPrimitive(-32600), unknown.obj("error")["code"])
            assertEquals("Host policy pre-check owner is unavailable", unknown.obj("error").str("message"))

            val plain = client.createSession(SessionConfig())
            val noHandler = fake.request("hostPolicy.preCheck", JsonObject(params + ("sessionId" to JsonPrimitive(plain.sessionId))))
            assertEquals(JsonPrimitive(-32600), noHandler.obj("error")["code"])

            fake.on("session.permissions.getCapabilities") {
                buildJsonObject {
                    put("assistedApproval", false)
                    put("bypassPermissions", false)
                }
            }
            client.createSession(SessionConfig(hostPolicyPreCheck = HostPolicyPreCheckOptions(policyRevision = 8) { request ->
                HostPolicyPreCheckResult(HostPolicyPreCheckDecision.DEFER, request.policyRevision)
            }))
            fake.awaitRequests("session.permissions.getCapabilities", 2)
            Thread.sleep(200)
            assertEquals(1, fake.requests("session.permissions.configure").size)
        }
    }

    @Test
    fun `runtime command catalog and context board prompt`() {
        runBlocking {
            fake.on("commands.list") {
                buildJsonObject {
                    put("commands", buildJsonArray {
                        add(buildJsonObject {
                            put("name", "help")
                            put("description", "Show help")
                            put("kind", "builtin")
                            put("allowDuringAgentExecution", true)
                            put("aliases", buildJsonArray { add(JsonPrimitive("h")) })
                            put("input", buildJsonObject {
                                put("hint", "topic")
                                put("required", true)
                                put("completion", "directory")
                                put("choices", buildJsonArray {
                                    add(buildJsonObject {
                                        put("value", "tools")
                                        put("description", "Tool help")
                                    })
                                })
                            })
                            put("schedulable", false)
                        })
                    })
                }
            }
            fake.on("contextBoard.getConsolidationPrompt") { buildJsonObject { put("prompt", "Consolidate the board") } }
            client.start()

            val command = client.listRuntimeCommands(includeUnavailable = true).single()
            assertEquals(buildJsonObject { put("includeUnavailable", true) }, fake.awaitRequest("commands.list"))
            assertEquals("help", command.name)
            assertEquals("builtin", command.kind)
            assertTrue(command.allowDuringAgentExecution)
            assertEquals(listOf("h"), command.aliases)
            assertEquals("topic", command.input?.hint)
            assertEquals(true, command.input?.required)
            assertEquals("directory", command.input?.completion)
            assertEquals(1, command.input?.choices?.size)
            assertEquals(false, command.schedulable)
            client.listRuntimeCommands()
            assertEquals(JsonObject(emptyMap()), fake.awaitRequests("commands.list", 2)[1])

            assertEquals("Consolidate the board", client.getContextBoardConsolidationPrompt())
            assertEquals(JsonObject(emptyMap()), fake.awaitRequest("contextBoard.getConsolidationPrompt"))
        }
    }

    @Test
    fun `event envelopes keep occurredAt and agentId`() {
        runBlocking {
            val session = openSession(SessionConfig())
            val events = CopyOnWriteArrayList<SessionEvent>()
            session.on { events.add(it) }
            fake.event(session.sessionId, "assistant.message", buildJsonObject { put("content", "hi") }) {
                put("occurredAt", "2026-11-24T23:59:59.000Z")
                put("agentId", "sub-1")
                put("parentId", "evt-0")
                put("ephemeral", true)
            }
            val deadline = System.currentTimeMillis() + 30_000
            while (events.isEmpty() && System.currentTimeMillis() < deadline) Thread.sleep(10)
            val event = events.single()
            assertEquals("assistant.message", event.type)
            assertEquals("2026-11-24T23:59:59.000Z", event.occurredAt)
            assertEquals("2026-11-25T00:00:00.000Z", event.timestamp)
            assertEquals("sub-1", event.agentId)
            assertEquals("evt-0", event.parentId)
            assertEquals(true, event.ephemeral)
            assertTrue(event.id.isNotEmpty())

            fake.on("session.getMessages") {
                buildJsonObject {
                    put("events", buildJsonArray {
                        add(buildJsonObject {
                            put("type", "user.message")
                            put("id", "m-1")
                            put("timestamp", "2026-11-25T00:00:02.000Z")
                            put("occurredAt", "2026-11-25T00:00:01.000Z")
                            put("data", buildJsonObject { put("content", "hello") })
                        })
                    })
                }
            }
            val history = session.getMessages().single()
            assertEquals("m-1", history.id)
            assertEquals("2026-11-25T00:00:01.000Z", history.occurredAt)
        }
    }

    @Test
    fun `hook output maps are encoded in the hooks invoke answer`() {
        runBlocking {
            val session = openSession(SessionConfig(hooks = SessionHooks(onPreToolUse = { _, _ ->
                mapOf("permissionDecision" to "allow", "additionalContext" to listOf("a"))
            })))
            val response = fake.request("hooks.invoke", buildJsonObject {
                put("sessionId", session.sessionId)
                put("hookType", "preToolUse")
                put("input", buildJsonObject { put("toolName", "view") })
            })
            assertEquals(buildJsonObject {
                put("output", buildJsonObject {
                    put("permissionDecision", "allow")
                    put("additionalContext", buildJsonArray { add(JsonPrimitive("a")) })
                })
            }, response["result"])
        }
    }
}
