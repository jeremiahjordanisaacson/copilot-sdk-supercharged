// Copyright (c) Microsoft Corporation. All rights reserved.

package com.github.copilot

import io.circe.*
import io.circe.syntax.*
import org.scalatest.funsuite.AnyFunSuite

import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/**
 * Protocol 4 dispatch tests against a scripted CLI ([[FakeCli]]): custom tools, permissions,
 * elicitation and slash commands arrive as session events and are answered with session RPCs,
 * plus the v3.2 options and RPCs.
 */
class EventDispatchSpec extends AnyFunSuite:
  given ExecutionContext = ExecutionContext.global

  private def await[T](future: Future[T]): T = Await.result(future, 60.seconds)

  private def withClient(test: (FakeCli, CopilotClient) => Unit): Unit =
    val fake = new FakeCli
    val client = new CopilotClient(CopilotClientOptions(cliUrl = Some(s"127.0.0.1:${fake.port}")))
    try test(fake, client)
    finally
      client.forceStop()
      fake.close()

  private def openSession(client: CopilotClient, config: SessionConfig): CopilotSession =
    await(client.start())
    await(client.createSession(config))

  private val hello: ToolResultObject = ToolResultObject("HELLO", ToolResultType.Success)

  private def encryptTool(handler: ToolHandler): Tool = Tool(
    name = "encrypt_string",
    description = Some("Encrypts a string"),
    parameters = Some(JsonObject("type" -> "object".asJson)),
    handler = handler
  )

  private def toolRequest(sessionId: String, requestId: String, toolName: String = "encrypt_string", extra: Json = Json.obj()): Json =
    Json.obj(
      "requestId" -> requestId.asJson,
      "sessionId" -> sessionId.asJson,
      "toolCallId" -> s"call-$requestId".asJson,
      "toolName" -> toolName.asJson,
      "arguments" -> Json.obj("input" -> "Hello".asJson)
    ).deepMerge(extra)

  extension (json: Json)
    private def str(key: String): Option[String] = json.hcursor.get[String](key).toOption
    private def at(key: String): Json = json.hcursor.downField(key).focus.getOrElse(fail(s"No $key in ${json.noSpaces}"))
    private def has(key: String): Boolean = json.hcursor.downField(key).succeeded

  test("external tool requests run the handler and answer handlePendingToolCall") {
    withClient { (fake, client) =>
      val invocations = new CopyOnWriteArrayList[ToolInvocation]()
      val session = openSession(client, SessionConfig(
        tools = List(encryptTool { (_, invocation) => invocations.add(invocation); Future.successful(hello) }),
        onPermissionRequest = Some((_, _) => Future.successful(PermissionRequestResult(PermissionRequestResult.ApproveOnce)))
      ))

      val create = fake.awaitRequest("session.create")
      assert(create.str("sessionId").contains(session.sessionId))
      val definition = create.at("tools").at("definitions").asArray.get.head
      assert(definition.str("name").contains("encrypt_string"))
      assert(definition.at("hasHandler") == true.asJson)
      assert(create.at("permissions").at("request") == true.asJson)

      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"), Json.obj("agentId" -> "agent-7".asJson))
      val answer = fake.awaitRequest("session.tools.handlePendingToolCall")
      assert(answer.str("sessionId").contains(session.sessionId))
      assert(answer.str("requestId").contains("req-1"))
      assert(answer.at("result") == Json.obj("textResultForLlm" -> "HELLO".asJson, "resultType" -> "success".asJson))
      assert(!answer.has("error"))

      val invocation = invocations.asScala.head
      assert(invocation.requestId.contains("req-1"))
      assert(invocation.toolCallId == "call-req-1")
      assert(invocation.agentId.contains("agent-7"))
      assert(invocation.arguments == Json.obj("input" -> "Hello".asJson))
    }
  }

  test("a failing tool handler answers with an error") {
    withClient { (fake, client) =>
      val session = openSession(client, SessionConfig(tools = List(encryptTool { (_, _) =>
        Future.failed(new IllegalStateException("boom"))
      })))
      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
      val answer = fake.awaitRequest("session.tools.handlePendingToolCall")
      assert(answer.str("error").contains("boom"))
      assert(!answer.has("result"))
    }
  }

  test("tool requests this session does not own get no answer") {
    withClient { (fake, client) =>
      val session = openSession(client, SessionConfig(tools = List(encryptTool { (_, _) => Future.successful(hello) })))
      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "unknown", toolName = "other_tool"))
      fake.event(session.sessionId, "external_tool.requested",
        toolRequest(session.sessionId, "no-handler", extra = Json.obj("hasHandler" -> false.asJson)))
      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "owned"))

      assert(fake.awaitRequest("session.tools.handlePendingToolCall").str("requestId").contains("owned"))
      Thread.sleep(300)
      assert(fake.requests("session.tools.handlePendingToolCall").flatMap(_.str("requestId")) == List("owned"))
    }
  }

  test("completed before the answer response and success false do not break the answer") {
    withClient { (fake, client) =>
      val calls = new AtomicInteger()
      val session = openSession(client, SessionConfig(tools = List(encryptTool { (_, _) =>
        calls.incrementAndGet()
        Future.successful(hello)
      })))
      fake.on("session.tools.handlePendingToolCall") { params =>
        fake.event(session.sessionId, "external_tool.completed", Json.obj("requestId" -> params.at("requestId")))
        Json.obj("success" -> false.asJson)
      }

      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
      fake.awaitRequestWhere("session.tools.handlePendingToolCall")(_.str("requestId").contains("req-1"))
      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-2"))
      fake.awaitRequestWhere("session.tools.handlePendingToolCall")(_.str("requestId").contains("req-2"))

      Thread.sleep(200)
      assert(fake.requests("session.tools.handlePendingToolCall").size == 2)
      assert(calls.get() == 2)
    }
  }

  test("completed while the handler runs releases the call without an answer") {
    withClient { (fake, client) =>
      val started = Promise[Unit]()
      val release = Promise[ToolResultObject]()
      val session = openSession(client, SessionConfig(tools = List(encryptTool { (_, _) =>
        started.trySuccess(())
        release.future
      })))

      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
      await(started.future)
      fake.event(session.sessionId, "external_tool.completed", Json.obj("requestId" -> "req-1".asJson))
      Thread.sleep(200)
      release.success(hello)
      Thread.sleep(300)
      assert(fake.requests("session.tools.handlePendingToolCall").isEmpty)
    }
  }

  test("tool progress is reported best-effort and stops when the handler completes") {
    withClient { (fake, client) =>
      fake.on("session.tools.reportProgress") { _ =>
        throw new FakeCli.RpcError(-32601, "Unhandled method session.tools.reportProgress")
      }
      val retained = new AtomicReference[ToolInvocation]()
      val session = openSession(client, SessionConfig(tools = List(encryptTool { (_, invocation) =>
        retained.set(invocation)
        invocation.reportProgress("encrypting").map(_ => hello)
      })))

      fake.event(session.sessionId, "external_tool.requested", toolRequest(session.sessionId, "req-1"))
      val progress = fake.awaitRequest("session.tools.reportProgress")
      assert(progress.str("sessionId").contains(session.sessionId))
      assert(progress.str("requestId").contains("req-1"))
      assert(progress.str("message").contains("encrypting"))
      val answer = fake.awaitRequest("session.tools.handlePendingToolCall")
      assert(answer.at("result").str("textResultForLlm").contains("HELLO"))

      await(retained.get().reportProgress("too late"))
      Thread.sleep(200)
      assert(fake.requests("session.tools.reportProgress").size == 1)
    }
  }

  test("permission requests are answered with protocol 4 decision kinds") {
    withClient { (fake, client) =>
      val decisions = Map(
        "p-approved" -> PermissionRequestResult.Approved,
        "p-denied" -> PermissionRequestResult.DeniedInteractively,
        "p-rules" -> PermissionRequestResult.DeniedByRules,
        "p-session" -> PermissionRequestResult.ApproveForSession,
        "p-reject" -> PermissionRequestResult.Reject,
        "p-none" -> PermissionRequestResult.NoResult,
        "p-throw" -> "throw"
      )
      val seen = new CopyOnWriteArrayList[(PermissionRequest, PermissionInvocation)]()
      val session = openSession(client, SessionConfig(onPermissionRequest = Some { (request, invocation) =>
        seen.add((request, invocation))
        decisions(invocation.requestId.get) match
          case "throw" => Future.failed(new IllegalStateException("handler failed"))
          case PermissionRequestResult.Reject =>
            Future.successful(PermissionRequestResult(PermissionRequestResult.Reject, feedback = Some("not now")))
          case kind => Future.successful(PermissionRequestResult(kind))
      }))
      for requestId <- decisions.keys.toList :+ "p-hook" do
        fake.event(session.sessionId, "permission.requested", Json.obj(
          "requestId" -> requestId.asJson,
          "permissionRequest" -> Json.obj(
            "kind" -> "custom-tool".asJson,
            "toolCallId" -> "call-1".asJson,
            "toolName" -> "encrypt_string".asJson
          ),
          "promptRequest" -> Json.obj("kind" -> "custom-tool".asJson),
          "agentMode" -> "interactive".asJson,
          "resolvedByHook" -> (requestId == "p-hook").asJson
        ))

      val answers = fake.awaitRequests("session.permissions.handlePendingPermissionRequest", 6)
        .map(a => a.str("requestId").get -> a.at("result")).toMap
      assert(answers("p-approved").str("kind").contains("approve-once"))
      assert(answers("p-denied").str("kind").contains("reject"))
      assert(answers("p-rules").str("kind").contains("reject"))
      assert(answers("p-session").str("kind").contains("approve-for-session"))
      assert(answers("p-reject") == Json.obj("kind" -> "reject".asJson, "feedback" -> "not now".asJson))
      assert(answers("p-throw") == Json.obj("kind" -> "user-not-available".asJson))
      Thread.sleep(300)
      val answered = fake.requests("session.permissions.handlePendingPermissionRequest").flatMap(_.str("requestId"))
      assert(!answered.contains("p-none"))
      assert(!answered.contains("p-hook"))

      val (request, invocation) = seen.asScala.find(_._2.requestId.contains("p-approved")).get
      assert(request.kind == "custom-tool")
      assert(request.toolCallId.contains("call-1"))
      assert(request.extra.str("toolName").contains("encrypt_string"))
      assert(invocation.sessionId == session.sessionId)
      assert(invocation.agentMode.contains("interactive"))
      assert(invocation.promptRequest.contains(Json.obj("kind" -> "custom-tool".asJson)))
      assert(!seen.asScala.exists(_._2.requestId.contains("p-hook")))
    }
  }

  test("elicitation requests are answered through handlePendingElicitation") {
    withClient { (fake, client) =>
      val contexts = new CopyOnWriteArrayList[ElicitationContext]()
      val session = openSession(client, SessionConfig(onElicitationRequest = Some { context =>
        contexts.add(context)
        if context.requestId.contains("e-fail") then Future.failed(new IllegalStateException("no form"))
        else Future.successful(ElicitationResult("accept", content = Some(Map("name" -> "Mona".asJson))))
      }))
      assert(fake.awaitRequest("session.create").at("interaction").at("requestElicitation") == true.asJson)

      fake.event(session.sessionId, "elicitation.requested", Json.obj(
        "requestId" -> "e-1".asJson,
        "message" -> "Your name?".asJson,
        "mode" -> "form".asJson,
        "requestedSchema" -> Json.obj("type" -> "object".asJson, "required" -> List("name").asJson),
        "_meta" -> Json.obj("trace" -> "t-1".asJson)
      ))
      fake.event(session.sessionId, "elicitation.requested", Json.obj("requestId" -> "e-fail".asJson, "message" -> "Broken".asJson))

      val answers = fake.awaitRequests("session.ui.handlePendingElicitation", 2).map(a => a.str("requestId").get -> a).toMap
      assert(answers("e-1").str("sessionId").contains(session.sessionId))
      assert(answers("e-1").at("result") == Json.obj("action" -> "accept".asJson, "content" -> Json.obj("name" -> "Mona".asJson)))
      assert(answers("e-fail").at("result") == Json.obj("action" -> "cancel".asJson))

      val context = contexts.asScala.find(_.requestId.contains("e-1")).get
      assert(context.message == "Your name?")
      assert(context.mode.contains("form"))
      assert(context.requestedSchema.flatMap(_.get("type")).contains("object".asJson))
      assert(context.meta.contains(Json.obj("trace" -> "t-1".asJson)))
    }
  }

  test("slash commands are dispatched and answered through handlePendingCommand") {
    withClient { (fake, client) =>
      val seen = new CopyOnWriteArrayList[CommandContext]()
      val session = openSession(client, SessionConfig(commands = Some(List(
        CommandDefinition("deploy", Some("Deploy the app"), context => { seen.add(context); Future.unit }),
        CommandDefinition("fail", None, _ => Future.failed(new IllegalStateException("deploy failed")))
      ))))
      val declared = fake.awaitRequest("session.create").at("interaction").at("commands")
      assert(declared == Json.arr(
        Json.obj("name" -> "deploy".asJson, "description" -> "Deploy the app".asJson),
        Json.obj("name" -> "fail".asJson, "description" -> "".asJson)
      ))

      for (requestId, name) <- List("c-1" -> "deploy", "c-2" -> "fail", "c-3" -> "unknown") do
        fake.event(session.sessionId, "command.execute", Json.obj(
          "requestId" -> requestId.asJson,
          "command" -> s"/$name prod".asJson,
          "commandName" -> name.asJson,
          "args" -> "prod".asJson
        ))

      val answers = fake.awaitRequests("session.commands.handlePendingCommand", 3).map(a => a.str("requestId").get -> a).toMap
      assert(answers("c-1") == Json.obj("sessionId" -> session.sessionId.asJson, "requestId" -> "c-1".asJson))
      assert(answers("c-2").str("error").contains("deploy failed"))
      assert(answers("c-3").str("error").contains("Unknown command: unknown"))
      assert(seen.asScala.toList == List(CommandContext(session.sessionId, "/deploy prod", "deploy", "prod")))
    }
  }

  test("MCP OAuth requests are answered through handlePendingRequest on create and resume") {
    withClient { (fake, client) =>
      val calls = new AtomicInteger(0)
      val handler: McpAuthHandler = _ =>
        if calls.incrementAndGet() == 1 then Future.successful("token-1") else Future.successful("")
      val session = openSession(client, SessionConfig(onMcpAuthRequest = Some(handler)))
      assert(!fake.awaitRequest("session.create").has("mcpAuthHandler"))
      assert(fake.awaitRequest("session.eventLog.registerInterest") == Json.obj(
        "sessionId" -> session.sessionId.asJson,
        "eventType" -> "mcp.oauth_required".asJson
      ))

      fake.event(session.sessionId, "mcp.oauth_required", Json.obj(
        "requestId" -> "o-1".asJson,
        "serverName" -> "github".asJson,
        "serverUrl" -> "https://example.com/mcp".asJson
      ))
      val first = fake.awaitRequest("session.mcp.oauth.handlePendingRequest")
      assert(first == Json.obj(
        "sessionId" -> session.sessionId.asJson,
        "requestId" -> "o-1".asJson,
        "result" -> Json.obj("kind" -> "token".asJson, "accessToken" -> "token-1".asJson)
      ))
      fake.event(session.sessionId, "mcp.oauth_required", Json.obj("requestId" -> "o-2".asJson, "serverName" -> "other".asJson))
      val second = fake.awaitRequests("session.mcp.oauth.handlePendingRequest", 2)(1)
      assert(second.str("requestId").contains("o-2"))
      assert(second.at("result") == Json.obj("kind" -> "cancelled".asJson))

      await(client.resumeSession(session.sessionId, ResumeSessionConfig(onMcpAuthRequest = Some(handler))))
      assert(fake.awaitRequests("session.eventLog.registerInterest", 2).size == 2)
    }
  }

  test("create and resume payloads carry extension options and MCP deferTools") {
    withClient { (fake, client) =>
      val session = openSession(client, SessionConfig(
        extensionSources = Some(ExtensionSources(plugins = Some(false))),
        extensionPaths = Some(List("./ext/extension.mjs")),
        mcpServers = Some(Map(
          "local" -> MCPServerConfig.local("node", List("server.js"), deferTools = Some(ToolDefer.Never)),
          "remote" -> MCPServerConfig.remote("https://example.com/mcp", deferTools = Some(ToolDefer.Auto)),
          "plain" -> MCPServerConfig.local("node", Nil)
        ))
      ))
      val create = fake.awaitRequest("session.create")
      assert(create.at("extensionSources") == Json.obj("plugins" -> false.asJson))
      assert(create.at("extensionPaths") == List("./ext/extension.mjs").asJson)
      val servers = create.at("mcp").at("servers")
      assert(servers.at("local").str("deferTools").contains("never"))
      assert(servers.at("remote").str("deferTools").contains("auto"))
      assert(!servers.at("plain").has("deferTools"))

      await(client.resumeSession(session.sessionId, ResumeSessionConfig(extensionPaths = Some(Nil))))
      val resume = fake.awaitRequest("session.resume")
      assert(resume.at("extensionPaths") == Json.arr())
      assert(!resume.has("extensionSources"))

      await(client.resumeSession(session.sessionId, ResumeSessionConfig()))
      assert(!fake.awaitRequests("session.resume", 2)(1).has("extensionPaths"))
    }
  }

  test("host policy pre-check is declared only when supported and routed to its session") {
    withClient { (fake, client) =>
      fake.on("session.permissions.getCapabilities") { _ =>
        Json.obj("assistedApproval" -> true.asJson, "bypassPermissions" -> false.asJson, "hostPolicyPreCheck" -> true.asJson)
      }
      val requests = new CopyOnWriteArrayList[HostPolicyPreCheckRequest]()
      val session = openSession(client, SessionConfig(hostPolicyPreCheck = Some(HostPolicyPreCheckOptions(7, { request =>
        requests.add(request)
        Future.successful(HostPolicyPreCheckResult(HostPolicyPreCheckDecision.Approve, request.policyRevision))
      }))))
      assert(!fake.awaitRequest("session.create").has("hostPolicyPreCheck"))
      assert(fake.awaitRequest("session.permissions.getCapabilities").str("sessionId").contains(session.sessionId))
      assert(fake.awaitRequest("session.permissions.configure") == Json.obj(
        "hostPolicyPreCheck" -> Json.obj("enabled" -> true.asJson, "policyRevision" -> 7.asJson),
        "sessionId" -> session.sessionId.asJson
      ))

      val params = Json.obj(
        "sessionId" -> session.sessionId.asJson,
        "requestId" -> "h-1".asJson,
        "permissionRequest" -> Json.obj("kind" -> "read".asJson),
        "promptRequest" -> Json.obj("kind" -> "read".asJson),
        "agentMode" -> "autopilot".asJson,
        "policyRevision" -> 7.asJson
      )
      val approved = fake.request("hostPolicy.preCheck", params)
      assert(approved.at("result") == Json.obj("decision" -> "approve".asJson, "policyRevision" -> 7.asJson))
      assert(requests.asScala.map(_.requestId).toList == List("h-1"))
      assert(requests.get(0).agentMode.contains("autopilot"))

      val unknown = fake.request("hostPolicy.preCheck", params.deepMerge(Json.obj("sessionId" -> "missing".asJson)))
      assert(unknown.at("error").at("code") == (-32600).asJson)
      assert(unknown.at("error").str("message").contains("Host policy pre-check owner is unavailable"))

      val plain = await(client.createSession(SessionConfig()))
      val noHandler = fake.request("hostPolicy.preCheck", params.deepMerge(Json.obj("sessionId" -> plain.sessionId.asJson)))
      assert(noHandler.at("error").at("code") == (-32600).asJson)

      fake.on("session.permissions.getCapabilities") { _ =>
        Json.obj("assistedApproval" -> false.asJson, "bypassPermissions" -> false.asJson)
      }
      await(client.createSession(SessionConfig(hostPolicyPreCheck = Some(HostPolicyPreCheckOptions(8, request =>
        Future.successful(HostPolicyPreCheckResult(HostPolicyPreCheckDecision.Defer, request.policyRevision))
      )))))
      fake.awaitRequests("session.permissions.getCapabilities", 2)
      Thread.sleep(200)
      assert(fake.requests("session.permissions.configure").size == 1)
    }
  }

  test("runtime command catalog and context board prompt") {
    withClient { (fake, client) =>
      fake.on("commands.list") { _ =>
        Json.obj("commands" -> Json.arr(Json.obj(
          "name" -> "help".asJson,
          "description" -> "Show help".asJson,
          "kind" -> "builtin".asJson,
          "allowDuringAgentExecution" -> true.asJson,
          "aliases" -> List("h").asJson,
          "input" -> Json.obj(
            "hint" -> "topic".asJson,
            "required" -> true.asJson,
            "completion" -> "directory".asJson,
            "preserveMultilineInput" -> true.asJson,
            "choices" -> Json.arr(Json.obj("value" -> "tools".asJson, "description" -> "Tool help".asJson))
          ),
          "schedulable" -> false.asJson,
          "source" -> "runtime".asJson
        )))
      }
      fake.on("contextBoard.getConsolidationPrompt") { _ => Json.obj("prompt" -> "Consolidate the board".asJson) }
      await(client.start())

      val command = await(client.listRuntimeCommands(includeUnavailable = Some(true))).head
      assert(fake.awaitRequest("commands.list") == Json.obj("includeUnavailable" -> true.asJson))
      assert(command.name == "help")
      assert(command.kind == SlashCommandKind.Builtin)
      assert(command.allowDuringAgentExecution)
      assert(command.aliases.contains(List("h")))
      assert(command.input.map(_.hint).contains("topic"))
      assert(command.input.flatMap(_.completion).contains(SlashCommandInputCompletion.Directory))
      assert(command.input.flatMap(_.choices).map(_.size).contains(1))
      assert(command.schedulable.contains(false))
      assert(command.source.contains("runtime"))
      await(client.listRuntimeCommands())
      assert(fake.awaitRequests("commands.list", 2)(1) == Json.obj())

      assert(await(client.getContextBoardConsolidationPrompt()) == "Consolidate the board")
      assert(fake.awaitRequest("contextBoard.getConsolidationPrompt") == Json.obj())
    }
  }

  test("event envelopes keep occurredAt and agentId") {
    withClient { (fake, client) =>
      val session = openSession(client, SessionConfig())
      val events = new CopyOnWriteArrayList[SessionEvent]()
      session.on(event => { events.add(event); () })
      fake.event(session.sessionId, "assistant.message", Json.obj("content" -> "hi".asJson), Json.obj(
        "occurredAt" -> "2026-11-24T23:59:59.000Z".asJson,
        "agentId" -> "sub-1".asJson,
        "parentId" -> "evt-0".asJson
      ))
      val deadline = System.currentTimeMillis() + 30000
      while events.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
      val event = events.get(0)
      assert(event.`type` == "assistant.message")
      assert(event.occurredAt.contains("2026-11-24T23:59:59.000Z"))
      assert(event.timestamp == "2026-11-25T00:00:00.000Z")
      assert(event.agentId.contains("sub-1"))
      assert(event.parentId.contains("evt-0"))
    }
  }

  test("hooks.invoke answers omit unset output fields and a missing output") {
    withClient { (fake, client) =>
      val session = openSession(client, SessionConfig(hooks = Some(SessionHooks(
        onPreToolUse = Some((_, _) => Future.successful(Some(PreToolUseHookOutput(permissionDecision = Some("allow")))))
      ))))
      val input = Json.obj(
        "timestamp" -> 1.asJson,
        "cwd" -> "/repo".asJson,
        "toolName" -> "view".asJson,
        "toolArgs" -> Json.obj()
      )
      val decided = fake.request("hooks.invoke", Json.obj(
        "sessionId" -> session.sessionId.asJson,
        "hookType" -> "preToolUse".asJson,
        "input" -> input
      ))
      assert(decided.at("result") == Json.obj("output" -> Json.obj("permissionDecision" -> "allow".asJson)))
      val unhandled = fake.request("hooks.invoke", Json.obj(
        "sessionId" -> session.sessionId.asJson,
        "hookType" -> "sessionEnd".asJson,
        "input" -> Json.obj()
      ))
      assert(unhandled.at("result") == Json.obj())
    }
  }
