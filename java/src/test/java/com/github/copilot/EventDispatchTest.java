/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.github.copilot.Types.CommandDefinition;
import com.github.copilot.Types.ElicitationResult;
import com.github.copilot.Types.PermissionRequest;
import com.github.copilot.Types.PermissionRequestResult;
import com.github.copilot.Types.Tool;
import com.github.copilot.Types.ToolInvocation;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Protocol 4 dispatch: custom tools, permission prompts, elicitations, commands and MCP OAuth
 * requests arrive as broadcast session events and are answered with session RPCs.
 */
class EventDispatchTest {
    private static final String TOOL = "encrypt_string";

    private FakeCliServer server;
    private CopilotClient client;

    @BeforeEach
    void setUp() throws Exception {
        server = new FakeCliServer();
        client = new CopilotClient(new CopilotClientOptions().cliUrl(server.url()));
        client.start();
    }

    @AfterEach
    void tearDown() throws Exception {
        client.forceStop();
        server.close();
    }

    private static Map<String, Object> toolRequest(String sessionId, String requestId, String toolName) {
        Map<String, Object> data = new HashMap<>();
        data.put("requestId", requestId);
        data.put("sessionId", sessionId);
        data.put("toolCallId", "call-" + requestId);
        data.put("toolName", toolName);
        data.put("arguments", Map.of("input", "Hello"));
        return data;
    }

    private static Map<String, Object> permissionRequest(String requestId) {
        Map<String, Object> data = new HashMap<>();
        data.put("requestId", requestId);
        data.put("permissionRequest", Map.of("kind", "custom-tool", "toolCallId", "call-1", "toolName", TOOL,
            "args", Map.of("input", "Hello")));
        data.put("promptRequest", Map.of("kind", "custom-tool", "toolName", TOOL));
        data.put("agentMode", "interactive");
        data.put("permissionMode", "manual");
        return data;
    }

    private CopilotSession sessionWithTool(Types.ToolHandler handler) throws Exception {
        return client.createSession(new SessionConfig().tools(List.of(new Tool(TOOL, "Encrypts a string",
            Map.of("type", "object"), handler))));
    }

    private List<Map<String, Object>> answersFor(String method, String requestId) {
        return server.requests(method).stream().filter(p -> requestId.equals(p.get("requestId"))).toList();
    }

    @Test
    void toolRequestRunsHandlerAndAnswersWithResult() throws Exception {
        AtomicReference<ToolInvocation> seen = new AtomicReference<>();
        CopilotSession session = sessionWithTool((args, invocation) -> {
            seen.set(invocation);
            return "HELLO";
        });

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));

        Map<String, Object> answer = server.awaitRequest("session.tools.handlePendingToolCall");
        assertEquals(session.getSessionId(), answer.get("sessionId"));
        assertEquals("req-1", answer.get("requestId"));
        assertEquals("HELLO", answer.get("result"));
        assertFalse(answer.containsKey("error"));
        assertEquals("req-1", seen.get().requestId);
        assertEquals("call-req-1", seen.get().toolCallId);
        assertEquals(TOOL, seen.get().toolName);
        assertEquals(Map.of("input", "Hello"), seen.get().arguments);
    }

    @Test
    void toolResultObjectIsSentWithoutNullFields() throws Exception {
        CopilotSession session = sessionWithTool((args, invocation) ->
            new Types.ToolResultObject("HELLO", "success", null));

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));

        Map<String, Object> answer = server.awaitRequest("session.tools.handlePendingToolCall");
        assertEquals(Map.of("textResultForLlm", "HELLO", "resultType", "success", "toolTelemetry", Map.of()), answer.get("result"));
    }

    @Test
    void throwingToolHandlerAnswersWithError() throws Exception {
        CopilotSession session = sessionWithTool((args, invocation) -> {
            throw new IllegalStateException("encryption failed");
        });

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));

        Map<String, Object> answer = server.awaitRequest("session.tools.handlePendingToolCall");
        assertEquals("req-1", answer.get("requestId"));
        assertEquals("encryption failed", answer.get("error"));
        assertFalse(answer.containsKey("result"));
    }

    @Test
    void toolRequestsForOtherOwnersAreNotAnswered() throws Exception {
        CopilotSession session = sessionWithTool((args, invocation) -> "HELLO");
        String id = session.getSessionId();

        server.sendEvent(id, "external_tool.requested", toolRequest(id, "req-unknown", "some_other_tool"));
        Map<String, Object> noHandler = toolRequest(id, "req-no-handler", TOOL);
        noHandler.put("hasHandler", false);
        server.sendEvent(id, "external_tool.requested", noHandler);
        server.sendEvent(id, "external_tool.requested", toolRequest(id, "req-mine", TOOL));

        server.awaitRequest("session.tools.handlePendingToolCall");
        Thread.sleep(200);
        List<Map<String, Object>> answers = server.requests("session.tools.handlePendingToolCall");
        assertEquals(1, answers.size(), "only the owned tool call is answered: " + answers);
        assertEquals("req-mine", answers.get(0).get("requestId"));
    }

    @Test
    void createPayloadDeclaresToolsWithHasHandler() throws Exception {
        client.createSession(new SessionConfig().tools(List.of(
            new Tool(TOOL, "Encrypts a string", Map.of("type", "object"), (args, invocation) -> "x"),
            new Tool("declared_only", "Answered elsewhere", Map.of("type", "object"), null))));

        Map<String, Object> wire = server.awaitRequest("session.create");
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> definitions = (List<Map<String, Object>>) ((Map<String, Object>) wire.get("tools")).get("definitions");
        assertEquals(TOOL, definitions.get(0).get("name"));
        assertEquals(Boolean.TRUE, definitions.get(0).get("hasHandler"));
        assertEquals("declared_only", definitions.get(1).get("name"));
        assertEquals(Boolean.FALSE, definitions.get(1).get("hasHandler"));
    }

    @Test
    void completedEventBeforeTheAnswersResponseDoesNotBreakTheAnswer() throws Exception {
        AtomicInteger calls = new AtomicInteger();
        AtomicReference<String> sessionId = new AtomicReference<>();
        server.respond("session.tools.handlePendingToolCall", params -> {
            try {
                // The runtime can publish external_tool.completed before it answers the RPC.
                server.sendEvent(sessionId.get(), "external_tool.completed", Map.of("requestId", params.get("requestId")));
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }
            return Map.of("success", true);
        });
        CopilotSession session = sessionWithTool((args, invocation) -> {
            calls.incrementAndGet();
            return "HELLO";
        });
        sessionId.set(session.getSessionId());

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));
        server.awaitRequest("session.tools.handlePendingToolCall");
        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-2", TOOL));
        server.awaitRequests("session.tools.handlePendingToolCall", 2);
        Thread.sleep(200);

        List<Map<String, Object>> answers = server.requests("session.tools.handlePendingToolCall");
        assertEquals(2, answers.size(), "each call is answered exactly once: " + answers);
        for (Map<String, Object> answer : answers) {
            assertEquals("HELLO", answer.get("result"));
            assertFalse(answer.containsKey("error"));
        }
        assertEquals(2, calls.get());
    }

    @Test
    void completedEventCancelsARunningHandlerWithoutAnswering() throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch interrupted = new CountDownLatch(1);
        CopilotSession session = sessionWithTool((args, invocation) -> {
            started.countDown();
            try {
                Thread.sleep(10_000);
            } catch (InterruptedException e) {
                interrupted.countDown();
                throw e;
            }
            return "too late";
        });

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));
        assertTrue(started.await(5, TimeUnit.SECONDS));
        server.sendEvent(session.getSessionId(), "external_tool.completed", Map.of("requestId", "req-1"));

        assertTrue(interrupted.await(5, TimeUnit.SECONDS), "the handler is cancelled");
        Thread.sleep(200);
        assertTrue(server.requests("session.tools.handlePendingToolCall").isEmpty());
    }

    @Test
    void duplicateToolRequestRunsTheHandlerOnce() throws Exception {
        CountDownLatch release = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        CopilotSession session = sessionWithTool((args, invocation) -> {
            calls.incrementAndGet();
            release.await(5, TimeUnit.SECONDS);
            return "HELLO";
        });
        // Listeners run after the SDK handled the same event, so this counts handled requests.
        CountDownLatch handled = new CountDownLatch(2);
        session.on("external_tool.requested", event -> handled.countDown());
        Map<String, Object> request = toolRequest(session.getSessionId(), "req-1", TOOL);

        server.sendEvent(session.getSessionId(), "external_tool.requested", request);
        server.sendEvent(session.getSessionId(), "external_tool.requested", request);
        assertTrue(handled.await(5, TimeUnit.SECONDS));
        release.countDown();

        server.awaitRequest("session.tools.handlePendingToolCall");
        Thread.sleep(200);
        assertEquals(1, calls.get());
        assertEquals(1, server.requests("session.tools.handlePendingToolCall").size());
    }

    @Test
    void successFalseAnswersAreNotErrors() throws Exception {
        server.respond("session.tools.handlePendingToolCall", params -> Map.of("success", false));
        server.respond("session.permissions.handlePendingPermissionRequest", params -> Map.of("success", false));
        CopilotSession session = client.createSession(new SessionConfig()
            .tools(List.of(new Tool(TOOL, "Encrypts a string", Map.of("type", "object"), (args, invocation) -> "HELLO")))
            .onPermissionRequest((request, sessionId) -> PermissionRequestResult.approveOnce()));

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1", TOOL));
        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));
        server.awaitRequest("session.tools.handlePendingToolCall");
        server.awaitRequest("session.permissions.handlePendingPermissionRequest");
        Thread.sleep(200);

        // No error or user-not-available fallback follows a {success: false} answer.
        List<Map<String, Object>> toolAnswers = server.requests("session.tools.handlePendingToolCall");
        assertEquals(1, toolAnswers.size());
        assertEquals("HELLO", toolAnswers.get(0).get("result"));
        List<Map<String, Object>> permissionAnswers = server.requests("session.permissions.handlePendingPermissionRequest");
        assertEquals(1, permissionAnswers.size());
        assertEquals(Map.of("kind", "approve-once"), permissionAnswers.get(0).get("result"));
    }

    @Test
    void permissionRequestIsAnsweredWithTheHandlersDecision() throws Exception {
        AtomicReference<PermissionRequest> seen = new AtomicReference<>();
        CopilotSession session = client.createSession(new SessionConfig().onPermissionRequest((request, sessionId) -> {
            seen.set(request);
            return PermissionRequestResult.approveForSession();
        }));

        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));

        Map<String, Object> answer = server.awaitRequest("session.permissions.handlePendingPermissionRequest");
        assertEquals(session.getSessionId(), answer.get("sessionId"));
        assertEquals("perm-1", answer.get("requestId"));
        assertEquals(Map.of("kind", "approve-for-session"), answer.get("result"));
        assertEquals("custom-tool", seen.get().kind);
        assertEquals("perm-1", seen.get().requestId);
        assertEquals(TOOL, seen.get().toolName);
        assertEquals("call-1", seen.get().toolCallId);
        assertEquals(Map.of("input", "Hello"), seen.get().details.get("args"));
        assertEquals("interactive", seen.get().agentMode);
        assertEquals("manual", seen.get().permissionMode);
    }

    @Test
    void legacyApprovedIsSentAsApproveOnce() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig()
            .onPermissionRequest((request, sessionId) -> new PermissionRequestResult("approved")));

        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));

        assertEquals(Map.of("kind", "approve-once"),
            server.awaitRequest("session.permissions.handlePendingPermissionRequest").get("result"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"denied-interactively-by-user", "denied-by-rules",
        "denied-no-approval-rule-and-could-not-request-from-user", "deny"})
    void legacyDenialsAreSentAsReject(String legacyKind) throws Exception {
        CopilotSession session = client.createSession(new SessionConfig()
            .onPermissionRequest((request, sessionId) -> new PermissionRequestResult(legacyKind)));

        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));

        assertEquals(Map.of("kind", "reject"),
            server.awaitRequest("session.permissions.handlePendingPermissionRequest").get("result"));
    }

    @Test
    void rejectCarriesFeedback() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig()
            .onPermissionRequest((request, sessionId) -> PermissionRequestResult.reject("not on Fridays")));

        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));

        assertEquals(Map.of("kind", "reject", "feedback", "not on Fridays"),
            server.awaitRequest("session.permissions.handlePendingPermissionRequest").get("result"));
    }

    @Test
    void throwingPermissionHandlerAnswersUserNotAvailable() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().onPermissionRequest((request, sessionId) -> {
            throw new IllegalStateException("policy service down");
        }));

        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-1"));

        Map<String, Object> answer = server.awaitRequest("session.permissions.handlePendingPermissionRequest");
        assertEquals("perm-1", answer.get("requestId"));
        assertEquals(Map.of("kind", "user-not-available"), answer.get("result"));
    }

    @Test
    void hookResolvedAndNoResultPermissionsAreNotAnswered() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().onPermissionRequest((request, sessionId) ->
            "perm-skip".equals(request.requestId) ? PermissionRequestResult.noResult() : PermissionRequestResult.approveOnce()));
        Map<String, Object> resolved = permissionRequest("perm-hook");
        resolved.put("resolvedByHook", true);

        server.sendEvent(session.getSessionId(), "permission.requested", resolved);
        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-skip"));
        server.sendEvent(session.getSessionId(), "permission.requested", permissionRequest("perm-answered"));

        server.awaitRequest("session.permissions.handlePendingPermissionRequest");
        Thread.sleep(200);
        List<Map<String, Object>> answers = server.requests("session.permissions.handlePendingPermissionRequest");
        assertEquals(1, answers.size(), "only the handler's real decision is sent: " + answers);
        assertEquals("perm-answered", answers.get(0).get("requestId"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void createPayloadRequestsPermissionsOnlyWithAHandler() throws Exception {
        client.createSession(new SessionConfig().onPermissionRequest((request, sessionId) -> PermissionRequestResult.approveOnce()));
        client.createSession(new SessionConfig());

        List<Map<String, Object>> creates = server.awaitRequests("session.create", 2);
        assertEquals(Boolean.TRUE, ((Map<String, Object>) creates.get(0).get("permissions")).get("request"));
        Object permissions = creates.get(1).get("permissions");
        assertTrue(permissions == null || !Boolean.TRUE.equals(((Map<String, Object>) permissions).get("request")));
        assertNull(creates.get(0).get("requestPermission"), "no legacy root-level flag");
    }

    @Test
    void elicitationRequestIsAnsweredWithTheHandlersResult() throws Exception {
        AtomicReference<Types.ElicitationContext> seen = new AtomicReference<>();
        CopilotSession session = client.createSession(new SessionConfig().onElicitationRequest(context -> {
            seen.set(context);
            return new ElicitationResult("accept", Map.of("name", "Mona"));
        }));
        Map<String, Object> data = new HashMap<>();
        data.put("requestId", "eli-1");
        data.put("message", "What is your name?");
        data.put("requestedSchema", Map.of("type", "object"));
        data.put("mode", "form");

        server.sendEvent(session.getSessionId(), "elicitation.requested", data);

        Map<String, Object> answer = server.awaitRequest("session.ui.handlePendingElicitation");
        assertEquals(session.getSessionId(), answer.get("sessionId"));
        assertEquals("eli-1", answer.get("requestId"));
        assertEquals(Map.of("action", "accept", "content", Map.of("name", "Mona")), answer.get("result"));
        assertEquals("What is your name?", seen.get().message);
        assertEquals("eli-1", seen.get().requestId);
        assertEquals("form", seen.get().mode);
        Map<String, Object> wire = server.awaitRequest("session.create");
        assertEquals(Boolean.TRUE, ((Map<?, ?>) wire.get("interaction")).get("requestElicitation"));
    }

    @Test
    void throwingElicitationHandlerAnswersCancel() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().onElicitationRequest(context -> {
            throw new IllegalStateException("no UI");
        }));

        server.sendEvent(session.getSessionId(), "elicitation.requested", Map.of("requestId", "eli-1", "message", "?"));

        assertEquals(Map.of("action", "cancel"), server.awaitRequest("session.ui.handlePendingElicitation").get("result"));
    }

    @Test
    void commandExecuteRunsTheRegisteredHandler() throws Exception {
        AtomicReference<Types.CommandContext> seen = new AtomicReference<>();
        CopilotSession session = client.createSession(new SessionConfig().commands(List.of(
            new CommandDefinition("deploy", "Deploys the app", seen::set),
            new CommandDefinition("broken", null, context -> {
                throw new IllegalStateException("deploy target offline");
            }))));
        String id = session.getSessionId();

        server.sendEvent(id, "command.execute", Map.of("requestId", "cmd-1", "command", "/deploy prod", "commandName", "deploy", "args", "prod"));
        server.sendEvent(id, "command.execute", Map.of("requestId", "cmd-2", "command", "/broken", "commandName", "broken", "args", ""));
        server.sendEvent(id, "command.execute", Map.of("requestId", "cmd-3", "command", "/nope", "commandName", "nope", "args", ""));

        server.awaitRequests("session.commands.handlePendingCommand", 3);
        assertEquals(Map.of("sessionId", id, "requestId", "cmd-1"), answersFor("session.commands.handlePendingCommand", "cmd-1").get(0));
        assertEquals("deploy target offline", answersFor("session.commands.handlePendingCommand", "cmd-2").get(0).get("error"));
        assertEquals("Unknown command: nope", answersFor("session.commands.handlePendingCommand", "cmd-3").get(0).get("error"));
        assertEquals("deploy", seen.get().commandName);
        assertEquals("prod", seen.get().args);
        assertEquals(id, seen.get().sessionId);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> commands = (List<Map<String, Object>>) ((Map<String, Object>) server.awaitRequest("session.create").get("interaction")).get("commands");
        assertEquals(List.of(Map.of("name", "deploy", "description", "Deploys the app"), Map.of("name", "broken", "description", "")), commands);
    }

    @Test
    void mcpOAuthRequestIsAnsweredWithTheHandlersToken() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().onMcpAuthRequest((request, sessionId) ->
            "github".equals(request.get("serverName")) ? "token-123" : null));

        Map<String, Object> interest = server.awaitRequest("session.eventLog.registerInterest");
        assertEquals(Map.of("sessionId", session.getSessionId(), "eventType", "mcp.oauth_required"), interest);
        server.sendEvent(session.getSessionId(), "mcp.oauth_required", Map.of("requestId", "oauth-1", "serverName", "github"));
        server.sendEvent(session.getSessionId(), "mcp.oauth_required", Map.of("requestId", "oauth-2", "serverName", "other"));

        server.awaitRequests("session.mcp.oauth.handlePendingRequest", 2);
        assertEquals(Map.of("kind", "token", "accessToken", "token-123"),
            answersFor("session.mcp.oauth.handlePendingRequest", "oauth-1").get(0).get("result"));
        assertEquals(Map.of("kind", "cancelled"), answersFor("session.mcp.oauth.handlePendingRequest", "oauth-2").get(0).get("result"));
    }

    @Test
    void destroyedSessionStopsAnswering() throws Exception {
        CopilotSession session = sessionWithTool((args, invocation) -> "HELLO");
        String id = session.getSessionId();
        session.destroy();

        server.sendEvent(id, "external_tool.requested", toolRequest(id, "req-1", TOOL));
        Thread.sleep(200);
        assertTrue(server.requests("session.tools.handlePendingToolCall").isEmpty());
    }
}
