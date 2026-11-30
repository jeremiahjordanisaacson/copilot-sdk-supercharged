/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.github.copilot.Types.CommandList;
import com.github.copilot.Types.ExitPlanModeResponse;
import com.github.copilot.Types.ExtensionSources;
import com.github.copilot.Types.HostPolicyPreCheckOptions;
import com.github.copilot.Types.HostPolicyPreCheckRequest;
import com.github.copilot.Types.HostPolicyPreCheckResult;
import com.github.copilot.Types.MCPHTTPServerConfig;
import com.github.copilot.Types.MCPServerConfig;
import com.github.copilot.Types.MCPStdioServerConfig;
import com.github.copilot.Types.SessionEvent;
import com.github.copilot.Types.SessionFsConfig;
import com.github.copilot.Types.SessionFsFileInfo;
import com.github.copilot.Types.SessionFsProvider;
import com.github.copilot.Types.SessionMetadata;
import com.github.copilot.Types.Tool;
import com.github.copilot.Types.ToolInvocation;

import java.nio.file.NoSuchFileException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

/** v3.2 features (tool progress, MCP deferTools, extension sources, host policy pre-check, ...) and option wiring. */
class SessionFeaturesTest {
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

    private static Map<String, Object> toolRequest(String sessionId, String requestId) {
        Map<String, Object> data = new HashMap<>();
        data.put("requestId", requestId);
        data.put("sessionId", sessionId);
        data.put("toolCallId", "call-1");
        data.put("toolName", "encrypt_string");
        data.put("arguments", Map.of("input", "Hello"));
        return data;
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Object> group(Map<String, Object> wire, String name) {
        return (Map<String, Object>) wire.get(name);
    }

    @Test
    void toolProgressIsReportedBeforeTheResultAndIsBestEffort() throws Exception {
        // CLI 1.0.113 does not implement session.tools.reportProgress.
        server.respond("session.tools.reportProgress", params -> new FakeCliServer.RpcError(-32601, "Unhandled method session.tools.reportProgress"));
        AtomicReference<ToolInvocation> retained = new AtomicReference<>();
        CopilotSession session = client.createSession(new SessionConfig().tools(List.of(new Tool("encrypt_string", "Encrypts a string",
            Map.of("type", "object"), (args, invocation) -> {
                invocation.reportProgress("encrypting");
                retained.set(invocation);
                return "HELLO";
            }))));

        server.sendEvent(session.getSessionId(), "external_tool.requested", toolRequest(session.getSessionId(), "req-1"));

        Map<String, Object> answer = server.awaitRequest("session.tools.handlePendingToolCall");
        assertEquals("HELLO", answer.get("result"), "a failing progress report does not fail the tool");
        Map<String, Object> progress = server.awaitRequest("session.tools.reportProgress");
        assertEquals(Map.of("sessionId", session.getSessionId(), "requestId", "req-1", "message", "encrypting"), progress);
        List<String> methods = server.methods();
        assertTrue(methods.indexOf("session.tools.reportProgress") < methods.indexOf("session.tools.handlePendingToolCall"));

        retained.get().reportProgress("after the handler returned");
        Thread.sleep(200);
        assertEquals(1, server.requests("session.tools.reportProgress").size(), "reports after the handler returned are dropped");
    }

    @Test
    void toolExecutionProgressEventExposesItsFields() throws Exception {
        CopilotSession session = client.createSession();
        List<SessionEvent> events = new CopyOnWriteArrayList<>();
        session.on("tool.execution_progress", events::add);

        server.sendEvent(session.getSessionId(), "tool.execution_progress", Map.of("toolCallId", "call-1", "progressMessage", "encrypting"));

        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
        while (events.isEmpty() && System.nanoTime() < deadline) Thread.sleep(5);
        assertEquals("call-1", events.get(0).data.get("toolCallId"));
        assertEquals("encrypting", events.get(0).data.get("progressMessage"));
    }

    @Test
    void mcpServersSendDeferToolsOnlyWhenSet() throws Exception {
        Map<String, MCPServerConfig> servers = new HashMap<>();
        servers.put("local", new MCPStdioServerConfig("node", List.of("server.js")).deferTools(Types.McpDeferTools.NEVER));
        servers.put("remote", new MCPHTTPServerConfig("https://example.com/mcp").deferTools(Types.McpDeferTools.AUTO));
        servers.put("plain", new MCPHTTPServerConfig("https://example.com/plain"));
        client.createSession(new SessionConfig().mcpServers(servers));

        @SuppressWarnings("unchecked")
        Map<String, Map<String, Object>> wire = (Map<String, Map<String, Object>>) group(server.awaitRequest("session.create"), "mcp").get("servers");
        assertEquals(Map.of("type", "stdio", "command", "node", "args", List.of("server.js"), "deferTools", "never"), wire.get("local"));
        assertEquals("auto", wire.get("remote").get("deferTools"));
        assertEquals(Map.of("type", "sse", "url", "https://example.com/plain"), wire.get("plain"));
    }

    @Test
    void extensionSourcesAndPathsAreRootLevelAndSentOnlyWhenSupplied() throws Exception {
        client.createSession(new SessionConfig()
            .extensionSources(new ExtensionSources().plugins(false))
            .extensionPaths(List.of("tools/extension.mjs")));
        client.createSession(new SessionConfig());
        client.resumeSession("resumed-session", new SessionConfig().extensionPaths(List.of()));

        List<Map<String, Object>> creates = server.awaitRequests("session.create", 2);
        assertEquals(Map.of("plugins", false), creates.get(0).get("extensionSources"));
        assertEquals(List.of("tools/extension.mjs"), creates.get(0).get("extensionPaths"));
        assertFalse(creates.get(1).containsKey("extensionSources"));
        assertFalse(creates.get(1).containsKey("extensionPaths"));
        Map<String, Object> resume = server.awaitRequest("session.resume");
        assertEquals(List.of(), resume.get("extensionPaths"), "an explicitly empty list is sent");
        assertFalse(resume.containsKey("extensionSources"));
    }

    @Test
    void hostPolicyPreCheckIsDeclaredWhenTheRuntimeSupportsIt() throws Exception {
        server.respond("session.permissions.getCapabilities", params ->
            Map.of("assistedApproval", true, "bypassPermissions", false, "hostPolicyPreCheck", true));
        server.respond("session.permissions.configure", params -> Map.of("success", true));
        List<HostPolicyPreCheckRequest> seen = new CopyOnWriteArrayList<>();
        CopilotSession session = client.createSession(new SessionConfig().hostPolicyPreCheck(new HostPolicyPreCheckOptions(7, request -> {
            seen.add(request);
            return HostPolicyPreCheckResult.approve(request.policyRevision);
        })));

        Map<String, Object> wire = server.awaitRequest("session.create");
        assertFalse(wire.toString().contains("hostPolicyPreCheck"), "never sent in the create payload");
        assertEquals(Map.of("sessionId", session.getSessionId()), server.awaitRequest("session.permissions.getCapabilities"));
        assertEquals(Map.of("sessionId", session.getSessionId(), "hostPolicyPreCheck", Map.of("enabled", true, "policyRevision", 7)),
            server.awaitRequest("session.permissions.configure"));
        List<String> methods = server.methods();
        assertTrue(methods.indexOf("session.create") < methods.indexOf("session.permissions.getCapabilities"));
        assertTrue(methods.indexOf("session.permissions.getCapabilities") < methods.indexOf("session.permissions.configure"));

        Map<String, Object> request = new HashMap<>();
        request.put("sessionId", session.getSessionId());
        request.put("requestId", "pre-1");
        request.put("permissionRequest", Map.of("kind", "read", "path", "/repo/a.txt"));
        request.put("promptRequest", Map.of("kind", "read"));
        request.put("agentMode", "autopilot");
        request.put("policyRevision", 7);
        Map<String, Object> response = server.sendRequest("hostPolicy.preCheck", request).get(10, TimeUnit.SECONDS);
        assertEquals(Map.of("decision", "approve", "policyRevision", 7), response.get("result"));
        assertEquals("pre-1", seen.get(0).requestId);
        assertEquals("autopilot", seen.get(0).agentMode);
        assertEquals(Map.of("kind", "read", "path", "/repo/a.txt"), seen.get(0).permissionRequest);
    }

    @Test
    void hostPolicyPreCheckIsNotDeclaredWithoutTheCapability() throws Exception {
        server.respond("session.permissions.getCapabilities", params -> Map.of("assistedApproval", true, "bypassPermissions", false));
        client.createSession(new SessionConfig().hostPolicyPreCheck(
            new HostPolicyPreCheckOptions(1, request -> HostPolicyPreCheckResult.defer(request.policyRevision))));

        server.awaitRequest("session.permissions.getCapabilities");
        Thread.sleep(100);
        assertTrue(server.requests("session.permissions.configure").isEmpty());
    }

    @Test
    @SuppressWarnings("unchecked")
    void hostPolicyPreCheckWithoutAnOwnerIsAnInvalidRequest() throws Exception {
        CopilotSession plain = client.createSession();
        for (String sessionId : List.of("unknown-session", plain.getSessionId())) {
            Map<String, Object> response = server.sendRequest("hostPolicy.preCheck", Map.of("sessionId", sessionId, "requestId", "pre-1",
                "permissionRequest", Map.of(), "promptRequest", Map.of(), "policyRevision", 0)).get(10, TimeUnit.SECONDS);
            Map<String, Object> error = (Map<String, Object>) response.get("error");
            assertEquals(-32600, error.get("code"));
            assertEquals("Host policy pre-check owner is unavailable", error.get("message"));
        }
    }

    @Test
    void invalidHostPolicyRevisionIsRejected() {
        assertThrows(IllegalArgumentException.class, () -> client.createSession(new SessionConfig().hostPolicyPreCheck(
            new HostPolicyPreCheckOptions(-1, request -> HostPolicyPreCheckResult.approve(0)))));
        assertThrows(IllegalArgumentException.class, () -> client.createSession(new SessionConfig().hostPolicyPreCheck(
            new HostPolicyPreCheckOptions(HostPolicyPreCheckOptions.MAX_POLICY_REVISION + 1, request -> HostPolicyPreCheckResult.approve(0)))));
    }

    @Test
    void permissionsConfigureSendsOnlySetFields() throws Exception {
        server.respond("session.permissions.configure", params -> Map.of("success", true));
        CopilotSession session = client.createSession();

        assertTrue(session.configurePermissions(new Types.PermissionsConfigureParams().approveAllReadPermissionRequests(true)));

        assertEquals(Map.of("sessionId", session.getSessionId(), "approveAllReadPermissionRequests", true),
            server.awaitRequest("session.permissions.configure"));
    }

    @Test
    void runtimeCommandCatalogSendsIncludeUnavailable() throws Exception {
        Map<String, Object> help = new HashMap<>();
        help.put("name", "help");
        help.put("description", "Show help");
        help.put("kind", "runtime");
        help.put("allowDuringAgentExecution", true);
        help.put("aliases", List.of("h"));
        help.put("input", Map.of("hint", "topic", "required", false));
        server.respond("commands.list", params -> Map.of("commands", List.of(help)));

        CommandList catalog = client.listCommands(true);
        client.listCommands();

        List<Map<String, Object>> requests = server.awaitRequests("commands.list", 2);
        assertEquals(Map.of("includeUnavailable", true), requests.get(0));
        assertEquals(Map.of(), requests.get(1));
        assertEquals("help", catalog.commands.get(0).name);
        assertEquals("runtime", catalog.commands.get(0).kind);
        assertTrue(catalog.commands.get(0).allowDuringAgentExecution);
        assertEquals(List.of("h"), catalog.commands.get(0).aliases);
        assertEquals("topic", catalog.commands.get(0).input.hint);
    }

    @Test
    void contextBoardConsolidationPromptIsReturned() throws Exception {
        server.respond("contextBoard.getConsolidationPrompt", params -> Map.of("prompt", "Consolidate the board."));

        assertEquals("Consolidate the board.", client.getContextBoardConsolidationPrompt());
        assertEquals(Map.of(), server.awaitRequest("contextBoard.getConsolidationPrompt"));
    }

    @Test
    void eventEnvelopeIsParsedIncludingOccurredAtAndAgentId() throws Exception {
        CopilotSession session = client.createSession();
        List<SessionEvent> events = new CopyOnWriteArrayList<>();
        session.on(events::add);
        Map<String, Object> event = new HashMap<>();
        event.put("type", "assistant.message");
        event.put("id", "event-1");
        event.put("parentId", "event-0");
        event.put("timestamp", "2026-11-25T10:00:05.000Z");
        event.put("occurredAt", "2026-11-25T10:00:01.000Z");
        event.put("agentId", "sub-agent-1");
        event.put("ephemeral", true);
        event.put("data", Map.of("content", "hi"));

        server.sendEvent(session.getSessionId(), event);

        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
        while (events.isEmpty() && System.nanoTime() < deadline) Thread.sleep(5);
        SessionEvent received = events.get(0);
        assertEquals("assistant.message", received.type);
        assertEquals("event-1", received.id);
        assertEquals("event-0", received.parentId);
        assertEquals("2026-11-25T10:00:05.000Z", received.timestamp);
        assertEquals("2026-11-25T10:00:01.000Z", received.occurredAt);
        assertEquals("sub-agent-1", received.agentId);
        assertEquals(Boolean.TRUE, received.ephemeral);
        assertEquals("hi", received.data.get("content"));
        assertNull(SessionEvent.fromMap(Map.of("type", "session.idle", "data", Map.of())).occurredAt);
    }

    @Test
    void sessionMetadataIsReadFromTheSessionMember() throws Exception {
        Map<String, Object> metadata = new HashMap<>();
        metadata.put("sessionId", "s-1");
        metadata.put("startTime", "2026-11-25T10:00:00.000Z");
        metadata.put("modifiedTime", "2026-11-25T11:00:00.000Z");
        metadata.put("summary", "Fix the build");
        metadata.put("isRemote", false);
        metadata.put("clientName", "java-sdk");
        server.respond("session.getMetadata", params -> "s-1".equals(params.get("sessionId")) ? Map.of("session", metadata) : Map.of());

        SessionMetadata found = client.getSessionMetadata("s-1");
        assertEquals("s-1", found.sessionId);
        assertEquals("2026-11-25T10:00:00.000Z", found.startTime);
        assertEquals("2026-11-25T11:00:00.000Z", found.modifiedTime);
        assertEquals("Fix the build", found.summary);
        assertEquals("java-sdk", found.clientName);
        assertNull(client.getSessionMetadata("missing"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void exitPlanModeRequestIsAnsweredByTheHandler() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().onExitPlanModeRequest(request -> {
            ExitPlanModeResponse response = new ExitPlanModeResponse(false);
            response.selectedAction = request.recommendedAction;
            response.feedback = "Plan: " + request.summary;
            return response;
        }));
        assertEquals(Boolean.TRUE, group(server.awaitRequest("session.create"), "interaction").get("requestExitPlanMode"));

        Map<String, Object> response = server.sendRequest("exitPlanMode.request", Map.of("sessionId", session.getSessionId(),
            "summary", "refactor", "actions", List.of("interactive", "autopilot"), "recommendedAction", "autopilot")).get(10, TimeUnit.SECONDS);

        assertEquals(Map.of("approved", false, "selectedAction", "autopilot", "feedback", "Plan: refactor"), response.get("result"));
    }

    @Test
    void sessionLevelRequestHeadersAreSentWithEachMessage() throws Exception {
        CopilotSession session = client.createSession(new SessionConfig().requestHeaders(Map.of("X-Team", "sdk", "X-Trace", "session")));

        session.send(new MessageOptions("hello").requestHeaders(Map.of("X-Trace", "message")));

        assertFalse(server.awaitRequest("session.create").containsKey("requestHeaders"));
        assertEquals(Map.of("X-Team", "sdk", "X-Trace", "message"), server.awaitRequest("session.send").get("requestHeaders"));
    }

    @Test
    void explicitCliPathWinsOverCopilotCliPathEnvironment() {
        String explicitPath = "copilot-explicit-missing-" + System.nanoTime();
        String envPath = "copilot-env-missing-" + System.nanoTime();
        Map<String, String> env = Map.of("COPILOT_CLI_PATH", envPath);

        Exception explicit = assertThrows(Exception.class,
            () -> new CopilotClient(new CopilotClientOptions().cliPath(explicitPath).env(env)).start());
        assertTrue(explicit.getMessage().contains(explicitPath), explicit.getMessage());

        Exception fallback = assertThrows(Exception.class, () -> new CopilotClient(new CopilotClientOptions().env(env)).start());
        assertTrue(fallback.getMessage().contains(envPath), fallback.getMessage());
    }

    @Test
    void sessionFsRequestsAreServedByTheProvider() throws Exception {
        client.forceStop();
        server.close();
        server = new FakeCliServer();
        InMemoryFs fs = new InMemoryFs();
        SessionFsConfig config = new SessionFsConfig();
        config.initialCwd = "/repo";
        config.sessionStatePath = "/state";
        config.conventions = "posix";
        config.provider = fs;
        client = new CopilotClient(new CopilotClientOptions().cliUrl(server.url()).sessionFs(config));
        client.start();
        assertEquals(Map.of("initialCwd", "/repo", "sessionStatePath", "/state", "conventions", "posix"),
            server.awaitRequest("sessionFs.setProvider"));
        CopilotSession session = client.createSession();
        String id = session.getSessionId();

        Map<String, Object> write = server.sendRequest("sessionFs.writeFile", Map.of("sessionId", id, "path", "/state/a.txt", "content", "data"))
            .get(10, TimeUnit.SECONDS);
        assertTrue(write.containsKey("result"));
        assertNull(write.get("result"));
        assertEquals(Map.of("content", "data"),
            server.sendRequest("sessionFs.readFile", Map.of("sessionId", id, "path", "/state/a.txt")).get(10, TimeUnit.SECONDS).get("result"));
        @SuppressWarnings("unchecked")
        Map<String, Object> missing = (Map<String, Object>) server.sendRequest("sessionFs.readFile",
            Map.of("sessionId", id, "path", "/state/missing.txt")).get(10, TimeUnit.SECONDS).get("result");
        assertEquals("", missing.get("content"));
        assertEquals("ENOENT", ((Map<?, ?>) missing.get("error")).get("code"));
        assertEquals(Map.of("exists", true),
            server.sendRequest("sessionFs.exists", Map.of("sessionId", id, "path", "/state/a.txt")).get(10, TimeUnit.SECONDS).get("result"));
        assertEquals(List.of(id), fs.sessions);
    }

    @Test
    void sessionFsWithoutAProviderFailsFast() throws Exception {
        client.forceStop();
        server.close();
        server = new FakeCliServer();
        SessionFsConfig config = new SessionFsConfig();
        config.initialCwd = "/repo";
        config.sessionStatePath = "/state";
        config.conventions = "posix";
        client = new CopilotClient(new CopilotClientOptions().cliUrl(server.url()).sessionFs(config));
        client.start();

        assertThrows(IllegalStateException.class, () -> client.createSession());
    }

    /** A minimal in-memory provider that records which sessions it served. */
    private static final class InMemoryFs implements SessionFsProvider {
        final Map<String, String> files = new HashMap<>();
        final List<String> sessions = new ArrayList<>();

        private void touch(String sessionId) {
            if (!sessions.contains(sessionId)) sessions.add(sessionId);
        }

        @Override public String readFile(String sessionId, String path) throws Exception {
            touch(sessionId);
            String content = files.get(path);
            if (content == null) throw new NoSuchFileException(path);
            return content;
        }
        @Override public void writeFile(String sessionId, String path, String content) { touch(sessionId); files.put(path, content); }
        @Override public void appendFile(String sessionId, String path, String content) { touch(sessionId); files.merge(path, content, String::concat); }
        @Override public boolean exists(String sessionId, String path) { touch(sessionId); return files.containsKey(path); }
        @Override public SessionFsFileInfo stat(String sessionId, String path) throws Exception { throw new NoSuchFileException(path); }
        @Override public void mkdir(String sessionId, String path, boolean recursive) { touch(sessionId); }
        @Override public List<String> readdir(String sessionId, String path) { return List.of(); }
        @Override public List<SessionFsFileInfo> readdirWithTypes(String sessionId, String path) { return List.of(); }
        @Override public void rm(String sessionId, String path, boolean recursive) { files.remove(path); }
        @Override public void rename(String sessionId, String oldPath, String newPath) { files.put(newPath, files.remove(oldPath)); }
    }
}
