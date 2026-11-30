/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot.conformance;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.github.copilot.CopilotClient;
import com.github.copilot.CopilotClientOptions;
import com.github.copilot.CopilotSession;
import com.github.copilot.DefineTool;
import com.github.copilot.MessageOptions;
import com.github.copilot.SessionConfig;
import com.github.copilot.Types.PermissionRequestResult;
import com.github.copilot.Types.ToolResultObject;
import com.github.copilot.Types.UserInputResponse;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Protocol conformance client for the Java SDK: runs one scenario of
 * {@code test/conformance/README.md} against the real Copilot CLI using only the SDK's public API
 * and prints a single {@code CONFORMANCE_RESULT <json>} line.
 *
 * <p>Inputs: {@code CONFORMANCE_SCENARIO}, {@code CONFORMANCE_WORK_DIR} and
 * {@code COPILOT_CLI_PATH} (the SDK spawns that CLI over stdio when no explicit {@code cliPath}
 * is set; the CLI inherits this process's environment).
 */
public final class ConformanceClient {
    private static final String MODEL = "claude-sonnet-4.5";
    private static final String TOOL_NAME = "encrypt_string";
    private static final String TOOL_DESCRIPTION = "Encrypts a string";
    private static final String TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello";
    private static final String TOOL_RESULT = "HELLO";
    private static final String PROGRESS_MESSAGE = "encrypting";
    private static final String ASK_USER_PROMPT =
        "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.";
    private static final String ASK_USER_ANSWER = "Option A";
    private static final List<String> SCENARIOS = List.of("tools", "permission-reject", "tool-progress", "ask-user");
    private static final ObjectMapper MAPPER = new ObjectMapper();

    private final String scenario;
    private final List<Object> toolCalls = Collections.synchronizedList(new ArrayList<>());
    private final List<Object> permissionRequests = Collections.synchronizedList(new ArrayList<>());
    private final List<Object> progressMessages = Collections.synchronizedList(new ArrayList<>());
    private final List<Object> userInputRequests = Collections.synchronizedList(new ArrayList<>());
    private volatile String finalMessage = "";
    private volatile String error;

    private ConformanceClient(String scenario) {
        this.scenario = scenario;
    }

    public static void main(String[] args) {
        String scenario = System.getenv().getOrDefault("CONFORMANCE_SCENARIO", "");
        ConformanceClient client = new ConformanceClient(scenario);
        if (!SCENARIOS.contains(scenario)) {
            client.error = "unknown scenario '" + scenario + "'; expected one of " + String.join(", ", SCENARIOS);
        } else {
            try {
                client.run();
            } catch (Throwable t) {
                t.printStackTrace();
                if (client.error == null) client.error = t.getClass().getSimpleName() + ": " + t.getMessage();
            }
        }
        System.out.println("CONFORMANCE_RESULT " + client.resultJson());
        System.out.flush();
        System.exit(0);
    }

    private void run() throws Exception {
        String workDir = System.getenv("CONFORMANCE_WORK_DIR");
        // Stop waiting before the runner's hard limit so a hang is reported instead of killed.
        long waitSeconds = Math.max(10, Long.parseLong(System.getenv().getOrDefault("CONFORMANCE_TIMEOUT_SECONDS", "180")) - 20);

        // No cliPath: the SDK falls back to COPILOT_CLI_PATH, spawns it over stdio, and the CLI
        // inherits this process's environment (the runner's proxy settings and fake token).
        CopilotClient client = new CopilotClient(new CopilotClientOptions().cwd(workDir));
        try {
            client.start();
            SessionConfig config = new SessionConfig()
                .model(MODEL)
                .workingDirectory(workDir)
                .onPermissionRequest((request, sessionId) -> {
                    permissionRequests.add(Map.of("kind", String.valueOf(request.kind)));
                    return "permission-reject".equals(scenario)
                        ? PermissionRequestResult.reject()
                        : PermissionRequestResult.approveOnce();
                });
            if ("ask-user".equals(scenario)) {
                config.onUserInputRequest((request, sessionId) -> {
                    userInputRequests.add(Map.of("question", String.valueOf(request.question)));
                    return new UserInputResponse(ASK_USER_ANSWER, false);
                });
            } else {
                config.tools(List.of(DefineTool.create(TOOL_NAME)
                    .description(TOOL_DESCRIPTION)
                    .parameters(toolParameters())
                    .handler((arguments, invocation) -> {
                        Object parsed = arguments instanceof String ? MAPPER.readValue((String) arguments, Map.class) : arguments;
                        toolCalls.add(Map.of("name", invocation.toolName, "arguments", parsed));
                        if ("tool-progress".equals(scenario)) {
                            // Best-effort by contract: never throws, even when the runtime lacks the method.
                            invocation.reportProgress(PROGRESS_MESSAGE);
                        }
                        return new ToolResultObject(TOOL_RESULT, "success", null);
                    })
                    .build()));
            }

            CopilotSession session = client.createSession(config);
            CountDownLatch idle = new CountDownLatch(1);
            AtomicBoolean sent = new AtomicBoolean();
            session.on(event -> {
                if (event.agentId != null) return; // sub-agent events never end the main turn
                Map<String, Object> data = event.data;
                switch (event.type) {
                    case "assistant.message":
                        Object content = data.get("content");
                        finalMessage = content instanceof String ? (String) content : "";
                        break;
                    case "tool.execution_progress":
                        progressMessages.add(String.valueOf(data.get("progressMessage")));
                        break;
                    case "session.error":
                        if (error == null) error = "session.error: " + data.get("message");
                        break;
                    case "session.idle":
                        if (sent.get()) idle.countDown();
                        break;
                    default:
                        break;
                }
            });

            sent.set(true);
            session.send(new MessageOptions("ask-user".equals(scenario) ? ASK_USER_PROMPT : TOOL_PROMPT));
            if (!idle.await(waitSeconds, TimeUnit.SECONDS) && error == null) {
                error = "timed out after " + waitSeconds + "s waiting for session.idle";
            }
            session.destroy();
        } finally {
            try {
                client.stop();
            } catch (RuntimeException e) {
                client.forceStop();
            }
        }
    }

    private static Map<String, Object> toolParameters() {
        Map<String, Object> input = new LinkedHashMap<>();
        input.put("type", "string");
        input.put("description", "String to encrypt");
        Map<String, Object> parameters = new LinkedHashMap<>();
        parameters.put("type", "object");
        parameters.put("properties", Map.of("input", input));
        parameters.put("required", List.of("input"));
        return parameters;
    }

    private String resultJson() {
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("scenario", scenario);
        synchronized (toolCalls) { result.put("toolCalls", new ArrayList<>(toolCalls)); }
        synchronized (permissionRequests) { result.put("permissionRequests", new ArrayList<>(permissionRequests)); }
        synchronized (progressMessages) { result.put("progressMessages", new ArrayList<>(progressMessages)); }
        synchronized (userInputRequests) { result.put("userInputRequests", new ArrayList<>(userInputRequests)); }
        result.put("finalMessage", finalMessage);
        result.put("error", error);
        try {
            return MAPPER.writeValueAsString(result);
        } catch (Exception e) {
            return "{\"scenario\":\"" + scenario + "\",\"toolCalls\":[],\"permissionRequests\":[],\"progressMessages\":[],"
                + "\"userInputRequests\":[],\"finalMessage\":\"\",\"error\":\"could not encode the result\"}";
        }
    }
}
