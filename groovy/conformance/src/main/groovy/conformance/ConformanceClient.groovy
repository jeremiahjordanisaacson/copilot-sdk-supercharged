/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package conformance

import com.github.copilot.CopilotClient
import com.github.copilot.CopilotSession
import com.github.copilot.DefineTool
import com.github.copilot.Types.PermissionRequest
import com.github.copilot.Types.PermissionRequestResult
import com.github.copilot.Types.PermissionResultKind
import com.github.copilot.Types.SessionEvent
import com.github.copilot.Types.Tool
import com.github.copilot.Types.ToolExecutionProgressData
import com.github.copilot.Types.ToolInvocation
import com.github.copilot.Types.UserInputRequest
import com.github.copilot.Types.UserInputResponse
import groovy.json.JsonOutput

import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit

/**
 * Conformance client for the Groovy SDK. Implements the scenarios of
 * {@code test/conformance/README.md} with the SDK's public API only, so it also shows how to use
 * custom tools, tool progress, permissions, and user input. It runs the scenario named by
 * {@code CONFORMANCE_SCENARIO} against the CLI at {@code COPILOT_CLI_PATH} and prints one
 * {@code CONFORMANCE_RESULT} line.
 */
class ConformanceClient {
    static final List<String> SCENARIOS = ['tools', 'permission-reject', 'tool-progress', 'ask-user']
    static final String TOOL_PROMPT = 'Use encrypt_string to encrypt this string: Hello'
    static final String ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. " +
        'Wait for my response before continuing.'
    static final Map<String, Object> ENCRYPT_PARAMETERS = [
        type      : 'object',
        properties: [input: [type: 'string', description: 'String to encrypt']],
        required  : ['input']
    ]

    final String scenario
    final List<Map<String, Object>> toolCalls = new CopyOnWriteArrayList<>()
    final List<Map<String, Object>> permissionRequests = new CopyOnWriteArrayList<>()
    final List<String> progressMessages = new CopyOnWriteArrayList<>()
    final List<Map<String, Object>> userInputRequests = new CopyOnWriteArrayList<>()
    volatile String finalMessage = ''
    volatile String error

    ConformanceClient(String scenario) {
        this.scenario = scenario
    }

    static void main(String[] args) {
        ConformanceClient conformance = new ConformanceClient(System.getenv('CONFORMANCE_SCENARIO') ?: '')
        if (!(conformance.scenario in SCENARIOS)) {
            conformance.error = "unknown scenario '${conformance.scenario}'; expected one of ${SCENARIOS.join(', ')}".toString()
        } else {
            try {
                conformance.run()
            } catch (Throwable t) {
                t.printStackTrace()
                if (conformance.error == null) conformance.error = "${t.class.name}: ${t.message}".toString()
            }
        }
        println "CONFORMANCE_RESULT ${JsonOutput.toJson(conformance.result())}"
        System.out.flush()
        System.exit(0)
    }

    Map<String, Object> result() {
        [scenario          : scenario,
         toolCalls         : toolCalls,
         permissionRequests: permissionRequests,
         progressMessages  : progressMessages,
         userInputRequests : userInputRequests,
         finalMessage      : finalMessage,
         error             : error] as Map<String, Object>
    }

    void run() {
        String workDir = System.getenv('CONFORMANCE_WORK_DIR')
        double limitSeconds = (System.getenv('CONFORMANCE_TIMEOUT_SECONDS') ?: '180') as double
        long waitMillis = (long) (Math.max(10d, limitSeconds - 20d) * 1000)

        // Spawns the CLI over stdio with the inherited environment; no token is configured.
        CopilotClient client = new CopilotClient(cliPath: System.getenv('COPILOT_CLI_PATH'), cwd: workDir)
        client.start()
        try {
            Map<String, Object> options = [
                model              : 'claude-sonnet-4.5',
                workingDirectory   : workDir,
                onPermissionRequest: { PermissionRequest request, String sessionId ->
                    permissionRequests << ([kind: request.kind] as Map<String, Object>)
                    new PermissionRequestResult(scenario == 'permission-reject'
                        ? PermissionResultKind.REJECT
                        : PermissionResultKind.APPROVE_ONCE)
                }
            ] as Map<String, Object>
            if (scenario == 'ask-user') {
                options.onUserInputRequest = { UserInputRequest request, String sessionId ->
                    userInputRequests << ([question: request.question] as Map<String, Object>)
                    new UserInputResponse('Option A', false)
                }
            } else {
                options.tools = [encryptTool()]
            }
            CopilotSession session = client.createSession(options)

            CountDownLatch idle = new CountDownLatch(1)
            boolean[] sent = [false] as boolean[]
            session.on { SessionEvent event ->
                // Sub-agent events never end the main turn.
                if (event.agentId) return
                switch (event.type) {
                    case 'assistant.message':
                        finalMessage = (event.data?.content ?: '') as String
                        break
                    case ToolExecutionProgressData.EVENT_TYPE:
                        progressMessages << ToolExecutionProgressData.fromEvent(event).progressMessage
                        break
                    case 'session.error':
                        if (error == null) error = "session.error: ${event.data?.message}".toString()
                        break
                    case 'session.idle':
                        if (sent[0]) idle.countDown()
                        break
                }
            }
            sent[0] = true
            session.send(scenario == 'ask-user' ? ASK_USER_PROMPT : TOOL_PROMPT)
            if (!idle.await(waitMillis, TimeUnit.MILLISECONDS) && error == null) {
                error = "timed out after ${waitMillis.intdiv(1000)}s waiting for session.idle".toString()
            }
            session.destroy()
        } finally {
            client.stop()
        }
    }

    private Tool encryptTool() {
        DefineTool.create('encrypt_string')
            .description('Encrypts a string')
            .parameters(ENCRYPT_PARAMETERS)
            .handler { Object args, ToolInvocation invocation ->
                toolCalls << ([name: invocation.toolName, arguments: args] as Map<String, Object>)
                if (scenario == 'tool-progress') {
                    // Best-effort: never throws, also on runtimes without the method.
                    invocation.reportProgress('encrypting')
                }
                ((args as Map).input as String).toUpperCase()
            }
            .build()
    }
}
