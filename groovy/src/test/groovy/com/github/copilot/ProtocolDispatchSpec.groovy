/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot

import com.github.copilot.Types.*
import spock.lang.Specification

import java.util.concurrent.CompletableFuture
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

/**
 * SDK protocol 4 dispatch (session event broadcasts answered with session RPCs) and the v3.2.0
 * options, exercised end to end against {@link FakeCli}.
 */
class ProtocolDispatchSpec extends Specification {

    static final Map<String, Object> SCHEMA = [type: 'object', properties: [input: [type: 'string']], required: ['input']]

    FakeCli cli
    CopilotClient client

    def cleanup() {
        client?.forceStop()
        cli?.close()
    }

    private void connect(Closure responder = null) {
        cli = new FakeCli(responder)
        client = new CopilotClient(cliUrl: cli.url)
        client.start()
    }

    private static Map event(String type, Map data, Map envelope = [:]) {
        [type: type, id: UUID.randomUUID().toString(), timestamp: '2026-11-25T00:00:00Z', data: data] + envelope
    }

    private static Map toolRequested(String requestId, String toolName, Map args, Map extra = [:]) {
        event('external_tool.requested', [requestId: requestId, sessionId: 'session-1', toolCallId: "call-${requestId}".toString(),
                                          toolName : toolName, arguments: args] + extra)
    }

    // --- Custom tools (external_tool.requested) ---

    def 'external_tool.requested runs the handler and answers with session.tools.handlePendingToolCall'() {
        given:
        connect()
        def seen = new CompletableFuture<List>()
        def tool = new Tool('encrypt_string', 'Encrypts a string', SCHEMA, { args, ToolInvocation invocation ->
            seen.complete([args, invocation])
            args.input.toUpperCase()
        })
        client.createSession(tools: [tool, new Tool('declared_only', 'No handler', SCHEMA, null)])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'encrypt_string', [input: 'Hello']))
        def answer = cli.paramsOf('session.tools.handlePendingToolCall')
        def (args, ToolInvocation invocation) = seen.get(5, TimeUnit.SECONDS)

        then:
        cli.paramsOf('session.create').tools.definitions == [
            [name: 'encrypt_string', description: 'Encrypts a string', parameters: SCHEMA, hasHandler: true],
            [name: 'declared_only', description: 'No handler', parameters: SCHEMA, hasHandler: false]
        ]
        answer == [sessionId: 'session-1', requestId: 'req-1', result: 'HELLO']
        args == [input: 'Hello']
        invocation.requestId == 'req-1'
        invocation.toolCallId == 'call-req-1'
        invocation.toolName == 'encrypt_string'
        invocation.sessionId == 'session-1'
    }

    def 'a throwing tool handler answers with error'() {
        given:
        connect()
        client.createSession(tools: [new Tool('boom', 'Fails', SCHEMA, { args, inv -> throw new IllegalStateException('kaboom') })])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'boom', [input: 'x']))

        then:
        cli.paramsOf('session.tools.handlePendingToolCall') == [sessionId: 'session-1', requestId: 'req-1', error: 'kaboom']
    }

    def 'tool requests this client does not own are not answered'() {
        given:
        connect()
        def calls = new AtomicInteger()
        def echo = new Tool('echo', 'Echo', SCHEMA, { args, inv -> calls.incrementAndGet(); args.input })
        client.createSession(tools: [echo, new Tool('declared_only', 'No handler', SCHEMA, null)])

        when:
        cli.sendEvent('session-1', toolRequested('req-unknown', 'someone_elses_tool', [input: 'a']))
        cli.sendEvent('session-1', toolRequested('req-declared', 'declared_only', [input: 'b']))
        cli.sendEvent('session-1', toolRequested('req-other', 'echo', [input: 'c'], [hasHandler: false]))
        // Events are handled in order, so once this one is answered the others were dropped.
        cli.sendEvent('session-1', toolRequested('req-mine', 'echo', [input: 'd']))
        cli.await('session.tools.handlePendingToolCall')
        Thread.sleep(200)

        then:
        cli.requestsOf('session.tools.handlePendingToolCall')*.params*.requestId == ['req-mine']
        calls.get() == 1
    }

    def 'a duplicate tool request runs the handler once'() {
        given:
        connect()
        def calls = new AtomicInteger()
        def release = new CompletableFuture<Boolean>()
        def slow = new Tool('slow', 'Slow', SCHEMA, { args, inv -> calls.incrementAndGet(); release.get(5, TimeUnit.SECONDS); 'done' })
        def echo = new Tool('echo', 'Echo', SCHEMA, { args, inv -> args.input })
        client.createSession(tools: [slow, echo])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'slow', [input: 'a']))
        cli.sendEvent('session-1', toolRequested('req-1', 'slow', [input: 'a']))
        cli.sendEvent('session-1', toolRequested('req-2', 'echo', [input: 'b']))
        cli.await('session.tools.handlePendingToolCall')
        release.complete(true)
        cli.await('session.tools.handlePendingToolCall', 2)
        Thread.sleep(200)

        then:
        calls.get() == 1
        cli.requestsOf('session.tools.handlePendingToolCall')*.params*.requestId.sort() == ['req-1', 'req-2']
    }

    def 'a tool call completed elsewhere before it was answered is not answered'() {
        given:
        connect()
        def started = new CompletableFuture<Boolean>()
        def release = new CompletableFuture<Boolean>()
        def slow = new Tool('slow', 'Slow', SCHEMA, { args, inv ->
            started.complete(true)
            try { release.get(5, TimeUnit.SECONDS) } catch (InterruptedException ignored) {}
            'late result'
        })
        def echo = new Tool('echo', 'Echo', SCHEMA, { args, inv -> args.input })
        client.createSession(tools: [slow, echo])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'slow', [input: 'a']))
        started.get(5, TimeUnit.SECONDS)
        cli.sendEvent('session-1', event('external_tool.completed', [requestId: 'req-1']))
        cli.sendEvent('session-1', toolRequested('req-2', 'echo', [input: 'b']))
        cli.await('session.tools.handlePendingToolCall')
        release.complete(true)
        Thread.sleep(300)

        then:
        cli.requestsOf('session.tools.handlePendingToolCall')*.params*.requestId == ['req-2']
    }

    def 'external_tool.completed racing the answer and a success false reply do not break the answer'() {
        given: 'a runtime that announces completion before it answers, and answers success false for req-2'
        connect { FakeCli fake, String method, Map params ->
            if (method != 'session.tools.handlePendingToolCall') return null
            fake.sendEvent('session-1', event('external_tool.completed', [requestId: params.requestId]))
            [result: [success: params.requestId != 'req-2']]
        }
        client.createSession(tools: [new Tool('echo', 'Echo', SCHEMA, { args, inv -> args.input })])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'echo', [input: 'first']))
        cli.sendEvent('session-1', toolRequested('req-2', 'echo', [input: 'second']))
        def answers = cli.answersByRequest('session.tools.handlePendingToolCall', 2)
        Thread.sleep(200)
        cli.sendEvent('session-1', toolRequested('req-3', 'echo', [input: 'third']))

        then:
        answers['req-1'].result == 'first'
        answers['req-2'].result == 'second'
        cli.await('session.tools.handlePendingToolCall', 3).size() == 3
    }

    // --- Tool progress (session.tools.reportProgress) ---

    def 'tool progress is best-effort and ends with the call'() {
        given: 'a runtime without session.tools.reportProgress'
        connect { FakeCli fake, String method, Map params ->
            method == 'session.tools.reportProgress' ? [error: [code: -32601, message: 'Unhandled method session.tools.reportProgress']] : null
        }
        def kept = new CompletableFuture<ToolInvocation>()
        client.createSession(tools: [new Tool('encrypt_string', 'Encrypts a string', SCHEMA, { args, ToolInvocation inv ->
            kept.complete(inv)
            inv.reportProgress('encrypting')
            args.input.toUpperCase()
        })])

        when:
        cli.sendEvent('session-1', toolRequested('req-1', 'encrypt_string', [input: 'Hello']))
        def progress = cli.paramsOf('session.tools.reportProgress')
        def answer = cli.paramsOf('session.tools.handlePendingToolCall')
        kept.get(1, TimeUnit.SECONDS).reportProgress('too late')
        Thread.sleep(200)

        then:
        progress == [sessionId: 'session-1', requestId: 'req-1', message: 'encrypting']
        answer.result == 'HELLO'
        cli.requestsOf('session.tools.reportProgress').size() == 1
    }

    // --- Permissions (permission.requested) ---

    def 'permission requests are answered with protocol 4 decisions'() {
        given:
        connect()
        def requests = new CopyOnWriteArrayList<PermissionRequest>()
        def results = [
            'tc-approved': new PermissionRequestResult('approved'),
            'tc-denied'  : new PermissionRequestResult(kind: 'denied-interactively-by-user', feedback: 'not now'),
            'tc-rules'   : [kind: 'denied-by-rules', rules: [[kind: 'shell']]],
            'tc-session' : [kind: 'approve-for-session', approval: [kind: 'custom-tool', toolName: 'encrypt_string'],
                            decisionContext: [source: 'policy']],
            'tc-no'      : new PermissionRequestResult(PermissionResultKind.NO_RESULT),
        ]
        client.createSession(onPermissionRequest: { PermissionRequest request, String sessionId ->
            requests << request
            if (request.toolCallId == 'tc-throws') throw new IllegalStateException('handler failed')
            results[request.toolCallId]
        })
        def permission = { String requestId, String toolCallId, Map extra = [:] ->
            event('permission.requested', [requestId        : requestId,
                                           permissionRequest: [kind: 'custom-tool', toolCallId: toolCallId, toolName: 'encrypt_string'],
                                           promptRequest    : [kind: 'custom-tool', toolCallId: toolCallId],
                                           agentMode        : 'interactive'] + extra)
        }

        when:
        [['p1', 'tc-approved'], ['p2', 'tc-denied'], ['p3', 'tc-rules'], ['p4', 'tc-session'], ['p5', 'tc-throws'], ['p6', 'tc-no']].each {
            cli.sendEvent('session-1', permission(it[0], it[1]))
        }
        cli.sendEvent('session-1', permission('p7', 'tc-approved', [resolvedByHook: true]))
        def answers = cli.answersByRequest('session.permissions.handlePendingPermissionRequest', 5)
        Thread.sleep(300)

        then: 'the create payload asks the runtime for permission requests'
        cli.paramsOf('session.create').permissions == [request: true]

        and: 'legacy kinds are mapped and other decisions keep their wire fields'
        answers['p1'] == [sessionId: 'session-1', requestId: 'p1', result: [kind: 'approve-once']]
        answers['p2'].result == [kind: 'reject', feedback: 'not now']
        answers['p3'].result == [kind: 'reject']
        answers['p4'].result == [kind: 'approve-for-session', approval: [kind: 'custom-tool', toolName: 'encrypt_string']]
        answers['p4'].decisionContext == [source: 'policy']
        answers['p5'].result == [kind: 'user-not-available']

        and: 'no-result and requests resolved by a hook are not answered'
        cli.requestsOf('session.permissions.handlePendingPermissionRequest')*.params*.requestId.toSet() == ['p1', 'p2', 'p3', 'p4', 'p5'] as Set

        and: 'the handler receives the request ID and the optional fields'
        def first = requests.find { it.requestId == 'p1' }
        first.kind == 'custom-tool'
        first.promptRequest == [kind: 'custom-tool', toolCallId: 'tc-approved']
        first.agentMode == 'interactive'
    }

    def 'permission events are ignored without a handler'() {
        given:
        connect()
        client.createSession(tools: [new Tool('echo', 'Echo', SCHEMA, { args, inv -> args.input })])

        when:
        cli.sendEvent('session-1', event('permission.requested', [requestId: 'p1', permissionRequest: [kind: 'read']]))
        cli.sendEvent('session-1', toolRequested('req-1', 'echo', [input: 'x']))
        cli.await('session.tools.handlePendingToolCall')
        Thread.sleep(200)

        then:
        cli.paramsOf('session.create').permissions == null
        cli.requestsOf('session.permissions.handlePendingPermissionRequest').isEmpty()
    }

    // --- Elicitation, slash commands, MCP OAuth ---

    def 'elicitation requests are answered'() {
        given:
        connect()
        def contexts = new CopyOnWriteArrayList<ElicitationContext>()
        client.createSession(onElicitationRequest: { ElicitationContext context ->
            contexts << context
            if (context.message == 'fail') throw new IllegalStateException('no UI')
            new ElicitationResult('accept', [name: 'Mona'])
        })

        when:
        cli.sendEvent('session-1', event('elicitation.requested', [requestId: 'e1', message: 'Your name?', mode: 'form',
                                                                   requestedSchema: [type: 'object'], _meta: [k: 1]]))
        cli.sendEvent('session-1', event('elicitation.requested', [requestId: 'e2', message: 'fail']))
        def answers = cli.answersByRequest('session.ui.handlePendingElicitation', 2)

        then:
        cli.paramsOf('session.create').interaction.requestElicitation == true
        answers['e1'] == [sessionId: 'session-1', requestId: 'e1', result: [action: 'accept', content: [name: 'Mona']]]
        answers['e2'].result == [action: 'cancel']
        with(contexts.find { it.requestId == 'e1' }) {
            sessionId == 'session-1'
            message == 'Your name?'
            mode == 'form'
            requestedSchema == [type: 'object']
            meta == [k: 1]
        }
    }

    def 'command.execute events are answered'() {
        given:
        connect()
        def seen = new CompletableFuture<CommandContext>()
        client.createSession(commands: [
            new CommandDefinition('deploy', 'Deploy the app', { CommandContext context -> seen.complete(context) }),
            new CommandDefinition('fail', null, { CommandContext context -> throw new IllegalStateException('deploy failed') })
        ])

        when:
        [['c1', 'deploy'], ['c2', 'fail'], ['c3', 'unknown']].each {
            cli.sendEvent('session-1', event('command.execute', [requestId: it[0], commandName: it[1], command: "/${it[1]} prod".toString(), args: 'prod']))
        }
        def answers = cli.answersByRequest('session.commands.handlePendingCommand', 3)
        def context = seen.get(1, TimeUnit.SECONDS)

        then:
        cli.paramsOf('session.create').interaction.commands == [[name: 'deploy', description: 'Deploy the app'], [name: 'fail', description: '']]
        answers['c1'] == [sessionId: 'session-1', requestId: 'c1']
        answers['c2'].error == 'deploy failed'
        answers['c3'].error == 'Unknown command: unknown'
        context.command == '/deploy prod'
        context.args == 'prod'
        context.sessionId == 'session-1'
    }

    def 'mcp.oauth_required events are answered and interest is registered'() {
        given:
        connect()
        client.createSession(onMcpAuthRequest: { Map request, String sessionId ->
            request.serverName == 'github' ? [accessToken: 'tok', tokenType: 'Bearer', expiresIn: 3600] : null
        })

        when:
        cli.sendEvent('session-1', event('mcp.oauth_required', [requestId: 'o1', serverName: 'github', serverUrl: 'https://x', reason: 'initial']))
        cli.sendEvent('session-1', event('mcp.oauth_required', [requestId: 'o2', serverName: 'other', serverUrl: 'https://y', reason: 'initial']))
        def answers = cli.answersByRequest('session.mcp.oauth.handlePendingRequest', 2)

        then:
        cli.paramsOf('session.eventLog.registerInterest') == [sessionId: 'session-1', eventType: 'mcp.oauth_required']
        answers['o1'].result == [kind: 'token', accessToken: 'tok', tokenType: 'Bearer', expiresIn: 3600]
        answers['o2'].result == [kind: 'cancelled']
    }

    // --- v3.2.0 session options ---

    def 'extensionSources and extensionPaths are root keys sent only when supplied'() {
        given:
        connect()

        when:
        client.createSession(sessionId: 'a', extensionSources: new ExtensionSources(plugins: false), extensionPaths: [])
        client.createSession(sessionId: 'b')
        client.resumeSession('a', extensionPaths: ['./ext/extension.mjs'], extensionSources: [user: true, project: null])
        def creates = cli.await('session.create', 2)*.params
        def resumed = cli.paramsOf('session.resume')

        then:
        creates[0].extensionSources == [plugins: false]
        creates[0].extensionPaths == []
        !creates[1].containsKey('extensionSources')
        !creates[1].containsKey('extensionPaths')
        resumed.extensionPaths == ['./ext/extension.mjs']
        resumed.extensionSources == [user: true]
    }

    def 'MCP servers carry deferTools only when set'() {
        given:
        connect()

        when:
        client.createSession(mcpServers: [
            local : new MCPServerConfig(command: 'node', args: ['server.js'], tools: ['*'], deferTools: McpDeferTools.NEVER),
            remote: [type: 'http', url: 'https://mcp.example', tools: ['*'], deferTools: 'auto'],
            plain : new MCPServerConfig(command: 'node', args: ['plain.js'], tools: ['*'])
        ])
        def servers = cli.paramsOf('session.create').mcp.servers

        then:
        servers.local == [tools: ['*'], command: 'node', args: ['server.js'], deferTools: 'never']
        servers.remote.deferTools == 'auto'
        servers.plain == [tools: ['*'], command: 'node', args: ['plain.js']]
    }

    def 'the host policy pre-check is configured when supported and routed to its closure'() {
        given:
        connect { FakeCli fake, String method, Map params ->
            method == 'session.permissions.getCapabilities' ? [result: [assistedApproval: true, bypassPermissions: true, hostPolicyPreCheck: true]] : null
        }
        def seen = new CompletableFuture<HostPolicyPreCheckRequest>()
        client.createSession(hostPolicyPreCheck: new HostPolicyPreCheckOptions(policyRevision: 7, onRequest: { HostPolicyPreCheckRequest request ->
            seen.complete(request)
            new HostPolicyPreCheckResult(HostPolicyPreCheckDecision.APPROVE, 7)
        }))

        when:
        def response = cli.request('hostPolicy.preCheck', [sessionId        : 'session-1', requestId: 'hp-1', policyRevision: 7,
                                                           permissionRequest: [kind: 'read', path: 'a.txt'], promptRequest: [kind: 'read'],
                                                           agentMode        : 'autopilot'])
        def request = seen.get(1, TimeUnit.SECONDS)

        then:
        cli.paramsOf('session.permissions.getCapabilities') == [sessionId: 'session-1']
        cli.paramsOf('session.permissions.configure') == [sessionId: 'session-1', hostPolicyPreCheck: [enabled: true, policyRevision: 7]]
        !cli.paramsOf('session.create').toString().contains('ostPolicy')
        response.result == [decision: 'approve', policyRevision: 7]
        request.requestId == 'hp-1'
        request.permissionRequest == [kind: 'read', path: 'a.txt']
        request.agentMode == 'autopilot'
        request.policyRevision == 7L
    }

    def 'the host policy pre-check is not configured without the capability'() {
        given:
        connect { FakeCli fake, String method, Map params ->
            method == 'session.permissions.getCapabilities' ? [result: [assistedApproval: true, bypassPermissions: true]] : null
        }

        when:
        client.createSession(hostPolicyPreCheck: [policyRevision: 1, onRequest: { request -> 'defer' }])
        cli.await('session.permissions.getCapabilities')
        Thread.sleep(100)

        then:
        cli.requestsOf('session.permissions.configure').isEmpty()
    }

    def 'an in-flight host policy pre-check is cancelled when the session disconnects'() {
        given:
        connect { FakeCli fake, String method, Map params ->
            method == 'session.permissions.getCapabilities' ? [result: [assistedApproval: true, bypassPermissions: true, hostPolicyPreCheck: true]] : null
        }
        def started = new CompletableFuture<Boolean>()
        def session = client.createSession(hostPolicyPreCheck: [policyRevision: 1, onRequest: { request ->
            started.complete(true)
            Thread.sleep(30_000)
            'approve'
        }])

        when:
        def response = CompletableFuture.supplyAsync {
            cli.request('hostPolicy.preCheck', [sessionId: 'session-1', requestId: 'hp-1', policyRevision: 1,
                                                permissionRequest: [:], promptRequest: [:]], 20_000)
        }
        started.get(5, TimeUnit.SECONDS)
        session.destroy()
        def answer = response.get(10, TimeUnit.SECONDS)

        then:
        answer.error.code == -32603
        answer.error.message.contains('cancelled')
    }

    def 'a host policy pre-check without an owner is an invalid request'() {
        given:
        connect()
        client.createSession()

        when:
        def responses = ['session-1', 'unknown-session'].collect { String id ->
            cli.request('hostPolicy.preCheck', [sessionId: id, requestId: 'hp', policyRevision: 1, permissionRequest: [:], promptRequest: [:]])
        }

        then:
        responses*.error*.code == [-32600, -32600]
        responses*.error*.message == ['Host policy pre-check owner is unavailable'] * 2
        cli.requestsOf('session.permissions.getCapabilities').isEmpty()
    }

    // --- Server-scoped v3.2.0 RPCs and the event envelope ---

    def 'commands.list and contextBoard.getConsolidationPrompt'() {
        given:
        connect { FakeCli fake, String method, Map params ->
            switch (method) {
                case 'commands.list': return [result: [commands: [[name: 'help', description: 'Help', kind: 'runtime', allowDuringAgentExecution: true]]]]
                case 'contextBoard.getConsolidationPrompt': return [result: [prompt: 'Consolidate the board.']]
                default: return null
            }
        }

        when:
        def catalog = client.listCommands(includeUnavailable: true)
        client.listCommands()
        def prompt = client.contextBoardConsolidationPrompt

        then:
        catalog.commands*.name == ['help']
        cli.requestsOf('commands.list')*.params == [[includeUnavailable: true], [:]]
        prompt == 'Consolidate the board.'
        cli.paramsOf('contextBoard.getConsolidationPrompt') == [:]
    }

    def 'session events keep their envelope including occurredAt'() {
        given:
        connect()
        def session = client.createSession()
        def events = new CopyOnWriteArrayList<SessionEvent>()
        session.on { SessionEvent e -> events << e }

        when:
        cli.sendEvent('session-1', event('assistant.message', [content: 'copied'], [occurredAt: '2026-11-24T10:00:00Z', parentId: 'p0', agentId: 'sub-1']))
        cli.sendEvent('session-1', event('tool.execution_progress', [toolCallId: 'call-1', progressMessage: 'encrypting'], [ephemeral: true]))
        long deadline = System.currentTimeMillis() + 5000
        while (events.size() < 2 && System.currentTimeMillis() < deadline) Thread.sleep(10)

        then:
        events[0].occurredAt == '2026-11-24T10:00:00Z'
        events[0].parentId == 'p0'
        events[0].agentId == 'sub-1'
        events[0].timestamp == '2026-11-25T00:00:00Z'
        events[1].occurredAt == null
        events[1].ephemeral == true
        ToolExecutionProgressData.fromEvent(events[1]).progressMessage == 'encrypting'
        ToolExecutionProgressData.fromEvent(events[1]).toolCallId == 'call-1'
    }
}
