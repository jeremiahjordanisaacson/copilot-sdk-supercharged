// Copyright (c) Microsoft Corporation. All rights reserved.

/// Unit tests for SDK protocol 4 dispatch and the v3.2 features, driven
/// through the public API against a fake CLI (no Copilot CLI needed).

import 'dart:async';

import 'package:copilot_sdk_supercharged/copilot_sdk_supercharged.dart';
import 'package:test/test.dart';

import 'fake_cli.dart';

const _schema = {
  'type': 'object',
  'properties': {
    'input': {'type': 'string', 'description': 'String to encrypt'},
  },
  'required': ['input'],
};

void main() {
  late FakeCli cli;
  late CopilotClient client;

  setUp(() async {
    cli = await FakeCli.start();
    client = CopilotClient(CopilotClientOptions(cliUrl: cli.cliUrl));
    await client.start();
  });

  tearDown(() async {
    await client.forceStop();
    await cli.close();
  });

  Tool encryptTool(ToolHandler handler) => defineTool(
        'encrypt_string',
        description: 'Encrypts a string',
        parameters: _schema,
        handler: handler,
      );

  void requestTool(String sessionId, String requestId,
      {String toolName = 'encrypt_string', Map<String, dynamic>? extra}) {
    cli.sendEvent(sessionId, 'external_tool.requested', {
      'requestId': requestId,
      'sessionId': sessionId,
      'toolCallId': 'call-$requestId',
      'toolName': toolName,
      'arguments': {'input': 'Hello'},
      ...?extra,
    });
  }

  group('custom tools (external_tool.requested)', () {
    test('create payload declares tools with hasHandler and permissions.request',
        () async {
      await client.createSession(SessionConfig(
        tools: [encryptTool((args, inv) async => 'x')],
        onPermissionRequest: (req, ctx) async =>
            const PermissionRequestResult(kind: PermissionResultKind.approveOnce),
      ));
      final create = await cli.waitFor('session.create');
      expect(create['tools'], {
        'definitions': [
          {
            'name': 'encrypt_string',
            'description': 'Encrypts a string',
            'parameters': _schema,
            'hasHandler': true,
          }
        ],
      });
      expect(create['permissions'], {'request': true});
      expect(create['sessionId'], isA<String>());
      expect(create.containsKey('extensionSources'), isFalse);
      expect(create.containsKey('extensionPaths'), isFalse);
      expect(create.containsKey('hostPolicyPreCheck'), isFalse);
    });

    test('runs the handler and answers session.tools.handlePendingToolCall',
        () async {
      ToolInvocation? seen;
      final session = await client.createSession(SessionConfig(
        tools: [
          encryptTool((args, inv) async {
            seen = inv;
            return ((args as Map)['input'] as String).toUpperCase();
          }),
        ],
      ));
      requestTool(session.sessionId, 'r1');
      final answer = await cli.waitFor('session.tools.handlePendingToolCall');
      expect(answer, {
        'sessionId': session.sessionId,
        'requestId': 'r1',
        'result': 'HELLO',
      });
      expect(seen!.toolCallId, 'call-r1');
      expect(seen!.requestId, 'r1');
      expect(seen!.toolName, 'encrypt_string');
      expect(seen!.arguments, {'input': 'Hello'});
    });

    test('a throwing handler answers with error', () async {
      final session = await client.createSession(SessionConfig(
        tools: [encryptTool((args, inv) async => throw StateError('boom'))],
      ));
      requestTool(session.sessionId, 'r1');
      final answer = await cli.waitFor('session.tools.handlePendingToolCall');
      expect(answer['requestId'], 'r1');
      expect(answer.containsKey('result'), isFalse);
      expect(answer['error'], contains('boom'));
    });

    test('ignores tools it does not own, hasHandler false and duplicates',
        () async {
      var calls = 0;
      final release = Completer<void>();
      final session = await client.createSession(SessionConfig(
        tools: [
          encryptTool((args, inv) async {
            calls++;
            if (inv.requestId == 'slow') await release.future;
            return 'ok';
          }),
        ],
      ));
      requestTool(session.sessionId, 'other', toolName: 'not_mine');
      requestTool(session.sessionId, 'flag', extra: {'hasHandler': false});
      requestTool(session.sessionId, 'slow');
      requestTool(session.sessionId, 'slow');
      requestTool(session.sessionId, 'r1');
      await cli.waitFor('session.tools.handlePendingToolCall');
      release.complete();
      await cli.waitFor('session.tools.handlePendingToolCall', count: 2);
      await client.ping();
      expect(
        cli.requests('session.tools.handlePendingToolCall').map((a) => a['requestId']),
        ['r1', 'slow'],
      );
      expect(calls, 2);
    });

    test('external_tool.completed before the answer response keeps the answer',
        () async {
      final session = await client.createSession(SessionConfig(
        tools: [encryptTool((args, inv) async => 'HELLO')],
      ));
      cli.responders['session.tools.handlePendingToolCall'] = (p) {
        cli.sendEvent(session.sessionId, 'external_tool.completed',
            {'requestId': p['requestId']});
        return {'success': true};
      };
      requestTool(session.sessionId, 'r1');
      await cli.waitFor('session.tools.handlePendingToolCall');
      requestTool(session.sessionId, 'r2');
      await cli.waitFor('session.tools.handlePendingToolCall', count: 2);
      await client.ping();
      final answers = cli.requests('session.tools.handlePendingToolCall');
      expect(answers.map((a) => a['requestId']), ['r1', 'r2']);
      expect(answers.every((a) => a['result'] == 'HELLO'), isTrue);
    });

    test('external_tool.completed while the handler runs drops the answer',
        () async {
      final release = Completer<void>();
      final session = await client.createSession(SessionConfig(
        tools: [
          encryptTool((args, inv) async {
            if (inv.requestId == 'gone') await release.future;
            return 'ok';
          }),
        ],
      ));
      requestTool(session.sessionId, 'gone');
      cli.sendEvent(
          session.sessionId, 'external_tool.completed', {'requestId': 'gone'});
      await client.ping();
      release.complete();
      requestTool(session.sessionId, 'r2');
      await cli.waitFor('session.tools.handlePendingToolCall');
      await client.ping();
      expect(
        cli.requests('session.tools.handlePendingToolCall').map((a) => a['requestId']),
        ['r2'],
      );
    });

    test('a {success: false} answer is not an error', () async {
      cli.responders['session.tools.handlePendingToolCall'] =
          (_) => {'success': false};
      final session = await client.createSession(SessionConfig(
        tools: [encryptTool((args, inv) async => 'HELLO')],
      ));
      requestTool(session.sessionId, 'r1');
      await cli.waitFor('session.tools.handlePendingToolCall');
      await client.ping();
      expect(cli.requests('session.tools.handlePendingToolCall'), hasLength(1));
    });
  });

  group('permissions (permission.requested)', () {
    void requestPermission(String sessionId, String requestId, String kind,
        {Map<String, dynamic>? extra}) {
      cli.sendEvent(sessionId, 'permission.requested', {
        'requestId': requestId,
        'permissionRequest': {'kind': kind, 'toolCallId': 'call-1'},
        ...?extra,
      });
    }

    test('maps legacy kinds to approve-once and reject', () async {
      final contexts = <SessionInvocationContext>[];
      final session = await client.createSession(SessionConfig(
        onPermissionRequest: (request, context) async {
          contexts.add(context);
          switch (request.kind) {
            case 'read':
              return const PermissionRequestResult(kind: 'approved');
            case 'write':
              return const PermissionRequestResult(
                  kind: 'denied-interactively-by-user');
            case 'shell':
              return const PermissionRequestResult(
                  kind: 'denied-by-rules', rules: []);
            default:
              return const PermissionRequestResult(
                  kind: PermissionResultKind.reject, feedback: 'no');
          }
        },
      ));
      requestPermission(session.sessionId, 'p1', 'read');
      await cli.waitFor('session.permissions.handlePendingPermissionRequest');
      requestPermission(session.sessionId, 'p2', 'write');
      await cli.waitFor('session.permissions.handlePendingPermissionRequest',
          count: 2);
      requestPermission(session.sessionId, 'p3', 'shell');
      await cli.waitFor('session.permissions.handlePendingPermissionRequest',
          count: 3);
      requestPermission(session.sessionId, 'p4', 'custom-tool');
      await cli.waitFor('session.permissions.handlePendingPermissionRequest',
          count: 4);
      expect(cli.requests('session.permissions.handlePendingPermissionRequest'), [
        {
          'sessionId': session.sessionId,
          'requestId': 'p1',
          'result': {'kind': 'approve-once'},
        },
        {
          'sessionId': session.sessionId,
          'requestId': 'p2',
          'result': {'kind': 'reject'},
        },
        {
          'sessionId': session.sessionId,
          'requestId': 'p3',
          'result': {'kind': 'reject'},
        },
        {
          'sessionId': session.sessionId,
          'requestId': 'p4',
          'result': {'kind': 'reject', 'feedback': 'no'},
        },
      ]);
      expect(contexts.map((c) => c.requestId), ['p1', 'p2', 'p3', 'p4']);
    });

    test('a throwing handler answers user-not-available', () async {
      final session = await client.createSession(SessionConfig(
        onPermissionRequest: (request, context) async => throw StateError('x'),
      ));
      requestPermission(session.sessionId, 'p1', 'custom-tool');
      final answer =
          await cli.waitFor('session.permissions.handlePendingPermissionRequest');
      expect(answer['result'], {'kind': 'user-not-available'});
    });

    test('resolvedByHook and no-result send nothing', () async {
      final session = await client.createSession(SessionConfig(
        onPermissionRequest: (request, context) async => request.kind == 'read'
            ? const PermissionRequestResult(kind: PermissionResultKind.noResult)
            : const PermissionRequestResult(kind: PermissionResultKind.approveOnce),
      ));
      requestPermission(session.sessionId, 'hooked', 'custom-tool',
          extra: {'resolvedByHook': true});
      requestPermission(session.sessionId, 'none', 'read');
      requestPermission(session.sessionId, 'p1', 'custom-tool');
      await cli.waitFor('session.permissions.handlePendingPermissionRequest');
      await client.ping();
      expect(
        cli
            .requests('session.permissions.handlePendingPermissionRequest')
            .map((a) => a['requestId']),
        ['p1'],
      );
    });
  });

  group('elicitation and commands', () {
    test('elicitation.requested answers session.ui.handlePendingElicitation',
        () async {
      ElicitationContext? seen;
      final session = await client.createSession(SessionConfig(
        onElicitationRequest: (context) async {
          seen = context;
          if (context.message == 'fail') throw StateError('x');
          return const ElicitationResult(
              action: 'accept', content: {'name': 'Ada'});
        },
      ));
      final create = await cli.waitFor('session.create');
      expect(create['interaction'], containsPair('requestElicitation', true));

      cli.sendEvent(session.sessionId, 'elicitation.requested', {
        'requestId': 'e1',
        'message': 'Name?',
        'requestedSchema': {'type': 'object'},
        'mode': 'form',
      });
      final answer = await cli.waitFor('session.ui.handlePendingElicitation');
      expect(answer, {
        'sessionId': session.sessionId,
        'requestId': 'e1',
        'result': {
          'action': 'accept',
          'content': {'name': 'Ada'},
        },
      });
      expect(seen!.requestId, 'e1');
      expect(seen!.mode, 'form');

      cli.sendEvent(session.sessionId, 'elicitation.requested',
          {'requestId': 'e2', 'message': 'fail'});
      final cancel =
          await cli.waitFor('session.ui.handlePendingElicitation', count: 2);
      expect(cancel['result'], {'action': 'cancel'});
    });

    test('command.execute answers session.commands.handlePendingCommand',
        () async {
      final ran = <String>[];
      final session = await client.createSession(SessionConfig(
        commands: [
          CommandDefinition(
            name: 'deploy',
            description: 'Deploy it',
            handler: (context) async => ran.add(context.args),
          ),
          CommandDefinition(
            name: 'broken',
            handler: (context) async => throw StateError('nope'),
          ),
        ],
      ));
      final create = await cli.waitFor('session.create');
      expect(create['interaction'], {
        'commands': [
          {'name': 'deploy', 'description': 'Deploy it'},
          {'name': 'broken', 'description': ''},
        ],
        'requestUserInput': false,
      });

      void execute(String requestId, String name) =>
          cli.sendEvent(session.sessionId, 'command.execute', {
            'requestId': requestId,
            'command': '/$name prod',
            'commandName': name,
            'args': 'prod',
          });

      execute('c1', 'deploy');
      await cli.waitFor('session.commands.handlePendingCommand');
      execute('c2', 'broken');
      await cli.waitFor('session.commands.handlePendingCommand', count: 2);
      execute('c3', 'missing');
      await cli.waitFor('session.commands.handlePendingCommand', count: 3);
      final answers = cli.requests('session.commands.handlePendingCommand');
      expect(answers[0], {'sessionId': session.sessionId, 'requestId': 'c1'});
      expect(answers[1]['error'], contains('nope'));
      expect(answers[2]['error'], 'Unknown command: missing');
      expect(ran, ['prod']);
    });
  });

  group('v3.2 options', () {
    test('extensionSources and extensionPaths are root keys on create and resume',
        () async {
      await client.createSession(const SessionConfig(
        extensionSources: ExtensionSources(plugins: false),
        extensionPaths: ['ext/extension.mjs'],
      ));
      final create = await cli.waitFor('session.create');
      expect(create['extensionSources'], {'plugins': false});
      expect(create['extensionPaths'], ['ext/extension.mjs']);

      await client.resumeSession(
          'resumed-id', const ResumeSessionConfig(extensionPaths: []));
      final resume = await cli.waitFor('session.resume');
      expect(resume['extensionPaths'], isEmpty);
      expect(resume.containsKey('extensionPaths'), isTrue);
      expect(resume.containsKey('extensionSources'), isFalse);
    });

    test('MCP servers send deferTools only when set', () async {
      await client.createSession(const SessionConfig(mcpServers: {
        'local': MCPLocalServerConfig(
          tools: ['*'],
          command: 'server',
          args: [],
          deferTools: ToolDefer.never,
        ),
        'remote': MCPRemoteServerConfig(
          tools: ['*'],
          type: 'http',
          url: 'https://example.com/mcp',
          deferTools: ToolDefer.auto,
        ),
        'plain': MCPLocalServerConfig(tools: ['*'], command: 'x', args: []),
      }));
      final servers = (await cli.waitFor('session.create'))['mcp']['servers'];
      expect(servers['local']['deferTools'], 'never');
      expect(servers['remote']['deferTools'], 'auto');
      expect((servers['plain'] as Map).containsKey('deferTools'), isFalse);
    });

    test('host policy pre-check: routed during create, configured when supported',
        () async {
      final requests = <HostPolicyPreCheckRequest>[];
      Map<String, dynamic>? duringCreate;
      cli.responders['session.create'] = (p) async {
        duringCreate = await cli.call('hostPolicy.preCheck', {
          'sessionId': p['sessionId'],
          'requestId': 'h1',
          'permissionRequest': {'kind': 'read'},
          'promptRequest': {'kind': 'read'},
          'policyRevision': 7,
        });
        return {'sessionId': p['sessionId']};
      };
      cli.responders['session.permissions.getCapabilities'] = (_) => {
            'assistedApproval': true,
            'bypassPermissions': false,
            'hostPolicyPreCheck': true,
          };
      cli.responders['session.permissions.configure'] = (_) => {'success': true};
      final session = await client.createSession(SessionConfig(
        hostPolicyPreCheck: HostPolicyPreCheckOptions(
          policyRevision: 7,
          onRequest: (request) async {
            requests.add(request);
            return HostPolicyPreCheckResult(
              decision: HostPolicyPreCheckDecision.approve,
              policyRevision: request.policyRevision,
            );
          },
        ),
      ));
      expect(duringCreate!['result'],
          {'decision': 'approve', 'policyRevision': 7});
      expect(requests.single.permissionRequest, {'kind': 'read'});
      expect(cli.requests('session.permissions.getCapabilities').single,
          {'sessionId': session.sessionId});
      expect(cli.requests('session.permissions.configure').single, {
        'sessionId': session.sessionId,
        'hostPolicyPreCheck': {'enabled': true, 'policyRevision': 7},
      });
      expect((await cli.waitFor('session.create')).containsKey('hostPolicyPreCheck'),
          isFalse);
    });

    test('host policy pre-check: no configure without the capability', () async {
      cli.responders['session.permissions.getCapabilities'] =
          (_) => {'assistedApproval': true, 'bypassPermissions': true};
      await client.createSession(SessionConfig(
        hostPolicyPreCheck: HostPolicyPreCheckOptions(
          policyRevision: 1,
          onRequest: (request) async => const HostPolicyPreCheckResult(
              decision: HostPolicyPreCheckDecision.defer, policyRevision: 1),
        ),
      ));
      await cli.waitFor('session.permissions.getCapabilities');
      await client.ping();
      expect(cli.requests('session.permissions.configure'), isEmpty);
    });

    test('hostPolicy.preCheck without an owner answers -32600', () async {
      final session = await client.createSession();
      expect(cli.requests('session.permissions.getCapabilities'), isEmpty);
      for (final sessionId in [session.sessionId, 'unknown-session']) {
        final response = await cli.call('hostPolicy.preCheck', {
          'sessionId': sessionId,
          'requestId': 'h1',
          'permissionRequest': {'kind': 'read'},
          'promptRequest': {'kind': 'read'},
          'policyRevision': 1,
        });
        expect(response['error'], {
          'code': -32600,
          'message': 'Host policy pre-check owner is unavailable',
        });
      }
    });

    test('tool progress is best-effort and stops when the handler returns',
        () async {
      ToolInvocation? retained;
      cli.responders['session.tools.reportProgress'] = (_) => throw const FakeRpcError(
          -32601, 'Unhandled method session.tools.reportProgress');
      final session = await client.createSession(SessionConfig(
        tools: [
          encryptTool((args, inv) async {
            retained = inv;
            await inv.reportProgress('encrypting');
            return 'HELLO';
          }),
        ],
      ));
      requestTool(session.sessionId, 'r1');
      final answer = await cli.waitFor('session.tools.handlePendingToolCall');
      expect(answer['result'], 'HELLO');
      expect(cli.requests('session.tools.reportProgress'), [
        {'sessionId': session.sessionId, 'requestId': 'r1', 'message': 'encrypting'},
      ]);

      await retained!.reportProgress('too late');
      await client.ping();
      expect(cli.requests('session.tools.reportProgress'), hasLength(1));
    });

    test('commands.list sends includeUnavailable only when set', () async {
      cli.responders['commands.list'] = (_) => {
            'commands': [
              {
                'name': 'help',
                'description': 'Show help',
                'kind': 'builtin',
                'allowDuringAgentExecution': true,
              }
            ],
          };
      final catalog = await client.listCommands(includeUnavailable: true);
      await client.listCommands();
      expect(cli.requests('commands.list'), [
        {'includeUnavailable': true},
        <String, dynamic>{},
      ]);
      expect((catalog['commands'] as List).single['name'], 'help');
    });

    test('contextBoard.getConsolidationPrompt returns the prompt', () async {
      cli.responders['contextBoard.getConsolidationPrompt'] =
          (_) => {'prompt': 'Consolidate the board.'};
      expect(await client.getContextBoardConsolidationPrompt(),
          'Consolidate the board.');
      expect(cli.requests('contextBoard.getConsolidationPrompt'),
          [<String, dynamic>{}]);
    });

    test('event envelopes expose occurredAt', () async {
      final session = await client.createSession();
      final events = session.events.take(2).toList();
      cli.sendEvent(session.sessionId, 'assistant.message', {'content': 'a'},
          envelope: {'occurredAt': '2026-11-25T01:02:03.000Z'});
      cli.sendEvent(session.sessionId, 'assistant.message', {'content': 'b'});
      final received = await events.timeout(const Duration(seconds: 10));
      expect(received[0].occurredAt, '2026-11-25T01:02:03.000Z');
      expect(received[1].occurredAt, isNull);
    });
  });

  group('other runtime requests', () {
    test('systemMessage.transform applies section callbacks', () async {
      final session = await client.createSession(SessionConfig(
        systemMessage: SystemMessageCustomizeConfig(sections: {
          'tone': SectionOverride(action: (String content) => '$content!'),
        }),
      ));
      final create = await cli.waitFor('session.create');
      expect(create['systemMessage']['sections']['tone'], {'action': 'transform'});
      final response = await cli.call('systemMessage.transform', {
        'sessionId': session.sessionId,
        'sections': {
          'tone': {'content': 'Be brief'},
          'safety': {'content': 'Be safe'},
        },
      });
      expect(response['result'], {
        'sections': {
          'tone': {'content': 'Be brief!'},
          'safety': {'content': 'Be safe'},
        },
      });
    });

    test('exitPlanMode.request reaches the handler', () async {
      final session = await client.createSession(SessionConfig(
        onExitPlanMode: (request, context) async =>
            ExitPlanModeResult(approved: false, feedback: request.summary),
      ));
      final create = await cli.waitFor('session.create');
      expect(create['interaction'], containsPair('requestExitPlanMode', true));
      final response = await cli.call('exitPlanMode.request', {
        'sessionId': session.sessionId,
        'summary': 'Plan',
        'actions': ['autopilot'],
        'recommendedAction': 'autopilot',
      });
      expect(response['result'], {'approved': false, 'feedback': 'Plan'});
    });
  });
}
