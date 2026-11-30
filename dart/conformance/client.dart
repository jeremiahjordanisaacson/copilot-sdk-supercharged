// Copyright (c) Microsoft Corporation. All rights reserved.

/// Conformance client for the Dart SDK: runs one scenario of
/// test/conformance/README.md against the real Copilot CLI and prints a
/// single `CONFORMANCE_RESULT <json>` line. It uses only the SDK's public
/// API, so it doubles as a usage example for custom tools, permission
/// handlers, tool progress and user input.
///
/// Inputs (environment): CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR,
/// COPILOT_CLI_PATH (the SDK spawns it over stdio) and, optionally,
/// CONFORMANCE_TIMEOUT_SECONDS.

import 'dart:async';
import 'dart:convert';
import 'dart:io';

import 'package:copilot_sdk_supercharged/copilot_sdk_supercharged.dart';

const model = 'claude-sonnet-4.5';
const toolName = 'encrypt_string';
const toolDescription = 'Encrypts a string';
const toolParameters = {
  'type': 'object',
  'properties': {
    'input': {'type': 'string', 'description': 'String to encrypt'},
  },
  'required': ['input'],
};
const toolResult = 'HELLO';
const toolPrompt = 'Use encrypt_string to encrypt this string: Hello';
const progressMessage = 'encrypting';
const askUserPrompt =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user "
    'tool. Wait for my response before continuing.';
const askUserAnswer = 'Option A';
const scenarios = ['tools', 'permission-reject', 'tool-progress', 'ask-user'];

Future<void> main() async {
  final scenario = Platform.environment['CONFORMANCE_SCENARIO'] ?? '';
  final result = <String, dynamic>{
    'scenario': scenario,
    'toolCalls': <Map<String, dynamic>>[],
    'permissionRequests': <Map<String, dynamic>>[],
    'progressMessages': <String>[],
    'userInputRequests': <Map<String, dynamic>>[],
    'finalMessage': '',
    'error': null,
  };
  if (!scenarios.contains(scenario)) {
    result['error'] =
        "unknown scenario '$scenario'; expected one of ${scenarios.join(', ')}";
  } else {
    try {
      await run(scenario, result);
    } catch (error, stack) {
      stderr.writeln('$error\n$stack');
      result['error'] ??= '${error.runtimeType}: $error';
    }
  }
  stdout.writeln('CONFORMANCE_RESULT ${jsonEncode(result)}');
  await stdout.flush();
  exit(0);
}

Future<void> run(String scenario, Map<String, dynamic> result) async {
  final workDir = Platform.environment['CONFORMANCE_WORK_DIR']!;
  // Report our own timeout before the runner's per-scenario limit kills us.
  final limit = double.tryParse(
          Platform.environment['CONFORMANCE_TIMEOUT_SECONDS'] ?? '') ??
      180;
  final waitSeconds = limit - 20 < 10 ? 10 : limit - 20;
  final wait = Duration(milliseconds: (waitSeconds * 1000).round());

  final toolCalls = result['toolCalls'] as List<Map<String, dynamic>>;
  final permissionRequests =
      result['permissionRequests'] as List<Map<String, dynamic>>;
  final progressMessages = result['progressMessages'] as List<String>;
  final userInputRequests =
      result['userInputRequests'] as List<Map<String, dynamic>>;

  final encryptString = defineTool(
    toolName,
    description: toolDescription,
    parameters: toolParameters,
    handler: (args, invocation) async {
      final arguments = args is String ? jsonDecode(args) : args;
      toolCalls.add({'name': invocation.toolName, 'arguments': arguments});
      if (scenario == 'tool-progress') {
        // Best-effort: never fails the call, even on runtimes without it.
        await invocation.reportProgress(progressMessage);
      }
      return toolResult;
    },
  );

  // The SDK spawns COPILOT_CLI_PATH over stdio with the inherited
  // environment (the runner's proxy settings, fake tokens and homes).
  final client = CopilotClient(CopilotClientOptions(cwd: workDir));
  await client.start();
  try {
    final session = await client.createSession(SessionConfig(
      model: model,
      workingDirectory: workDir,
      tools: scenario == 'ask-user' ? null : [encryptString],
      onPermissionRequest: (request, context) async {
        permissionRequests.add({'kind': request.kind});
        return PermissionRequestResult(
          kind: scenario == 'permission-reject'
              ? PermissionResultKind.reject
              : PermissionResultKind.approveOnce,
        );
      },
      onUserInputRequest: scenario != 'ask-user'
          ? null
          : (request, context) async {
              userInputRequests.add({'question': request.question ?? ''});
              return const UserInputResponse(
                  answer: askUserAnswer, wasFreeform: false);
            },
    ));

    final done = Completer<void>();
    var lastMessage = '';
    var sent = false;
    final progress = session.toolProgress
        .listen((data) => progressMessages.add(data.progressMessage));
    final events = session.events.listen((event) {
      // Sub-agent events never end the main turn.
      if (event['agentId'] != null) return;
      final data = event['data'];
      final fields = data is Map ? data : const <String, dynamic>{};
      switch (event['type']) {
        case 'assistant.message':
          lastMessage = fields['content'] as String? ?? '';
          break;
        case 'session.error':
          result['error'] ??= 'session.error: ${fields['message']}';
          break;
        case 'session.idle':
          if (sent && !done.isCompleted) done.complete();
          break;
      }
    });

    sent = true;
    await session.send(MessageOptions(
        prompt: scenario == 'ask-user' ? askUserPrompt : toolPrompt));
    try {
      await done.future.timeout(wait);
    } on TimeoutException {
      result['error'] ??=
          'timed out after ${wait.inSeconds}s waiting for session.idle';
    }
    result['finalMessage'] = lastMessage;
    await progress.cancel();
    await events.cancel();
    await session.detach();
  } finally {
    try {
      await client.stop().timeout(const Duration(seconds: 30));
    } catch (_) {
      await client.forceStop();
    }
  }
}
