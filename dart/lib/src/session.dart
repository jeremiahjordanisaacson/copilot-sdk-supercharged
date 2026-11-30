// Copyright (c) Microsoft Corporation. All rights reserved.

/// Copilot Session - represents a single conversation session with the
/// Copilot CLI.

import 'dart:async';
import 'dart:convert';

import 'json_rpc_client.dart';
import 'types.dart';

/// Represents a single conversation session with the Copilot CLI.
///
/// A session maintains conversation state, handles events, and manages tool
/// execution. Sessions are created via [CopilotClient.createSession] or
/// resumed via [CopilotClient.resumeSession].
///
/// ```dart
/// final session = await client.createSession();
///
/// // Listen to all events.
/// session.events.listen((event) {
///   final type = event['type'] as String;
///   if (type == 'assistant.message') {
///     print(event['data']['content']);
///   }
/// });
///
/// // Send and wait for completion.
/// final response = await session.sendAndWait(MessageOptions(prompt: 'Hello!'));
/// print(response?['data']?['content']);
///
/// await session.destroy();
/// ```
class CopilotSession {
  /// Unique identifier for this session.
  String get sessionId => _sessionId;
  String _sessionId;

  /// Path to the session workspace directory (when infinite sessions enabled).
  String? get workspacePath => _workspacePath;
  String? _workspacePath;

  final JsonRpcClient _connection;

  // Event handling.
  final StreamController<Map<String, dynamic>> _eventController =
      StreamController<Map<String, dynamic>>.broadcast();

  // Tool handling.
  final Map<String, ToolHandler> _toolHandlers = {};

  // `external_tool.requested` calls whose handler runs and whose answer is
  // not sent yet, by request ID. Answering removes the entry first, so an
  // `external_tool.completed` that arrives before the answer's response is
  // not mistaken for a cancellation.
  final Map<String, Object> _pendingExternalTools = {};

  // Permission / input / hooks handlers.
  PermissionHandler? _permissionHandler;
  UserInputHandler? _userInputHandler;
  SessionHooks? _hooks;
  ExitPlanModeHandler? _exitPlanModeHandler;
  TraceContextProvider? _traceContextProvider;
  ShellAuthenticationHandler? _shellAuthenticationHandler;
  MemoryStoreHandler? _memoryStoreHandler;
  ElicitationHandler? _elicitationHandler;
  final Map<String, CommandHandler> _commandHandlers = {};
  McpAuthRequestHandler? _mcpAuthHandler;
  HostPolicyPreCheckHandler? _hostPolicyPreCheckHandler;
  final Map<String, Function> _transformCallbacks = {};

  // Pending shell authentication prompts by request ID, completed on cancel.
  final Map<String, Completer<ShellAuthenticationResponse>>
      _pendingShellAuthentications = {};

  // Called once when the session is released (detached or destroyed).
  void Function()? _onClose;
  bool _closed = false;

  /// Creates a new [CopilotSession].
  ///
  /// This constructor is internal. Use [CopilotClient.createSession] or
  /// [CopilotClient.resumeSession] to create sessions.
  CopilotSession({
    required String sessionId,
    required JsonRpcClient connection,
    String? workspacePath,
    TraceContextProvider? traceContextProvider,
    void Function()? onClose,
  })  : _sessionId = sessionId,
        _workspacePath = workspacePath,
        _connection = connection,
        _traceContextProvider = traceContextProvider,
        _onClose = onClose;

  /// Broadcast stream of all session events.
  ///
  /// Each event is a `Map<String, dynamic>` with at least:
  /// - `type`: The event type string (e.g. `assistant.message`, `session.idle`)
  /// - `id`: Event ID
  /// - `timestamp`: ISO 8601 timestamp
  /// - `data`: Event payload
  ///
  /// You can filter by type:
  /// ```dart
  /// session.events
  ///   .where((e) => e['type'] == 'assistant.message')
  ///   .listen((e) => print(e['data']['content']));
  /// ```
  Stream<Map<String, dynamic>> get events => _eventController.stream;

  /// Returns a filtered stream of events matching [eventType].
  ///
  /// Convenience wrapper over [events] with a type filter.
  Stream<Map<String, dynamic>> on(String eventType) {
    return _eventController.stream
        .where((event) => event['type'] == eventType);
  }

  /// Live shell output chunks (`tool.shell_output` events). Chunks are
  /// ephemeral: they are not persisted or replayed to late subscribers.
  Stream<ToolShellOutputData> get shellOutput =>
      on(SessionEventTypes.toolShellOutput).map((event) {
        final data = event['data'];
        return ToolShellOutputData.fromJson(
            data is Map<String, dynamic> ? data : const <String, dynamic>{});
      });

  /// Progress reported by running tools (`tool.execution_progress` events,
  /// experimental; see [ToolInvocation.reportProgress]).
  Stream<ToolExecutionProgressData> get toolProgress =>
      on(SessionEventTypes.toolExecutionProgress).map((event) {
        final data = event['data'];
        return ToolExecutionProgressData.fromJson(
            data is Map<String, dynamic> ? data : const <String, dynamic>{});
      });

  /// Sends a message to this session.
  ///
  /// The message is enqueued for processing. Subscribe to [events] to receive
  /// streaming responses and other session events.
  ///
  /// Returns the message ID of the enqueued message.
  Future<String> send(MessageOptions options) async {
    final traceCtx = await _getTraceContext();
    final responseSchema = options.responseSchema;
    final response = await _connection.sendRequest('session.send', {
      ...traceCtx,
      'sessionId': sessionId,
      'prompt': options.prompt,
      if (options.attachments != null) 'attachments': options.attachments,
      if (options.mode != null) 'mode': options.mode,
      if (options.agentMode != null) 'agentMode': options.agentMode,
      if (options.displayPrompt != null) 'displayPrompt': options.displayPrompt,
      if (options.requestHeaders != null)
        'requestHeaders': options.requestHeaders,
      if (options.source != null) 'source': options.source,
      if (options.clientTurnId != null) 'clientTurnId': options.clientTurnId,
      if (responseSchema != null)
        'responseFormat': {
          'type': 'json_schema',
          'jsonSchema': {
            'name': 'response',
            'strict': true,
            'schema': responseSchema,
          },
        },
      if (options.imageOptions != null)
        'imageOptions': options.imageOptions!.toJson(),
    }) as Map<String, dynamic>;

    return response['messageId'] as String;
  }

  /// Sends a message and waits until the session becomes idle.
  ///
  /// This combines [send] with waiting for the `session.idle` event.
  /// Events are still delivered to [events] subscribers while waiting.
  ///
  /// Returns the final `assistant.message` event, or `null` if none received.
  ///
  /// [timeout] controls how long to wait (default 60 seconds).
  /// Throws [TimeoutException] if the timeout is reached.
  /// Throws if a `session.error` event is received.
  Future<Map<String, dynamic>?> sendAndWait(
    MessageOptions options, {
    Duration timeout = const Duration(seconds: 60),
  }) async {
    final idleCompleter = Completer<void>();
    Map<String, dynamic>? lastAssistantMessage;

    // Subscribe BEFORE sending to avoid race conditions.
    final subscription = events.listen((event) {
      final type = event['type'] as String?;
      if (type == 'assistant.message') {
        lastAssistantMessage = event;
      } else if (type == 'session.idle') {
        if (!idleCompleter.isCompleted) {
          idleCompleter.complete();
        }
      } else if (type == 'session.error') {
        if (!idleCompleter.isCompleted) {
          final data = event['data'] as Map<String, dynamic>?;
          final message = data?['message'] as String? ?? 'Unknown error';
          idleCompleter.completeError(Exception(message));
        }
      }
    });

    try {
      await send(options);
      await idleCompleter.future.timeout(timeout);
      return lastAssistantMessage;
    } finally {
      await subscription.cancel();
    }
  }

  /// Retrieves all events/messages from this session's history.
  Future<List<Map<String, dynamic>>> getMessages() async {
    final response = await _connection.sendRequest('session.getMessages', {
      'sessionId': sessionId,
    }) as Map<String, dynamic>;

    return (response['events'] as List<dynamic>)
        .cast<Map<String, dynamic>>();
  }

  /// Retrieves metadata for this session.
  Future<Map<String, dynamic>> getMetadata() async {
    final response = await _connection.sendRequest('session.getMetadata', {
      'sessionId': sessionId,
    }) as Map<String, dynamic>;

    return response;
  }

  /// Releases this session without deleting its on-disk state
  /// (`session.detach`), so it can be resumed later with
  /// [CopilotClient.resumeSession]. Falls back to the legacy
  /// `session.destroy` on runtimes without `session.detach`.
  Future<void> detach() async {
    if (_closed) return;
    dynamic response;
    try {
      response = await _connection.sendRequest('session.detach', {
        'sessionId': sessionId,
      });
    } on JsonRpcError catch (e) {
      if (!e.isMethodNotFound) rethrow;
      response = await _connection.sendRequest('session.destroy', {
        'sessionId': sessionId,
      });
    }
    if (response is Map && response['success'] == false) {
      throw Exception('Failed to detach session $sessionId: '
          '${response['error'] ?? 'Unknown error'}');
    }
    await _release();
  }

  /// Destroys this session and releases all resources.
  ///
  /// After calling this, the session can no longer be used. To continue the
  /// conversation, use [CopilotClient.resumeSession] with the session ID.
  /// Equivalent to [detach]: the on-disk state is kept.
  Future<void> destroy() => detach();

  Future<void> _release() async {
    if (_closed) return;
    _closed = true;
    _toolHandlers.clear();
    _pendingExternalTools.clear();
    _permissionHandler = null;
    _userInputHandler = null;
    _hooks = null;
    _exitPlanModeHandler = null;
    _traceContextProvider = null;
    _shellAuthenticationHandler = null;
    _memoryStoreHandler = null;
    _elicitationHandler = null;
    _commandHandlers.clear();
    _mcpAuthHandler = null;
    _hostPolicyPreCheckHandler = null;
    _transformCallbacks.clear();
    for (final pending in _pendingShellAuthentications.values) {
      if (!pending.isCompleted) {
        pending.complete(const ShellAuthenticationResponse.cancel());
      }
    }
    _pendingShellAuthentications.clear();
    final onClose = _onClose;
    _onClose = null;
    onClose?.call();
    await _eventController.close();
  }

  /// Releases this session's handlers and local resources without
  /// contacting the runtime. Internal: called by [CopilotClient] when
  /// `session.create` or `session.resume` fails.
  Future<void> releaseLocally() => _release();

  /// Applies the `session.create` / `session.resume` response: the canonical
  /// session ID (resume can resolve an ID prefix) and the workspace path.
  /// Internal: called by [CopilotClient].
  void bindStartResult({required String sessionId, String? workspacePath}) {
    _sessionId = sessionId;
    _workspacePath = workspacePath;
  }

  /// Aborts the currently processing message.
  ///
  /// The session remains valid and can continue to be used. Failures arrive
  /// as a [JsonRpcError].
  Future<void> abort() async {
    await _connection.sendRequest('session.abort', {
      'sessionId': sessionId,
    });
  }

  /// Changes the Auto routing preference without changing the session's
  /// model (`session.model.switchAutoTier`). [tier] is one of [AutoTier]
  /// (`fast`, `efficiency`, `balance`, `intelligence`), or null to return to
  /// the provider's default Auto routing. Experimental.
  Future<Map<String, dynamic>> switchAutoTier(String? tier) async {
    final result = await _connection.sendRequest(
        'session.model.switchAutoTier', {
      'sessionId': sessionId,
      'autoTier': tier,
    });
    return result is Map<String, dynamic> ? result : <String, dynamic>{};
  }

  /// Re-runs the managed-settings policy helper for this session
  /// (`session.managedSettings.recheckPolicyHelper`) and returns the
  /// managed settings snapshot (including `policyHelperFailure` when the
  /// helper still fails).
  Future<Map<String, dynamic>> recheckPolicyHelper() async {
    final result = await _connection.sendRequest(
        'session.managedSettings.recheckPolicyHelper', {
      'sessionId': sessionId,
    });
    return result is Map<String, dynamic> ? result : <String, dynamic>{};
  }

  /// Sets the permission mode (`session.permissions.setMode`): `manual`,
  /// `assisted`, or `allow-all`. A refused mode returns `success: false`
  /// with a [PermissionModeSetResult.reason] such as
  /// [PermissionModeRefusalReason.managedPolicy].
  Future<PermissionModeSetResult> setPermissionMode(String mode) async {
    final result = await _connection.sendRequest('session.permissions.setMode', {
      'sessionId': sessionId,
      'mode': mode,
    });
    return PermissionModeSetResult.fromJson(
        result is Map<String, dynamic> ? result : const <String, dynamic>{});
  }

  /// Reads the session's permission capabilities
  /// (`session.permissions.getCapabilities`, experimental).
  Future<PermissionsCapabilities> getPermissionCapabilities() async {
    final result = await _connection.sendRequest(
        'session.permissions.getCapabilities', {'sessionId': sessionId});
    return PermissionsCapabilities.fromJson(
        result is Map<String, dynamic> ? result : const <String, dynamic>{});
  }

  /// Updates the session's permission policy
  /// (`session.permissions.configure`, experimental). Only the fields set in
  /// [params] are sent; the others stay unchanged. Returns the result's
  /// `success`.
  Future<bool> configurePermissions(PermissionsConfigureParams params) async {
    final result =
        await _connection.sendRequest('session.permissions.configure', {
      ...params.toJson(),
      'sessionId': sessionId,
    });
    return result is Map && result['success'] == true;
  }

  // -------------------------------------------------------------------------
  // Tool Registration (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Registers tool handlers for this session.
  void registerTools(List<Tool>? tools) {
    _toolHandlers.clear();
    if (tools == null) return;
    for (final tool in tools) {
      _toolHandlers[tool.name] = tool.handler;
    }
  }

  /// Gets a registered tool handler by name.
  ToolHandler? getToolHandler(String name) => _toolHandlers[name];

  /// Registers a permission handler for this session.
  void registerPermissionHandler(PermissionHandler? handler) {
    _permissionHandler = handler;
  }

  /// Registers a user input handler for this session.
  void registerUserInputHandler(UserInputHandler? handler) {
    _userInputHandler = handler;
  }

  /// Registers hook handlers for this session.
  void registerHooks(SessionHooks? hooks) {
    _hooks = hooks;
  }

  /// Registers an exit-plan-mode handler for this session.
  void registerExitPlanModeHandler(ExitPlanModeHandler? handler) {
    _exitPlanModeHandler = handler;
  }

  /// Registers a shell authentication handler for this session.
  void registerShellAuthenticationHandler(ShellAuthenticationHandler? handler) {
    _shellAuthenticationHandler = handler;
  }

  /// Registers an app-side memory store for this session.
  void registerMemoryStore(MemoryStoreHandler? handler) {
    _memoryStoreHandler = handler;
  }

  /// Registers the elicitation handler (`elicitation.requested` events).
  void registerElicitationHandler(ElicitationHandler? handler) {
    _elicitationHandler = handler;
  }

  /// Registers the slash command handlers (`command.execute` events).
  void registerCommands(List<CommandDefinition>? commands) {
    _commandHandlers.clear();
    if (commands == null) return;
    for (final command in commands) {
      _commandHandlers[command.name] = command.handler;
    }
  }

  /// Registers the MCP OAuth handler (`mcp.oauth_required` events).
  void registerMcpAuthHandler(McpAuthRequestHandler? handler) {
    _mcpAuthHandler = handler;
  }

  /// Registers the host policy pre-check callback (`hostPolicy.preCheck`).
  void registerHostPolicyPreCheck(HostPolicyPreCheckHandler? handler) {
    _hostPolicyPreCheckHandler = handler;
  }

  /// Registers system message section transform callbacks by section ID
  /// (`systemMessage.transform`).
  void registerTransformCallbacks(Map<String, Function>? callbacks) {
    _transformCallbacks.clear();
    if (callbacks != null) _transformCallbacks.addAll(callbacks);
  }

  // -------------------------------------------------------------------------
  // Internal: Shell authentication / memory store (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Handles a `shellAuthentication.request`. Answers `cancel` when no handler
  /// is registered, the handler fails, or the runtime cancels the request
  /// first (see [cancelShellAuthenticationRequest]).
  Future<ShellAuthenticationResponse> handleShellAuthenticationRequest(
      ShellAuthenticationRequest request) async {
    final handler = _shellAuthenticationHandler;
    if (handler == null) return const ShellAuthenticationResponse.cancel();

    final pending = Completer<ShellAuthenticationResponse>();
    _pendingShellAuthentications[request.requestId] = pending;
    handler(request, SessionInvocationContext(sessionId: sessionId)).then(
      (response) {
        if (!pending.isCompleted) pending.complete(response);
      },
      onError: (Object _) {
        if (!pending.isCompleted) {
          pending.complete(const ShellAuthenticationResponse.cancel());
        }
      },
    );
    try {
      return await pending.future;
    } finally {
      _pendingShellAuthentications.remove(request.requestId);
    }
  }

  /// Handles a `shellAuthentication.cancel`: the pending prompt is answered
  /// with `cancel` and the handler's later answer is ignored.
  void cancelShellAuthenticationRequest(String requestId) {
    final pending = _pendingShellAuthentications.remove(requestId);
    if (pending != null && !pending.isCompleted) {
      pending.complete(const ShellAuthenticationResponse.cancel());
    }
  }

  /// Handles a `memoryStore.store` request by invoking the registered store.
  Future<void> handleMemoryStore(StoredMemory memory) async {
    final handler = _memoryStoreHandler;
    if (handler == null) {
      throw StateError('Memory store owner is unavailable');
    }
    await handler(memory, SessionInvocationContext(sessionId: sessionId));
  }

  /// Handles a `hostPolicy.preCheck` request with the registered callback
  /// (experimental). Throws a [JsonRpcError] -32600 ("Host policy pre-check
  /// owner is unavailable") when the session has no callback or is released.
  Future<HostPolicyPreCheckResult> handleHostPolicyPreCheck(
      HostPolicyPreCheckRequest request) async {
    final handler = _hostPolicyPreCheckHandler;
    if (_closed || handler == null) {
      throw const JsonRpcError(
        code: -32600,
        message: 'Host policy pre-check owner is unavailable',
      );
    }
    return await handler(request);
  }

  /// Handles a `systemMessage.transform` request: each section with a
  /// registered transform callback gets the callback's output, the others
  /// (and sections whose callback fails) keep their content.
  Future<Map<String, dynamic>> handleSystemMessageTransform(
      Map<String, dynamic> sections) async {
    final result = <String, dynamic>{};
    for (final entry in sections.entries) {
      final section = entry.value;
      final content =
          section is Map && section['content'] is String ? section['content'] as String : '';
      var transformed = content;
      final callback = _transformCallbacks[entry.key];
      if (callback != null) {
        try {
          final output = await (callback as dynamic)(content);
          if (output is String) transformed = output;
        } catch (_) {
          // A failed callback keeps the original content.
        }
      }
      result[entry.key] = <String, dynamic>{'content': transformed};
    }
    return {'sections': result};
  }

  // -------------------------------------------------------------------------
  // Internal: Event dispatch (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Dispatches a session event to all subscribers.
  ///
  /// This is called internally by [CopilotClient] when a `session.event`
  /// notification is received from the server. Protocol 4 delivers custom
  /// tool calls, permission prompts, elicitations, slash commands and MCP
  /// OAuth requests as broadcast events; the matching registered handler
  /// runs asynchronously and its answer is sent with the corresponding
  /// session RPC.
  void dispatchEvent(Map<String, dynamic> event) {
    _handleBroadcastEvent(event);
    if (!_eventController.isClosed) {
      _eventController.add(event);
    }
  }

  void _handleBroadcastEvent(Map<String, dynamic> event) {
    if (_closed) return;
    final data = event['data'];
    if (data is! Map<String, dynamic>) return;
    final requestId = data['requestId'];
    if (requestId is! String) return;

    switch (event['type']) {
      case 'external_tool.requested':
        final toolName = data['toolName'];
        if (data['hasHandler'] == false || toolName is! String) return;
        final handler = _toolHandlers[toolName];
        // Another connection may own the tool: never answer for it.
        if (handler == null || _pendingExternalTools.containsKey(requestId)) {
          return;
        }
        final token = Object();
        _pendingExternalTools[requestId] = token;
        unawaited(
            _executeToolAndRespond(requestId, toolName, data, handler, token));
        break;
      case 'external_tool.completed':
        // The runtime finished the call without this client's answer.
        _pendingExternalTools.remove(requestId);
        break;
      case 'permission.requested':
        if (data['resolvedByHook'] == true || _permissionHandler == null) {
          return;
        }
        unawaited(_executePermissionAndRespond(requestId, data));
        break;
      case 'elicitation.requested':
        if (_elicitationHandler == null) return;
        unawaited(_handleElicitationRequest(requestId, data));
        break;
      case 'command.execute':
        unawaited(_executeCommandAndRespond(requestId, data));
        break;
      case 'mcp.oauth_required':
        if (_mcpAuthHandler == null) return;
        unawaited(_executeMcpAuthAndRespond(requestId, data));
        break;
    }
  }

  /// Runs a tool handler for an `external_tool.requested` event and answers
  /// with `session.tools.handlePendingToolCall` (`result`, or `error` when
  /// the handler fails). A `{success: false}` reply means another client
  /// answered first or the request is gone; it is not an error.
  Future<void> _executeToolAndRespond(
    String requestId,
    String toolName,
    Map<String, dynamic> data,
    ToolHandler handler,
    Object token,
  ) async {
    var claimed = false;
    var reporting = true;
    try {
      final arguments = data['arguments'];
      final invocation = ToolInvocation(
        sessionId: sessionId,
        toolCallId: data['toolCallId'] as String? ?? '',
        toolName: toolName,
        arguments: arguments,
        requestId: requestId,
        traceparent: data['traceparent'] as String?,
        tracestate: data['tracestate'] as String?,
        progressReporter: (message) async {
          if (!reporting || _closed) return;
          try {
            await _connection.sendRequest('session.tools.reportProgress', {
              'sessionId': sessionId,
              'requestId': requestId,
              'message': message,
            });
          } catch (_) {
            // Progress is best-effort and never fails the tool call.
          }
        },
      );
      dynamic rawResult;
      try {
        rawResult = await handler(arguments, invocation);
      } finally {
        // A handler can retain its invocation; it reports nothing afterwards.
        reporting = false;
      }
      final result = _toolResultToWire(rawResult);
      if (!_claimExternalTool(requestId, token)) return;
      claimed = true;
      await _connection.sendRequest('session.tools.handlePendingToolCall', {
        'sessionId': sessionId,
        'requestId': requestId,
        'result': result,
      });
    } catch (error) {
      if (claimed) {
        // The result never reached the runtime, which still waits for the
        // call: answer it with the delivery failure instead.
        if (_closed) return;
      } else if (!_claimExternalTool(requestId, token)) {
        return;
      }
      var message = _errorMessage(error);
      // Retry a failed initial error answer once; never retry the fallback.
      for (var attempt = 0; attempt < (claimed ? 1 : 2); attempt++) {
        try {
          await _connection.sendRequest('session.tools.handlePendingToolCall', {
            'sessionId': sessionId,
            'requestId': requestId,
            'error': message,
          });
          return;
        } catch (rpcError) {
          if (claimed || attempt > 0 || _closed) return;
          message = _errorMessage(rpcError);
        }
      }
    } finally {
      if (identical(_pendingExternalTools[requestId], token)) {
        _pendingExternalTools.remove(requestId);
      }
    }
  }

  /// Claims a pending tool call for answering: false when the session was
  /// released or the runtime already completed the call.
  bool _claimExternalTool(String requestId, Object token) {
    if (_closed || !identical(_pendingExternalTools[requestId], token)) {
      return false;
    }
    _pendingExternalTools.remove(requestId);
    return true;
  }

  /// The `result` of `session.tools.handlePendingToolCall` for a handler's
  /// return value: strings and [ToolResultObject]s (or maps shaped like one)
  /// are sent as they are, other values as JSON text, and null as a failure.
  static dynamic _toolResultToWire(dynamic result) {
    if (result == null) {
      return <String, dynamic>{
        'textResultForLlm': 'Tool returned no result',
        'resultType': 'failure',
        'error': 'tool returned no result',
        'toolTelemetry': <String, dynamic>{},
      };
    }
    if (result is String) return result;
    if (result is ToolResultObject) {
      final json = result.toJson();
      jsonEncode(json);
      return json;
    }
    if (ToolResultObject.isToolResultObject(result)) {
      // A result that cannot be encoded fails the call instead of leaving it
      // unanswered.
      jsonEncode(result);
      return result;
    }
    if (result is Map || result is List || result is num || result is bool) {
      return jsonEncode(result);
    }
    return result.toString();
  }

  /// Answers a `permission.requested` event with
  /// `session.permissions.handlePendingPermissionRequest`. Legacy result
  /// kinds are mapped to protocol 4 (`approved` to `approve-once`, any
  /// `denied-*` to `reject`); `no-result` sends nothing; a failing handler is
  /// answered with `user-not-available`.
  Future<void> _executePermissionAndRespond(
      String requestId, Map<String, dynamic> data) async {
    final handler = _permissionHandler;
    if (handler == null) return;
    try {
      final rawRequest = data['permissionRequest'];
      final request = PermissionRequest.fromJson(rawRequest is Map<String, dynamic>
          ? rawRequest
          : const <String, dynamic>{'kind': ''});
      final result = await handler(
        request,
        SessionInvocationContext(sessionId: sessionId, requestId: requestId),
      );
      if (result.kind == PermissionResultKind.noResult || _closed) return;
      await _connection
          .sendRequest('session.permissions.handlePendingPermissionRequest', {
        'sessionId': sessionId,
        'requestId': requestId,
        'result': _permissionDecisionToWire(result),
      });
    } catch (_) {
      if (_closed) return;
      try {
        await _connection
            .sendRequest('session.permissions.handlePendingPermissionRequest', {
          'sessionId': sessionId,
          'requestId': requestId,
          'result': const <String, dynamic>{
            'kind': PermissionResultKind.userNotAvailable,
          },
        });
      } catch (_) {
        // Connection lost or the request is gone: nothing left to do.
      }
    }
  }

  /// The protocol 4 wire form of a permission decision: `approved` becomes
  /// `approve-once` and every `denied-*` kind becomes `reject` (with
  /// [PermissionRequestResult.feedback]); other kinds are sent with their
  /// [PermissionRequestResult.extra] fields.
  static Map<String, dynamic> _permissionDecisionToWire(
      PermissionRequestResult result) {
    final kind = result.kind;
    if (kind == 'approved') {
      return const <String, dynamic>{'kind': PermissionResultKind.approveOnce};
    }
    if (kind == PermissionResultKind.reject || kind.startsWith('denied')) {
      return <String, dynamic>{
        'kind': PermissionResultKind.reject,
        if (result.feedback != null) 'feedback': result.feedback,
      };
    }
    return <String, dynamic>{...?result.extra, 'kind': kind};
  }

  /// Answers an `elicitation.requested` event with
  /// `session.ui.handlePendingElicitation`; a failing handler cancels.
  Future<void> _handleElicitationRequest(
      String requestId, Map<String, dynamic> data) async {
    final handler = _elicitationHandler;
    if (handler == null) return;
    try {
      final schema = data['requestedSchema'];
      final meta = data['_meta'];
      final result = await handler(ElicitationContext(
        sessionId: sessionId,
        message: data['message'] as String? ?? '',
        requestedSchema: schema is Map<String, dynamic> ? schema : null,
        mode: data['mode'] as String?,
        elicitationSource: data['elicitationSource'] as String?,
        url: data['url'] as String?,
        requestId: requestId,
        meta: meta is Map<String, dynamic> ? meta : null,
      ));
      if (_closed) return;
      await _connection.sendRequest('session.ui.handlePendingElicitation', {
        'sessionId': sessionId,
        'requestId': requestId,
        'result': <String, dynamic>{
          'action': result.action,
          if (result.content != null) 'content': result.content,
          if (result.meta != null) '_meta': result.meta,
        },
      });
    } catch (_) {
      if (_closed) return;
      try {
        await _connection.sendRequest('session.ui.handlePendingElicitation', {
          'sessionId': sessionId,
          'requestId': requestId,
          'result': const <String, dynamic>{'action': 'cancel'},
        });
      } catch (_) {
        // Connection lost or the request is gone: nothing left to do.
      }
    }
  }

  /// Runs the registered handler for a `command.execute` event and answers
  /// with `session.commands.handlePendingCommand` (with `error` when the
  /// handler fails or no handler is registered for the command).
  Future<void> _executeCommandAndRespond(
      String requestId, Map<String, dynamic> data) async {
    final commandName = data['commandName'] as String? ?? '';
    final handler = _commandHandlers[commandName];
    if (handler == null) {
      await _sendPendingCommandAnswer(
          requestId, 'Unknown command: $commandName');
      return;
    }
    try {
      await handler(CommandContext(
        sessionId: sessionId,
        command: data['command'] as String? ?? '',
        commandName: commandName,
        args: data['args'] as String? ?? '',
      ));
      if (_closed) return;
      await _connection.sendRequest('session.commands.handlePendingCommand', {
        'sessionId': sessionId,
        'requestId': requestId,
      });
    } catch (error) {
      if (_closed) return;
      await _sendPendingCommandAnswer(requestId, _errorMessage(error));
    }
  }

  Future<void> _sendPendingCommandAnswer(String requestId, String error) async {
    try {
      await _connection.sendRequest('session.commands.handlePendingCommand', {
        'sessionId': sessionId,
        'requestId': requestId,
        'error': error,
      });
    } catch (_) {
      // Connection lost or the request is gone: nothing left to do.
    }
  }

  /// Answers an `mcp.oauth_required` event with
  /// `session.mcp.oauth.handlePendingRequest`: the handler's token as
  /// `{kind: "token", accessToken}`, otherwise `{kind: "cancelled"}`.
  Future<void> _executeMcpAuthAndRespond(
      String requestId, Map<String, dynamic> data) async {
    final handler = _mcpAuthHandler;
    if (handler == null) return;
    Map<String, dynamic> response = const {'kind': 'cancelled'};
    try {
      final token = await handler(
        data,
        SessionInvocationContext(sessionId: sessionId, requestId: requestId),
      );
      if (token != null && token.isNotEmpty) {
        response = {'kind': 'token', 'accessToken': token};
      }
    } catch (_) {
      // A failing handler cancels the request.
    }
    if (_closed) return;
    for (final result in [response, const {'kind': 'cancelled'}]) {
      try {
        await _connection.sendRequest('session.mcp.oauth.handlePendingRequest', {
          'sessionId': sessionId,
          'requestId': requestId,
          'result': result,
        });
        return;
      } catch (_) {
        if (_closed || result['kind'] == 'cancelled') return;
      }
    }
  }

  /// A non-empty message for an error answer.
  static String _errorMessage(Object error) {
    final message = error.toString();
    return message.isEmpty ? 'Error' : message;
  }

  // -------------------------------------------------------------------------
  // Legacy: direct permission handler call (kept for source compatibility)
  // -------------------------------------------------------------------------

  /// Runs the registered permission handler for a raw permission request.
  ///
  /// No longer used by the client: SDK protocol 4 delivers permission
  /// prompts as `permission.requested` events, which the session answers
  /// itself with `session.permissions.handlePendingPermissionRequest`.
  @Deprecated('Permission prompts arrive as permission.requested events and '
      'are answered by the session; this method is no longer called.')
  Future<PermissionRequestResult> handlePermissionRequest(
      dynamic rawRequest) async {
    if (_permissionHandler == null) {
      return const PermissionRequestResult(
        kind: 'denied-no-approval-rule-and-could-not-request-from-user',
      );
    }

    try {
      final request = PermissionRequest.fromJson(
          rawRequest as Map<String, dynamic>);
      return await _permissionHandler!(
        request,
        SessionInvocationContext(sessionId: sessionId),
      );
    } catch (_) {
      return const PermissionRequestResult(
        kind: 'denied-no-approval-rule-and-could-not-request-from-user',
      );
    }
  }

  // -------------------------------------------------------------------------
  // Internal: User input handling (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Handles a user input request from the CLI server.
  Future<UserInputResponse> handleUserInputRequest(
      UserInputRequest request) async {
    if (_userInputHandler == null) {
      throw Exception('User input requested but no handler registered');
    }

    return await _userInputHandler!(
      request,
      SessionInvocationContext(sessionId: sessionId),
    );
  }

  // -------------------------------------------------------------------------
  // Internal: Hooks handling (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Handles a hooks invocation from the CLI server.
  Future<dynamic> handleHooksInvoke(String hookType, dynamic input) async {
    if (_hooks == null) return null;

    final context = SessionInvocationContext(sessionId: sessionId);
    final inputMap = input as Map<String, dynamic>? ?? {};

    try {
      switch (hookType) {
        case 'preToolUse':
          if (_hooks!.onPreToolUse == null) return null;
          final result = await _hooks!.onPreToolUse!(
            PreToolUseHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'postToolUse':
          if (_hooks!.onPostToolUse == null) return null;
          final result = await _hooks!.onPostToolUse!(
            PostToolUseHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'preMcpToolCall':
          if (_hooks!.onPreMcpToolCall == null) return null;
          return await _hooks!.onPreMcpToolCall!(inputMap, context);

        case 'userPromptSubmitted':
          if (_hooks!.onUserPromptSubmitted == null) return null;
          final result = await _hooks!.onUserPromptSubmitted!(
            UserPromptSubmittedHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'userPromptTransformed':
          if (_hooks!.onUserPromptTransformed == null) return null;
          final result = await _hooks!.onUserPromptTransformed!(
            UserPromptSubmittedHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'sessionStart':
          if (_hooks!.onSessionStart == null) return null;
          final result = await _hooks!.onSessionStart!(
            SessionStartHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'sessionEnd':
          if (_hooks!.onSessionEnd == null) return null;
          final result = await _hooks!.onSessionEnd!(
            SessionEndHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'errorOccurred':
          if (_hooks!.onErrorOccurred == null) return null;
          final result = await _hooks!.onErrorOccurred!(
            ErrorOccurredHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'subagentStart':
          if (_hooks!.onSubagentStart == null) return null;
          final result = await _hooks!.onSubagentStart!(
            SubagentStartHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        case 'subagentStop':
          if (_hooks!.onSubagentStop == null) return null;
          final result = await _hooks!.onSubagentStop!(
            SubagentStopHookInput.fromJson(inputMap),
            context,
          );
          return result?.toJson();

        default:
          return null;
      }
    } catch (_) {
      return null;
    }
  }

  // -------------------------------------------------------------------------
  // Internal: Exit Plan Mode handling (called by CopilotClient)
  // -------------------------------------------------------------------------

  /// Handles an exit-plan-mode request from the CLI server.
  Future<ExitPlanModeResult> handleExitPlanModeRequest(
      ExitPlanModeRequest request) async {
    if (_exitPlanModeHandler == null) {
      return const ExitPlanModeResult(approved: true);
    }
    return await _exitPlanModeHandler!(
      request,
      SessionInvocationContext(sessionId: sessionId),
    );
  }

  // -------------------------------------------------------------------------
  // Internal: Trace Context helper
  // -------------------------------------------------------------------------

  /// Returns the current W3C Trace Context, or an empty map if unavailable.
  Future<Map<String, dynamic>> _getTraceContext() async {
    if (_traceContextProvider == null) return {};
    try {
      final ctx = await _traceContextProvider!();
      return ctx.toJson();
    } catch (_) {
      return {};
    }
  }
}
