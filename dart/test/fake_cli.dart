// Copyright (c) Microsoft Corporation. All rights reserved.

/// A fake Copilot CLI for unit tests: a TCP JSON-RPC peer (Content-Length
/// framing) that a [CopilotClient] reaches through `cliUrl`. It records the
/// client's requests, answers them with per-method responders, and sends
/// `session.event` notifications and server-to-client requests.

import 'dart:async';
import 'dart:convert';
import 'dart:io';

/// Thrown by a [FakeCli] responder to answer with a JSON-RPC error.
class FakeRpcError implements Exception {
  final int code;
  final String message;
  const FakeRpcError(this.code, this.message);
}

typedef FakeResponder = FutureOr<dynamic> Function(Map<String, dynamic> params);

class FakeCli {
  FakeCli._(this._server);

  final ServerSocket _server;
  Socket? _socket;
  final List<int> _buffer = [];
  final List<Map<String, dynamic>> _received = [];
  final StreamController<void> _receivedSignal =
      StreamController<void>.broadcast();
  final Map<int, Completer<Map<String, dynamic>>> _pendingCalls = {};
  int _nextId = 1;
  int _nextEventId = 1;

  /// Answers for the client's requests by method; unknown methods get `{}`.
  final Map<String, FakeResponder> responders = {};

  static Future<FakeCli> start() async {
    final server = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
    final cli = FakeCli._(server);
    server.listen((socket) {
      cli._socket = socket;
      socket.listen(cli._onData, onError: (_) {}, cancelOnError: true);
    });
    cli.responders['ping'] = (_) => {
          'message': 'pong',
          'timestamp': '2026-11-25T00:00:00.000Z',
          'protocolVersion': 4,
        };
    cli.responders['session.create'] = (p) => {'sessionId': p['sessionId']};
    cli.responders['session.resume'] = (p) => {'sessionId': p['sessionId']};
    return cli;
  }

  /// The `cliUrl` the client connects to.
  String get cliUrl => '127.0.0.1:${_server.port}';

  Future<void> close() async {
    _socket?.destroy();
    await _server.close();
  }

  /// Params of every request received for [method], in order.
  List<Map<String, dynamic>> requests(String method) => _received
      .where((m) => m['method'] == method)
      .map((m) => m['params'] as Map<String, dynamic>? ?? <String, dynamic>{})
      .toList();

  /// Waits until [count] requests for [method] arrived and returns the
  /// params of the [count]th one.
  Future<Map<String, dynamic>> waitFor(String method, {int count = 1}) async {
    if (requests(method).length < count) {
      await _receivedSignal.stream
          .firstWhere((_) => requests(method).length >= count)
          .timeout(const Duration(seconds: 10));
    }
    return requests(method)[count - 1];
  }

  /// Sends a `session.event` notification with an envelope.
  void sendEvent(
    String sessionId,
    String type,
    Map<String, dynamic> data, {
    Map<String, dynamic> envelope = const {},
  }) {
    _write({
      'jsonrpc': '2.0',
      'method': 'session.event',
      'params': {
        'sessionId': sessionId,
        'event': {
          'id': 'event-${_nextEventId++}',
          'timestamp': '2026-11-25T00:00:00.000Z',
          'parentId': null,
          ...envelope,
          'type': type,
          'data': data,
        },
      },
    });
  }

  /// Sends a server-to-client request and returns the client's response
  /// message (with `result` or `error`).
  Future<Map<String, dynamic>> call(String method, Map<String, dynamic> params) {
    final id = _nextId++;
    final completer = Completer<Map<String, dynamic>>();
    _pendingCalls[id] = completer;
    _write({'jsonrpc': '2.0', 'id': id, 'method': method, 'params': params});
    return completer.future.timeout(const Duration(seconds: 10));
  }

  void _write(Map<String, dynamic> message) {
    final body = utf8.encode(jsonEncode(message));
    _socket!.add(ascii.encode('Content-Length: ${body.length}\r\n\r\n'));
    _socket!.add(body);
  }

  void _onData(List<int> chunk) {
    _buffer.addAll(chunk);
    while (true) {
      final separator = _separatorIndex();
      if (separator < 0) return;
      final header = ascii.decode(_buffer.sublist(0, separator));
      final length = int.parse(RegExp(r'Content-Length:\s*(\d+)',
              caseSensitive: false)
          .firstMatch(header)!
          .group(1)!);
      final start = separator + 4;
      if (_buffer.length < start + length) return;
      final body = utf8.decode(_buffer.sublist(start, start + length));
      _buffer.removeRange(0, start + length);
      _handle(jsonDecode(body) as Map<String, dynamic>);
    }
  }

  int _separatorIndex() {
    for (var i = 0; i + 3 < _buffer.length; i++) {
      if (_buffer[i] == 13 &&
          _buffer[i + 1] == 10 &&
          _buffer[i + 2] == 13 &&
          _buffer[i + 3] == 10) {
        return i;
      }
    }
    return -1;
  }

  void _handle(Map<String, dynamic> message) {
    if (message.containsKey('method') && message.containsKey('id')) {
      _received.add(message);
      _receivedSignal.add(null);
      unawaited(_respond(message));
    } else if (message.containsKey('id')) {
      _pendingCalls.remove(message['id'])?.complete(message);
    }
  }

  Future<void> _respond(Map<String, dynamic> message) async {
    final params = message['params'] is Map<String, dynamic>
        ? message['params'] as Map<String, dynamic>
        : <String, dynamic>{};
    final responder = responders[message['method']];
    try {
      final result =
          responder == null ? <String, dynamic>{} : await responder(params);
      _write({'jsonrpc': '2.0', 'id': message['id'], 'result': result});
    } on FakeRpcError catch (e) {
      _write({
        'jsonrpc': '2.0',
        'id': message['id'],
        'error': {'code': e.code, 'message': e.message},
      });
    }
  }
}
