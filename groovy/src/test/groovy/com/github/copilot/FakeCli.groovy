/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot

import groovy.json.JsonOutput
import groovy.json.JsonSlurper

import java.nio.charset.StandardCharsets
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

/**
 * A TCP JSON-RPC server that plays the Copilot CLI in unit tests. The SDK connects to it with
 * {@code cliUrl}. It records every request the SDK sends, answers them with a responder closure,
 * and can push session events and server-to-client requests to the SDK.
 */
class FakeCli implements Closeable {
    final ServerSocket server = new ServerSocket(0)
    final List<Map<String, Object>> requests = new CopyOnWriteArrayList<>()
    /** (FakeCli cli, String method, Map params) -> answer map ({@code [result: ...]} or {@code [error: ...]}), or null for the default. */
    private final Closure responder
    private final CompletableFuture<OutputStream> out = new CompletableFuture<>()
    private final Object writeLock = new Object()
    private final ConcurrentHashMap<Object, CompletableFuture<Map>> pending = new ConcurrentHashMap<>()
    private final AtomicInteger nextId = new AtomicInteger()

    FakeCli(Closure responder = null) {
        this.responder = responder
        Thread thread = new Thread({ serve() } as Runnable, 'fake-copilot-cli')
        thread.daemon = true
        thread.start()
    }

    String getUrl() { "localhost:${server.localPort}" }

    static Map<String, Object> defaultAnswer(String method, Map params) {
        switch (method) {
            case 'ping': return [result: [message: 'pong', timestamp: '2026-01-01T00:00:00Z', protocolVersion: 4]]
            case 'session.create': return [result: [sessionId: params?.sessionId ?: 'session-1']]
            case 'session.resume': return [result: [sessionId: params?.sessionId]]
            default: return [result: [success: true]]
        }
    }

    private void serve() {
        try {
            Socket socket = server.accept()
            out.complete(socket.outputStream)
            InputStream input = new BufferedInputStream(socket.inputStream)
            while (true) {
                Map msg = readFrame(input)
                if (msg == null) break
                if (msg.method && msg.containsKey('id')) {
                    Map params = (Map) (msg.params ?: [:])
                    Map answer = (Map) responder?.call(this, msg.method, params) ?: defaultAnswer((String) msg.method, params)
                    requests << ([method: msg.method, params: params] as Map<String, Object>)
                    write([jsonrpc: '2.0', id: msg.id] + answer)
                } else if (msg.method) {
                    requests << ([method: msg.method, params: msg.params] as Map<String, Object>)
                } else {
                    pending.remove(msg.id)?.complete(msg)
                }
            }
        } catch (IOException ignored) {
            // Closed.
        }
    }

    private static Map readFrame(InputStream input) {
        StringBuilder header = new StringBuilder()
        int c
        while ((c = input.read()) != -1) {
            if (c == 10) break
            if (c != 13) header.append((char) c)
        }
        if (c == -1) return null
        int length = header.toString().substring('Content-Length:'.length()).trim() as int
        while ((c = input.read()) != -1 && c != 10) { /* blank line */ }
        byte[] body = new byte[length]
        int read = 0
        while (read < length) {
            int n = input.read(body, read, length - read)
            if (n < 0) return null
            read += n
        }
        (Map) new JsonSlurper().parse(body)
    }

    void write(Map message) {
        byte[] payload = JsonOutput.toJson(message).getBytes(StandardCharsets.UTF_8)
        OutputStream stream = out.get(5, TimeUnit.SECONDS)
        synchronized (writeLock) {
            stream.write("Content-Length: ${payload.length}\r\n\r\n".toString().getBytes(StandardCharsets.UTF_8))
            stream.write(payload)
            stream.flush()
        }
    }

    /** Pushes a {@code session.event} notification. */
    void sendEvent(String sessionId, Map event) {
        write([jsonrpc: '2.0', method: 'session.event', params: [sessionId: sessionId, event: event]])
    }

    /** Sends a server-to-client request with a numeric id, like the CLI; returns the SDK's response message. */
    Map request(String method, Map params, long timeoutMs = 5000) {
        int id = nextId.incrementAndGet()
        CompletableFuture<Map> response = new CompletableFuture<>()
        pending.put(id, response)
        write([jsonrpc: '2.0', id: id, method: method, params: params])
        response.get(timeoutMs, TimeUnit.MILLISECONDS)
    }

    /** The recorded requests the SDK sent with {@code method}. */
    List<Map<String, Object>> requestsOf(String method) {
        requests.findAll { it.method == method }
    }

    /** Waits until {@code count} requests with {@code method} were recorded; returns them (possibly fewer after the timeout). */
    List<Map<String, Object>> await(String method, int count = 1, long timeoutMs = 5000) {
        long deadline = System.currentTimeMillis() + timeoutMs
        while (requestsOf(method).size() < count && System.currentTimeMillis() < deadline) {
            Thread.sleep(10)
        }
        requestsOf(method)
    }

    /** The params of the first request with {@code method}. */
    Map paramsOf(String method) {
        (Map) await(method).find()?.params
    }

    /** The params of the requests with {@code method}, keyed by their {@code requestId}. */
    Map<String, Map> answersByRequest(String method, int count) {
        await(method, count).collectEntries { [(it.params.requestId): it.params] }
    }

    @Override
    void close() {
        server.close()
    }
}
