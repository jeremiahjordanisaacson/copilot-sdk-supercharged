/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import com.fasterxml.jackson.databind.ObjectMapper;

import java.io.BufferedInputStream;
import java.io.EOFException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

/**
 * A scripted stand-in for the Copilot CLI: a loopback TCP server speaking Content-Length framed
 * JSON-RPC, so tests drive the real {@link CopilotClient} through its public API
 * ({@code cliUrl}). It records every client request, answers them with per-method responders
 * (defaults: {@code ping} reports protocol 4, {@code session.create}/{@code session.resume} echo
 * the session ID, everything else answers {@code {}}), and can push session events and
 * server-to-client requests.
 */
final class FakeCliServer implements AutoCloseable {
    /** A responder result that answers with a JSON-RPC error. */
    static final class RpcError {
        final int code;
        final String message;

        RpcError(int code, String message) {
            this.code = code;
            this.message = message;
        }
    }

    private final ObjectMapper mapper = new ObjectMapper();
    private final ServerSocket server;
    private final CompletableFuture<OutputStream> output = new CompletableFuture<>();
    private final Object writeLock = new Object();
    private final List<Map<String, Object>> requests = new CopyOnWriteArrayList<>();
    private final Map<String, Function<Map<String, Object>, Object>> responders = new ConcurrentHashMap<>();
    private final Map<String, CompletableFuture<Map<String, Object>>> serverRequests = new ConcurrentHashMap<>();
    private final AtomicInteger nextId = new AtomicInteger(1);
    private volatile Socket socket;

    FakeCliServer() throws IOException {
        server = new ServerSocket(0, 1, InetAddress.getLoopbackAddress());
        Thread acceptor = new Thread(this::serve, "fake-cli-server");
        acceptor.setDaemon(true);
        acceptor.start();
        respond("ping", params -> Map.of("message", "pong", "timestamp", 0, "protocolVersion", 4));
        respond("session.create", FakeCliServer::sessionResult);
        respond("session.resume", FakeCliServer::sessionResult);
    }

    /** The {@code cliUrl} that connects to this server. */
    String url() {
        return "127.0.0.1:" + server.getLocalPort();
    }

    /** Sets the responder of a request method (return {@link RpcError} to answer with an error). */
    void respond(String method, Function<Map<String, Object>, Object> responder) {
        responders.put(method, responder);
    }

    /** Every client request of a method received so far, in order (their {@code params}). */
    List<Map<String, Object>> requests(String method) {
        List<Map<String, Object>> matching = new ArrayList<>();
        for (Map<String, Object> request : requests) {
            if (method.equals(request.get("method"))) matching.add(params(request));
        }
        return matching;
    }

    /** Every client request method received so far, in order. */
    List<String> methods() {
        List<String> methods = new ArrayList<>();
        for (Map<String, Object> request : requests) methods.add(String.valueOf(request.get("method")));
        return methods;
    }

    /** Waits until at least {@code count} requests of a method arrived and returns their params. */
    List<Map<String, Object>> awaitRequests(String method, int count) throws InterruptedException {
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
        while (System.nanoTime() < deadline) {
            List<Map<String, Object>> matching = requests(method);
            if (matching.size() >= count) return matching;
            Thread.sleep(5);
        }
        throw new AssertionError("timed out waiting for " + count + " " + method + " request(s); got " + methods());
    }

    /** Waits for the first request of a method and returns its params. */
    Map<String, Object> awaitRequest(String method) throws InterruptedException {
        return awaitRequests(method, 1).get(0);
    }

    /** Sends a {@code session.event} notification with a generated envelope. */
    void sendEvent(String sessionId, String type, Map<String, Object> data) throws IOException {
        Map<String, Object> event = new HashMap<>();
        event.put("type", type);
        event.put("data", data);
        event.put("id", "event-" + nextId.getAndIncrement());
        event.put("timestamp", "2026-11-25T00:00:00.000Z");
        sendEvent(sessionId, event);
    }

    /** Sends a {@code session.event} notification with a complete event envelope. */
    void sendEvent(String sessionId, Map<String, Object> event) throws IOException {
        Map<String, Object> params = new HashMap<>();
        params.put("sessionId", sessionId);
        params.put("event", event);
        Map<String, Object> message = new HashMap<>();
        message.put("jsonrpc", "2.0");
        message.put("method", "session.event");
        message.put("params", params);
        write(message);
    }

    /** Sends a server-to-client request; the future completes with the client's response message. */
    CompletableFuture<Map<String, Object>> sendRequest(String method, Map<String, Object> params) throws IOException {
        int id = nextId.getAndIncrement();
        CompletableFuture<Map<String, Object>> response = new CompletableFuture<>();
        serverRequests.put(String.valueOf(id), response);
        Map<String, Object> message = new HashMap<>();
        message.put("jsonrpc", "2.0");
        message.put("id", id);
        message.put("method", method);
        message.put("params", params);
        write(message);
        return response;
    }

    @Override
    public void close() throws IOException {
        server.close();
        Socket current = socket;
        if (current != null) current.close();
    }

    private static Object sessionResult(Map<String, Object> params) {
        Map<String, Object> result = new HashMap<>();
        result.put("sessionId", params.get("sessionId"));
        return result;
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Object> params(Map<String, Object> message) {
        Object params = message.get("params");
        return params instanceof Map ? (Map<String, Object>) params : new HashMap<>();
    }

    private void serve() {
        try {
            socket = server.accept();
            output.complete(socket.getOutputStream());
            InputStream input = new BufferedInputStream(socket.getInputStream());
            while (true) {
                Map<String, Object> message = read(input);
                if (message == null) return;
                handle(message);
            }
        } catch (IOException e) {
            output.completeExceptionally(e);
        }
    }

    private void handle(Map<String, Object> message) throws IOException {
        if (message.containsKey("method")) {
            requests.add(message);
            if (!message.containsKey("id")) return;
            Function<Map<String, Object>, Object> responder = responders.get((String) message.get("method"));
            Object result = responder != null ? responder.apply(params(message)) : new HashMap<String, Object>();
            Map<String, Object> response = new HashMap<>();
            response.put("jsonrpc", "2.0");
            response.put("id", message.get("id"));
            if (result instanceof RpcError) {
                Map<String, Object> error = new HashMap<>();
                error.put("code", ((RpcError) result).code);
                error.put("message", ((RpcError) result).message);
                response.put("error", error);
            } else {
                response.put("result", result);
            }
            write(response);
        } else {
            CompletableFuture<Map<String, Object>> pending = serverRequests.remove(String.valueOf(message.get("id")));
            if (pending != null) pending.complete(message);
        }
    }

    private void write(Map<String, Object> message) throws IOException {
        OutputStream stream;
        try {
            stream = output.get(10, TimeUnit.SECONDS);
        } catch (Exception e) {
            throw new IOException("client never connected", e);
        }
        byte[] content = mapper.writeValueAsBytes(message);
        byte[] header = ("Content-Length: " + content.length + "\r\n\r\n").getBytes(StandardCharsets.UTF_8);
        synchronized (writeLock) {
            stream.write(header);
            stream.write(content);
            stream.flush();
        }
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> read(InputStream input) throws IOException {
        int contentLength = -1;
        StringBuilder line = new StringBuilder();
        while (true) {
            int c = input.read();
            if (c == -1) return null;
            if (c == '\n') {
                String header = line.toString().trim();
                line.setLength(0);
                if (header.isEmpty()) break;
                if (header.toLowerCase().startsWith("content-length:")) {
                    contentLength = Integer.parseInt(header.substring("content-length:".length()).trim());
                }
            } else if (c != '\r') {
                line.append((char) c);
            }
        }
        byte[] content = new byte[contentLength];
        int offset = 0;
        while (offset < contentLength) {
            int read = input.read(content, offset, contentLength - offset);
            if (read == -1) throw new EOFException();
            offset += read;
        }
        return mapper.readValue(content, Map.class);
    }
}
