/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

package com.github.copilot

import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonObjectBuilder
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.booleanOrNull
import kotlinx.serialization.json.buildJsonObject
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.put
import kotlinx.serialization.json.Json
import java.io.BufferedInputStream
import java.io.InputStream
import java.io.OutputStream
import java.net.InetAddress
import java.net.ServerSocket
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

/**
 * A scripted stand-in for the Copilot CLI: speaks Content-Length framed JSON-RPC on a loopback
 * socket, records the SDK's requests, answers them (per-method handlers or defaults), and sends
 * session events and server-to-client requests on demand.
 */
internal class FakeCli : AutoCloseable {
    /** Thrown by a method handler to answer with a JSON-RPC error. */
    class RpcError(val code: Int, override val message: String) : RuntimeException(message)

    private val server = ServerSocket(0, 50, InetAddress.getLoopbackAddress())
    val port: Int = server.localPort
    private val received = CopyOnWriteArrayList<JsonObject>()
    private val handlers = ConcurrentHashMap<String, (JsonObject) -> JsonElement>()
    private val pendingReplies = ConcurrentHashMap<String, CompletableFuture<JsonObject>>()
    private val nextId = AtomicInteger(1000)
    private val writeLock = Any()

    @Volatile
    private var socket: Socket? = null

    @Volatile
    private var output: OutputStream? = null

    init {
        Thread({ serve() }, "fake-cli").apply { isDaemon = true }.start()
    }

    /** Answers [method] with [handler]'s result; throw [RpcError] to answer with an error. */
    fun on(method: String, handler: (JsonObject) -> JsonElement) {
        handlers[method] = handler
    }

    /** The params of every [method] request received so far, in arrival order. */
    fun requests(method: String): List<JsonObject> =
        received.filter { it.str("method") == method }.map { it.obj("params") }

    /** Waits for a [method] request whose params match [predicate] and returns its params. */
    fun awaitRequest(method: String, timeoutMs: Long = 30_000, predicate: (JsonObject) -> Boolean = { true }): JsonObject {
        val deadline = System.currentTimeMillis() + timeoutMs
        while (System.currentTimeMillis() < deadline) {
            requests(method).firstOrNull(predicate)?.let { return it }
            Thread.sleep(10)
        }
        throw AssertionError("No matching $method request within ${timeoutMs}ms; received ${received.map { it.str("method") }}")
    }

    /** Waits until [count] [method] requests arrived and returns their params. */
    fun awaitRequests(method: String, count: Int, timeoutMs: Long = 30_000): List<JsonObject> {
        val deadline = System.currentTimeMillis() + timeoutMs
        while (System.currentTimeMillis() < deadline) {
            val matching = requests(method)
            if (matching.size >= count) return matching
            Thread.sleep(10)
        }
        throw AssertionError("Expected $count $method requests within ${timeoutMs}ms, got ${requests(method)}")
    }

    /** Sends a JSON-RPC notification to the SDK. */
    fun notify(method: String, params: JsonObject) = write(buildJsonObject {
        put("jsonrpc", "2.0")
        put("method", method)
        put("params", params)
    })

    /** Sends a `session.event` notification; [envelope] adds envelope members such as `agentId`. */
    fun event(sessionId: String, type: String, data: JsonObject, envelope: JsonObjectBuilder.() -> Unit = {}) =
        notify("session.event", buildJsonObject {
            put("sessionId", sessionId)
            put("event", buildJsonObject {
                put("type", type)
                put("id", "evt-${nextId.incrementAndGet()}")
                put("timestamp", "2026-11-25T00:00:00.000Z")
                envelope()
                put("data", data)
            })
        })

    /** Sends a server-to-client request and returns the SDK's response message. */
    fun request(method: String, params: JsonObject, timeoutMs: Long = 30_000): JsonObject {
        val id = nextId.incrementAndGet()
        val reply = CompletableFuture<JsonObject>()
        pendingReplies[id.toString()] = reply
        write(buildJsonObject {
            put("jsonrpc", "2.0")
            put("id", id)
            put("method", method)
            put("params", params)
        })
        return reply.get(timeoutMs, TimeUnit.MILLISECONDS)
    }

    override fun close() {
        try { socket?.close() } catch (_: Exception) {}
        try { server.close() } catch (_: Exception) {}
    }

    private fun serve() {
        try {
            val accepted = server.accept()
            socket = accepted
            output = accepted.getOutputStream()
            val input = BufferedInputStream(accepted.getInputStream())
            while (true) {
                val message = read(input) ?: break
                val method = message.str("method")
                val id = message["id"]
                if (method != null && id != null) {
                    received.add(message)
                    val params = message["params"] as? JsonObject ?: JsonObject(emptyMap())
                    val reply = try {
                        val result = handlers[method]?.invoke(params) ?: defaultResult(method, params)
                        buildJsonObject {
                            put("jsonrpc", "2.0")
                            put("id", id)
                            put("result", result)
                        }
                    } catch (e: RpcError) {
                        buildJsonObject {
                            put("jsonrpc", "2.0")
                            put("id", id)
                            put("error", buildJsonObject {
                                put("code", e.code)
                                put("message", e.message)
                            })
                        }
                    }
                    write(reply)
                } else if (method == null && id is JsonPrimitive) {
                    pendingReplies.remove(id.content)?.complete(message)
                }
            }
        } catch (_: Exception) {
            // The socket closed.
        }
    }

    private fun defaultResult(method: String, params: JsonObject): JsonElement = when (method) {
        "ping" -> buildJsonObject {
            put("message", "pong")
            put("timestamp", "0")
            put("protocolVersion", 4)
        }
        "session.create", "session.resume" -> buildJsonObject { params.str("sessionId")?.let { put("sessionId", it) } }
        "session.permissions.getCapabilities" -> buildJsonObject {
            put("assistedApproval", false)
            put("bypassPermissions", false)
        }
        else -> buildJsonObject { put("success", true) }
    }

    private fun write(message: JsonObject) {
        val body = message.toString().toByteArray(StandardCharsets.UTF_8)
        synchronized(writeLock) {
            val out = output ?: throw IllegalStateException("No SDK client is connected")
            out.write("Content-Length: ${body.size}\r\n\r\n".toByteArray(StandardCharsets.US_ASCII))
            out.write(body)
            out.flush()
        }
    }

    private fun read(input: InputStream): JsonObject? {
        var length = -1
        while (true) {
            val line = readLine(input) ?: return null
            if (line.isEmpty()) break
            if (line.startsWith("Content-Length:", ignoreCase = true)) length = line.substringAfter(':').trim().toInt()
        }
        if (length < 0) return null
        val body = ByteArray(length)
        var read = 0
        while (read < length) {
            val n = input.read(body, read, length - read)
            if (n < 0) return null
            read += n
        }
        return Json.parseToJsonElement(String(body, StandardCharsets.UTF_8)).jsonObject
    }

    private fun readLine(input: InputStream): String? {
        val line = StringBuilder()
        while (true) {
            val c = input.read()
            if (c < 0) return if (line.isEmpty()) null else line.toString()
            if (c == '\n'.code) return line.toString()
            if (c != '\r'.code) line.append(c.toChar())
        }
    }
}

internal fun JsonObject.str(key: String): String? = (this[key] as? JsonPrimitive)?.takeIf { it.isString }?.content

internal fun JsonObject.obj(key: String): JsonObject = this[key] as? JsonObject ?: error("No object \"$key\" in $this")

internal fun JsonObject.arr(key: String): JsonArray = this[key] as? JsonArray ?: error("No array \"$key\" in $this")

internal fun JsonObject.bool(key: String): Boolean? = (this[key] as? JsonPrimitive)?.booleanOrNull
