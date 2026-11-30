// Copyright (c) Microsoft Corporation. All rights reserved.

package com.github.copilot

import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*

import java.io.{BufferedInputStream, InputStream, OutputStream}
import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, CopyOnWriteArrayList, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

/**
 * A scripted stand-in for the Copilot CLI: speaks Content-Length framed JSON-RPC on a loopback
 * socket, records the SDK's requests, answers them (per-method handlers or defaults), and sends
 * session events and server-to-client requests on demand.
 */
final class FakeCli extends AutoCloseable:
  private val server = new ServerSocket(0, 50, InetAddress.getLoopbackAddress)
  val port: Int = server.getLocalPort
  private val received = new CopyOnWriteArrayList[Json]()
  private val handlers = new ConcurrentHashMap[String, Json => Json]()
  private val pendingReplies = new ConcurrentHashMap[String, CompletableFuture[Json]]()
  private val nextId = new AtomicInteger(1000)
  private val writeLock = new Object
  @volatile private var socket: Option[Socket] = None
  @volatile private var output: Option[OutputStream] = None

  private val thread = new Thread(() => serve(), "fake-cli")
  thread.setDaemon(true)
  thread.start()

  /** Answers `method` with `handler`'s result; throw [[FakeCli.RpcError]] to answer with an error. */
  def on(method: String)(handler: Json => Json): Unit =
    handlers.put(method, handler)

  /** The params of every `method` request received so far, in arrival order. */
  def requests(method: String): List[Json] =
    received.asScala.toList
      .filter(_.hcursor.get[String]("method").contains(method))
      .map(_.hcursor.downField("params").focus.getOrElse(Json.obj()))

  /** Waits for a `method` request whose params match `predicate` and returns its params. */
  def awaitRequestWhere(method: String, timeoutMs: Long = 30000)(predicate: Json => Boolean): Json =
    val deadline = System.currentTimeMillis() + timeoutMs
    var found: Option[Json] = None
    while found.isEmpty && System.currentTimeMillis() < deadline do
      found = requests(method).find(predicate)
      if found.isEmpty then Thread.sleep(10)
    found.getOrElse(throw new AssertionError(
      s"No matching $method request within ${timeoutMs}ms; received ${received.asScala.map(_.hcursor.get[String]("method"))}"
    ))

  /** Waits for a `method` request and returns its params. */
  def awaitRequest(method: String): Json = awaitRequestWhere(method)(_ => true)

  /** Waits until `count` `method` requests arrived and returns their params. */
  def awaitRequests(method: String, count: Int, timeoutMs: Long = 30000): List[Json] =
    val deadline = System.currentTimeMillis() + timeoutMs
    while requests(method).size < count && System.currentTimeMillis() < deadline do Thread.sleep(10)
    val matching = requests(method)
    if matching.size < count then throw new AssertionError(s"Expected $count $method requests, got $matching")
    matching

  /** Sends a JSON-RPC notification to the SDK. */
  def notify(method: String, params: Json): Unit =
    write(Json.obj("jsonrpc" -> "2.0".asJson, "method" -> method.asJson, "params" -> params))

  /** Sends a `session.event` notification; `envelope` adds envelope members such as `agentId`. */
  def event(sessionId: String, tpe: String, data: Json, envelope: Json = Json.obj()): Unit =
    notify("session.event", Json.obj(
      "sessionId" -> sessionId.asJson,
      "event" -> Json.obj(
        "type" -> tpe.asJson,
        "id" -> s"evt-${nextId.incrementAndGet()}".asJson,
        "timestamp" -> "2026-11-25T00:00:00.000Z".asJson,
        "data" -> data
      ).deepMerge(envelope)
    ))

  /** Sends a server-to-client request and returns the SDK's response message. */
  def request(method: String, params: Json, timeoutMs: Long = 30000): Json =
    val id = nextId.incrementAndGet()
    val reply = new CompletableFuture[Json]()
    pendingReplies.put(id.toString, reply)
    write(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "method" -> method.asJson, "params" -> params))
    reply.get(timeoutMs, TimeUnit.MILLISECONDS)

  override def close(): Unit =
    socket.foreach(s => try s.close() catch case _: Exception => ())
    try server.close() catch case _: Exception => ()

  private def serve(): Unit =
    try
      val accepted = server.accept()
      socket = Some(accepted)
      output = Some(accepted.getOutputStream)
      val input = new BufferedInputStream(accepted.getInputStream)
      var running = true
      while running do
        read(input) match
          case None => running = false
          case Some(message) =>
            val c = message.hcursor
            val method = c.get[String]("method").toOption
            val id = c.downField("id").focus.filterNot(_.isNull)
            (method, id) match
              case (Some(name), Some(requestId)) =>
                received.add(message)
                val params = c.downField("params").focus.getOrElse(Json.obj())
                val reply =
                  try
                    val result = Option(handlers.get(name)).map(_(params)).getOrElse(defaultResult(name, params))
                    Json.obj("jsonrpc" -> "2.0".asJson, "id" -> requestId, "result" -> result)
                  catch
                    case e: FakeCli.RpcError =>
                      Json.obj(
                        "jsonrpc" -> "2.0".asJson,
                        "id" -> requestId,
                        "error" -> Json.obj("code" -> e.code.asJson, "message" -> e.getMessage.asJson)
                      )
                write(reply)
              case (None, Some(responseId)) =>
                val key = responseId.asString.getOrElse(responseId.noSpaces)
                Option(pendingReplies.remove(key)).foreach(_.complete(message))
              case _ => ()
    catch case _: Exception => () // The socket closed.

  private def defaultResult(method: String, params: Json): Json = method match
    case "ping" =>
      Json.obj("message" -> "pong".asJson, "timestamp" -> "2026-11-25T00:00:00.000Z".asJson, "protocolVersion" -> 4.asJson)
    case "session.create" | "session.resume" =>
      Json.obj("sessionId" -> params.hcursor.get[String]("sessionId").toOption.asJson).dropNullValues
    case "session.permissions.getCapabilities" =>
      Json.obj("assistedApproval" -> false.asJson, "bypassPermissions" -> false.asJson)
    case _ => Json.obj("success" -> true.asJson)

  private def write(message: Json): Unit =
    val body = message.noSpaces.getBytes(StandardCharsets.UTF_8)
    writeLock.synchronized {
      val out = output.getOrElse(throw new IllegalStateException("No SDK client is connected"))
      out.write(s"Content-Length: ${body.length}\r\n\r\n".getBytes(StandardCharsets.US_ASCII))
      out.write(body)
      out.flush()
    }

  private def read(input: InputStream): Option[Json] =
    var length = -1
    var headersDone = false
    var eof = false
    while !headersDone && !eof do
      readLine(input) match
        case None => eof = true
        case Some("") => headersDone = true
        case Some(line) =>
          if line.toLowerCase.startsWith("content-length:") then length = line.substring(line.indexOf(':') + 1).trim.toInt
    if eof || length < 0 then None
    else
      val body = new Array[Byte](length)
      var read = 0
      while read < length && !eof do
        val n = input.read(body, read, length - read)
        if n < 0 then eof = true else read += n
      if eof then None else parse(new String(body, StandardCharsets.UTF_8)).toOption

  private def readLine(input: InputStream): Option[String] =
    val line = new StringBuilder
    var c = input.read()
    if c < 0 then None
    else
      while c >= 0 && c != '\n' do
        if c != '\r' then line.append(c.toChar)
        c = input.read()
      Some(line.toString)

object FakeCli:
  /** Thrown by a method handler to answer with a JSON-RPC error. */
  final class RpcError(val code: Int, message: String) extends RuntimeException(message)
