// Copyright (c) Microsoft Corporation. All rights reserved.

package com.github.copilot

import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*

import java.util.concurrent.ConcurrentHashMap
import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

/**
 * Represents a single conversation session with the Copilot CLI.
 *
 * A session maintains conversation state, handles events, and manages tool execution.
 * Sessions are created via [[CopilotClient.createSession]] or resumed via
 * [[CopilotClient.resumeSession]].
 *
 * == Usage ==
 * {{{
 * val session = Await.result(client.createSession(), 30.seconds)
 *
 * // Subscribe to events
 * val unsub = session.on { event =>
 *   if event.`type` == SessionEventType.AssistantMessage then
 *     println(s"Assistant: ${event.data}")
 * }
 *
 * // Send and wait
 * val response = Await.result(
 *   session.sendAndWait(MessageOptions(prompt = "Hello!")),
 *   60.seconds
 * )
 *
 * unsub() // unsubscribe
 * Await.result(session.destroy(), 10.seconds)
 * }}}
 *
 * @param sessionId     The unique session identifier
 * @param connection    The JSON-RPC client for server communication
 * @param workspacePath Path to the workspace directory (when infinite sessions enabled); set by the
 *                      SDK when the session opens
 */
class CopilotSession(
  val sessionId: String,
  private val connection: JsonRpcClient,
  @volatile var workspacePath: Option[String] = None
)(using ec: ExecutionContext):

  // Event handlers
  private val eventHandlers = java.util.Collections.newSetFromMap(
    new ConcurrentHashMap[SessionEvent => Unit, java.lang.Boolean]()
  )
  private val typedEventHandlers = new ConcurrentHashMap[String, mutable.Set[SessionEvent => Unit]]()

  // Tool and slash command handlers
  private val toolHandlers = new ConcurrentHashMap[String, ToolHandler]()
  private val commandHandlers = new ConcurrentHashMap[String, CommandHandler]()

  /** Set once the session is destroyed or its client stops; broadcast requests are then ignored. */
  @volatile private var disconnected = false

  // Permission, user input, and hooks handlers
  @volatile private var permissionHandler: Option[PermissionHandler] = None
  @volatile private var userInputHandler: Option[UserInputHandler] = None
  @volatile private var hooks: Option[SessionHooks] = None
  @volatile private var exitPlanModeHandler: Option[ExitPlanModeHandler] = None
  @volatile private var shellAuthenticationHandler: Option[ShellAuthenticationHandler] = None
  @volatile private var memoryStoreHandler: Option[MemoryStoreHandler] = None
  @volatile private var elicitationHandler: Option[ElicitationHandler] = None
  @volatile private var mcpAuthHandler: Option[McpAuthHandler] = None
  @volatile private var hostPolicyPreCheckHandler: Option[HostPolicyPreCheckHandler] = None
  @volatile private var onDestroyed: Option[() => Unit] = None

  /** In-flight shell authentication answers keyed by request ID, completed early by `shellAuthentication.cancel`. */
  private val pendingShellAuthentications = new ConcurrentHashMap[String, Promise[Json]]()
  private val shellAuthInputKinds = Set("secret", "text", "confirm")
  private def shellAuthenticationCancel: Json = Json.obj("action" -> "cancel".asJson)

  /** In-flight external tool calls keyed by request ID; `external_tool.completed` completes the token so no answer is sent. */
  private val pendingExternalTools = new ConcurrentHashMap[String, Promise[Unit]]()

  // -------------------------------------------------------------------------
  // Sending Messages
  // -------------------------------------------------------------------------

  /**
   * Sends a message to the session.
   *
   * The message is enqueued for processing. Events are dispatched to registered handlers
   * as the assistant processes the message.
   *
   * @param options The message options
   * @return A Future with the message ID
   */
  def send(options: MessageOptions): Future[String] =
    val params = buildSendPayload(sessionId, options)

    connection.sendRequest("session.send", params).map { result =>
      result.hcursor.get[String]("messageId").getOrElse(
        throw new RuntimeException("session.send response missing messageId")
      )
    }

  /**
   * Sends a message and waits until the session becomes idle.
   *
   * This is a convenience method that combines [[send]] with waiting for the
   * `session.idle` event. Events are still delivered to registered handlers while waiting.
   *
   * @param options The message options
   * @param timeout Maximum time to wait (default: 60 seconds)
   * @return A Future with the last assistant.message event, or None if no assistant message was received
   */
  def sendAndWait(
    options: MessageOptions,
    timeout: FiniteDuration = 60.seconds
  ): Future[Option[SessionEvent]] =
    val idlePromise = Promise[Option[SessionEvent]]()
    @volatile var lastAssistantMessage: Option[SessionEvent] = None

    // Register event handler BEFORE calling send to avoid race condition
    val unsubscribe = on { event =>
      event.`type` match
        case SessionEventType.AssistantMessage =>
          lastAssistantMessage = Some(event)
        case SessionEventType.SessionIdle =>
          idlePromise.trySuccess(lastAssistantMessage)
        case SessionEventType.SessionError =>
          val errorMsg = event.data.hcursor.get[String]("message").getOrElse("Unknown error")
          val errorStack = event.data.hcursor.get[String]("stack").toOption
          val ex = new RuntimeException(errorMsg)
          errorStack.foreach(s => ex.setStackTrace(Array.empty)) // stack from server
          idlePromise.tryFailure(ex)
        case _ => // ignore other events
    }

    // Create timeout Future
    val timeoutFuture = Future:
      Thread.sleep(timeout.toMillis)
      throw new java.util.concurrent.TimeoutException(
        s"Timeout after ${timeout.toMillis}ms waiting for session.idle"
      )

    val resultFuture = send(options).flatMap { _ =>
      Future.firstCompletedOf(Seq(idlePromise.future, timeoutFuture))
    }

    // Clean up on completion
    resultFuture.andThen { case _ => unsubscribe() }

  /**
   * Sends a message with `responseSchema` set to `schema`, waits via [[sendAndWait]], and returns
   * the final assistant content parsed as JSON. The caller's options are not modified.
   *
   * @param options The message options
   * @param schema  JSON Schema the response must satisfy
   * @param timeout Maximum time to wait (default: 60 seconds)
   * @return A Future with the structured response parsed as JSON; fails when no content is returned
   */
  def sendAndWaitStructured(
    options: MessageOptions,
    schema: JsonObject,
    timeout: FiniteDuration = 60.seconds
  ): Future[Json] =
    sendAndWait(options.copy(responseSchema = Some(schema)), timeout).flatMap { response =>
      response.flatMap(_.data.hcursor.get[String]("content").toOption).filter(_.trim.nonEmpty) match
        case None =>
          Future.failed(new IllegalStateException(
            "The requested run completed without a structured assistant response."
          ))
        case Some(content) =>
          parse(content) match
            case Right(json) => Future.successful(json)
            case Left(err) =>
              Future.failed(new RuntimeException(s"Structured response is not valid JSON: ${err.message}", err))
    }

  // -------------------------------------------------------------------------
  // Event Subscriptions
  // -------------------------------------------------------------------------

  /**
   * Subscribes to all events from this session.
   *
   * @param handler Callback for all session events
   * @return An unsubscribe function
   */
  def on(handler: SessionEvent => Unit): () => Unit =
    eventHandlers.add(handler)
    () => eventHandlers.remove(handler)

  /**
   * Subscribes to a specific event type.
   *
   * @param eventType The event type string (e.g., SessionEventType.AssistantMessage)
   * @param handler   Callback for matching events
   * @return An unsubscribe function
   */
  def on(eventType: String, handler: SessionEvent => Unit): () => Unit =
    typedEventHandlers
      .computeIfAbsent(eventType, _ => mutable.Set.empty)
      .addOne(handler)
    () =>
      val handlers = typedEventHandlers.get(eventType)
      if handlers != null then handlers.remove(handler)

  // -------------------------------------------------------------------------
  // Message History
  // -------------------------------------------------------------------------

  /**
   * Retrieves all events and messages from this session's history.
   *
   * @return A Future with all session events
   */
  def getMessages(): Future[List[SessionEvent]] =
    connection.sendRequest("session.getMessages", Json.obj("sessionId" -> sessionId.asJson)).flatMap { result =>
      result.hcursor.get[List[SessionEvent]]("events") match
        case Right(events) => Future.successful(events)
        case Left(err) => Future.failed(new RuntimeException(s"Failed to decode messages: $err"))
    }

  /**
   * Retrieves metadata for this session.
   *
   * @return A Future with the session metadata
   */
  def getMetadata(): Future[Json] =
    connection.sendRequest("session.getMetadata", Json.obj("sessionId" -> sessionId.asJson))

  // -------------------------------------------------------------------------
  // Session Lifecycle
  // -------------------------------------------------------------------------

  /**
   * Detaches this session and releases all associated resources.
   *
   * Sends `session.detach` (falling back to `session.destroy` on older runtimes); on-disk session
   * state is preserved. After calling this, the session can no longer be used. To continue the
   * conversation, use [[CopilotClient.resumeSession]] with the session ID.
   */
  def destroy(): Future[Unit] =
    val params = Json.obj("sessionId" -> sessionId.asJson)
    connection.sendRequest("session.detach", params).recoverWith {
      case ex: JsonRpcException if isMethodNotFound(ex, "session.detach") =>
        connection.sendRequest("session.destroy", params)
    }.map { result =>
      if result.hcursor.get[Boolean]("success").toOption.contains(false) then
        val error = result.hcursor.get[String]("error").getOrElse("Unknown error")
        throw new RuntimeException(s"Failed to disconnect session $sessionId: $error")
      markDisconnected()
      eventHandlers.clear()
      typedEventHandlers.clear()
      toolHandlers.clear()
      commandHandlers.clear()
      permissionHandler = None
      userInputHandler = None
      hooks = None
      exitPlanModeHandler = None
      shellAuthenticationHandler = None
      memoryStoreHandler = None
      elicitationHandler = None
      mcpAuthHandler = None
      val callback = onDestroyed
      onDestroyed = None
      callback.foreach(f => f())
    }

  /**
   * Marks the session disconnected: pending broadcast requests are released, tool progress
   * reporters stop sending, and later broadcast requests are ignored.
   */
  private[copilot] def markDisconnected(): Unit =
    disconnected = true
    cancelPendingShellAuthentications()
    pendingExternalTools.forEach((_, token) => { token.trySuccess(()); () })
    pendingExternalTools.clear()
    hostPolicyPreCheckHandler = None

  /**
   * Aborts the currently processing message.
   *
   * The session remains valid and can be used for new messages.
   */
  def abort(): Future[Unit] =
    connection.sendRequest("session.abort", Json.obj("sessionId" -> sessionId.asJson)).map(_ => ())

  /**
   * Changes the Auto routing preference without changing the selected model (experimental).
   * The runtime commits it on a later turn that uses the `auto` model.
   *
   * @param autoTier Routing preference (see [[AutoTier]]), or None to return to default routing
   * @return A Future with the acknowledgement (`status`, `effectiveAutoTier`, `pendingAutoTier`,
   *         `activatingAutoTier`, `supersededAutoTier`)
   */
  def setAutoTier(autoTier: Option[String]): Future[Json] =
    connection.sendRequest("session.model.switchAutoTier", Json.obj(
      "sessionId" -> sessionId.asJson,
      "autoTier" -> autoTier.asJson
    ))

  /** Returns the session's effective enterprise managed settings snapshot. */
  def getManagedSettings(): Future[Json] =
    connection.sendRequest("session.managedSettings.get", Json.obj("sessionId" -> sessionId.asJson))

  /** Runs a fresh Policy Helper evaluation and returns the resulting managed settings snapshot. */
  def recheckPolicyHelper(): Future[Json] =
    connection.sendRequest("session.managedSettings.recheckPolicyHelper", Json.obj("sessionId" -> sessionId.asJson))

  /**
   * Changes the session's permission mode. A refused change reports `success == false` with the
   * authoritative mode and, when known, a `reason` such as [[PermissionModeRefusalReason.ManagedPolicy]].
   *
   * @param mode The permission mode (see [[PermissionMode]])
   */
  def setPermissionMode(mode: String): Future[PermissionModeResult] =
    connection.sendRequest("session.permissions.setMode", Json.obj(
      "sessionId" -> sessionId.asJson,
      "mode" -> mode.asJson
    )).map { result =>
      val c = result.hcursor
      PermissionModeResult(
        success = c.get[Boolean]("success").getOrElse(false),
        mode = c.get[String]("mode").toOption,
        reason = c.get[String]("reason").toOption
      )
    }

  /**
   * Reads the session's permission capabilities (`session.permissions.getCapabilities`,
   * experimental), including whether the runtime supports the host policy pre-check.
   */
  def getPermissionCapabilities(): Future[PermissionsCapabilities] =
    connection.sendRequest("session.permissions.getCapabilities", Json.obj("sessionId" -> sessionId.asJson))
      .map(PermissionsCapabilities.fromJson)

  /**
   * Patches the session's permission policy (`session.permissions.configure`, experimental). Only
   * the set fields are sent; omitted fields stay unchanged.
   *
   * @return Whether the runtime applied the patch (`success`)
   */
  def configurePermissions(params: PermissionsConfigureParams): Future[Boolean] =
    configurePermissions(params.toJson)

  /**
   * Patches the session's permission policy with raw `PermissionsConfigureParams` members
   * (`session.permissions.configure`, experimental). `sessionId` is added by the SDK.
   *
   * @return Whether the runtime applied the patch (`success`)
   */
  def configurePermissions(params: Json): Future[Boolean] =
    connection.sendRequest("session.permissions.configure", params.deepMerge(Json.obj("sessionId" -> sessionId.asJson)))
      .map(_.hcursor.get[Boolean]("success").getOrElse(false))

  // -------------------------------------------------------------------------
  // Tool Registration (internal)
  // -------------------------------------------------------------------------

  /** Registers tool handlers. Called internally by CopilotClient. */
  private[copilot] def registerTools(tools: List[Tool]): Unit =
    toolHandlers.clear()
    tools.foreach(t => toolHandlers.put(t.name, t.handler))

  /** Gets a registered tool handler by name. */
  private[copilot] def getToolHandler(name: String): Option[ToolHandler] =
    Option(toolHandlers.get(name))

  /** Registers a permission handler. */
  private[copilot] def registerPermissionHandler(handler: PermissionHandler): Unit =
    permissionHandler = Some(handler)

  /** Registers a user input handler. */
  private[copilot] def registerUserInputHandler(handler: UserInputHandler): Unit =
    userInputHandler = Some(handler)

  /** Registers session hooks. */
  private[copilot] def registerHooks(h: SessionHooks): Unit =
    hooks = Some(h)

  /** Registers an exit plan mode handler. */
  private[copilot] def registerExitPlanModeHandler(handler: ExitPlanModeHandler): Unit =
    exitPlanModeHandler = Some(handler)

  /** Registers a callback run once after this session is successfully destroyed. */
  private[copilot] def registerOnDestroyed(callback: () => Unit): Unit =
    onDestroyed = Some(callback)

  /** Registers a shell authentication handler. */
  private[copilot] def registerShellAuthenticationHandler(handler: ShellAuthenticationHandler): Unit =
    shellAuthenticationHandler = Some(handler)

  /** Registers the memory store callback. */
  private[copilot] def registerMemoryStore(handler: MemoryStoreHandler): Unit =
    memoryStoreHandler = Some(handler)

  /** Registers slash command handlers, keyed by command name. */
  private[copilot] def registerCommands(commands: Option[List[CommandDefinition]]): Unit =
    commandHandlers.clear()
    commands.getOrElse(Nil).foreach(command => commandHandlers.put(command.name, command.handler))

  /** Registers the elicitation handler served through `elicitation.requested` events. */
  private[copilot] def registerElicitationHandler(handler: ElicitationHandler): Unit =
    elicitationHandler = Some(handler)

  /** Registers the MCP OAuth handler served through `mcp.oauth_required` events. */
  private[copilot] def registerMcpAuthHandler(handler: McpAuthHandler): Unit =
    mcpAuthHandler = Some(handler)

  /** Registers the host policy pre-check callback (`hostPolicy.preCheck`). */
  private[copilot] def registerHostPolicyPreCheck(handler: HostPolicyPreCheckHandler): Unit =
    hostPolicyPreCheckHandler = Some(handler)

  /**
   * Answers a `hostPolicy.preCheck` request with the registered callback. A session without a
   * callback fails with JSON-RPC error -32600; a failing callback fails the request.
   */
  private[copilot] def handleHostPolicyPreCheck(params: Json): Future[Json] =
    hostPolicyPreCheckHandler match
      case Some(handler) if !disconnected =>
        val c = params.hcursor
        val request = HostPolicyPreCheckRequest(
          sessionId = c.get[String]("sessionId").getOrElse(sessionId),
          requestId = c.get[String]("requestId").getOrElse(""),
          permissionRequest = c.get[Json]("permissionRequest").getOrElse(Json.Null),
          promptRequest = c.get[Json]("promptRequest").getOrElse(Json.Null),
          agentMode = c.get[String]("agentMode").toOption,
          policyRevision = c.get[Long]("policyRevision").getOrElse(0L)
        )
        Future.delegate(handler(request)).map { result =>
          Json.obj("decision" -> result.decision.asJson, "policyRevision" -> result.policyRevision.asJson)
        }
      case _ => Future.failed(hostPolicyPreCheckUnavailable())

  /**
   * Answers a `shellAuthentication.request`. A `shellAuthentication.cancel` completes the answer
   * with `cancel` without waiting for the handler; invalid requests, missing handlers, and failures
   * also answer `cancel`. Never logs the answer.
   */
  private[copilot] def handleShellAuthenticationRequest(params: Json): Future[Json] =
    val c = params.hcursor
    val prepared = for
      handler   <- shellAuthenticationHandler
      requestId <- c.get[String]("requestId").toOption
      program   <- c.get[String]("program").toOption
      prompt    <- c.get[String]("prompt").toOption
      inputKind <- c.get[String]("inputKind").toOption
      if shellAuthInputKinds.contains(inputKind)
    yield (handler, ShellAuthenticationRequest(
      requestId = requestId,
      program = program,
      prompt = prompt,
      inputKind = inputKind,
      command = c.get[String]("command").getOrElse(""),
      cwd = c.get[String]("cwd").getOrElse("")
    ))
    prepared match
      case None => Future.successful(shellAuthenticationCancel)
      case Some((handler, request)) =>
        val answer = Promise[Json]()
        if pendingShellAuthentications.putIfAbsent(request.requestId, answer) != null then
          Future.successful(shellAuthenticationCancel)
        else
          val handled = Future.delegate(handler(request, sessionId)).map {
            case ShellAuthenticationResult.Accept(value) =>
              Json.obj("action" -> "accept".asJson, "value" -> value.asJson)
            case _ => shellAuthenticationCancel
          }.recover { case _ => shellAuthenticationCancel } // the error could contain the answer
          answer.completeWith(handled)
          answer.future.andThen { case _ => pendingShellAuthentications.remove(request.requestId, answer) }

  /** Cancels a pending shell authentication prompt (`shellAuthentication.cancel`). */
  private[copilot] def cancelShellAuthentication(requestId: String): Unit =
    val pending = pendingShellAuthentications.remove(requestId)
    if pending != null then pending.trySuccess(shellAuthenticationCancel)

  private def cancelPendingShellAuthentications(): Unit =
    pendingShellAuthentications.keySet().asScala.toList.foreach(cancelShellAuthentication)

  /** Invokes the memory store callback for a `memoryStore.store` request; answers with a JSON null. */
  private[copilot] def handleMemoryStore(params: Json): Future[Json] =
    memoryStoreHandler match
      case None => Future.failed(new IllegalStateException("No memory store is registered"))
      case Some(handler) =>
        val c = params.hcursor
        val memory = StoredMemory(
          sessionId = c.get[String]("sessionId").getOrElse(sessionId),
          subject = c.get[String]("subject").getOrElse(""),
          fact = c.get[String]("fact").getOrElse(""),
          citations = c.get[String]("citations").getOrElse(""),
          reason = c.get[String]("reason").getOrElse("")
        )
        Future.delegate(handler(memory)).map(_ => Json.Null).recoverWith { case _ =>
          Future.failed(new RuntimeException("Memory store callback failed"))
        }

  // -------------------------------------------------------------------------
  // Event Dispatch (internal)
  // -------------------------------------------------------------------------

  /** Dispatches an event to all registered handlers. Called by CopilotClient. */
  private[copilot] def dispatchEvent(event: SessionEvent): Unit =
    handleBroadcastEvent(event)
    // Typed handlers
    val typedSet = typedEventHandlers.get(event.`type`)
    if typedSet != null then
      typedSet.foreach { handler =>
        Try(handler(event)).failed.foreach(_ => ()) // ignore handler errors
      }
    // Wildcard handlers
    eventHandlers.forEach { handler =>
      Try(handler(event)).failed.foreach(_ => ()) // ignore handler errors
    }

  /**
   * Services the protocol 4 broadcast requests. Each handler runs on the execution context (never
   * on the transport's reader thread) and is answered with the matching session RPC:
   * `external_tool.requested` with `session.tools.handlePendingToolCall` (`external_tool.completed`
   * releases an unclaimed call without an answer), `permission.requested` with
   * `session.permissions.handlePendingPermissionRequest`, `elicitation.requested` with
   * `session.ui.handlePendingElicitation`, `command.execute` with
   * `session.commands.handlePendingCommand`, and `mcp.oauth_required` with
   * `session.mcp.oauth.handlePendingRequest`. A `{ "success": false }` answer (another client
   * answered first) is not an error.
   */
  private def handleBroadcastEvent(event: SessionEvent): Unit =
    if !disconnected then
      val c = event.data.hcursor
      event.`type` match
        case "external_tool.requested" =>
          for
            requestId <- c.get[String]("requestId").toOption
            toolName <- c.get[String]("toolName").toOption
            // Never answer for a tool this session does not own: another connection may own it.
            if !c.get[Boolean]("hasHandler").toOption.contains(false)
            handler <- Option(toolHandlers.get(toolName))
          do
            val token = Promise[Unit]()
            if pendingExternalTools.putIfAbsent(requestId, token) == null then
              val invocation = ToolInvocation(
                sessionId = sessionId,
                toolCallId = c.get[String]("toolCallId").getOrElse(""),
                toolName = toolName,
                arguments = c.get[Json]("arguments").getOrElse(Json.obj()),
                requestId = Some(requestId),
                agentId = event.agentId.filter(_.nonEmpty),
                traceparent = c.get[String]("traceparent").toOption,
                tracestate = c.get[String]("tracestate").toOption
              )
              runExternalTool(requestId, invocation, handler, token)
        case "external_tool.completed" =>
          c.get[String]("requestId").toOption.foreach { requestId =>
            Option(pendingExternalTools.remove(requestId)).foreach(_.trySuccess(()))
          }
        case "permission.requested" =>
          for
            requestId <- c.get[String]("requestId").toOption
            if !c.get[Boolean]("resolvedByHook").toOption.contains(true)
            handler <- permissionHandler
          do
            val invocation = PermissionInvocation(
              sessionId = sessionId,
              requestId = Some(requestId),
              promptRequest = c.get[Json]("promptRequest").toOption.filterNot(_.isNull),
              agentMode = c.get[String]("agentMode").toOption,
              permissionMode = c.get[String]("permissionMode").toOption,
              ownerSessionId = c.get[String]("ownerSessionId").toOption,
              assistedApprovalAssessment = c.get[Json]("assistedApprovalAssessment").toOption.filterNot(_.isNull),
              programToolCallId = c.get[String]("programToolCallId").toOption
            )
            val raw = c.get[Json]("permissionRequest").getOrElse(Json.obj())
            val request = raw.as[PermissionRequest].getOrElse(PermissionRequest(kind = "", extra = raw))
            respondToPermissionRequest(requestId, request, invocation, handler)
        case "elicitation.requested" =>
          for
            handler <- elicitationHandler
            requestId <- c.get[String]("requestId").toOption
          do
            val context = ElicitationContext(
              sessionId = sessionId,
              message = c.get[String]("message").getOrElse(""),
              requestedSchema = c.get[Map[String, Json]]("requestedSchema").toOption,
              mode = c.get[String]("mode").toOption,
              elicitationSource = c.get[String]("elicitationSource").toOption,
              url = c.get[String]("url").toOption,
              requestId = Some(requestId),
              meta = c.downField("_meta").focus.filter(_.isObject)
            )
            respondToElicitation(requestId, context, handler)
        case "command.execute" =>
          c.get[String]("requestId").toOption.foreach { requestId =>
            respondToCommand(requestId, CommandContext(
              sessionId = sessionId,
              command = c.get[String]("command").getOrElse(""),
              commandName = c.get[String]("commandName").getOrElse(""),
              args = c.get[String]("args").getOrElse("")
            ))
          }
        case "mcp.oauth_required" =>
          for
            requestId <- c.get[String]("requestId").toOption
            handler <- mcpAuthHandler
          do respondToMcpAuth(requestId, handler)
        case _ => ()

  private def runExternalTool(
    requestId: String,
    invocation: ToolInvocation,
    handler: ToolHandler,
    token: Promise[Unit]
  ): Unit =
    invocation.progressReporter = Some(message => reportToolProgress(requestId, message))
    Future.delegate(handler(invocation.arguments, invocation)).transformWith { outcome =>
      // A handler can retain its invocation; reports after it finishes do nothing.
      invocation.progressReporter = None
      // Claim the request before answering: `external_tool.completed` can arrive before the
      // answer's response and must not cancel this call's own answer.
      if token.isCompleted || !pendingExternalTools.remove(requestId, token) || disconnected then Future.unit
      else
        val answer = outcome.flatMap(result => Try(Json.obj("result" -> result.asJson.dropNullValues))) match
          case Success(json) => json
          case Failure(ex)   => Json.obj("error" -> errorMessage(ex).asJson)
        sendQuietly(
          "session.tools.handlePendingToolCall",
          Json.obj("sessionId" -> sessionId.asJson, "requestId" -> requestId.asJson).deepMerge(answer)
        )
    }
    ()

  /** Sends a tool progress report; best-effort, so the Future always succeeds. */
  private def reportToolProgress(requestId: String, message: String): Future[Unit] =
    if disconnected then Future.unit
    else sendQuietly("session.tools.reportProgress", Json.obj(
      "sessionId" -> sessionId.asJson,
      "requestId" -> requestId.asJson,
      "message" -> message.asJson
    ))

  private def respondToPermissionRequest(
    requestId: String,
    request: PermissionRequest,
    invocation: PermissionInvocation,
    handler: PermissionHandler
  ): Unit =
    Future.delegate(handler(request, invocation)).transform {
      case Success(result) if result != null => Success(Some(result))
      case _                                 => Success(None)
    }.flatMap { outcome =>
      if outcome.exists(_.kind == PermissionRequestResult.NoResult) || disconnected then Future.unit
      else
        val decision = outcome match
          case Some(result) =>
            Json.obj(
              "kind" -> toProtocolPermissionKind(result.kind).asJson,
              "feedback" -> result.feedback.asJson,
              "approval" -> result.approval.asJson,
              "domain" -> result.domain.asJson,
              "locationKey" -> result.locationKey.asJson
            ).dropNullValues
          case None => Json.obj("kind" -> PermissionRequestResult.UserNotAvailable.asJson)
        val context = outcome.flatMap(_.decisionContext).fold(Json.obj())(ctx => Json.obj("decisionContext" -> ctx.asJson))
        sendQuietly(
          "session.permissions.handlePendingPermissionRequest",
          Json.obj("sessionId" -> sessionId.asJson, "requestId" -> requestId.asJson, "result" -> decision).deepMerge(context)
        )
    }
    ()

  private def respondToElicitation(requestId: String, context: ElicitationContext, handler: ElicitationHandler): Unit =
    Future.delegate(handler(context)).transform {
      case Success(result) if result != null => Success(Some(result))
      case _                                 => Success(None)
    }.flatMap { outcome =>
      if disconnected then Future.unit
      else
        val answer = outcome match
          case Some(result) =>
            Json.obj(
              "action" -> result.action.asJson,
              "content" -> result.content.asJson,
              "_meta" -> result.meta.asJson
            ).dropNullValues
          case None => Json.obj("action" -> "cancel".asJson)
        sendQuietly("session.ui.handlePendingElicitation", Json.obj(
          "sessionId" -> sessionId.asJson,
          "requestId" -> requestId.asJson,
          "result" -> answer
        ))
    }
    ()

  private def respondToCommand(requestId: String, context: CommandContext): Unit =
    val outcome: Future[Option[String]] = Option(commandHandlers.get(context.commandName)) match
      case None => Future.successful(Some(s"Unknown command: ${context.commandName}"))
      case Some(handler) =>
        Future.delegate(handler(context)).transform {
          case Success(_)  => Success(None)
          case Failure(ex) => Success(Some(errorMessage(ex)))
        }
    outcome.flatMap { error =>
      if disconnected then Future.unit
      else sendQuietly("session.commands.handlePendingCommand", Json.obj(
        "sessionId" -> sessionId.asJson,
        "requestId" -> requestId.asJson,
        "error" -> error.asJson
      ).dropNullValues)
    }
    ()

  private def respondToMcpAuth(requestId: String, handler: McpAuthHandler): Unit =
    Future.delegate(handler(ProviderTokenArgs(sessionId))).transform {
      case Success(token) if token != null && token.nonEmpty =>
        Success(Json.obj("kind" -> "token".asJson, "accessToken" -> token.asJson))
      case _ => Success(Json.obj("kind" -> "cancelled".asJson))
    }.flatMap { result =>
      if disconnected then Future.unit
      else sendQuietly("session.mcp.oauth.handlePendingRequest", Json.obj(
        "sessionId" -> sessionId.asJson,
        "requestId" -> requestId.asJson,
        "result" -> result
      ))
    }
    ()

  /**
   * Sends a session RPC whose failure there is nobody to report to: a lost connection, an RPC
   * error, or a `{ "success": false }` answer (another client answered first) is ignored.
   */
  private def sendQuietly(method: String, params: Json): Future[Unit] =
    Future.delegate(connection.sendRequest(method, params)).map(_ => ()).recover { case _ => () }

  private def errorMessage(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.toString)

  // -------------------------------------------------------------------------
  // Request Handlers (internal, called by CopilotClient)
  // -------------------------------------------------------------------------

  /** Handles a user input request from the server. */
  private[copilot] def handleUserInputRequest(request: UserInputRequest): Future[Json] =
    userInputHandler match
      case None =>
        Future.failed(new RuntimeException("User input requested but no handler registered"))
      case Some(handler) =>
        handler(request, UserInputInvocation(sessionId)).map(_.asJson)

  /** Handles a hooks invocation from the server. */
  private[copilot] def handleHooksInvoke(hookType: String, input: Json): Future[Option[Json]] =
    hooks match
      case None => Future.successful(None)
      case Some(h) =>
        val invocation = HookInvocation(sessionId)
        hookType match
          case "preToolUse" =>
            h.onPreToolUse match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[PreToolUseHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "postToolUse" =>
            h.onPostToolUse match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[PostToolUseHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "userPromptSubmitted" =>
            h.onUserPromptSubmitted match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[UserPromptSubmittedHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "userPromptTransformed" =>
            h.onUserPromptTransformed match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[UserPromptSubmittedHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "sessionStart" =>
            h.onSessionStart match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[SessionStartHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "sessionEnd" =>
            h.onSessionEnd match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[SessionEndHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "errorOccurred" =>
            h.onErrorOccurred match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[ErrorOccurredHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "subagentStart" =>
            h.onSubagentStart match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[SubagentStartHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case "subagentStop" =>
            h.onSubagentStop match
              case None => Future.successful(None)
              case Some(handler) =>
                input.as[SubagentStopHookInput] match
                  case Left(_) => Future.successful(None)
                  case Right(parsed) =>
                    handler(parsed, invocation).map(_.map(_.asJson)).recover { case _ => None }

          case _ => Future.successful(None)

  /** Handles an exit plan mode request from the server. */
  private[copilot] def handleExitPlanModeRequest(request: ExitPlanModeRequest): Future[ExitPlanModeResponse] =
    exitPlanModeHandler match
      case None => Future.successful(ExitPlanModeResponse(approved = true))
      case Some(handler) =>
        handler(request).recover { case _ => ExitPlanModeResponse(approved = true) }

/** The JSON-RPC error answered for a `hostPolicy.preCheck` that no session callback can serve. */
private[copilot] def hostPolicyPreCheckUnavailable(): JsonRpcException =
  new JsonRpcException(JsonRpcError(-32600, "Host policy pre-check owner is unavailable"))