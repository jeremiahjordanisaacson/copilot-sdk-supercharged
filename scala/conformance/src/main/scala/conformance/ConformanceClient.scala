// Copyright (c) Microsoft Corporation. All rights reserved.

package conformance

import com.github.copilot.*
import io.circe.*
import io.circe.syntax.*

import java.util.concurrent.{CopyOnWriteArrayList, TimeoutException}
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/**
 * Real-CLI conformance client for the Scala SDK, written against the SDK's public API only. The
 * scenarios and the result line are specified in test/conformance/README.md.
 */
object ConformanceClient:
  given ExecutionContext = ExecutionContext.global

  private val Model = "claude-sonnet-4.5"
  private val ToolPrompt = "Use encrypt_string to encrypt this string: Hello"
  private val AskUserPrompt =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
  private val Scenarios = List("tools", "permission-reject", "tool-progress", "ask-user")

  /** What a scenario observed, printed as the `CONFORMANCE_RESULT` line. */
  private final class Observations(val scenario: String):
    val toolCalls = new CopyOnWriteArrayList[Json]()
    val permissionRequests = new CopyOnWriteArrayList[Json]()
    val progressMessages = new CopyOnWriteArrayList[String]()
    val userInputRequests = new CopyOnWriteArrayList[Json]()
    @volatile var finalMessage: String = ""
    @volatile var error: Option[String] = None

    def toJson: Json = Json.obj(
      "scenario" -> scenario.asJson,
      "toolCalls" -> toolCalls.asScala.toList.asJson,
      "permissionRequests" -> permissionRequests.asScala.toList.asJson,
      "progressMessages" -> progressMessages.asScala.toList.asJson,
      "userInputRequests" -> userInputRequests.asScala.toList.asJson,
      "finalMessage" -> finalMessage.asJson,
      "error" -> error.asJson
    )

  def main(args: Array[String]): Unit =
    val scenario = sys.env.getOrElse("CONFORMANCE_SCENARIO", "")
    val result = new Observations(scenario)
    if !Scenarios.contains(scenario) then
      result.error = Some(s"unknown scenario \"$scenario\"; expected one of ${Scenarios.mkString(", ")}")
    else
      try runScenario(scenario, result)
      catch
        case NonFatal(e) =>
          e.printStackTrace()
          if result.error.isEmpty then result.error = Some(s"${e.getClass.getSimpleName}: ${e.getMessage}")
    println(s"CONFORMANCE_RESULT ${result.toJson.noSpaces}")
    System.out.flush()
    sys.exit(0)

  private def runScenario(scenario: String, result: Observations): Unit =
    val workDir = sys.env.getOrElse("CONFORMANCE_WORK_DIR", throw new IllegalStateException("CONFORMANCE_WORK_DIR is not set"))
    // Report a timeout ourselves before the runner's per-scenario limit kills the process.
    val limitSeconds = sys.env.get("CONFORMANCE_TIMEOUT_SECONDS").flatMap(_.toDoubleOption).getOrElse(180.0)
    val idleWait = math.max(10.0, limitSeconds - 20.0).seconds

    val encryptString = Tool(
      name = "encrypt_string",
      description = Some("Encrypts a string"),
      parameters = Some(JsonObject(
        "type" -> "object".asJson,
        "properties" -> Json.obj("input" -> Json.obj("type" -> "string".asJson, "description" -> "String to encrypt".asJson)),
        "required" -> List("input").asJson
      )),
      handler = (arguments, invocation) => {
        result.toolCalls.add(Json.obj("name" -> invocation.toolName.asJson, "arguments" -> arguments))
        // Best-effort by contract: the Future always succeeds, also on runtimes without the method.
        val progress = if scenario == "tool-progress" then invocation.reportProgress("encrypting") else Future.unit
        progress.map(_ => ToolResultObject("HELLO", ToolResultType.Success))
      }
    )
    val permissionHandler: PermissionHandler = (request, _) => {
      result.permissionRequests.add(Json.obj("kind" -> request.kind.asJson))
      val kind = if scenario == "permission-reject" then PermissionRequestResult.Reject else PermissionRequestResult.ApproveOnce
      Future.successful(PermissionRequestResult(kind))
    }
    val userInputHandler: UserInputHandler = (request, _) => {
      result.userInputRequests.add(Json.obj("question" -> request.question.getOrElse("").asJson))
      Future.successful(UserInputResponse(answer = "Option A", wasFreeform = false))
    }

    // The SDK spawns the CLI at COPILOT_CLI_PATH over stdio; the CLI inherits this process's
    // environment (the runner's proxy settings, fake token and isolated COPILOT_HOME).
    val client = new CopilotClient(CopilotClientOptions(cwd = Some(workDir)))
    try
      log("starting the client")
      Await.result(client.start(), 120.seconds)
      log("creating the session")
      val session = Await.result(client.createSession(SessionConfig(
        model = Some(Model),
        workingDirectory = Some(workDir),
        tools = if scenario == "ask-user" then Nil else List(encryptString),
        onPermissionRequest = Some(permissionHandler),
        onUserInputRequest = if scenario == "ask-user" then Some(userInputHandler) else None
      )), 60.seconds)

      val sent = new AtomicBoolean(false)
      val idle = Promise[Unit]()
      session.on { event =>
        // Sub-agent events never end the main turn.
        if event.agentId.forall(_.isEmpty) then
          val data = event.data.hcursor
          event.`type` match
            case "assistant.message" => result.finalMessage = data.get[String]("content").getOrElse("")
            case "tool.execution_progress" => data.get[String]("progressMessage").foreach(result.progressMessages.add)
            case "session.error" =>
              if result.error.isEmpty then result.error = Some(s"session.error: ${data.get[String]("message").getOrElse("")}")
            case "session.idle" => if sent.get() then idle.trySuccess(())
            case _ => ()
      }

      sent.set(true)
      log("sending the prompt")
      Await.result(session.send(MessageOptions(prompt = if scenario == "ask-user" then AskUserPrompt else ToolPrompt)), 60.seconds)
      try Await.result(idle.future, idleWait)
      catch
        case _: TimeoutException =>
          if result.error.isEmpty then result.error = Some(s"timed out after ${idleWait.toSeconds}s waiting for session.idle")
      log("stopping")
      Await.result(session.destroy(), 30.seconds)
    finally
      client.stop()

  private def log(message: String): Unit = System.err.println(s"[conformance] $message")
