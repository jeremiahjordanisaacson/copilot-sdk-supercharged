## Protocol conformance client for the Nim SDK.
##
## Implements the scenarios of `test/conformance/README.md` with the public
## `copilot_sdk` API only, so it doubles as a usage example: a custom tool whose
## handler receives the `ToolInvocation`, a permission handler, tool progress
## reporting, a user input handler, and session events.
##
## Build it once with `bash conformance/build.sh`, then run it through the shared
## runner from the `nim/` directory:
##
##   node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh

import std/[asyncdispatch, json, os, strutils, times]
import copilot_sdk

const
  Model = "claude-sonnet-4.5"
  EncryptToolName = "encrypt_string"
  EncryptToolDescription = "Encrypts a string"
  EncryptResult = "HELLO"
  ToolPrompt = "Use encrypt_string to encrypt this string: Hello"
  ProgressMessage = "encrypting"
  AskUserPrompt = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
  AskUserAnswer = "Option A"
  Scenarios = ["tools", "permission-reject", "tool-progress", "ask-user"]

type
  Observed = ref object
    ## What the client observed, reported on the `CONFORMANCE_RESULT` line.
    toolCalls: JsonNode
    permissionRequests: JsonNode
    progressMessages: JsonNode
    userInputRequests: JsonNode
    finalMessage: string
    error: string
    hasError: bool

  TurnState = ref object
    sent: bool
    idle: Future[void]

let started = epochTime()

proc note(message: string) =
  ## Progress notes on stderr (shown by the runner when a scenario fails).
  stderr.writeLine("[conformance +" & formatFloat(epochTime() - started, ffDecimal, 1) &
                   "s] " & message)

proc setError(observed: Observed; message: string) =
  if not observed.hasError:
    observed.hasError = true
    observed.error = message

proc run(scenario: string; observed: Observed) {.async.} =
  let workDir = getEnv("CONFORMANCE_WORK_DIR")
  # Report our own timeout before the runner's per-scenario limit kills us.
  var limit = 180.0
  try:
    limit = parseFloat(getEnv("CONFORMANCE_TIMEOUT_SECONDS", "180"))
  except ValueError:
    discard
  let waitMs = int(max(10.0, limit - 20.0) * 1000)

  # No cliPath: the SDK spawns the CLI named by COPILOT_CLI_PATH over stdio, and
  # the CLI inherits this process's environment (proxy settings, fake token).
  let client = newCopilotClient()
  try:
    await client.start()
    note("CLI started")

    var config = newSessionConfig(
      model = Model,
      workingDirectory = workDir,
      onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
        observed.permissionRequests.add(%*{"kind": req.kind})
        if scenario == "permission-reject":
          PermissionResult(kind: prkReject)
        else:
          PermissionResult(kind: prkApproveOnce),
    )
    if scenario == "ask-user":
      config.onUserInputRequest = proc(req: UserInputRequest): UserInputResponse =
        observed.userInputRequests.add(%*{"question": req.question})
        UserInputResponse(answer: AskUserAnswer, wasFreeform: false)
    else:
      config.tools = @[newTool(EncryptToolName, EncryptToolDescription,
        @[newToolParameter("input", "string", "String to encrypt")],
        proc(params: JsonNode; invocation: ToolInvocation): string =
          observed.toolCalls.add(%*{"name": invocation.toolName, "arguments": params})
          if scenario == "tool-progress":
            # Best effort: never fails the tool call, also on runtimes without
            # session.tools.reportProgress.
            invocation.reportProgress(ProgressMessage)
          EncryptResult)]

    let session = await client.createSession(config)
    note("session " & session.sessionId & " created")

    # Subscribe before sending the prompt.
    let turn = TurnState(idle: newFuture[void]("conformance-idle"))
    session.on("*", proc(event: SessionEvent) =
      if event.agentId.len > 0:
        return  # sub-agent events never end the main turn
      case event.eventType
      of "assistant.message":
        observed.finalMessage = event.data{"content"}.getStr()
      of "tool.execution_progress":
        observed.progressMessages.add(%parseToolExecutionProgressData(event.data).progressMessage)
      of "session.error":
        observed.setError("session.error: " & event.data{"message"}.getStr())
      of "session.idle":
        if turn.sent and not turn.idle.finished:
          turn.idle.complete()
      else:
        discard
    )

    turn.sent = true
    let prompt = if scenario == "ask-user": AskUserPrompt else: ToolPrompt
    discard await session.send(newMessageOptions(prompt))
    note("prompt sent")
    if not await turn.idle.withTimeout(waitMs):
      observed.setError("timed out after " & $(waitMs div 1000) &
                        "s waiting for session.idle")
  except CatchableError as e:
    observed.setError(e.msg)
  finally:
    client.stop()
    note("client stopped")

proc main() =
  let scenario = getEnv("CONFORMANCE_SCENARIO")
  let observed = Observed(
    toolCalls: newJArray(),
    permissionRequests: newJArray(),
    progressMessages: newJArray(),
    userInputRequests: newJArray(),
  )
  if scenario in Scenarios:
    try:
      waitFor run(scenario, observed)
    except CatchableError as e:
      observed.setError(e.msg)
  else:
    observed.setError("unknown scenario \"" & scenario & "\"; expected one of " &
                      Scenarios.join(", "))
  let result = %*{
    "scenario": scenario,
    "toolCalls": observed.toolCalls,
    "permissionRequests": observed.permissionRequests,
    "progressMessages": observed.progressMessages,
    "userInputRequests": observed.userInputRequests,
    "finalMessage": observed.finalMessage,
    "error": (if observed.hasError: %observed.error else: newJNull()),
  }
  stdout.writeLine("CONFORMANCE_RESULT " & $result)
  stdout.flushFile()

main()
