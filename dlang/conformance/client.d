/// Real-CLI conformance client for the Copilot D SDK.
///
/// It uses only the public SDK API (it doubles as a usage example of custom
/// tools, tool progress, permission handlers, and ask_user answers) and
/// implements every scenario of test/conformance/README.md. Build it once with
/// `bash conformance/build.sh`, then run it through the shared runner from
/// `dlang/`:
///
///     node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
///
/// It prints exactly one `CONFORMANCE_RESULT <json>` line on stdout.
module conformance_client;

import copilot;

import core.sync.condition : Condition;
import core.sync.mutex : Mutex;
import core.time : Duration, MonoTime, msecs;
import std.algorithm.comparison : max;
import std.algorithm.searching : canFind;
import std.conv : to;
import std.json;
import std.process : environment;
import std.stdio : stderr, stdout;

enum string model = "claude-sonnet-4.5";
enum string toolName = "encrypt_string";
enum string toolDescription = "Encrypts a string";
enum string toolParameters = `{"type":"object","properties":{"input":`
    ~ `{"type":"string","description":"String to encrypt"}},"required":["input"]}`;
enum string toolResult = "HELLO";
enum string toolPrompt = "Use encrypt_string to encrypt this string: Hello";
enum string progressMessage = "encrypting";
enum string askUserPrompt = "Ask me to choose between 'Option A' and 'Option B' using the "
    ~ "ask_user tool. Wait for my response before continuing.";
enum string askUserAnswer = "Option A";
immutable string[] scenarios = ["tools", "permission-reject", "tool-progress", "ask-user"];

/// The CONFORMANCE_RESULT fields. SDK handlers run on worker threads and
/// event listeners on the reader thread, so every access holds `mutex`.
final class Recorder
{
    Mutex mutex;
    Condition changed;
    immutable string scenario;
    JSONValue[] toolCalls;
    JSONValue[] permissionRequests;
    string[] progressMessages;
    JSONValue[] userInputRequests;
    string finalMessage;
    string error;
    bool sent;
    bool idle;

    this(string scenario)
    {
        this.scenario = scenario;
        mutex = new Mutex();
        changed = new Condition(mutex);
    }

    /// Record the first error only.
    void fail(string message)
    {
        mutex.lock();
        scope (exit) mutex.unlock();
        if (error is null)
            error = message;
    }

    /// Observe one session event.
    void onEvent(SessionEvent event)
    {
        // Sub-agent events never end the main turn.
        if (!event.agentId.isNull) return;
        auto data = event.data();
        mutex.lock();
        scope (exit) mutex.unlock();
        switch (event.type)
        {
            case SessionEventType.assistantMessage:
                finalMessage = text(data, "content");
                break;
            case SessionEventType.toolExecutionProgress:
                progressMessages ~= text(data, "progressMessage");
                break;
            case SessionEventType.sessionError:
                if (error is null)
                    error = "session.error: " ~ text(data, "message");
                break;
            case SessionEventType.sessionIdle:
                if (sent)
                {
                    idle = true;
                    changed.notifyAll();
                }
                break;
            default:
                break;
        }
    }

    /// Wait until the turn ends; false on timeout.
    bool waitForIdle(Duration timeout)
    {
        auto deadline = MonoTime.currTime + timeout;
        mutex.lock();
        scope (exit) mutex.unlock();
        while (!idle)
        {
            auto left = deadline - MonoTime.currTime;
            if (left <= Duration.zero) return false;
            changed.wait(left);
        }
        return true;
    }

    JSONValue toJson()
    {
        mutex.lock();
        scope (exit) mutex.unlock();
        auto result = JSONValue(string[string].init);
        result["scenario"] = scenario;
        result["toolCalls"] = JSONValue(toolCalls.dup);
        result["permissionRequests"] = JSONValue(permissionRequests.dup);
        JSONValue[] progress;
        foreach (m; progressMessages) progress ~= JSONValue(m);
        result["progressMessages"] = JSONValue(progress);
        result["userInputRequests"] = JSONValue(userInputRequests.dup);
        result["finalMessage"] = finalMessage;
        result["error"] = error is null ? JSONValue(null) : JSONValue(error);
        return result;
    }
}

/// A string member of an event's data ("" when absent).
string text(JSONValue data, string key)
{
    if (data.type != JSONType.object) return "";
    auto p = key in data;
    return (p !is null && (*p).type == JSONType.string) ? (*p).str : "";
}

/// Stop the client, falling back to a hard stop.
void stopClient(CopilotClient client)
{
    try
    {
        client.stop();
    }
    catch (Exception)
    {
        client.forceStop();
    }
}

void run(Recorder rec)
{
    auto workDir = environment["CONFORMANCE_WORK_DIR"];
    // Report our own timeout before the runner's per-scenario limit kills us.
    auto limit = environment.get("CONFORMANCE_TIMEOUT_SECONDS", "180").to!double;
    auto waitFor = (cast(long) (max(10.0, limit - 20.0) * 1000)).msecs;

    // The SDK spawns COPILOT_CLI_PATH over stdio with the inherited
    // environment (the runner's proxy settings and isolated homes).
    CopilotClientOptions options;
    options.autoStart = false;
    options.cwd = workDir;
    auto client = new CopilotClient(options);
    client.start();
    scope (exit) stopClient(client);

    SessionConfig config;
    config.model = model;
    config.workingDirectory = workDir;
    config.onPermissionRequest = (PermissionRequest request, PermissionInvocation invocation) {
        rec.mutex.lock();
        scope (exit) rec.mutex.unlock();
        auto entry = JSONValue(string[string].init);
        entry["kind"] = request.kind;
        rec.permissionRequests ~= entry;
        return rec.scenario == "permission-reject"
            ? PermissionResult.reject()
            : PermissionResult.approveOnce();
    };

    CopilotSession session;
    if (rec.scenario == "ask-user")
    {
        config.onUserInputRequest = (UserInputRequest request) {
            rec.mutex.lock();
            scope (exit) rec.mutex.unlock();
            auto entry = JSONValue(string[string].init);
            entry["question"] = request.question;
            rec.userInputRequests ~= entry;
            UserInputResponse response;
            response.answer = askUserAnswer;
            response.wasFreeform = false;
            return response;
        };
        session = client.createSession(config);
    }
    else
    {
        auto encrypt = defineTool(toolName, toolDescription, toolParameters,
            (ToolInvocation invocation) {
                {
                    rec.mutex.lock();
                    scope (exit) rec.mutex.unlock();
                    auto call = JSONValue(string[string].init);
                    call["name"] = invocation.toolName;
                    call["arguments"] = invocation.arguments;
                    rec.toolCalls ~= call;
                }
                if (rec.scenario == "tool-progress")
                    invocation.reportProgress(progressMessage); // best-effort on older runtimes
                return successResult(invocation.toolCallId, toolResult);
            });
        session = client.createSession(config, [encrypt]);
    }

    session.addEventListener((SessionEvent event) @trusted { rec.onEvent(event); });
    {
        rec.mutex.lock();
        scope (exit) rec.mutex.unlock();
        rec.sent = true;
    }
    session.send(rec.scenario == "ask-user" ? askUserPrompt : toolPrompt);
    if (!rec.waitForIdle(waitFor))
        rec.fail("timed out after " ~ to!string(waitFor.total!"seconds")
            ~ "s waiting for session.idle");
    session.disconnect();
}

int main()
{
    auto scenario = environment.get("CONFORMANCE_SCENARIO", "");
    auto rec = new Recorder(scenario);
    if (!scenarios.canFind(scenario))
    {
        rec.fail("unknown scenario '" ~ scenario ~ "'; expected one of tools, "
            ~ "permission-reject, tool-progress, ask-user");
    }
    else
    {
        try
        {
            run(rec);
        }
        catch (Throwable e) // every failure must still produce a result line
        {
            stderr.writeln(e.toString());
            rec.fail(typeid(e).name ~ ": " ~ e.msg);
        }
    }
    stdout.writeln("CONFORMANCE_RESULT ", rec.toJson().toString());
    stdout.flush();
    return 0;
}
