/// Unit tests for the Copilot D SDK.
///
/// Tests exercise JSON serialization, type helpers, tool definitions,
/// the JSON-RPC framing logic, and session event dispatch.
module copilot.client_test;

import std.json;
import std.typecons : Nullable;
import std.conv : to;

import copilot.types;
import copilot.jsonrpc;
import copilot.session;
import copilot.tools;

// ---------------------------------------------------------------------------
// Type serialization tests
// ---------------------------------------------------------------------------

unittest
{
    // SessionConfig default serialization.
    auto cfg = SessionConfig.init;
    auto j = cfg.toJson();
    assert(j["streaming"].type == JSONType.false_);
    assert(j["infiniteSessions"]["enabled"].type == JSONType.true_);
    assert("systemMessage" !in j);
    assert("provider" !in j);
    assert("tools" !in j);
}

unittest
{
    // SessionConfig with all fields populated.
    auto cfg = SessionConfig(
        true,                                       // streaming
        Nullable!string("You are a helpful assistant."), // systemMessage
        Nullable!ProviderConfig(ProviderConfig(
            Nullable!string("gpt-4"),
            Nullable!string("https://api.example.com"),
        )),
        [Tool("greet", "Say hello", JSONValue(["type": "object"]))],
        false,                                      // infiniteSessions
    );
    auto j = cfg.toJson();
    assert(j["streaming"].type == JSONType.true_);
    assert(j["infiniteSessions"]["enabled"].type == JSONType.false_);
    assert(j["systemMessage"]["mode"].str == "append");
    assert(j["systemMessage"]["content"].str == "You are a helpful assistant.");
    assert(j["provider"]["wireModel"].str == "gpt-4");
    assert(j["provider"]["baseUrl"].str == "https://api.example.com");
    assert(j["tools"].array.length == 1);
    assert(j["tools"][0]["name"].str == "greet");
}

unittest
{
    // ResumeSessionConfig serialization.
    auto cfg = ResumeSessionConfig("sess-42", true);
    auto j = cfg.toJson();
    assert(j["sessionId"].str == "sess-42");
    assert(j["streaming"].type == JSONType.true_);
}

// ---------------------------------------------------------------------------
// Tool and ToolResult tests
// ---------------------------------------------------------------------------

unittest
{
    // Tool.toJson round-trip.
    auto t = Tool("calculator", "Do math", parseJSON(`{"type":"object","properties":{"expr":{"type":"string"}}}`));
    auto j = t.toJson();
    assert(j["name"].str == "calculator");
    assert(j["description"].str == "Do math");
    assert(j["parameters"]["type"].str == "object");
}

unittest
{
    // ToolResult success serialization.
    auto r = ToolResult("call-1", "42", false);
    auto j = r.toJson();
    assert(j["id"].str == "call-1");
    assert(j["result"].str == "42");
    assert("isError" !in j);
}

unittest
{
    // ToolResult error serialization.
    auto r = ToolResult("call-2", "boom", true);
    auto j = r.toJson();
    assert(j["isError"].type == JSONType.true_);
}

// ---------------------------------------------------------------------------
// defineTool helper tests
// ---------------------------------------------------------------------------

unittest
{
    auto binding = defineTool(
        "echo",
        "Echo input",
        `{"type":"object","properties":{"text":{"type":"string"}}}`,
        (string callId, JSONValue args) @safe {
            return successResult(callId, "echoed");
        },
    );
    assert(binding.tool.name == "echo");
    assert(binding.tool.description == "Echo input");

    auto result = binding.handler("id-1", JSONValue(null));
    assert(result.result == "echoed");
    assert(!result.isError);
}

unittest
{
    // errorResult helper.
    auto r = errorResult("id-x", "something failed");
    assert(r.isError);
    assert(r.result == "something failed");
}

// ---------------------------------------------------------------------------
// SessionEvent tests
// ---------------------------------------------------------------------------

unittest
{
    // parseEventType known values.
    assert(parseEventType("assistant.message") == SessionEventType.assistantMessage);
    assert(parseEventType("session.idle") == SessionEventType.sessionIdle);
    assert(parseEventType("session.compaction_start") == SessionEventType.compactionStart);
    assert(parseEventType("not.real") == SessionEventType.unknown);
}

unittest
{
    // SessionEvent.stringField extraction.
    auto payload = parseJSON(`{"content":"hello","number":42}`);
    auto ev = SessionEvent(SessionEventType.assistantMessage, payload);
    assert(!ev.stringField("content").isNull);
    assert(ev.stringField("content").get == "hello");
    assert(ev.stringField("number").isNull); // not a string
    assert(ev.stringField("missing").isNull);
}

// ---------------------------------------------------------------------------
// SessionInfo / CopilotStatus from JSON
// ---------------------------------------------------------------------------

unittest
{
    auto j = parseJSON(`{"sessionId":"abc-123"}`);
    auto info = SessionInfo.fromJson(j);
    assert(info.sessionId == "abc-123");
}

unittest
{
    auto j = parseJSON(`{"status":"ready","version":"1.2.3"}`);
    auto s = CopilotStatus.fromJson(j);
    assert(s.status == "ready");
    assert(!s.version_.isNull);
    assert(s.version_.get == "1.2.3");
}

unittest
{
    // Missing fields should not crash.
    auto j = parseJSON(`{}`);
    auto info = SessionInfo.fromJson(j);
    assert(info.sessionId == "");
    auto s = CopilotStatus.fromJson(j);
    assert(s.status == "");
    assert(s.version_.isNull);
}

// ---------------------------------------------------------------------------
// ProviderConfig serialization
// ---------------------------------------------------------------------------

unittest
{
    auto p = ProviderConfig(Nullable!string("gpt-4"), Nullable!string.init);
    auto j = p.toJson();
    assert(j["wireModel"].str == "gpt-4");
    assert("baseUrl" !in j);
}

// ---------------------------------------------------------------------------
// CopilotClientOptions defaults
// ---------------------------------------------------------------------------

unittest
{
    auto o = CopilotClientOptions.init;
    assert(o.cliPath == "github-copilot");
    assert(o.useStdio == true);
    assert(o.logLevel == "info");
    assert(o.autoStart == true);
    assert(o.autoRestart == false);
    assert(o.useLoggedInUser == true);
    assert(o.cliUrl.isNull);
    assert(o.port.isNull);
    assert(o.gitHubToken.isNull);
}

// ---------------------------------------------------------------------------
// MessageOptions defaults
// ---------------------------------------------------------------------------

unittest
{
    auto m = MessageOptions.init;
    assert(m.attachments.length == 0);
    assert(m.responseFormat.isNull);
}

// ---------------------------------------------------------------------------
// JsonRpcError
// ---------------------------------------------------------------------------

unittest
{
    bool caught = false;
    try
    {
        throw new JsonRpcError("test error");
    }
    catch (JsonRpcError e)
    {
        assert(e.msg == "test error");
        caught = true;
    }
    assert(caught);
}

// ---------------------------------------------------------------------------
// v2.6.0 upstream-sync features
// ---------------------------------------------------------------------------

unittest
{
    // JsonRpcError carries the JSON-RPC error code.
    auto e = new JsonRpcError("Method not found", methodNotFoundCode);
    assert(e.code == -32601);
    assert(new JsonRpcError("plain").code == 0);
}

unittest
{
    // capi carries the auto tier and WebSocket responses; nothing new by default.
    auto plain = SessionConfig.init.toJson();
    assert("capi" !in plain);
    assert("enableWebSocketResponses" !in plain);
    assert("hooks" !in plain);
    assert("featureFlags" !in plain);
    assert("gitHubTokenProviderRegistrationId" !in plain);

    SessionConfig cfg;
    cfg.autoTier = AutoTier.intelligence;
    cfg.enableWebSocketResponses = true;
    auto j = cfg.toJson();
    assert(j["capi"]["autoTier"].str == "intelligence");
    assert(j["capi"]["enableWebSocketResponses"].type == JSONType.true_);
    assert("enableWebSocketResponses" !in j);
}

unittest
{
    // Session create options.
    SessionConfig cfg;
    cfg.askUserVariant = AskUserVariant.elicitation;
    cfg.featureFlags = (bool[string]).init;
    cfg.allowedModels = ["gpt-5", "claude-sonnet-4.6"];
    cfg.authClientIdMetadataUrl = "https://example.com/client.json";
    cfg.name = "triage";
    cfg.agentDirectories = ["/agents"];
    cfg.hookDirectories = ["/hooks"];
    cfg.interactiveUser = true;
    cfg.excludedManagedSettings = ["model"];
    cfg.enforceManagedModelDefaults = true;
    cfg.trustWorkingDirectory = TrustWorkingDirectory.session;
    cfg.refreshCustomInstructions = true;

    SandboxConfig sandbox;
    sandbox.enabled = true;
    sandbox.allowBypass = true;
    sandbox.sandboxMcpServers = false;
    cfg.sandboxConfig = sandbox;

    ImageGenerationConfig images;
    images.enabled = true;
    images.saveToDisk = false;
    cfg.imageGeneration = images;

    AutopilotConfig autopilot;
    autopilot.continuationEnabled = true;
    autopilot.maxContinues = 3;
    cfg.autopilot = autopilot;

    auto j = cfg.toJson();
    assert(j["askUserVariant"].str == "elicitation");
    assert(j["featureFlags"].type == JSONType.object);
    assert(j["featureFlags"].toString() == "{}");
    assert(j["allowedModels"][1].str == "claude-sonnet-4.6");
    assert(j["authClientIdMetadataUrl"].str == "https://example.com/client.json");
    assert(j["name"].str == "triage");
    assert(j["agentDirectories"][0].str == "/agents");
    assert(j["hookDirectories"][0].str == "/hooks");
    assert(j["interactiveUser"].type == JSONType.true_);
    assert(j["excludedManagedSettings"][0].str == "model");
    assert(j["enforceManagedModelDefaults"].type == JSONType.true_);
    assert(j["trustWorkingDirectory"].str == "session");
    assert(j["refreshCustomInstructions"].type == JSONType.true_);
    assert(j["sandboxConfig"]["enabled"].type == JSONType.true_);
    assert(j["sandboxConfig"]["allowBypass"].type == JSONType.true_);
    assert(j["sandboxConfig"]["sandboxMcpServers"].type == JSONType.false_);
    assert("addCurrentWorkingDirectory" !in j["sandboxConfig"]);
    assert(j["imageGeneration"]["enabled"].type == JSONType.true_);
    assert(j["imageGeneration"]["saveToDisk"].type == JSONType.false_);
    assert("watermark" !in j["imageGeneration"]);
    assert(j["autopilot"]["continuationEnabled"].type == JSONType.true_);
    assert(j["autopilot"]["maxContinues"].integer == 3);
}

unittest
{
    // Session resume options.
    ResumeSessionConfig cfg;
    cfg.sessionId = "sess-1";
    cfg.autoTier = AutoTier.fast;
    cfg.allowTranscriptRecovery = true;
    cfg.featureFlags = ["beta": true];
    auto j = cfg.toJson();
    assert(j["capi"]["autoTier"].str == "fast");
    assert("enableWebSocketResponses" !in j["capi"]);
    assert(j["allowTranscriptRecovery"].type == JSONType.true_);
    assert(j["featureFlags"]["beta"].type == JSONType.true_);
    assert("name" !in j);
    assert("trustWorkingDirectory" !in j);
}

unittest
{
    // Sub-agent hooks enable the hooks flag and use typed inputs/outputs.
    SessionConfig cfg;
    cfg.onSubagentStart = (SubagentStartHookInput input) {
        SubagentStartHookOutput output;
        output.additionalContext = "context for " ~ input.agentName;
        return output;
    };
    assert(cfg.toJson()["hooks"].type == JSONType.true_);

    auto start = SubagentStartHookInput.fromJson(parseJSON(
        `{"sessionId":"s1","timestamp":1700000000000,"workingDirectory":"/w",` ~
        `"transcriptPath":"/t","agentName":"explore","agentDisplayName":"Explore"}`));
    assert(start.sessionId == "s1");
    assert(start.timestamp == 1700000000000);
    assert(start.agentName == "explore");
    assert(start.agentDisplayName.get == "Explore");
    assert(start.agentDescription.isNull);
    assert(cfg.onSubagentStart(start).toJson()["additionalContext"].str == "context for explore");

    auto stop = SubagentStopHookInput.fromJson(parseJSON(
        `{"sessionId":"s1","agentName":"explore","agentType":"explore",` ~
        `"stopReason":"end_turn","response":"done","agentId":"a-1"}`));
    assert(stop.agentType == "explore");
    assert(stop.stopReason == "end_turn");
    assert(stop.response == "done");
    assert(stop.agentId.get == "a-1");

    SubagentStopHookOutput out_;
    out_.decision = "block";
    out_.reason = "keep going";
    auto oj = out_.toJson();
    assert(oj["decision"].str == "block");
    assert(oj["reason"].str == "keep going");
    assert("modifiedResponse" !in oj);
}

unittest
{
    // Message source, client info, token results, BYOK provider, model limits.
    assert(MessageSource.user == "user");
    assert(MessageSource.system == "system");
    assert(MessageSource.agent("abc") == "agent-abc");

    auto m = MessageOptions.init;
    assert(m.source.isNull);
    assert(m.responseSchema.type == JSONType.null_);

    assert(ClientInfo.init.toWire().type == JSONType.null_);
    auto wire = ClientInfo("acme-portal", "2.4.0", "", "").toWire();
    assert(wire["editorName"].str == "acme-portal");
    assert(wire["editorVersion"].str == "2.4.0");
    assert("extensionName" !in wire);

    auto tok = GitHubTokenProviderResult.token("gho_x", 28_800).toJson();
    assert(tok["kind"].str == "token");
    assert(tok["accessToken"].str == "gho_x");
    assert(tok["expiresIn"].integer == 28_800);
    assert("tokenType" !in tok);
    auto cancelled = GitHubTokenProviderResult.cancelled().toJson();
    assert(cancelled["kind"].str == "cancelled");
    assert("accessToken" !in cancelled);

    ProviderConfig provider;
    provider.baseUrl = "http://localhost:11434/v1";
    provider.modelProvider = ModelProvider.ollama;
    provider.apiKeyCommand = "print-key";
    auto pj = provider.toJson();
    assert(pj["modelProvider"].str == "ollama");
    assert(pj["apiKeyCommand"].str == "print-key");

    ModelLimitsOverride limits;
    limits.maxOutputTokens = 4096;
    auto caps = limits.toModelCapabilities();
    assert(caps["limits"]["max_output_tokens"].integer == 4096);
    assert("max_prompt_tokens" !in caps["limits"]);
}

// ---------------------------------------------------------------------------
// SDK protocol 4
// ---------------------------------------------------------------------------

unittest
{
    import copilot.sdk_protocol_version : SdkProtocolVersion;
    import copilot.client : verifyProtocolVersion;
    import std.algorithm.searching : canFind;
    import std.exception : assertThrown, collectException;

    assert(SdkProtocolVersion == 4);
    verifyProtocolVersion(parseJSON(`{"protocolVersion":4}`));
    assertThrown(verifyProtocolVersion(parseJSON(`{"protocolVersion":3}`)));
    auto e = collectException(verifyProtocolVersion(parseJSON(`{"message":"pong"}`)));
    assert(e !is null && e.msg.canFind("does not report a protocol version"));
}

unittest
{
    import copilot.session_params : groupSessionParams;

    // Flat keys move into groups; resume renames and drops create-only keys.
    auto flat = parseJSON(`{"sessionId":"s","model":"m","streaming":true,` ~
        `"requestPermission":true,"tools":[{"name":"t","idempotent":true}],"hooks":true,` ~
        `"disableResume":true,"trustWorkingDirectory":"session",` ~
        `"mcpServers":{"x":{"command":"c"}},"futureKey":1}`);
    auto g = groupSessionParams(flat, true);
    assert(g["model"].str == "m");
    assert(g["events"]["streaming"].type == JSONType.true_);
    assert(g["permissions"]["request"].type == JSONType.true_);
    assert(g["tools"]["definitions"][0]["idempotent"].type == JSONType.true_);
    assert(g["hooks"]["hasHandlers"].type == JSONType.true_);
    assert(g["suppressResumeEvent"].type == JSONType.true_);
    assert(g["mcp"]["envValueMode"].str == "direct");
    assert(g["futureKey"].integer == 1);
    assert("streaming" !in g);
    assert("filesystem" !in g);
}

unittest
{
    import copilot.session_params : groupSessionParams, applyEmptyModeDefaults;

    // Legacy provider becomes the named "default" provider with CAPI disabled.
    SessionConfig cfg;
    cfg.model = "gpt";
    ProviderConfig provider;
    provider.type = "openai";
    provider.baseUrl = "https://example.com/v1";
    provider.apiKeyCommand = "get-key";
    provider.maxOutputTokens = 100;
    cfg.provider = provider;
    auto g = groupSessionParams(cfg.toJson(), false);
    assert("provider" !in g);
    assert(g["inference"]["providers"][0]["name"].str == "default");
    assert(g["inference"]["providers"][0]["apiKeyCommand"].str == "get-key");
    assert("maxOutputTokens" !in g["inference"]["providers"][0]);
    assert(g["inference"]["defaultProvider"].str == "default");
    assert(g["inference"]["models"][0]["id"].str == "gpt");
    assert(g["inference"]["models"][0]["maxOutputTokens"].integer == 100);
    assert(g["github"]["capi"]["enabled"].type == JSONType.false_);
    assert(g["state"]["infiniteSessions"]["enabled"].type == JSONType.true_);

    // WebSocket responses also live under capi but keep the legacy provider.
    cfg.enableWebSocketResponses = true;
    auto ws = groupSessionParams(cfg.toJson(), false);
    assert(ws["inference"]["defaultProvider"].str == "default");
    assert(ws["github"]["capi"]["enabled"].type == JSONType.false_);
    assert(ws["github"]["capi"]["enableWebSocketResponses"].type == JSONType.true_);

    // Empty-mode defaults never override caller values.
    auto payload = parseJSON(`{"state":{"memory":{"enabled":true}}}`);
    applyEmptyModeDefaults(payload);
    assert(payload["state"]["memory"]["enabled"].type == JSONType.true_);
    assert(payload["state"]["skipEmbeddingRetrieval"].type == JSONType.true_);
    assert(payload["mcp"]["oauthTokenStorage"].str == "in-memory");
    assert(parseClientMode("copilot-cli") == ClientMode.codingAgent);
}

// ---------------------------------------------------------------------------
// v3.1.0: ask-user image attachments
// ---------------------------------------------------------------------------

unittest
{
    // The user-input handler sees the image constraints, requestId and _meta;
    // attachments are sent only when set.
    SessionConfig cfg;
    cfg.onUserInputRequest = (UserInputRequest request) {
        UserInputResponse response;
        if (request.imageAttachmentConstraints.isNull)
        {
            response.answer = "no images";
            return response;
        }
        auto constraints = request.imageAttachmentConstraints.get;
        assert(constraints.allowedMimeTypes == ["image/png"]);
        assert(constraints.maxBytesPerImage == 1024);
        assert(constraints.maxCount == 2);
        assert(request.requestId.get == "req-1");
        assert(request.meta["ext"].str == "on");
        response.attachments = [UserInputImageAttachment("aGVsbG8=", "image/png")];
        return response;
    };
    assert(cfg.toJson()["requestUserInput"].type == JSONType.true_);
    auto noHandler = SessionConfig.init.toJson();
    assert("requestUserInput" !in noHandler);

    auto session = new CopilotSession("s1", null);
    session.configureCallbacks(null, null, cfg.onUserInputRequest);
    auto withImage = session.handleUserInput(parseJSON(
        `{"sessionId":"s1","question":"Attach a screenshot","requestId":"req-1",` ~
        `"imageAttachmentConstraints":{"allowedMimeTypes":["image/png"],` ~
        `"maxBytesPerImage":1024,"maxCount":2},"_meta":{"ext":"on"}}`));
    assert(withImage["answer"].str == "");
    assert(withImage["wasFreeform"].type == JSONType.true_);
    auto image = withImage["attachments"][0];
    assert(image["type"].str == "image");
    assert(image["data"].str == "aGVsbG8=");
    assert(image["mimeType"].str == "image/png");
    assert("displayName" !in image);

    auto plain = session.handleUserInput(parseJSON(`{"sessionId":"s1","question":"Name?"}`));
    assert(plain["answer"].str == "no images");
    assert("attachments" !in plain);
}

// ---------------------------------------------------------------------------
// v3.2.0: protocol 4 event-path dispatch against a scripted runtime
// ---------------------------------------------------------------------------

version (unittest)
{
    import copilot.client : CopilotClient;
    import core.sync.mutex : Mutex;
    import core.thread : Thread;
    import core.time : Duration, MonoTime, msecs, seconds;
    import std.process : pipe;
    import std.stdio : File;

    /// Read one Content-Length framed message (null at end of stream).
    Nullable!JSONValue readFrame(File input)
    {
        import std.string : indexOf, strip;
        char[] header;
        ubyte[1] one;
        while (header.length < 4 || header[$ - 4 .. $] != "\r\n\r\n")
        {
            if (input.rawRead(one[]).length == 0) return Nullable!JSONValue.init;
            header ~= cast(char) one[0];
        }
        auto text = cast(string) header;
        auto rest = text[text.indexOf("Content-Length:") + 15 .. $];
        auto length = rest[0 .. rest.indexOf("\r\n")].strip.to!size_t;
        auto body_ = new ubyte[length];
        size_t got = 0;
        while (got < length)
        {
            auto chunk = input.rawRead(body_[got .. $]);
            if (chunk.length == 0) return Nullable!JSONValue.init;
            got += chunk.length;
        }
        return Nullable!JSONValue(parseJSON(cast(string) body_));
    }

    /// A scripted runtime at the far end of two pipes, driving a real
    /// `CopilotClient`. It records every message the SDK sends and answers
    /// SDK requests with `respond` (a thrown `JsonRpcError` is sent as an
    /// error reply).
    final class FakeRuntime
    {
        CopilotClient client;
        JSONValue delegate(string method, JSONValue params) respond;
        /// Runs after an SDK request is recorded, before it is answered.
        void delegate(string method, JSONValue params) beforeReply;

        private File _fromSdk;
        private File _toSdk;
        private File _sdkOutput;
        private Thread _reader;
        private Mutex _mutex;
        private Mutex _writeMutex;
        private JSONValue[] _received;
        private int _nextId = 1000;

        this()
        {
            auto sdkToRuntime = pipe();
            auto runtimeToSdk = pipe();
            _fromSdk = sdkToRuntime.readEnd;
            _toSdk = runtimeToSdk.writeEnd;
            _sdkOutput = sdkToRuntime.writeEnd;
            _mutex = new Mutex();
            _writeMutex = new Mutex();
            respond = (string method, JSONValue params) => defaultReply(method, params);
            _reader = new Thread(&readLoop);
            _reader.isDaemon = true;
            _reader.start();
            CopilotClientOptions options;
            options.autoStart = false;
            client = new CopilotClient(options);
            client.attachTransport(runtimeToSdk.readEnd, sdkToRuntime.writeEnd);
        }

        /// Stop the client and end both reader threads by closing the write
        /// ends of the pipes.
        void close()
        {
            client.forceStop();
            {
                _writeMutex.lock();
                scope (exit) _writeMutex.unlock();
                _toSdk.close();
            }
            _sdkOutput.close();
            _reader.join(false);
        }

        static JSONValue defaultReply(string method, JSONValue params)
        {
            if (method == "session.create")
                return parseJSON(`{"sessionId":"s1"}`);
            if (method == "session.resume")
                return parseJSON(`{"sessionId":` ~ params["sessionId"].toString() ~ `}`);
            return parseJSON(`{"success":true}`);
        }

        void write(JSONValue message)
        {
            auto body_ = message.toString();
            auto frame = "Content-Length: " ~ to!string(body_.length) ~ "\r\n\r\n" ~ body_;
            _writeMutex.lock();
            scope (exit) _writeMutex.unlock();
            if (!_toSdk.isOpen) return;
            _toSdk.rawWrite(cast(const(ubyte)[]) frame);
            _toSdk.flush();
        }

        /// Deliver a session event envelope (`event` carries type and data).
        void rawEvent(JSONValue event, string sessionId = "s1")
        {
            auto params = JSONValue(string[string].init);
            params["sessionId"] = sessionId;
            params["event"] = event;
            auto message = JSONValue(string[string].init);
            message["jsonrpc"] = "2.0";
            message["method"] = "session.event";
            message["params"] = params;
            write(message);
        }

        /// Deliver a session event of `type` with `data`.
        void event(string type, string dataJson, string sessionId = "s1")
        {
            auto ev = JSONValue(string[string].init);
            ev["type"] = type;
            ev["data"] = parseJSON(dataJson);
            ev["id"] = "event-" ~ type;
            ev["timestamp"] = "2026-11-25T10:00:00.000Z";
            rawEvent(ev, sessionId);
        }

        /// Send a server-to-client request and return the SDK's reply.
        JSONValue call(string method, JSONValue params)
        {
            int id;
            {
                _mutex.lock();
                scope (exit) _mutex.unlock();
                id = _nextId++;
            }
            auto message = JSONValue(string[string].init);
            message["jsonrpc"] = "2.0";
            message["id"] = id;
            message["method"] = method;
            message["params"] = params;
            write(message);
            return waitFor((JSONValue m) => "method" !in m && "id" in m
                && m["id"].type == JSONType.integer && m["id"].integer == id);
        }

        /// The first recorded message matching `match`, waiting up to 5 seconds.
        JSONValue waitFor(bool delegate(JSONValue) match, Duration timeout = 5.seconds)
        {
            auto deadline = MonoTime.currTime + timeout;
            while (true)
            {
                foreach (m; snapshot())
                    if (match(m)) return m;
                assert(MonoTime.currTime < deadline, "timed out waiting for an SDK message");
                Thread.sleep(5.msecs);
            }
        }

        /// The params of the first SDK request for `method` matching `match`.
        JSONValue waitForRequest(string method, bool delegate(JSONValue) match = null)
        {
            return waitFor((JSONValue m) => isRequest(m, method)
                && (match is null || match(m["params"])))["params"];
        }

        /// The params of every recorded SDK request for `method`.
        JSONValue[] requests(string method)
        {
            JSONValue[] found;
            foreach (m; snapshot())
                if (isRequest(m, method)) found ~= m["params"];
            return found;
        }

        JSONValue[] snapshot()
        {
            _mutex.lock();
            scope (exit) _mutex.unlock();
            return _received.dup;
        }

        static bool isRequest(JSONValue m, string method)
        {
            return "id" in m && "method" in m && m["method"].str == method;
        }

        private void readLoop()
        {
            while (true)
            {
                Nullable!JSONValue next;
                try { next = readFrame(_fromSdk); } catch (Exception) { return; }
                if (next.isNull) return;
                auto message = next.get;
                {
                    _mutex.lock();
                    scope (exit) _mutex.unlock();
                    _received ~= message;
                }
                if ("id" !in message || "method" !in message) continue;
                auto method = message["method"].str;
                auto params = "params" in message ? message["params"] : JSONValue(null);
                if (beforeReply !is null) beforeReply(method, params);
                auto reply = JSONValue(string[string].init);
                reply["jsonrpc"] = "2.0";
                reply["id"] = message["id"];
                try
                {
                    reply["result"] = respond(method, params);
                }
                catch (JsonRpcError e)
                {
                    auto error = JSONValue(string[string].init);
                    error["code"] = e.code;
                    error["message"] = e.msg;
                    reply["error"] = error;
                }
                write(reply);
            }
        }
    }

    /// The `encrypt_string` schema used by the event-path tests.
    enum string encryptSchema = `{"type":"object","properties":{"input":{"type":"string"}}}`;

    /// Give an (incorrect) answer to an ignored event time to show up.
    void settle() { Thread.sleep(200.msecs); }
}

unittest
{
    // external_tool.requested runs the handler and answers with
    // session.tools.handlePendingToolCall; the payload declares the tool
    // with hasHandler and permissions.request.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    SessionConfig config;
    config.onPermissionRequest = (PermissionRequest r, PermissionInvocation i) =>
        PermissionResult.approveOnce();
    JSONValue seenArguments;
    auto tool = defineTool("encrypt_string", "Encrypts a string", encryptSchema,
        (ToolInvocation invocation) {
            seenArguments = invocation.arguments;
            assert(invocation.sessionId == "s1" && invocation.requestId == "r1");
            assert(invocation.toolCallId == "tc1" && invocation.toolName == "encrypt_string");
            return successResult(invocation.toolCallId, "HELLO");
        });
    auto session = fake.client.createSession(config, [tool]);
    auto create = fake.waitForRequest("session.create");
    assert(create["permissions"]["request"].type == JSONType.true_);
    auto definition = create["tools"]["definitions"][0];
    assert(definition["name"].str == "encrypt_string");
    assert(definition["hasHandler"].type == JSONType.true_);
    assert(definition["parameters"]["type"].str == "object");

    fake.event("external_tool.requested", `{"requestId":"r1","sessionId":"s1",`
        ~ `"toolCallId":"tc1","toolName":"encrypt_string","arguments":{"input":"Hello"}}`);
    auto answer = fake.waitForRequest("session.tools.handlePendingToolCall");
    assert(answer["sessionId"].str == "s1");
    assert(answer["requestId"].str == "r1");
    assert(answer["result"].str == "HELLO");
    assert("error" !in answer);
    assert(seenArguments["input"].str == "Hello");
}

unittest
{
    // A throwing handler answers with `error`; a failure result answers with
    // a failure ToolResultObject; a legacy (callId, arguments) handler works.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    auto boom = defineTool("boom", "Throws", encryptSchema, (ToolInvocation invocation) {
        if (invocation.toolName == "boom")
            throw new Exception("kaput");
        return successResult(invocation.toolCallId, "unreachable");
    });
    auto fails = defineTool("fails", "Fails", encryptSchema,
        (string callId, JSONValue args) @safe => errorResult(callId, "bad input"));
    auto legacy = defineTool("legacy", "Legacy", encryptSchema,
        (string callId, JSONValue args) @safe => successResult(callId, "id " ~ callId));
    fake.client.createSession(SessionConfig.init, [boom, fails, legacy]);

    fake.event("external_tool.requested",
        `{"requestId":"r-boom","toolCallId":"t1","toolName":"boom","arguments":{}}`);
    auto thrown = fake.waitForRequest("session.tools.handlePendingToolCall",
        (JSONValue p) => p["requestId"].str == "r-boom");
    assert(thrown["error"].str == "kaput");
    assert("result" !in thrown);

    fake.event("external_tool.requested",
        `{"requestId":"r-fails","toolCallId":"t2","toolName":"fails","arguments":{}}`);
    auto failure = fake.waitForRequest("session.tools.handlePendingToolCall",
        (JSONValue p) => p["requestId"].str == "r-fails");
    assert(failure["result"]["resultType"].str == "failure");
    assert(failure["result"]["textResultForLlm"].str == "bad input");

    fake.event("external_tool.requested",
        `{"requestId":"r-legacy","toolCallId":"t3","toolName":"legacy","arguments":{}}`);
    auto plain = fake.waitForRequest("session.tools.handlePendingToolCall",
        (JSONValue p) => p["requestId"].str == "r-legacy");
    assert(plain["result"].str == "id t3");
}

unittest
{
    // Requests for tools this session does not own, declaration-only tools
    // (hasHandler false), and duplicates of a running request are not answered.
    import core.atomic : atomicOp, atomicLoad;
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    shared int runs;
    auto tool = defineTool("encrypt_string", "Encrypts", encryptSchema,
        (ToolInvocation invocation) {
            atomicOp!"+="(runs, 1);
            Thread.sleep(100.msecs);
            return successResult(invocation.toolCallId, "ok");
        });
    fake.client.createSession(SessionConfig.init, [tool]);

    fake.event("external_tool.requested",
        `{"requestId":"other","toolCallId":"t0","toolName":"not_mine","arguments":{}}`);
    fake.event("external_tool.requested", `{"requestId":"declared","toolCallId":"t1",`
        ~ `"toolName":"encrypt_string","arguments":{},"hasHandler":false}`);
    fake.event("external_tool.requested",
        `{"requestId":"dup","toolCallId":"t2","toolName":"encrypt_string","arguments":{}}`);
    fake.event("external_tool.requested",
        `{"requestId":"dup","toolCallId":"t2","toolName":"encrypt_string","arguments":{}}`);
    fake.waitForRequest("session.tools.handlePendingToolCall",
        (JSONValue p) => p["requestId"].str == "dup");
    settle();
    auto answers = fake.requests("session.tools.handlePendingToolCall");
    assert(answers.length == 1);
    assert(atomicLoad(runs) == 1);
}

unittest
{
    // external_tool.completed arriving before the answer's RPC response does
    // not break the answer, and `{ "success": false }` is not raised as an
    // error (no retry with `error`).
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    fake.beforeReply = (string method, JSONValue params) {
        if (method == "session.tools.handlePendingToolCall")
            fake.event("external_tool.completed", `{"requestId":"` ~ params["requestId"].str ~ `"}`);
    };
    fake.respond = (string method, JSONValue params) {
        if (method == "session.tools.handlePendingToolCall")
            return parseJSON(`{"success":false}`);
        return FakeRuntime.defaultReply(method, params);
    };
    auto tool = defineTool("encrypt_string", "Encrypts", encryptSchema,
        (string callId, JSONValue args) @safe => successResult(callId, "HELLO"));
    fake.client.createSession(SessionConfig.init, [tool]);
    fake.event("external_tool.requested",
        `{"requestId":"r1","toolCallId":"t1","toolName":"encrypt_string","arguments":{}}`);
    fake.waitForRequest("session.tools.handlePendingToolCall");
    settle();
    auto answers = fake.requests("session.tools.handlePendingToolCall");
    assert(answers.length == 1);
    assert(answers[0]["result"].str == "HELLO");
}

unittest
{
    // external_tool.completed for a running call stops tracking it: the
    // handler's late result is never sent and its progress reports stop.
    import core.sync.semaphore : Semaphore;
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    auto started = new Semaphore(0);
    auto release = new Semaphore(0);
    ToolInvocation kept;
    auto tool = defineTool("slow", "Slow", encryptSchema, (ToolInvocation invocation) {
        kept = invocation;
        started.notify();
        release.wait();
        return successResult(invocation.toolCallId, "late");
    });
    fake.client.createSession(SessionConfig.init, [tool]);
    fake.event("external_tool.requested",
        `{"requestId":"r1","toolCallId":"t1","toolName":"slow","arguments":{}}`);
    started.wait();
    fake.event("external_tool.completed", `{"requestId":"r1"}`);
    settle();
    assert(!kept.isActive);
    release.notify();
    settle();
    assert(fake.requests("session.tools.handlePendingToolCall").length == 0);
}

unittest
{
    // Tool progress sends session.tools.reportProgress with sessionId,
    // requestId and message; a failing progress RPC does not fail the tool;
    // a report after the handler returned sends nothing.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    fake.respond = (string method, JSONValue params) {
        if (method == "session.tools.reportProgress")
            throw new JsonRpcError("Unhandled method session.tools.reportProgress", methodNotFoundCode);
        return FakeRuntime.defaultReply(method, params);
    };
    ToolInvocation kept;
    auto tool = defineTool("encrypt_string", "Encrypts", encryptSchema,
        (ToolInvocation invocation) {
            kept = invocation;
            invocation.reportProgress("encrypting");
            return successResult(invocation.toolCallId, "HELLO");
        });
    fake.client.createSession(SessionConfig.init, [tool]);
    fake.event("external_tool.requested",
        `{"requestId":"r1","toolCallId":"t1","toolName":"encrypt_string","arguments":{}}`);
    auto answer = fake.waitForRequest("session.tools.handlePendingToolCall");
    assert(answer["result"].str == "HELLO");
    auto progress = fake.requests("session.tools.reportProgress");
    assert(progress.length == 1);
    assert(progress[0]["sessionId"].str == "s1");
    assert(progress[0]["requestId"].str == "r1");
    assert(progress[0]["message"].str == "encrypting");

    kept.reportProgress("too late");
    settle();
    assert(fake.requests("session.tools.reportProgress").length == 1);
}

unittest
{
    // permission.requested: legacy approve and deny values map to the
    // protocol 4 kinds, a throwing handler answers user-not-available, and
    // resolvedByHook or no-result requests are not answered.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    SessionConfig config;
    config.onPermissionRequest = (PermissionRequest request, PermissionInvocation invocation) {
        assert(invocation.sessionId == "s1");
        assert(request.kind == "custom-tool");
        PermissionResult result;
        switch (invocation.requestId)
        {
            case "p-approved": result.kind = "approved"; break;
            case "p-denied": result.kind = "denied-interactively-by-user"; break;
            case "p-rules": result.kind = "denied-by-rules"; break;
            case "p-feedback": result = PermissionResult.reject("not today"); break;
            case "p-none": result = PermissionResult.noResult(); break;
            case "p-throw": throw new Exception("handler failed");
            default: result = PermissionResult.approveOnce(); break;
        }
        assert(invocation.agentMode.get == "interactive");
        return result;
    };
    fake.client.createSession(config);

    string request(string id, string extra = "")
    {
        return `{"requestId":"` ~ id ~ `","permissionRequest":{"kind":"custom-tool",`
            ~ `"toolCallId":"tc","toolName":"encrypt_string","args":{}},"agentMode":"interactive"`
            ~ extra ~ `}`;
    }
    JSONValue answerFor(string id)
    {
        return fake.waitForRequest("session.permissions.handlePendingPermissionRequest",
            (JSONValue p) => p["requestId"].str == id);
    }
    fake.event("permission.requested", request("p-approved"));
    assert(answerFor("p-approved")["result"]["kind"].str == "approve-once");
    assert(answerFor("p-approved")["sessionId"].str == "s1");
    fake.event("permission.requested", request("p-denied"));
    assert(answerFor("p-denied")["result"]["kind"].str == "reject");
    fake.event("permission.requested", request("p-rules"));
    assert(answerFor("p-rules")["result"]["kind"].str == "reject");
    fake.event("permission.requested", request("p-feedback"));
    assert(answerFor("p-feedback")["result"]["feedback"].str == "not today");
    fake.event("permission.requested", request("p-throw"));
    assert(answerFor("p-throw")["result"]["kind"].str == "user-not-available");

    fake.event("permission.requested", request("p-hook", `,"resolvedByHook":true`));
    fake.event("permission.requested", request("p-none"));
    fake.event("permission.requested", request("p-last"));
    answerFor("p-last");
    settle();
    foreach (p; fake.requests("session.permissions.handlePendingPermissionRequest"))
        assert(p["requestId"].str != "p-hook" && p["requestId"].str != "p-none");

    // Without a handler nothing is answered and request is not declared.
    auto other = new FakeRuntime();
    scope (exit) other.close();
    other.client.createSession(SessionConfig.init);
    assert("permissions" !in other.waitForRequest("session.create"));
    other.event("permission.requested", request("p-x"));
    settle();
    assert(other.requests("session.permissions.handlePendingPermissionRequest").length == 0);
}

unittest
{
    // elicitation.requested and command.execute answer with their RPCs.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    SessionConfig config;
    config.onElicitationRequest = (ElicitationRequest request) {
        if (request.message == "fail") throw new Exception("no form");
        assert(request.requestId == "el-1" && request.sessionId == "s1");
        assert(request.requestedSchema["type"].str == "object");
        ElicitationResult result;
        result.action = "accept";
        result.content = parseJSON(`{"name":"Ada"}`);
        return result;
    };
    string[] ran;
    config.commands = [
        CommandDefinition("deploy", "Deploy it", (CommandContext context) {
            assert(context.commandName == "deploy" && context.args == "prod");
            ran ~= context.command;
        }),
        CommandDefinition("broken", "Fails", (CommandContext context) {
            throw new Exception("deploy failed");
        }),
    ];
    fake.client.createSession(config);
    auto create = fake.waitForRequest("session.create");
    assert(create["interaction"]["requestElicitation"].type == JSONType.true_);
    assert(create["interaction"]["commands"][0]["name"].str == "deploy");
    assert("handler" !in create["interaction"]["commands"][0]);

    fake.event("elicitation.requested", `{"requestId":"el-1","message":"Who?",`
        ~ `"requestedSchema":{"type":"object","properties":{"name":{"type":"string"}}}}`);
    auto accepted = fake.waitForRequest("session.ui.handlePendingElicitation",
        (JSONValue p) => p["requestId"].str == "el-1");
    assert(accepted["sessionId"].str == "s1");
    assert(accepted["result"]["action"].str == "accept");
    assert(accepted["result"]["content"]["name"].str == "Ada");
    fake.event("elicitation.requested", `{"requestId":"el-2","message":"fail"}`);
    auto cancelled = fake.waitForRequest("session.ui.handlePendingElicitation",
        (JSONValue p) => p["requestId"].str == "el-2");
    assert(cancelled["result"]["action"].str == "cancel");

    fake.event("command.execute",
        `{"requestId":"c-1","command":"/deploy prod","commandName":"deploy","args":"prod"}`);
    auto done = fake.waitForRequest("session.commands.handlePendingCommand",
        (JSONValue p) => p["requestId"].str == "c-1");
    assert(done["sessionId"].str == "s1" && "error" !in done);
    assert(ran == ["/deploy prod"]);
    fake.event("command.execute",
        `{"requestId":"c-2","command":"/broken","commandName":"broken","args":""}`);
    assert(fake.waitForRequest("session.commands.handlePendingCommand",
        (JSONValue p) => p["requestId"].str == "c-2")["error"].str == "deploy failed");
    fake.event("command.execute",
        `{"requestId":"c-3","command":"/nope","commandName":"nope","args":""}`);
    assert(fake.waitForRequest("session.commands.handlePendingCommand",
        (JSONValue p) => p["requestId"].str == "c-3")["error"].str == "Unknown command: nope");
}

unittest
{
    // MCP OAuth: interest is registered after create and mcp.oauth_required
    // is answered with the handler's token.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    SessionConfig config;
    config.onMcpAuthRequest = (ProviderTokenArgs args) {
        assert(args.serverUrl == "https://mcp.example.com" && args.scopes == ["read", "write"]);
        return "token-1";
    };
    fake.client.createSession(config);
    auto interest = fake.waitForRequest("session.eventLog.registerInterest");
    assert(interest["eventType"].str == "mcp.oauth_required");
    fake.event("mcp.oauth_required", `{"requestId":"o-1","serverName":"m",`
        ~ `"serverUrl":"https://mcp.example.com","reason":"initial",`
        ~ `"wwwAuthenticateParams":{"scope":"read write"}}`);
    auto answer = fake.waitForRequest("session.mcp.oauth.handlePendingRequest");
    assert(answer["requestId"].str == "o-1");
    assert(answer["result"]["kind"].str == "token");
    assert(answer["result"]["accessToken"].str == "token-1");
}

unittest
{
    // Host policy pre-check: getCapabilities then configure only when the
    // capability is true; the handler answers hostPolicy.preCheck; a session
    // without a handler gets -32600 with the exact message.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    fake.respond = (string method, JSONValue params) {
        if (method == "session.permissions.getCapabilities")
            return parseJSON(`{"assistedApproval":true,"bypassPermissions":false,"hostPolicyPreCheck":true}`);
        return FakeRuntime.defaultReply(method, params);
    };
    SessionConfig config;
    HostPolicyPreCheckOptions hostPolicy;
    hostPolicy.policyRevision = 7;
    hostPolicy.onRequest = (HostPolicyPreCheckRequest request) {
        assert(request.requestId == "h-1" && request.permissionRequest["kind"].str == "read");
        return HostPolicyPreCheckResult.approve(request.policyRevision);
    };
    config.hostPolicyPreCheck = hostPolicy;
    fake.client.createSession(config);
    assert("hostPolicyPreCheck" !in fake.waitForRequest("session.create"));
    assert(fake.waitForRequest("session.permissions.getCapabilities")["sessionId"].str == "s1");
    auto configure = fake.waitForRequest("session.permissions.configure");
    assert(configure["sessionId"].str == "s1");
    assert(configure["hostPolicyPreCheck"]["enabled"].type == JSONType.true_);
    assert(configure["hostPolicyPreCheck"]["policyRevision"].integer == 7);

    auto reply = fake.call("hostPolicy.preCheck", parseJSON(`{"sessionId":"s1","requestId":"h-1",`
        ~ `"permissionRequest":{"kind":"read"},"promptRequest":{"kind":"read"},"policyRevision":7}`));
    assert(reply["result"]["decision"].str == "approve");
    assert(reply["result"]["policyRevision"].integer == 7);
    auto unknown = fake.call("hostPolicy.preCheck", parseJSON(`{"sessionId":"nope","requestId":"h-2",`
        ~ `"permissionRequest":{},"promptRequest":{},"policyRevision":7}`));
    assert(unknown["error"]["code"].integer == -32600);
    assert(unknown["error"]["message"].str == "Host policy pre-check owner is unavailable");

    // Without the capability nothing is configured; a session without a
    // handler rejects pre-checks with -32600.
    auto plain = new FakeRuntime();
    scope (exit) plain.close();
    plain.respond = (string method, JSONValue params) {
        if (method == "session.permissions.getCapabilities")
            return parseJSON(`{"assistedApproval":true,"bypassPermissions":false}`);
        return FakeRuntime.defaultReply(method, params);
    };
    plain.client.createSession(config);
    plain.waitForRequest("session.permissions.getCapabilities");
    settle();
    assert(plain.requests("session.permissions.configure").length == 0);
    auto noHandler = new FakeRuntime();
    scope (exit) noHandler.close();
    noHandler.client.createSession(SessionConfig.init);
    auto rejected = noHandler.call("hostPolicy.preCheck", parseJSON(`{"sessionId":"s1",`
        ~ `"requestId":"h-3","permissionRequest":{},"promptRequest":{},"policyRevision":1}`));
    assert(rejected["error"]["code"].integer == -32600);
    assert(rejected["error"]["message"].str == "Host policy pre-check owner is unavailable");
}

unittest
{
    // extensionSources (only set keys) and extensionPaths (sent when
    // supplied, including []) on create and resume; MCP deferTools; the
    // exit-plan-mode request; commands.list; the context board prompt;
    // occurredAt.
    auto fake = new FakeRuntime();
    scope (exit) fake.close();
    fake.respond = (string method, JSONValue params) {
        if (method == "commands.list")
            return parseJSON(`{"commands":[{"name":"help","description":"Show help",`
                ~ `"kind":"builtin","allowDuringAgentExecution":true,"aliases":["h"],`
                ~ `"input":{"hint":"topic"},"availableAtSessionStart":false}]}`);
        if (method == "contextBoard.getConsolidationPrompt")
            return parseJSON(`{"prompt":"Consolidate the board."}`);
        return FakeRuntime.defaultReply(method, params);
    };
    SessionConfig config;
    ExtensionSources sources;
    sources.plugins = false;
    config.extensionSources = sources;
    config.extensionPaths = ["ext/extension.mjs"];
    McpServerConfig local;
    local.type = McpServerType.stdio;
    local.command = "mcp-server";
    local.env = ["TOKEN": "x"];
    local.deferTools = ToolDefer.never;
    McpServerConfig remote;
    remote.type = McpServerType.http;
    remote.url = "https://mcp.example.com";
    remote.deferTools = ToolDefer.auto_;
    McpServerConfig plainServer;
    plainServer.type = McpServerType.stdio;
    plainServer.command = "other";
    config.mcpServers = ["local": local, "remote": remote, "plain": plainServer];
    config.onExitPlanModeRequest = (ExitPlanModeRequest request) @safe {
        ExitPlanModeResponse response;
        response.approved = request.actions.length > 0;
        response.selectedAction = request.recommendedAction;
        return response;
    };
    auto session = fake.client.createSession(config);
    auto create = fake.waitForRequest("session.create");
    assert(create["extensionSources"].toString() == `{"plugins":false}`);
    assert(create["extensionPaths"][0].str == "ext/extension.mjs");
    assert(create["mcp"]["servers"]["local"]["deferTools"].str == "never");
    assert(create["mcp"]["servers"]["local"]["env"]["TOKEN"].str == "x");
    assert(create["mcp"]["servers"]["remote"]["deferTools"].str == "auto");
    assert("deferTools" !in create["mcp"]["servers"]["plain"]);
    assert(create["interaction"]["requestExitPlanMode"].type == JSONType.true_);
    assert("extensions" !in create);

    auto plan = fake.call("exitPlanMode.request", parseJSON(`{"sessionId":"s1","summary":"Plan",`
        ~ `"actions":["interactive","autopilot"],"recommendedAction":"autopilot"}`));
    assert(plan["result"]["approved"].type == JSONType.true_);
    assert(plan["result"]["selectedAction"].str == "autopilot");

    ResumeSessionConfig resume;
    resume.sessionId = "s2";
    resume.extensionPaths = (string[]).init;
    fake.client.resumeSession(resume);
    auto resumed = fake.waitForRequest("session.resume");
    assert(resumed["extensionPaths"].type == JSONType.array);
    assert(resumed["extensionPaths"].array.length == 0);
    assert("extensionSources" !in resumed);
    assert("extensionPaths" !in SessionConfig.init.toJson());

    RuntimeCommandCatalogRequest catalogRequest;
    catalogRequest.includeUnavailable = true;
    auto catalog = fake.client.listCommands(catalogRequest);
    assert(fake.waitForRequest("commands.list").toString() == `{"includeUnavailable":true}`);
    assert(catalog.commands.length == 1);
    assert(catalog.commands[0].name == "help" && catalog.commands[0].kind == "builtin");
    assert(catalog.commands[0].allowDuringAgentExecution);
    assert(catalog.commands[0].aliases == ["h"]);
    assert(catalog.commands[0].input.get.hint == "topic");
    assert(!catalog.commands[0].availableAtSessionStart.get);
    fake.client.listCommands();
    assert(fake.requests("commands.list")[1].toString() == `{}`);
    assert(fake.client.getContextBoardConsolidationPrompt() == "Consolidate the board.");

    SessionEvent[] seen;
    session.addEventListener((SessionEvent ev) @safe { seen ~= ev; });
    fake.rawEvent(parseJSON(`{"type":"assistant.message","data":{"content":"hi"},"id":"e1",`
        ~ `"timestamp":"2026-11-25T10:00:05.000Z","occurredAt":"2026-11-25T10:00:01.000Z","agentId":"a1"}`));
    fake.rawEvent(parseJSON(`{"type":"tool.execution_progress","data":{"toolCallId":"t1",`
        ~ `"progressMessage":"encrypting"},"id":"e2","timestamp":"2026-11-25T10:00:06.000Z"}`));
    auto deadline = MonoTime.currTime + 5.seconds;
    while (seen.length < 2 && MonoTime.currTime < deadline)
        Thread.sleep(5.msecs);
    assert(seen.length == 2);
    assert(seen[0].occurredAt.get == "2026-11-25T10:00:01.000Z");
    assert(seen[0].timestamp == "2026-11-25T10:00:05.000Z");
    assert(seen[1].occurredAt.isNull);
    assert(seen[1].type == SessionEventType.toolExecutionProgress);
    assert(seen[1].data()["progressMessage"].str == "encrypting");
    assert(parseEventType("external_tool.requested") == SessionEventType.externalToolRequested);
}

unittest
{
    // Permission results: legacy kinds and PermissionResponse map to protocol 4.
    assert(PermissionResult.init.toWire()["kind"].str == "reject");
    PermissionResult legacy;
    legacy.kind = "approved";
    assert(legacy.toWire()["kind"].str == "approve-once");
    legacy.kind = "denied-no-approval-rule-and-could-not-request-from-user";
    assert(legacy.toWire()["kind"].str == "reject");
    assert(PermissionResult.fromResponse(PermissionResponse(true)).wireKind() == "approve-once");
    assert(PermissionResult.fromResponse(PermissionResponse(false)).wireKind() == "reject");
    auto forSession = PermissionResult.approveForSession(parseJSON(`{"kind":"custom-tool","toolName":"t"}`));
    assert(forSession.toWire()["approval"]["toolName"].str == "t");
    assert("feedback" !in PermissionResult.approveOnce().toWire());

    PermissionsConfigureParams configure;
    configure.approveAllReadPermissionRequests = true;
    assert(configure.toJson().toString() == `{"approveAllReadPermissionRequests":true}`);
    assert(PermissionsCapabilities.fromJson(parseJSON(`{"assistedApproval":true,"bypassPermissions":true}`))
        .hostPolicyPreCheck.isNull);
}

// ---------------------------------------------------------------------------
// Main for running unit tests from DUB.
// ---------------------------------------------------------------------------

version (unittest)
{
    void main() {}
}
