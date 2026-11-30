// client.zig -- Protocol conformance client for the Zig SDK.
//
// Implements the scenarios of test/conformance/README.md with the SDK's public API only,
// so it doubles as a usage example: a custom tool with a handler, a permission handler,
// tool progress and an ask_user handler on the protocol 4 event path.
//
// Build: bash conformance/build.sh    Run: see conformance/README.md

const std = @import("std");
const copilot = @import("copilot-sdk");

const MODEL = "claude-sonnet-4.5";
const TOOL_PARAMETERS =
    \\{"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}
;
const TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello";
const PROGRESS_MESSAGE = "encrypting";
const ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.";
const ASK_USER_ANSWER = "Option A";
const SCENARIOS = [_][]const u8{ "tools", "permission-reject", "tool-progress", "ask-user" };

/// What the client saw. SDK handlers are plain functions, so the state is global; strings
/// are copied into `arena` because the SDK's slices only live during a callback.
const State = struct {
    var arena: std.heap.ArenaAllocator = undefined;
    var scenario: []const u8 = "";
    var tool_calls: std.ArrayList(std.json.Value) = undefined;
    var permission_requests: std.ArrayList(KindEntry) = undefined;
    var progress_messages: std.ArrayList([]const u8) = undefined;
    var user_input_requests: std.ArrayList(QuestionEntry) = undefined;
    var final_message: []const u8 = "";
    var error_message: ?[]const u8 = null;
};

const KindEntry = struct { kind: []const u8 };
const QuestionEntry = struct { question: []const u8 };

fn keep(text: []const u8) []const u8 {
    return State.arena.allocator().dupe(u8, text) catch "";
}

fn encryptString(invocation: copilot.ToolInvocation) anyerror!copilot.ToolResult {
    const a = State.arena.allocator();
    const arguments = try std.json.parseFromSliceLeaky(std.json.Value, a, invocation.arguments_json, .{ .allocate = .alloc_always });
    var call = std.json.ObjectMap.init(a);
    try call.put("name", .{ .string = keep(invocation.name) });
    try call.put("arguments", arguments);
    try State.tool_calls.append(.{ .object = call });
    // Best-effort: runtimes without session.tools.reportProgress never fail the call.
    if (std.mem.eql(u8, State.scenario, "tool-progress")) invocation.reportProgress(PROGRESS_MESSAGE);
    var input: []const u8 = "";
    if (arguments == .object) {
        if (arguments.object.get("input")) |value| {
            if (value == .string) input = value.string;
        }
    }
    return .{ .text_result_for_llm = try std.ascii.allocUpperString(a, input) };
}

fn onPermissionRequest(request: copilot.PermissionRequest, _: []const u8) anyerror!copilot.PermissionResult {
    try State.permission_requests.append(.{ .kind = keep(request.kind_name) });
    if (std.mem.eql(u8, State.scenario, "permission-reject")) return .{ .decision = .reject };
    return .{ .decision = .approve_once };
}

fn onUserInput(request: copilot.UserInputRequest, _: []const u8) anyerror!copilot.UserInputResponse {
    try State.user_input_requests.append(.{ .question = keep(request.question) });
    return .{ .answer = ASK_USER_ANSWER, .was_freeform = false };
}

fn onEvent(event: copilot.SessionEvent) void {
    // Sub-agent events never end the main turn.
    if (event.agent_id) |agent_id| {
        if (agent_id.len > 0) return;
    }
    if (event.assistantMessageContent()) |content| {
        State.final_message = keep(content);
    } else if (std.mem.eql(u8, event.event_type, "assistant.message")) {
        State.final_message = "";
    } else if (event.tool_progress) |progress| {
        State.progress_messages.append(keep(progress.progress_message)) catch {};
    } else if (std.mem.eql(u8, event.event_type, "session.error") and State.error_message == null) {
        State.error_message = sessionErrorMessage(event);
    }
}

/// "session.error: <data.message>" from the event JSON.
fn sessionErrorMessage(event: copilot.SessionEvent) []const u8 {
    const a = State.arena.allocator();
    var message: []const u8 = "";
    if (event.raw_json) |raw| {
        if (std.json.parseFromSliceLeaky(std.json.Value, a, raw, .{ .allocate = .alloc_always })) |value| {
            if (value == .object) {
                if (value.object.get("data")) |data| {
                    if (data == .object) {
                        if (data.object.get("message")) |m| {
                            if (m == .string) message = m.string;
                        }
                    }
                }
            }
        } else |_| {}
    }
    return std.fmt.allocPrint(a, "session.error: {s}", .{message}) catch "session.error";
}

fn run(allocator: std.mem.Allocator) !void {
    const work_dir = try std.process.getEnvVarOwned(allocator, "CONFORMANCE_WORK_DIR");
    defer allocator.free(work_dir);
    var limit_seconds: u64 = 180;
    if (std.process.getEnvVarOwned(allocator, "CONFORMANCE_TIMEOUT_SECONDS")) |text| {
        defer allocator.free(text);
        limit_seconds = std.fmt.parseInt(u64, text, 10) catch 180;
    } else |_| {}
    // Report a timeout before the runner's per-scenario limit kills the process.
    const wait_seconds = @max(limit_seconds -| 20, 10);

    // Spawns the CLI at COPILOT_CLI_PATH over stdio in the scenario's work directory; it
    // inherits this process's environment.
    var client = copilot.CopilotClient.init(allocator, .{ .cwd = work_dir });
    defer client.deinit();
    try client.start();
    defer client.stop() catch {};

    const tools = [_]copilot.ToolDefinition{.{
        .name = "encrypt_string",
        .description = "Encrypts a string",
        .parameters_json = TOOL_PARAMETERS,
        .handler = encryptString,
    }};
    const ask_user = std.mem.eql(u8, State.scenario, "ask-user");
    var config = copilot.SessionConfig{
        .model = MODEL,
        .working_directory = work_dir,
        .streaming = false,
        .on_permission_request = onPermissionRequest,
    };
    if (ask_user) {
        config.on_user_input = onUserInput;
    } else {
        config.tools = &tools;
    }
    const session = try client.createSession(config);
    _ = session.on(onEvent);

    const prompt = if (ask_user) ASK_USER_PROMPT else TOOL_PROMPT;
    _ = session.sendAndWait(.{ .prompt = prompt }, wait_seconds * 1000) catch |err| {
        if (err != copilot.SdkError.Timeout) return err;
        if (State.error_message == null) {
            State.error_message = std.fmt.allocPrint(State.arena.allocator(), "timed out after {d}s waiting for session.idle", .{wait_seconds}) catch "timed out waiting for session.idle";
        }
    };
}

fn writeResult(allocator: std.mem.Allocator) !void {
    var line = std.ArrayList(u8).init(allocator);
    defer line.deinit();
    const writer = line.writer();
    try writer.writeAll("CONFORMANCE_RESULT ");
    try std.json.stringify(.{
        .scenario = State.scenario,
        .toolCalls = State.tool_calls.items,
        .permissionRequests = State.permission_requests.items,
        .progressMessages = State.progress_messages.items,
        .userInputRequests = State.user_input_requests.items,
        .finalMessage = State.final_message,
        .@"error" = State.error_message,
    }, .{}, writer);
    try writer.writeAll("\n");
    try std.io.getStdOut().writeAll(line.items);
}

pub fn main() !void {
    var gpa = std.heap.GeneralPurposeAllocator(.{}){};
    const allocator = gpa.allocator();
    State.arena = std.heap.ArenaAllocator.init(allocator);
    State.tool_calls = std.ArrayList(std.json.Value).init(allocator);
    State.permission_requests = std.ArrayList(KindEntry).init(allocator);
    State.progress_messages = std.ArrayList([]const u8).init(allocator);
    State.user_input_requests = std.ArrayList(QuestionEntry).init(allocator);

    State.scenario = std.process.getEnvVarOwned(State.arena.allocator(), "CONFORMANCE_SCENARIO") catch "";
    var known = false;
    for (SCENARIOS) |name| {
        if (std.mem.eql(u8, name, State.scenario)) known = true;
    }
    if (!known) {
        State.error_message = std.fmt.allocPrint(State.arena.allocator(), "unknown scenario \"{s}\"; expected one of tools, permission-reject, tool-progress, ask-user", .{State.scenario}) catch "unknown scenario";
    } else {
        run(allocator) catch |err| {
            std.debug.print("conformance client failed: {s}\n", .{@errorName(err)});
            if (State.error_message == null) State.error_message = @errorName(err);
        };
    }
    try writeResult(allocator);
}
