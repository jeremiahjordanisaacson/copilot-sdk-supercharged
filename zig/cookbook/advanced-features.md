# Advanced Features

Streaming, permissions, user input, image generation, and custom providers.

## Streaming

Enable streaming to receive incremental content deltas:

```zig
var session = try client.createSession(.{ .streaming = true });

_ = session.on(struct {
    fn handler(event: copilot.SessionEvent) void {
        if (event.isDelta()) {
            if (event.delta_content) |delta| {
                std.io.getStdOut().writer().print("{s}", .{delta}) catch {};
            }
        }
    }
}.handler);
```

## Permission Handling

Set `on_permission_request` when you create the session (it sends `permissions.request: true`);
each `permission.requested` event is answered with the handler's protocol 4 decision. Legacy
kinds still work: `.approved` is sent as `approve-once` and denied kinds as `reject`.

```zig
fn onPermission(req: copilot.PermissionRequest, _: []const u8) anyerror!copilot.PermissionResult {
    if (req.kind == .read or std.mem.eql(u8, req.kind_name, "custom-tool")) return .{ .decision = .approve_once };
    return .{ .decision = .reject };
}

var session = try client.createSession(.{ .on_permission_request = onPermission });
```

## User Input Handling

Enable the `ask_user` tool by setting `on_user_input` when you create the session (it sends
`interaction.requestUserInput`; `registerUserInputHandler` replaces the handler later):

```zig
fn askUser(req: copilot.UserInputRequest, _: []const u8) anyerror!copilot.UserInputResponse {
    std.debug.print("Agent asks: {s}\n", .{req.question});
    return .{
        .answer = "Yes, proceed.",
        .was_freeform = true,
    };
}

var session = try client.createSession(.{ .on_user_input = askUser });
```

## Image Generation

Request image responses using response_format and image_options:

```zig
_ = try session.sendAndWait(.{
    .prompt = "Generate a sunset over mountains",
    .response_format = .image,
    .image_options = .{
        .size = "1024x1024",
        .quality = "hd",
        .style = "natural",
    },
}, 60_000);
```

## Custom Provider (BYOK)

Point to your own OpenAI-compatible endpoint:

```zig
var session = try client.createSession(.{
    .model = "llama3",
    .provider = .{
        .type_name = "openai",
        .base_url = "http://localhost:11434/v1",
        .api_key = null,
    },
});
```

## Session Idle Timeout

Configure automatic session cleanup after inactivity:

```zig
var client = copilot.CopilotClient.init(allocator, .{
    .session_idle_timeout_seconds = 300,
});
```

## Session Metadata

Retrieve metadata about a session:

```zig
const meta = try client.getSessionMetadata("session-123");
_ = meta;
```
