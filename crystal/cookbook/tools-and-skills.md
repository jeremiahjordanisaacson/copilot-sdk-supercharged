# Tools and Skills

Defining and composing tools that the Copilot assistant can invoke.

Declare tools when you create (or resume) the session: the runtime only calls tools it was told
about there. A `ToolDefinition` with a `handler` is sent with `hasHandler: true`, and the session
answers each `external_tool.requested` event with the handler's result. Custom tools also need a
permission answer, so set `on_permission_request`.

## Basic Tool Definition

```crystal
require "copilot-sdk-supercharged/copilot_sdk"

client = CopilotSDK::CopilotClient.new(
  CopilotSDK::CopilotClientOptions.new(cli_path: "/usr/local/bin/copilot-cli")
)
client.start

# The builder DSL attaches the handler to the definition
calculate, _ = CopilotSDK.define_tool("calculate") do |t|
  t.description = "Evaluate a math expression"
  t.parameter("expression", "string", "The math expression to evaluate", required: true)
  t.handler do |args, _invocation|
    expr = args["expression"].as_s
    # Simple evaluation (for demo purposes)
    JSON::Any.new("Result: #{expr}")
  end
end

session = client.create_session(CopilotSDK::SessionConfig.new(
  tools: [calculate],
  on_permission_request: ->(_request : CopilotSDK::PermissionRequest, _session_id : String) {
    CopilotSDK::PermissionRequestResult.approve_once
  },
))
```

## Tool with Multiple Parameters

```crystal
search_files, _ = CopilotSDK.define_tool("search_files") do |t|
  t.description = "Search for files matching a pattern"
  t.parameter("directory", "string", "Directory to search in", required: true)
  t.parameter("pattern", "string", "Glob pattern to match", required: true)
  t.parameter("recursive", "boolean", "Search recursively")
  t.handler do |args, invocation|
    dir = args["directory"].as_s
    pattern = args["pattern"].as_s
    recursive = args["recursive"]?.try(&.as_bool) || false

    # Experimental, best-effort progress (a tool.execution_progress event)
    invocation.report_progress("searching #{dir}")
    glob = recursive ? "#{dir}/**/#{pattern}" : "#{dir}/#{pattern}"
    files = Dir.glob(glob).first(20)
    JSON::Any.new(files.join("\n"))
  end
end
```

## Manual Tool Definition

```crystal
# Build the definition with its handler
get_env = CopilotSDK::ToolDefinition.new(
  name: "get_env",
  description: "Get an environment variable",
  parameters: JSON.parse(%({
    "type": "object",
    "properties": {
      "name": {"type": "string", "description": "Variable name"}
    },
    "required": ["name"]
  })),
  handler: ->(args : JSON::Any, _invocation : CopilotSDK::ToolInvocation) {
    JSON::Any.new(ENV[args["name"].as_s]? || "(not set)")
  }
)

session = client.create_session(CopilotSDK::SessionConfig.new(tools: [get_env]))
```

`session.add_tool(definition) { |args, invocation| ... }` attaches a handler to a tool that was
declared in `SessionConfig#tools` without one.

## Composing Tools with a Registry

```crystal
class ToolRegistry
  getter definitions = [] of CopilotSDK::ToolDefinition

  def register(name : String, &block : CopilotSDK::ToolBuilder ->)
    defn, _handler = CopilotSDK.define_tool(name) { |t| yield t }
    @definitions << defn
  end
end

# Build a reusable registry
file_tools = ToolRegistry.new
file_tools.register("read_file") do |t|
  t.description = "Read a file"
  t.parameter("path", "string", "File path", required: true)
  t.handler { |args, _| JSON::Any.new(File.read(args["path"].as_s)) }
end

file_tools.register("list_dir") do |t|
  t.description = "List a directory"
  t.parameter("path", "string", "Directory path", required: true)
  t.handler { |args, _| JSON::Any.new(Dir.children(args["path"].as_s).join("\n")) }
end

# Declare them on any session
session = client.create_session(CopilotSDK::SessionConfig.new(tools: file_tools.definitions))
```
