# Conformance client for the Julia SDK: implements every scenario of
# test/conformance/README.md with the SDK's public API. Started by conformance/client.sh.

using CopilotSDK
using JSON3

const MODEL = "claude-sonnet-4.5"
const TOOL_NAME = "encrypt_string"
const TOOL_DESCRIPTION = "Encrypts a string"
const TOOL_PARAMETERS = Dict{String, Any}(
    "type" => "object",
    "properties" => Dict{String, Any}(
        "input" => Dict{String, Any}("type" => "string", "description" => "String to encrypt"),
    ),
    "required" => ["input"],
)
const TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello"
const ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. " *
    "Wait for my response before continuing."
const SCENARIOS = ("tools", "permission-reject", "tool-progress", "ask-user")

function run_scenario(scenario::String, result::Dict{String, Any})
    cli_path = ENV["COPILOT_CLI_PATH"]
    work_dir = ENV["CONFORMANCE_WORK_DIR"]
    # Report our own timeout before the runner's per-scenario limit kills us.
    wait_seconds = max(10.0, parse(Float64, get(ENV, "CONFORMANCE_TIMEOUT_SECONDS", "180")) - 20.0)

    # Spawns the CLI over stdio with the inherited environment (no token or URL is set).
    client = CopilotClient(cli_path=cli_path, cwd=work_dir)
    start!(client)
    try
        tools = Any[]
        if scenario != "ask-user"
            push!(tools, define_tool(TOOL_NAME, TOOL_DESCRIPTION; parameters=TOOL_PARAMETERS) do inv
                arguments = inv.arguments isa AbstractString ?
                    JSON3.read(inv.arguments, Dict{String, Any}) : inv.arguments
                push!(result["toolCalls"], Dict{String, Any}("name" => inv.tool_name, "arguments" => arguments))
                if scenario == "tool-progress"
                    # Best-effort: never fails the call, also on runtimes without the method.
                    report_progress(inv, "encrypting")
                end
                ToolResult(text_result_for_llm="HELLO")
            end)
        end

        on_permission = function (request::PermissionRequest)
            push!(result["permissionRequests"], Dict{String, Any}("kind" => request.kind))
            return scenario == "permission-reject" ? (kind="reject",) : (kind="approve-once",)
        end
        on_user_input = scenario != "ask-user" ? nothing : function (request)
            push!(result["userInputRequests"], Dict{String, Any}("question" => request.question))
            return UserInputResponse(answer="Option A", was_freeform=false)
        end

        session = create_session(client; model=MODEL, working_directory=work_dir, streaming=false,
            tools=tools, on_permission_request=on_permission, on_user_input_request=on_user_input)

        done = Channel{Nothing}(1)
        last_message = Ref("")
        sent = Ref(false)
        on(session) do event
            # Sub-agent events never end the main turn
            (event.agent_id === nothing || isempty(event.agent_id)) || return
            if event.type == "assistant.message"
                content = get(event.data, "content", "")
                last_message[] = content === nothing ? "" : string(content)
            elseif event.type == "tool.execution_progress"
                push!(result["progressMessages"], string(get(event.data, "progressMessage", "")))
            elseif event.type == "session.error"
                if result["error"] === nothing
                    message = get(event.data, "message", "")
                    result["error"] = "session.error: " * (message === nothing ? "" : string(message))
                end
            elseif event.type == "session.idle" && sent[]
                isready(done) || put!(done, nothing)
            end
        end

        sent[] = true
        send(session, scenario == "ask-user" ? ASK_USER_PROMPT : TOOL_PROMPT)
        if timedwait(() -> isready(done), wait_seconds) === :timed_out && result["error"] === nothing
            result["error"] = "timed out after $(round(Int, wait_seconds))s waiting for session.idle"
        end
        result["finalMessage"] = last_message[]
        disconnect(session)
    finally
        stop!(client)
    end
    return nothing
end

function main()
    scenario = get(ENV, "CONFORMANCE_SCENARIO", "")
    result = Dict{String, Any}(
        "scenario" => scenario,
        "toolCalls" => Any[],
        "permissionRequests" => Any[],
        "progressMessages" => Any[],
        "userInputRequests" => Any[],
        "finalMessage" => "",
        "error" => nothing,
    )
    if !(scenario in SCENARIOS)
        result["error"] = "unknown scenario \"$scenario\"; expected one of $(join(SCENARIOS, ", "))"
    else
        try
            run_scenario(scenario, result)
        catch e
            showerror(stderr, e, catch_backtrace())
            println(stderr)
            result["error"] === nothing && (result["error"] = sprint(showerror, e))
        end
    end
    println(stdout, "CONFORMANCE_RESULT ", JSON3.write(result))
    flush(stdout)
    return nothing
end

main()
