# tools.tcl - Tool definition and registry for the Copilot SDK for Tcl
#
# Provides a convenience proc for defining tools and a registry namespace
# for managing tool handlers that the Copilot model can invoke.
#
# Copyright (c) Microsoft Corporation. All rights reserved.

package require Tcl 8.6
package require copilot::types
package require copilot::jsonrpc

namespace eval ::copilot::tools {
    variable registry [dict create]
    # Running tool calls, innermost last: each entry is {invocation <dict> write_ch <channel>}
    variable invocation_stack [list]
    # "<session id>/<request id>" -> 1 while the call's handler runs (progress is accepted)
    variable active_invocations [dict create]
    namespace export define_tool get_tool list_tools invoke_tool \
                     remove_tool clear_tools tools_to_wire tools_to_wire_json \
                     current_invocation report_progress
}

# define_tool name description handler ?parameters? ?idempotent? ?skip_permission?
# idempotent ("1"/"0") marks a tool as safe to call repeatedly with the same
# arguments; it is sent as "idempotent" in the tool definition. skip_permission
# ("1") lets the runtime run the tool without a permission prompt; otherwise the
# session needs an on_permission_request handler that approves it.
proc ::copilot::tools::define_tool {name description handler args} {
    variable registry

    set parameters {}
    if {[llength $args] > 0} {
        set parameters [lindex $args 0]
    }
    set idempotent ""
    if {[llength $args] > 1} {
        set idempotent [lindex $args 1]
    }
    set skip_permission ""
    if {[llength $args] > 2} {
        set skip_permission [lindex $args 2]
    }

    set tool [::copilot::types::make_tool $name $description $handler $parameters \
        $idempotent $skip_permission]
    dict set registry $name $tool
    return $tool
}

proc ::copilot::tools::get_tool {name} {
    variable registry
    if {![dict exists $registry $name]} {
        error "Tool not found: $name"
    }
    return [dict get $registry $name]
}

proc ::copilot::tools::list_tools {} {
    variable registry
    return [dict keys $registry]
}

proc ::copilot::tools::invoke_tool {name params} {
    variable registry
    if {![dict exists $registry $name]} {
        return [::copilot::types::make_error "Unknown tool: $name"]
    }
    set tool [dict get $registry $name]
    set handler [dict get $tool handler]

    if {[catch {set result [uplevel #0 [list {*}$handler $params]]} err]} {
        return [::copilot::types::make_error "Tool error ($name): $err"]
    }
    return [::copilot::types::make_ok $result]
}

proc ::copilot::tools::remove_tool {name} {
    variable registry
    if {[dict exists $registry $name]} {
        dict unset registry $name
        return 1
    }
    return 0
}

proc ::copilot::tools::clear_tools {} {
    variable registry
    set registry [dict create]
}

# Convert registered tools to the wire format expected by JSON-RPC
proc ::copilot::tools::tools_to_wire {} {
    variable registry
    set wire_tools {}
    dict for {name tool} $registry {
        set wire_tool [dict create \
            name        [dict get $tool name] \
            description [dict get $tool description] \
        ]
        set params [dict get $tool parameters]
        if {$params ne ""  && [llength $params] > 0} {
            dict set wire_tool parameters $params
        }
        if {[dict exists $tool idempotent] && [dict get $tool idempotent] ne ""} {
            dict set wire_tool idempotent [dict get $tool idempotent]
        }
        if {[dict exists $tool skip_permission] && [string is true -strict [dict get $tool skip_permission]]} {
            dict set wire_tool skipPermission true
        }
        lappend wire_tools $wire_tool
    }
    return $wire_tools
}

# Registered tools as a JSON array of tool definitions (tools.definitions on the
# wire). Parameters may be raw JSON (::copilot::jsonrpc::json_raw) or a Tcl dict.
proc ::copilot::tools::tools_to_wire_json {} {
    variable registry
    set texts [list]
    dict for {name tool} $registry {
        set members [dict create \
            name        [::copilot::jsonrpc::json_string [dict get $tool name]] \
            description [::copilot::jsonrpc::json_string [dict get $tool description]] \
        ]
        set params [dict get $tool parameters]
        if {$params ne ""} {
            dict set members parameters [::copilot::jsonrpc::params_json $params]
        }
        if {[dict exists $tool idempotent] && [dict get $tool idempotent] ne ""} {
            dict set members idempotent [::copilot::jsonrpc::json_bool [dict get $tool idempotent]]
        }
        if {[dict exists $tool skip_permission] && [string is true -strict [dict get $tool skip_permission]]} {
            dict set members skipPermission true
        }
        # Calls arrive as external_tool.requested events answered by this SDK
        dict set members hasHandler true
        lappend texts [::copilot::jsonrpc::json_object $members]
    }
    return [::copilot::jsonrpc::json_array $texts]
}

# -- Tool invocation context and progress (experimental) ----------------------

# The invocation of the tool call whose handler is running (innermost when a
# handler processes nested events), or "" outside a tool handler. The dict has
# session_id, tool_call_id, tool_name, arguments, and request_id (the runtime's
# pending external tool request ID).
proc ::copilot::tools::current_invocation {} {
    variable invocation_stack
    if {[llength $invocation_stack] == 0} {
        return ""
    }
    return [dict get [lindex $invocation_stack end] invocation]
}

# Report progress for a running tool call (session.tools.reportProgress,
# experimental): the runtime emits a tool.execution_progress session event with
# the call's toolCallId and the message in progressMessage. Uses the current
# invocation unless one is given (handlers can keep their invocation dict).
# Best-effort: delivery failures (including runtimes without the method) are
# ignored and never fail the tool call, and reports after the handler returned or
# after the session is gone do nothing.
proc ::copilot::tools::report_progress {message {invocation ""}} {
    variable invocation_stack
    variable active_invocations
    if {$invocation eq ""} {
        set invocation [current_invocation]
    }
    if {$invocation eq "" || [catch {
        set key "[dict get $invocation session_id]/[dict get $invocation request_id]"
    }]} {
        return
    }
    if {![dict exists $active_invocations $key]} {
        return
    }
    set write_ch ""
    foreach entry $invocation_stack {
        set inv [dict get $entry invocation]
        if {"[dict get $inv session_id]/[dict get $inv request_id]" eq $key} {
            set write_ch [dict get $entry write_ch]
        }
    }
    if {$write_ch eq ""} {
        return
    }
    # The reply is not awaited; a JSON-RPC error reply is ignored.
    catch {
        ::copilot::jsonrpc::send_request $write_ch "session.tools.reportProgress" \
            [::copilot::jsonrpc::json_raw [::copilot::jsonrpc::json_object [dict create \
                sessionId [::copilot::jsonrpc::json_string [dict get $invocation session_id]] \
                requestId [::copilot::jsonrpc::json_string [dict get $invocation request_id]] \
                message   [::copilot::jsonrpc::json_string $message] \
            ]]]
    }
    return
}

# Internal: mark an invocation running (its progress reports go to write_ch).
proc ::copilot::tools::_begin_invocation {invocation write_ch} {
    variable invocation_stack
    variable active_invocations
    lappend invocation_stack [dict create invocation $invocation write_ch $write_ch]
    dict set active_invocations \
        "[dict get $invocation session_id]/[dict get $invocation request_id]" 1
}

# Internal: the invocation's handler returned; later reports do nothing.
proc ::copilot::tools::_end_invocation {invocation} {
    variable invocation_stack
    variable active_invocations
    set key "[dict get $invocation session_id]/[dict get $invocation request_id]"
    if {[dict exists $active_invocations $key]} {
        dict unset active_invocations $key
    }
    for {set i [expr {[llength $invocation_stack] - 1}]} {$i >= 0} {incr i -1} {
        set inv [dict get [lindex $invocation_stack $i] invocation]
        if {"[dict get $inv session_id]/[dict get $inv request_id]" eq $key} {
            set invocation_stack [lreplace $invocation_stack $i $i]
            break
        }
    }
}

# Internal: end every running invocation of a session (it was destroyed).
proc ::copilot::tools::_end_session_invocations {session_id} {
    variable active_invocations
    set prefix "$session_id/"
    foreach key [dict keys $active_invocations] {
        if {[string equal -length [string length $prefix] $prefix $key]} {
            dict unset active_invocations $key
        }
    }
}

package provide copilot::tools 2.0.0
