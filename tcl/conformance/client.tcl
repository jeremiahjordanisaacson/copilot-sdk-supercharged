#!/usr/bin/env tclsh
# conformance/client.tcl - Conformance client for the Tcl SDK: implements every scenario of
# test/conformance/README.md with the SDK's public API. Started by conformance/client.sh.

set script_dir [file dirname [file normalize [info script]]]
lappend auto_path [file join $script_dir .. lib]
package require copilot::client

namespace eval ::conformance {
    variable model "claude-sonnet-4.5"
    variable tool_prompt "Use encrypt_string to encrypt this string: Hello"
    variable ask_user_prompt "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
    variable scenarios {tools permission-reject tool-progress ask-user}
    variable scenario ""
    # Collected result: lists of JSON texts, and the final message / error
    variable tool_calls {}
    variable permission_requests {}
    variable progress_messages {}
    variable user_input_requests {}
    variable final_message ""
    variable error ""
}

# JSON object text of a flat dict of strings (the tool arguments).
proc ::conformance::strings_object {d} {
    set members [dict create]
    dict for {key value} $d {
        dict set members $key [::copilot::jsonrpc::json_string $value]
    }
    return [::copilot::jsonrpc::json_object $members]
}

proc ::conformance::encrypt_string {arguments} {
    variable scenario
    variable tool_calls
    set invocation [::copilot::tools::current_invocation]
    lappend tool_calls [::copilot::jsonrpc::json_object [dict create \
        name      [::copilot::jsonrpc::json_string [dict get $invocation tool_name]] \
        arguments [strings_object $arguments] \
    ]]
    if {$scenario eq "tool-progress"} {
        # Best-effort: never fails the call, also on runtimes without the method.
        ::copilot::tools::report_progress "encrypting"
    }
    return HELLO
}

proc ::conformance::on_permission {request} {
    variable scenario
    variable permission_requests
    lappend permission_requests [::copilot::jsonrpc::json_object [dict create \
        kind [::copilot::jsonrpc::json_string [dict get $request kind]]]]
    if {$scenario eq "permission-reject"} {
        return reject
    }
    return approve-once
}

proc ::conformance::on_user_input {request context} {
    variable user_input_requests
    lappend user_input_requests [::copilot::jsonrpc::json_object [dict create \
        question [::copilot::jsonrpc::json_string [dict get $request question]]]]
    return [::copilot::types::make_user_input_response answer "Option A" was_freeform 0]
}

proc ::conformance::on_event {event} {
    variable progress_messages
    variable final_message
    variable error
    # Sub-agent events never end the main turn
    if {[dict exists $event agentId] && [dict get $event agentId] ni {"" null}} {
        return
    }
    set type [dict get $event type]
    set data {}
    if {[dict exists $event data]} {
        set data [dict get $event data]
    }
    switch -- $type {
        assistant.message {
            set final_message ""
            if {[dict exists $data content] && [dict get $data content] ne "null"} {
                set final_message [dict get $data content]
            }
        }
        tool.execution_progress {
            if {[dict exists $data progressMessage]} {
                lappend progress_messages \
                    [::copilot::jsonrpc::json_string [dict get $data progressMessage]]
            }
        }
        session.error {
            if {$error eq ""} {
                set message ""
                if {[dict exists $data message]} {
                    set message [dict get $data message]
                }
                set error "session.error: $message"
            }
        }
    }
}

proc ::conformance::run {} {
    variable scenario
    variable model
    variable tool_prompt
    variable ask_user_prompt
    variable error

    set work_dir $::env(CONFORMANCE_WORK_DIR)
    set limit 180
    if {[info exists ::env(CONFORMANCE_TIMEOUT_SECONDS)]} {
        set limit $::env(CONFORMANCE_TIMEOUT_SECONDS)
    }
    # Report our own timeout before the runner's per-scenario limit kills us.
    set wait_seconds [expr {max(10, int($limit) - 20)}]

    # The CLI process starts in the work directory and inherits the environment.
    cd $work_dir
    set client [::copilot::client::new cli_path $::env(COPILOT_CLI_PATH)]
    ::copilot::client::start $client
    try {
        set options [list model $model working_directory $work_dir \
            on_permission_request ::conformance::on_permission]
        if {$scenario eq "ask-user"} {
            lappend options on_user_input_request ::conformance::on_user_input
        } else {
            ::copilot::tools::define_tool encrypt_string "Encrypts a string" \
                ::conformance::encrypt_string \
                [::copilot::jsonrpc::json_raw {{"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}}]
        }
        set session [::copilot::client::create_session $client {*}$options]
        ::copilot::client::on_event $session ::conformance::on_event

        set prompt [expr {$scenario eq "ask-user" ? $ask_user_prompt : $tool_prompt}]
        if {[catch {
            ::copilot::client::send_and_wait $session \
                [::copilot::types::make_send_options message $prompt timeout [expr {$wait_seconds * 1000}]]
        } err]} {
            if {$error eq ""} {
                if {[string match "Timeout*" $err]} {
                    set error "timed out after ${wait_seconds}s waiting for session.idle"
                } elseif {![string match "Session error:*" $err]} {
                    set error $err
                }
            }
        }
        ::copilot::client::destroy_session $client $session
    } finally {
        ::copilot::client::stop $client
    }
}

proc ::conformance::result_json {} {
    variable scenario
    variable tool_calls
    variable permission_requests
    variable progress_messages
    variable user_input_requests
    variable final_message
    variable error
    set error_json null
    if {$error ne ""} {
        set error_json [::copilot::jsonrpc::json_string $error]
    }
    return [::copilot::jsonrpc::json_object [dict create \
        scenario           [::copilot::jsonrpc::json_string $scenario] \
        toolCalls          [::copilot::jsonrpc::json_array $tool_calls] \
        permissionRequests [::copilot::jsonrpc::json_array $permission_requests] \
        progressMessages   [::copilot::jsonrpc::json_array $progress_messages] \
        userInputRequests  [::copilot::jsonrpc::json_array $user_input_requests] \
        finalMessage       [::copilot::jsonrpc::json_string $final_message] \
        error              $error_json \
    ]]
}

set ::conformance::scenario ""
if {[info exists ::env(CONFORMANCE_SCENARIO)]} {
    set ::conformance::scenario $::env(CONFORMANCE_SCENARIO)
}
if {$::conformance::scenario ni $::conformance::scenarios} {
    set ::conformance::error "unknown scenario \"$::conformance::scenario\"; expected one of [join $::conformance::scenarios {, }]"
} elseif {[catch {::conformance::run} err]} {
    puts stderr $::errorInfo
    if {$::conformance::error eq ""} {
        set ::conformance::error $err
    }
}
puts stdout "CONFORMANCE_RESULT [::conformance::result_json]"
flush stdout
# The script ends here, so tclsh exits with status 0.
