//! Protocol conformance client for the Rust SDK.
//!
//! Implements the scenarios of `test/conformance/README.md` with the public `copilot_sdk` API
//! only, so it doubles as a usage example: a custom tool with an inline handler, a permission
//! handler, tool progress reporting, a user input handler, and session events.
//!
//! Build it once with `bash conformance/build.sh`, then run it through the shared runner from
//! the `rust/` directory:
//!
//! ```text
//! node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
//! ```

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use copilot_sdk::*;
use serde_json::{json, Value};

const MODEL: &str = "claude-sonnet-4.5";
const TOOL_NAME: &str = "encrypt_string";
const TOOL_DESCRIPTION: &str = "Encrypts a string";
const TOOL_RESULT: &str = "HELLO";
const TOOL_PROMPT: &str = "Use encrypt_string to encrypt this string: Hello";
const PROGRESS_MESSAGE: &str = "encrypting";
const ASK_USER_PROMPT: &str = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.";
const ASK_USER_ANSWER: &str = "Option A";
const SCENARIOS: [&str; 4] = ["tools", "permission-reject", "tool-progress", "ask-user"];

/// What the client observed, reported on the `CONFORMANCE_RESULT` line.
#[derive(Default)]
struct Observed {
    tool_calls: Vec<Value>,
    permission_requests: Vec<Value>,
    progress_messages: Vec<String>,
    user_input_requests: Vec<Value>,
    final_message: String,
    error: Option<String>,
}

type Shared = Arc<Mutex<Observed>>;

/// Progress notes on stderr (shown by the runner when a scenario fails).
fn note(started: Instant, message: &str) {
    eprintln!("[conformance +{:.1}s] {}", started.elapsed().as_secs_f64(), message);
}

fn record(observed: &Shared, update: impl FnOnce(&mut Observed)) {
    let mut observed = observed.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    update(&mut observed);
}

fn set_error(observed: &Shared, message: String) {
    record(observed, |o| {
        o.error.get_or_insert(message);
    });
}

/// The `encrypt_string` tool, declared with its handler so the SDK sends `hasHandler: true`.
fn encrypt_tool(observed: Shared, report_progress: bool) -> ToolDefinition {
    ToolDefinition {
        name: TOOL_NAME.to_string(),
        description: Some(TOOL_DESCRIPTION.to_string()),
        parameters: Some(json!({
            "type": "object",
            "properties": { "input": { "type": "string", "description": "String to encrypt" } },
            "required": ["input"]
        })),
        handler: Some(ToolHandlerFn::new(
            move |arguments: Value, invocation: ToolInvocation| {
                let observed = Arc::clone(&observed);
                async move {
                    let arguments = match arguments {
                        Value::String(text) => {
                            serde_json::from_str(&text).unwrap_or(Value::String(text))
                        }
                        other => other,
                    };
                    record(&observed, |o| {
                        o.tool_calls
                            .push(json!({ "name": invocation.tool_name, "arguments": arguments }));
                    });
                    if report_progress {
                        // Best effort: never fails the tool call, also on runtimes without
                        // session.tools.reportProgress.
                        invocation.report_progress(PROGRESS_MESSAGE).await;
                    }
                    Ok(Value::String(TOOL_RESULT.to_string()))
                }
            },
        )),
        ..Default::default()
    }
}

/// Records each permission request, then approves it once or rejects it.
fn permission_handler(observed: Shared, reject: bool) -> PermissionRequestHandlerFn {
    PermissionRequestHandlerFn::new(move |request: PermissionRequest, _session_id: String| {
        let observed = Arc::clone(&observed);
        async move {
            let kind = serde_json::to_value(&request.kind).unwrap_or(Value::Null);
            record(&observed, |o| o.permission_requests.push(json!({ "kind": kind })));
            Ok(PermissionRequestResult {
                kind: if reject {
                    PermissionResultKind::Reject
                } else {
                    PermissionResultKind::ApproveOnce
                },
                rules: None,
                decision_context: None,
            })
        }
    })
}

async fn run_session(
    client: &CopilotClient,
    scenario: &str,
    work_dir: &str,
    wait: Duration,
    observed: &Shared,
    started: Instant,
) -> Result<(), CopilotError> {
    let ask_user = scenario == "ask-user";
    let mut config = SessionConfig {
        model: Some(MODEL.to_string()),
        working_directory: Some(work_dir.to_string()),
        on_permission_request: Some(permission_handler(
            Arc::clone(observed),
            scenario == "permission-reject",
        )),
        ..Default::default()
    };
    if ask_user {
        // The handler is registered right after creation, before the prompt is sent.
        config.request_user_input = Some(true);
    } else {
        config.tools = Some(vec![encrypt_tool(
            Arc::clone(observed),
            scenario == "tool-progress",
        )]);
    }
    let session = client.create_session(config).await?;
    note(started, &format!("session {} created", session.session_id()));

    if ask_user {
        let observed = Arc::clone(observed);
        session
            .register_user_input_handler(Arc::new(move |request: UserInputRequest, _session_id| {
                record(&observed, |o| {
                    o.user_input_requests
                        .push(json!({ "question": request.question }));
                });
                Box::pin(async move {
                    Ok(UserInputResponse {
                        answer: ASK_USER_ANSWER.to_string(),
                        was_freeform: false,
                    })
                })
            }))
            .await;
    }

    // Subscribe before sending the prompt.
    let (idle_tx, mut idle_rx) = tokio::sync::mpsc::unbounded_channel::<()>();
    let sent = Arc::new(AtomicBool::new(false));
    let _subscription = {
        let observed = Arc::clone(observed);
        let sent = Arc::clone(&sent);
        session
            .on(move |event: SessionEvent| {
                if event.agent_id.as_deref().is_some_and(|id| !id.is_empty()) {
                    return; // sub-agent events never end the main turn
                }
                match event.event_type.as_str() {
                    event_types::ASSISTANT_MESSAGE => {
                        let content = event.assistant_message_content().unwrap_or_default();
                        record(&observed, |o| o.final_message = content.to_string());
                    }
                    event_types::TOOL_EXECUTION_PROGRESS => {
                        if let Some(progress) = event.tool_execution_progress() {
                            record(&observed, |o| {
                                o.progress_messages.push(progress.progress_message)
                            });
                        }
                    }
                    event_types::SESSION_ERROR => {
                        let message = event.error_message().unwrap_or_default();
                        set_error(&observed, format!("session.error: {}", message));
                    }
                    event_types::SESSION_IDLE if sent.load(Ordering::SeqCst) => {
                        let _ = idle_tx.send(());
                    }
                    _ => {}
                }
            })
            .await
    };

    sent.store(true, Ordering::SeqCst);
    let prompt = if ask_user { ASK_USER_PROMPT } else { TOOL_PROMPT };
    session
        .send(MessageOptions {
            prompt: prompt.to_string(),
            ..Default::default()
        })
        .await?;
    note(started, "prompt sent");

    if tokio::time::timeout(wait, idle_rx.recv()).await.is_err() {
        set_error(
            observed,
            format!(
                "timed out after {}s waiting for session.idle",
                wait.as_secs()
            ),
        );
    }
    Ok(())
}

async fn run(scenario: &str, observed: &Shared) -> Result<(), CopilotError> {
    let work_dir = std::env::var("CONFORMANCE_WORK_DIR").map_err(|_| {
        CopilotError::Configuration("CONFORMANCE_WORK_DIR is not set".to_string())
    })?;
    // Report our own timeout before the runner's per-scenario limit kills the process.
    let limit = std::env::var("CONFORMANCE_TIMEOUT_SECONDS")
        .ok()
        .and_then(|value| value.parse::<f64>().ok())
        .unwrap_or(180.0);
    let wait = Duration::from_secs_f64((limit - 20.0).max(10.0));

    // No `cli_path`: the SDK spawns the CLI named by COPILOT_CLI_PATH over stdio, and the CLI
    // inherits this process's environment (the runner's proxy settings and fake token).
    let started = Instant::now();
    let client = CopilotClient::new(CopilotClientOptions {
        cwd: Some(work_dir.clone()),
        ..Default::default()
    });
    let result = match client.start().await {
        Ok(()) => {
            note(started, "CLI started");
            run_session(&client, scenario, &work_dir, wait, observed, started).await
        }
        Err(e) => Err(e),
    };
    if tokio::time::timeout(Duration::from_secs(30), client.stop())
        .await
        .is_err()
    {
        client.force_stop().await;
    }
    note(started, "client stopped");
    result
}

#[tokio::main]
async fn main() {
    let scenario = std::env::var("CONFORMANCE_SCENARIO").unwrap_or_default();
    let observed: Shared = Arc::default();
    if SCENARIOS.contains(&scenario.as_str()) {
        if let Err(e) = run(&scenario, &observed).await {
            eprintln!("conformance client failed: {:?}", e);
            set_error(&observed, e.to_string());
        }
    } else {
        set_error(
            &observed,
            format!(
                "unknown scenario {:?}; expected one of {}",
                scenario,
                SCENARIOS.join(", ")
            ),
        );
    }

    let observed = observed.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    let result = json!({
        "scenario": scenario,
        "toolCalls": observed.tool_calls,
        "permissionRequests": observed.permission_requests,
        "progressMessages": observed.progress_messages,
        "userInputRequests": observed.user_input_requests,
        "finalMessage": observed.final_message,
        "error": observed.error,
    });
    println!("CONFORMANCE_RESULT {}", result);
}
