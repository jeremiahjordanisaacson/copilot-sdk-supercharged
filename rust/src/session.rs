// Copyright (c) Microsoft Corporation. All rights reserved.

//! CopilotSession - represents a single conversation session with the Copilot CLI.
//!
//! Sessions are created via [`CopilotClient::create_session`] or resumed via
//! [`CopilotClient::resume_session`]. They maintain conversation state, handle events,
//! and manage tool execution.

use std::collections::HashMap;
use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, OnceLock};

use serde_json::Value;
use tokio::sync::{mpsc, oneshot, Mutex, Notify};

use crate::jsonrpc::JsonRpcClient;
use crate::types::*;
use crate::CopilotError;

// ============================================================================
// Handler Type Aliases
// ============================================================================

/// A tool handler is an async function that takes arguments and invocation info,
/// and returns a result value.
pub type ToolHandler = Arc<
    dyn Fn(
            Value,
            ToolInvocation,
        ) -> Pin<Box<dyn Future<Output = Result<Value, CopilotError>> + Send>>
        + Send
        + Sync,
>;

/// A permission handler is an async function that takes a permission request
/// and returns a permission result.
pub type PermissionHandlerFn = Arc<
    dyn Fn(
            PermissionRequest,
            String,
        ) -> Pin<Box<dyn Future<Output = Result<PermissionRequestResult, CopilotError>> + Send>>
        + Send
        + Sync,
>;

/// A user input handler is an async function that takes a user input request
/// and returns a response. To answer with images, use an
/// `on_user_input_request_with_images` handler ([`UserInputImageHandlerFn`]) instead.
pub type UserInputHandlerFn = Arc<
    dyn Fn(
            UserInputRequest,
            String,
        ) -> Pin<Box<dyn Future<Output = Result<UserInputResponse, CopilotError>> + Send>>
        + Send
        + Sync,
>;

/// A hooks handler is an async function that takes hook type, input, and session ID,
/// and returns optional output.
pub type HooksHandlerFn = Arc<
    dyn Fn(
            String,
            Value,
            String,
        ) -> Pin<Box<dyn Future<Output = Result<Option<Value>, CopilotError>> + Send>>
        + Send
        + Sync,
>;

/// A session event handler callback.
pub type SessionEventHandlerFn = Arc<dyn Fn(SessionEvent) + Send + Sync>;

/// A typed session event handler for a specific event type.
pub type TypedSessionEventHandlerFn = Arc<dyn Fn(SessionEvent) + Send + Sync>;

/// A GitHub token provider registered for one session (routes `gitHubToken.getToken`).
#[derive(Clone)]
pub(crate) struct GitHubTokenRegistration {
    pub(crate) provider: GitHubTokenProviderFn,
    pub(crate) session_id: Option<String>,
}

/// Client-level registry of GitHub token providers, keyed by registration ID.
pub(crate) type GitHubTokenRegistry = Arc<Mutex<HashMap<String, GitHubTokenRegistration>>>;

/// Builds the structured-output `responseFormat` wire object for a JSON Schema.
fn structured_response_format(schema: &Value) -> Value {
    serde_json::json!({
        "type": "json_schema",
        "jsonSchema": {
            "name": "response",
            "strict": true,
            "schema": schema,
        },
    })
}

/// Applies `f` to the locked value without blocking a runtime thread.
///
/// Uses `try_lock` first; when contended inside a runtime the update runs on a
/// spawned task (tokio's `blocking_lock` panics there), otherwise it blocks.
fn lock_detached<T, F>(mutex: Arc<Mutex<T>>, f: F)
where
    T: Send + 'static,
    F: FnOnce(&mut T) + Send + 'static,
{
    if let Ok(mut guard) = mutex.try_lock() {
        f(&mut guard);
        return;
    }
    match tokio::runtime::Handle::try_current() {
        Ok(runtime) => {
            runtime.spawn(async move {
                let mut guard = mutex.lock().await;
                f(&mut guard);
            });
        }
        Err(_) => {
            let mut guard = mutex.blocking_lock();
            f(&mut guard);
        }
    }
}

/// Locks a std mutex, recovering the data if a panicking thread poisoned it.
fn lock_std<T>(mutex: &std::sync::Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// The JSON-RPC error for a `hostPolicy.preCheck` request that no session handler owns.
pub(crate) fn host_policy_owner_unavailable() -> CopilotError {
    CopilotError::JsonRpc {
        code: -32600,
        message: "Host policy pre-check owner is unavailable".to_string(),
        data: None,
    }
}

/// Error text for a failed handler, never empty (an empty error reads as a success).
fn error_text(message: String) -> String {
    if message.trim().is_empty() {
        "Error".to_string()
    } else {
        message
    }
}

fn str_field<'a>(data: &'a Value, key: &str) -> Option<&'a str> {
    data.get(key).and_then(Value::as_str)
}

// ============================================================================
// Custom tool calls (protocol 4 event path)
// ============================================================================

/// A custom tool call this session is running, keyed by its `requestId`.
struct PendingExternalTool {
    /// Identifies the run that owns the request.
    token: u64,
    /// Sending or dropping it cancels the handler.
    _cancel: oneshot::Sender<()>,
}

/// Reports progress (`session.tools.reportProgress`) for one running custom tool call.
struct ToolProgressReporter {
    rpc_client: Arc<JsonRpcClient>,
    session_id: String,
    request_id: String,
    active: AtomicBool,
    session_disconnected: Arc<AtomicBool>,
}

impl ToolProgressReporter {
    /// Best effort: failures (including method-not-found on older runtimes) are ignored.
    async fn report(&self, message: String) {
        if !self.active.load(Ordering::SeqCst) || self.session_disconnected.load(Ordering::SeqCst)
        {
            return;
        }
        let params = serde_json::json!({
            "sessionId": self.session_id,
            "requestId": self.request_id,
            "message": message,
        });
        if let Err(e) = self
            .rpc_client
            .request("session.tools.reportProgress", params, None)
            .await
        {
            tracing::debug!("Tool progress report was not delivered: {}", e);
        }
    }
}

/// Running custom tool calls by `(session ID, tool call ID)`, so a [`ToolInvocation`]
/// (which carries both) can report progress while its handler runs.
type ActiveToolCalls = std::sync::Mutex<HashMap<(String, String), Arc<ToolProgressReporter>>>;

fn active_tool_calls() -> &'static ActiveToolCalls {
    static ACTIVE: OnceLock<ActiveToolCalls> = OnceLock::new();
    ACTIVE.get_or_init(Default::default)
}

fn active_reporter(invocation: &ToolInvocation) -> Option<Arc<ToolProgressReporter>> {
    let key = (invocation.session_id.clone(), invocation.tool_call_id.clone());
    lock_std(active_tool_calls()).get(&key).cloned()
}

/// Keeps a tool call's progress reporter registered while its handler runs, and disables it
/// when dropped.
struct ActiveToolCall {
    key: (String, String),
    reporter: Arc<ToolProgressReporter>,
}

impl ActiveToolCall {
    fn register(key: (String, String), reporter: Arc<ToolProgressReporter>) -> Self {
        lock_std(active_tool_calls()).insert(key.clone(), Arc::clone(&reporter));
        Self { key, reporter }
    }
}

impl Drop for ActiveToolCall {
    fn drop(&mut self) {
        self.reporter.active.store(false, Ordering::SeqCst);
        let mut active = lock_std(active_tool_calls());
        if active
            .get(&self.key)
            .is_some_and(|reporter| Arc::ptr_eq(reporter, &self.reporter))
        {
            active.remove(&self.key);
        }
    }
}

impl ToolInvocation {
    /// Reports progress for this tool call (experimental): sends
    /// `session.tools.reportProgress`, which the runtime turns into a
    /// `tool.execution_progress` session event carrying the message verbatim.
    ///
    /// Best effort: delivery failures (including runtimes without the method) are ignored
    /// and never fail the tool call. Calls do nothing once the handler has returned, after
    /// the session disconnects, or for an invocation that did not come from the runtime.
    pub async fn report_progress(&self, message: impl Into<String>) {
        if let Some(reporter) = active_reporter(self) {
            reporter.report(message.into()).await;
        }
    }

    /// The runtime's pending request ID for this call (`requestId` of the
    /// `external_tool.requested` event), while the handler runs.
    pub fn request_id(&self) -> Option<String> {
        active_reporter(self)
            .filter(|reporter| reporter.active.load(Ordering::SeqCst))
            .map(|reporter| reporter.request_id.clone())
    }
}

/// Normalizes an arbitrary tool handler return value into a ToolResultObject.
pub(crate) fn normalize_tool_result(value: Value) -> ToolResultObject {
    if value.is_null() {
        return ToolResultObject {
            text_result_for_llm: "Tool returned no result".to_string(),
            binary_results_for_llm: None,
            result_type: ToolResultType::Failure,
            error: Some("tool returned no result".to_string()),
            session_log: None,
            tool_telemetry: Some(HashMap::new()),
        };
    }

    // Check if it's already a ToolResultObject (duck-type check)
    if value.get("textResultForLlm").is_some() && value.get("resultType").is_some() {
        if let Ok(result) = serde_json::from_value::<ToolResultObject>(value.clone()) {
            return result;
        }
    }

    // Wrap as success
    let text_result = if let Some(s) = value.as_str() {
        s.to_string()
    } else {
        serde_json::to_string(&value).unwrap_or_else(|_| "".to_string())
    };

    ToolResultObject {
        text_result_for_llm: text_result,
        binary_results_for_llm: None,
        result_type: ToolResultType::Success,
        error: None,
        session_log: None,
        tool_telemetry: Some(HashMap::new()),
    }
}

// ============================================================================
// Unsubscribe Guard
// ============================================================================

/// An RAII guard that unsubscribes a handler when dropped.
/// Can also be explicitly unsubscribed via `unsubscribe()`.
pub struct Subscription {
    unsubscribe_fn: Option<Box<dyn FnOnce() + Send>>,
}

impl Subscription {
    fn new(f: impl FnOnce() + Send + 'static) -> Self {
        Self {
            unsubscribe_fn: Some(Box::new(f)),
        }
    }

    /// Explicitly unsubscribes this handler.
    pub fn unsubscribe(mut self) {
        if let Some(f) = self.unsubscribe_fn.take() {
            f();
        }
    }
}

impl Drop for Subscription {
    fn drop(&mut self) {
        if let Some(f) = self.unsubscribe_fn.take() {
            f();
        }
    }
}

// ============================================================================
// CopilotSession
// ============================================================================

/// Represents a single conversation session with the Copilot CLI.
///
/// A session maintains conversation state, handles events, and manages tool execution.
///
/// # Examples
///
/// ```rust,no_run
/// # use copilot_sdk::*;
/// # async fn example() -> Result<(), CopilotError> {
/// let client = CopilotClient::new(CopilotClientOptions::default());
/// let session = client.create_session(SessionConfig::default()).await?;
///
/// // Subscribe to events
/// let sub = session.on(|event| {
///     if event.is_assistant_message() {
///         if let Some(content) = event.assistant_message_content() {
///             println!("Assistant: {}", content);
///         }
///     }
/// }).await;
///
/// // Send a message and wait for completion
/// let response = session.send_and_wait(
///     MessageOptions { prompt: "Hello!".into(), ..Default::default() },
///     None,
/// ).await?;
///
/// // Clean up
/// session.destroy().await?;
/// # Ok(())
/// # }
/// ```
pub struct CopilotSession {
    /// The unique session ID.
    session_id: String,
    /// Path to the session workspace directory (when infinite sessions are enabled).
    workspace_path: OnceLock<String>,
    /// Reference to the JSON-RPC client.
    rpc_client: Arc<JsonRpcClient>,
    /// Registered tool handlers, keyed by tool name.
    tool_handlers: Arc<Mutex<HashMap<String, ToolHandler>>>,
    /// Permission request handler.
    permission_handler: Arc<Mutex<Option<PermissionHandlerFn>>>,
    /// User input request handler.
    user_input_handler: Arc<Mutex<Option<UserInputHandlerFn>>>,
    /// User input handler that can answer with images (`on_user_input_request_with_images`);
    /// takes precedence over `user_input_handler`.
    user_input_image_handler: Mutex<Option<UserInputImageHandlerFn>>,
    /// Hooks handler.
    hooks_handler: Arc<Mutex<Option<HooksHandlerFn>>>,
    /// Wildcard event handlers.
    event_handlers: Arc<Mutex<Vec<(u64, SessionEventHandlerFn)>>>,
    /// Typed event handlers, keyed by event type string.
    typed_event_handlers: Arc<Mutex<HashMap<String, Vec<(u64, TypedSessionEventHandlerFn)>>>>,
    /// Counter for handler IDs (for unsubscribe).
    next_handler_id: Arc<Mutex<u64>>,
    /// GitHub token provider registration owned by this session (removed on destroy).
    github_token_registration: Mutex<Option<(String, GitHubTokenRegistry)>>,
    /// Shell authentication handler (`shellAuthentication.request`).
    shell_authentication_handler: Mutex<Option<ShellAuthenticationHandlerFn>>,
    /// Cancellation senders for in-flight shell authentication requests, keyed by request ID.
    pending_shell_authentications: Mutex<HashMap<String, oneshot::Sender<()>>>,
    /// Application memory store (`memoryStore.store`).
    memory_store: Mutex<Option<MemoryStoreHandlerFn>>,
    /// Elicitation handler (`elicitation.requested` events).
    elicitation_handler: std::sync::Mutex<Option<ElicitationHandlerFn>>,
    /// Slash command handlers by command name (`command.execute` events).
    command_handlers: std::sync::Mutex<HashMap<String, CommandHandlerFn>>,
    /// MCP OAuth host-token handler (`mcp.oauth_required` events).
    mcp_auth_handler: std::sync::Mutex<Option<McpAuthHandlerFn>>,
    /// Host policy pre-check callback (`hostPolicy.preCheck`).
    host_policy_pre_check: std::sync::Mutex<Option<HostPolicyPreCheckHandlerFn>>,
    /// Custom tool calls this session is running, keyed by request ID.
    pending_external_tools: std::sync::Mutex<HashMap<String, PendingExternalTool>>,
    /// Source of [`PendingExternalTool::token`] values.
    next_external_tool_token: AtomicU64,
    /// Set once the session is destroyed or its client stops.
    disconnected: Arc<AtomicBool>,
    /// Wakes callbacks waiting for the session to disconnect.
    disconnect_notify: Notify,
}

impl CopilotSession {
    /// Creates a new CopilotSession. This is called internally by CopilotClient.
    pub(crate) fn new(
        session_id: String,
        rpc_client: Arc<JsonRpcClient>,
        workspace_path: Option<String>,
    ) -> Self {
        let workspace = OnceLock::new();
        if let Some(path) = workspace_path {
            let _ = workspace.set(path);
        }
        Self {
            session_id,
            workspace_path: workspace,
            rpc_client,
            tool_handlers: Arc::new(Mutex::new(HashMap::new())),
            permission_handler: Arc::new(Mutex::new(None)),
            user_input_handler: Arc::new(Mutex::new(None)),
            user_input_image_handler: Mutex::new(None),
            hooks_handler: Arc::new(Mutex::new(None)),
            event_handlers: Arc::new(Mutex::new(Vec::new())),
            typed_event_handlers: Arc::new(Mutex::new(HashMap::new())),
            next_handler_id: Arc::new(Mutex::new(0)),
            github_token_registration: Mutex::new(None),
            shell_authentication_handler: Mutex::new(None),
            pending_shell_authentications: Mutex::new(HashMap::new()),
            memory_store: Mutex::new(None),
            elicitation_handler: std::sync::Mutex::new(None),
            command_handlers: std::sync::Mutex::new(HashMap::new()),
            mcp_auth_handler: std::sync::Mutex::new(None),
            host_policy_pre_check: std::sync::Mutex::new(None),
            pending_external_tools: std::sync::Mutex::new(HashMap::new()),
            next_external_tool_token: AtomicU64::new(0),
            disconnected: Arc::new(AtomicBool::new(false)),
            disconnect_notify: Notify::new(),
        }
    }

    /// Returns the session ID.
    pub fn session_id(&self) -> &str {
        &self.session_id
    }

    /// Returns the workspace path (when infinite sessions are enabled).
    pub fn workspace_path(&self) -> Option<&str> {
        self.workspace_path.get().map(String::as_str)
    }

    /// Records the workspace path reported by `session.create` / `session.resume`.
    pub(crate) fn set_workspace_path(&self, path: Option<String>) {
        if let Some(path) = path {
            let _ = self.workspace_path.set(path);
        }
    }

    /// Whether the session was destroyed or its client stopped.
    pub(crate) fn is_disconnected(&self) -> bool {
        self.disconnected.load(Ordering::SeqCst)
    }

    /// Stops the session's callbacks: later events are ignored, running custom tool
    /// handlers are cancelled, and pending host policy pre-checks end.
    pub(crate) fn mark_disconnected(&self) {
        self.disconnected.store(true, Ordering::SeqCst);
        self.disconnect_notify.notify_waiters();
        lock_std(&self.pending_external_tools).clear();
        *lock_std(&self.host_policy_pre_check) = None;
    }

    /// Resolves once the session disconnects.
    async fn wait_disconnected(&self) {
        loop {
            let notified = self.disconnect_notify.notified();
            tokio::pin!(notified);
            notified.as_mut().enable();
            if self.is_disconnected() {
                return;
            }
            notified.await;
        }
    }

    // ========================================================================
    // Message Sending
    // ========================================================================

    /// Sends a message to this session.
    ///
    /// The message is processed asynchronously. Subscribe to events via `on()`
    /// to receive streaming responses and other session events.
    ///
    /// Returns the message ID.
    pub async fn send(&self, options: MessageOptions) -> Result<String, CopilotError> {
        let mut params = serde_json::json!({
            "sessionId": self.session_id,
            "prompt": options.prompt,
            "attachments": options.attachments,
            "mode": options.mode,
            "agentMode": options.agent_mode,
            "displayPrompt": options.display_prompt,
            "requestHeaders": options.request_headers,
            "responseFormat": options.response_format,
            "imageOptions": options.image_options,
        });
        if let Some(source) = options.source.as_ref() {
            params["source"] = Value::String(source.to_string());
        }
        if let Some(client_turn_id) = options.client_turn_id.as_ref() {
            params["clientTurnId"] = Value::String(client_turn_id.clone());
        }
        // Structured output takes precedence over the legacy string response format.
        if let Some(schema) = options.response_schema.as_ref() {
            params["responseFormat"] = structured_response_format(schema);
        }
        // Unset options are omitted: protocol 4 runtimes reject `null` for them (for example
        // `responseFormat: null`).
        if let Some(params) = params.as_object_mut() {
            params.retain(|_, value| !value.is_null());
        }

        let response = self.rpc_client.request("session.send", params, None).await?;
        let message_id = response
            .get("messageId")
            .and_then(|v| v.as_str())
            .unwrap_or("")
            .to_string();
        Ok(message_id)
    }

    /// Sends a message and waits until the session becomes idle.
    ///
    /// This combines `send()` with waiting for the `session.idle` event.
    /// Returns the last `assistant.message` event received, or `None`.
    ///
    /// # Arguments
    /// * `options` - The message options
    /// * `timeout` - Optional timeout in milliseconds (defaults to 60000)
    pub async fn send_and_wait(
        &self,
        options: MessageOptions,
        timeout: Option<u64>,
    ) -> Result<Option<SessionEvent>, CopilotError> {
        let effective_timeout = timeout.unwrap_or(60_000);

        // Channel to signal idle or error
        let (idle_tx, mut idle_rx) = mpsc::channel::<Result<(), CopilotError>>(1);
        // A std mutex: the handler runs synchronously on a runtime thread, where
        // tokio's `blocking_lock` would panic.
        let last_assistant_message: Arc<std::sync::Mutex<Option<SessionEvent>>> =
            Arc::new(std::sync::Mutex::new(None));

        let last_msg_clone = Arc::clone(&last_assistant_message);
        let idle_tx_clone = idle_tx.clone();

        // Register event handler BEFORE calling send to avoid race condition
        let sub = self
            .on(move |event: SessionEvent| {
                if event.is_assistant_message() {
                    if let Ok(mut msg) = last_msg_clone.lock() {
                        *msg = Some(event);
                    }
                } else if event.is_session_idle() {
                    let _ = idle_tx_clone.try_send(Ok(()));
                } else if event.is_session_error() {
                    let error_msg = event
                        .error_message()
                        .unwrap_or("Unknown error")
                        .to_string();
                    let _ = idle_tx_clone.try_send(Err(CopilotError::SessionError(error_msg)));
                }
            })
            .await;

        // Send the message
        self.send(options).await?;

        // Wait for idle or timeout
        let result = tokio::time::timeout(
            std::time::Duration::from_millis(effective_timeout),
            idle_rx.recv(),
        )
        .await;

        // Unsubscribe
        sub.unsubscribe();

        match result {
            Ok(Some(Ok(()))) => {
                let msg = last_assistant_message
                    .lock()
                    .map(|msg| msg.clone())
                    .unwrap_or(None);
                Ok(msg)
            }
            Ok(Some(Err(e))) => Err(e),
            Ok(None) => Err(CopilotError::ConnectionClosed),
            Err(_) => Err(CopilotError::Timeout(effective_timeout)),
        }
    }

    /// Sends a message requesting structured output and returns the parsed JSON result.
    ///
    /// Sets `response_schema` on the message, waits via [`send_and_wait`](Self::send_and_wait),
    /// and parses the final assistant message content as JSON. Returns an error when the
    /// run completes without assistant content.
    ///
    /// # Arguments
    /// * `options` - The message options, or just a prompt (`&str` / `String`)
    /// * `schema` - JSON Schema describing the expected response
    /// * `timeout` - Optional timeout in milliseconds (defaults to 60000)
    pub async fn send_and_wait_structured(
        &self,
        options: impl Into<MessageOptions>,
        schema: Value,
        timeout: Option<u64>,
    ) -> Result<Value, CopilotError> {
        let mut options = options.into();
        options.response_schema = Some(schema);
        let event = self.send_and_wait(options, timeout).await?;
        let content = event
            .as_ref()
            .and_then(|e| e.assistant_message_content())
            .map(str::trim)
            .filter(|c| !c.is_empty())
            .ok_or_else(|| {
                CopilotError::SessionError(
                    "The requested run completed without a structured assistant response."
                        .to_string(),
                )
            })?;
        serde_json::from_str(content).map_err(|e| CopilotError::Serialization(e.to_string()))
    }

    // ========================================================================
    // Event Subscription
    // ========================================================================

    /// Subscribes to all events from this session.
    ///
    /// Returns a `Subscription` that unsubscribes when dropped or when
    /// `unsubscribe()` is called.
    pub async fn on<F>(&self, handler: F) -> Subscription
    where
        F: Fn(SessionEvent) + Send + Sync + 'static,
    {
        let handler_id = {
            let mut id = self.next_handler_id.lock().await;
            *id += 1;
            *id
        };

        let handler_arc: SessionEventHandlerFn = Arc::new(handler);
        {
            let mut handlers = self.event_handlers.lock().await;
            handlers.push((handler_id, handler_arc));
        }

        let event_handlers = Arc::clone(&self.event_handlers);
        Subscription::new(move || {
            // Unsubscribe may run from Drop in sync or async contexts
            lock_detached(event_handlers, move |handlers| {
                handlers.retain(|(id, _)| *id != handler_id);
            });
        })
    }

    /// Subscribes to a specific event type from this session.
    ///
    /// # Arguments
    /// * `event_type` - The event type string (e.g., "assistant.message", "session.idle")
    /// * `handler` - The callback function
    pub async fn on_event<F>(&self, event_type: &str, handler: F) -> Subscription
    where
        F: Fn(SessionEvent) + Send + Sync + 'static,
    {
        let handler_id = {
            let mut id = self.next_handler_id.lock().await;
            *id += 1;
            *id
        };

        let handler_arc: TypedSessionEventHandlerFn = Arc::new(handler);
        let event_type_str = event_type.to_string();
        {
            let mut handlers = self.typed_event_handlers.lock().await;
            handlers
                .entry(event_type_str.clone())
                .or_default()
                .push((handler_id, handler_arc));
        }

        let typed_handlers = Arc::clone(&self.typed_event_handlers);
        let et = event_type_str;
        Subscription::new(move || {
            lock_detached(typed_handlers, move |handlers| {
                if let Some(list) = handlers.get_mut(&et) {
                    list.retain(|(id, _)| *id != handler_id);
                }
            });
        })
    }

    // ========================================================================
    // Event Dispatch (internal, called by CopilotClient)
    // ========================================================================

    /// Dispatches a session event: answers the runtime's broadcast requests (custom tool
    /// calls, permission prompts, elicitations, commands, MCP OAuth) with the registered
    /// handlers, then delivers the event to all subscribed handlers.
    pub(crate) async fn dispatch_event(self: &Arc<Self>, event: SessionEvent) {
        self.handle_broadcast_event(&event).await;

        // Dispatch to typed handlers
        {
            let handlers = self.typed_event_handlers.lock().await;
            if let Some(list) = handlers.get(&event.event_type) {
                for (_, handler) in list {
                    handler(event.clone());
                }
            }
        }

        // Dispatch to wildcard handlers
        {
            let handlers = self.event_handlers.lock().await;
            for (_, handler) in handlers.iter() {
                handler(event.clone());
            }
        }
    }

    /// Starts the work for a broadcast request event. Handlers run on their own tasks, never
    /// on the transport reader or the event dispatcher, because answering them takes RPCs.
    async fn handle_broadcast_event(self: &Arc<Self>, event: &SessionEvent) {
        if self.is_disconnected() {
            return;
        }
        let data = &event.data;
        match event.event_type.as_str() {
            event_types::EXTERNAL_TOOL_REQUESTED => self.on_external_tool_requested(data).await,
            event_types::EXTERNAL_TOOL_COMPLETED => self.on_external_tool_completed(data),
            event_types::PERMISSION_REQUESTED => self.on_permission_requested(data).await,
            event_types::ELICITATION_REQUESTED => self.on_elicitation_requested(data),
            event_types::COMMAND_EXECUTE => self.on_command_execute(data),
            event_types::MCP_OAUTH_REQUIRED => self.on_mcp_oauth_required(data),
            _ => {}
        }
    }

    /// `external_tool.requested`: runs the tool's handler and answers with
    /// `session.tools.handlePendingToolCall`. Requests for tools this session has no
    /// handler for (another client may own them), declaration-only tools
    /// (`hasHandler: false`), and duplicate request IDs are ignored.
    async fn on_external_tool_requested(self: &Arc<Self>, data: &Value) {
        if data.get("hasHandler").and_then(Value::as_bool) == Some(false) {
            return;
        }
        let (Some(request_id), Some(tool_name)) =
            (str_field(data, "requestId"), str_field(data, "toolName"))
        else {
            return;
        };
        let Some(handler) = self.get_tool_handler(tool_name).await else {
            return;
        };
        let token = self.next_external_tool_token.fetch_add(1, Ordering::SeqCst);
        let (cancel_tx, cancel_rx) = oneshot::channel();
        {
            let mut pending = lock_std(&self.pending_external_tools);
            if self.is_disconnected() || pending.contains_key(request_id) {
                return;
            }
            pending.insert(
                request_id.to_string(),
                PendingExternalTool {
                    token,
                    _cancel: cancel_tx,
                },
            );
        }
        let invocation = ToolInvocation {
            session_id: self.session_id.clone(),
            tool_call_id: str_field(data, "toolCallId").unwrap_or_default().to_string(),
            tool_name: tool_name.to_string(),
            arguments: data.get("arguments").cloned().unwrap_or(Value::Null),
        };
        let session = Arc::clone(self);
        let request_id = request_id.to_string();
        tokio::spawn(async move {
            session
                .run_external_tool(request_id, token, invocation, handler, cancel_rx)
                .await;
        });
    }

    /// `external_tool.completed`: the call was answered (possibly by another client) or is
    /// gone. A handler that is still running and has not claimed the request is cancelled.
    fn on_external_tool_completed(&self, data: &Value) {
        if let Some(request_id) = str_field(data, "requestId") {
            // Dropping the entry cancels its handler.
            lock_std(&self.pending_external_tools).remove(request_id);
        }
    }

    /// Takes ownership of answering a pending custom tool call. Fails when the call was
    /// cancelled, completed elsewhere, or the session disconnected. Claiming first means a
    /// later `external_tool.completed` for our own answer is not mistaken for cancellation.
    fn claim_external_tool(&self, request_id: &str, token: u64) -> bool {
        let mut pending = lock_std(&self.pending_external_tools);
        if self.is_disconnected() || pending.get(request_id).map(|p| p.token) != Some(token) {
            return false;
        }
        pending.remove(request_id);
        true
    }

    async fn run_external_tool(
        self: Arc<Self>,
        request_id: String,
        token: u64,
        invocation: ToolInvocation,
        handler: ToolHandler,
        cancel: oneshot::Receiver<()>,
    ) {
        let reporter = Arc::new(ToolProgressReporter {
            rpc_client: Arc::clone(&self.rpc_client),
            session_id: self.session_id.clone(),
            request_id: request_id.clone(),
            active: AtomicBool::new(true),
            session_disconnected: Arc::clone(&self.disconnected),
        });
        let outcome = {
            let _active = ActiveToolCall::register(
                (self.session_id.clone(), invocation.tool_call_id.clone()),
                reporter,
            );
            // The handler runs as its own task so a panic is reported as a tool error.
            let arguments = invocation.arguments.clone();
            let task = tokio::spawn(handler(arguments, invocation));
            let abort = task.abort_handle();
            tokio::select! {
                joined = task => match joined {
                    Ok(result) => Some(result),
                    Err(e) if e.is_panic() => Some(Err(CopilotError::SessionError(
                        "Tool handler panicked".to_string(),
                    ))),
                    Err(_) => None,
                },
                _ = cancel => {
                    abort.abort();
                    None
                }
            }
        };
        let Some(outcome) = outcome else {
            return;
        };
        if !self.claim_external_tool(&request_id, token) {
            return;
        }
        match outcome {
            Ok(value) => {
                let result = serde_json::to_value(normalize_tool_result(value))
                    .unwrap_or_else(|_| Value::String(String::new()));
                let params = serde_json::json!({
                    "sessionId": self.session_id,
                    "requestId": request_id,
                    "result": result,
                });
                // A `{ "success": false }` answer (already answered or gone) is not an error.
                if let Err(e) = self
                    .rpc_client
                    .request("session.tools.handlePendingToolCall", params, None)
                    .await
                {
                    if self.is_disconnected() {
                        return;
                    }
                    tracing::warn!("Tool result for request {} was not delivered: {}", request_id, e);
                    // The runtime still waits on the call: answer it with the failure.
                    self.answer_external_tool_error(&request_id, e.to_string(), 1)
                        .await;
                }
            }
            Err(e) => {
                self.answer_external_tool_error(&request_id, e.to_string(), 2)
                    .await;
            }
        }
    }

    /// Answers a custom tool call with an error, trying up to `attempts` times.
    async fn answer_external_tool_error(&self, request_id: &str, message: String, attempts: u32) {
        let mut message = error_text(message);
        for attempt in 1..=attempts {
            let params = serde_json::json!({
                "sessionId": self.session_id,
                "requestId": request_id,
                "error": message,
            });
            match self
                .rpc_client
                .request("session.tools.handlePendingToolCall", params, None)
                .await
            {
                Ok(_) => return,
                Err(e) => {
                    if attempt == attempts || self.is_disconnected() {
                        tracing::warn!(
                            "Tool error for request {} was not delivered: {}",
                            request_id,
                            e
                        );
                        return;
                    }
                    message = error_text(e.to_string());
                }
            }
        }
    }

    /// `permission.requested`: asks the permission handler and answers with
    /// `session.permissions.handlePendingPermissionRequest`. Requests a `permissionRequest`
    /// hook already resolved, and all requests while no handler is registered, are ignored.
    async fn on_permission_requested(self: &Arc<Self>, data: &Value) {
        if data.get("resolvedByHook").and_then(Value::as_bool) == Some(true) {
            return;
        }
        let Some(request_id) = str_field(data, "requestId") else {
            return;
        };
        let Some(handler) = self.permission_handler.lock().await.clone() else {
            return;
        };
        let request = data.get("permissionRequest").cloned().unwrap_or(Value::Null);
        let session = Arc::clone(self);
        let request_id = request_id.to_string();
        tokio::spawn(async move {
            session
                .run_permission_request(request_id, request, handler)
                .await;
        });
    }

    async fn run_permission_request(
        self: Arc<Self>,
        request_id: String,
        request: Value,
        handler: PermissionHandlerFn,
    ) {
        let outcome = match serde_json::from_value::<PermissionRequest>(request) {
            Ok(request) => match tokio::spawn(handler(request, self.session_id.clone())).await {
                Ok(result) => result,
                Err(e) => Err(CopilotError::SessionError(format!(
                    "Permission handler failed: {}",
                    e
                ))),
            },
            Err(e) => Err(CopilotError::Serialization(e.to_string())),
        };
        if self.is_disconnected() {
            return;
        }
        let unavailable = serde_json::json!({
            "sessionId": self.session_id,
            "requestId": request_id,
            "result": { "kind": "user-not-available" },
        });
        let params = match outcome {
            Ok(result) => {
                let Some(kind) = result.kind.wire_kind() else {
                    return;
                };
                let mut params = serde_json::json!({
                    "sessionId": self.session_id,
                    "requestId": request_id,
                    "result": { "kind": kind },
                });
                if let Some(context) = result.decision_context {
                    params["decisionContext"] = context;
                }
                params
            }
            Err(e) => {
                tracing::warn!("Permission handler failed for request {}: {}", request_id, e);
                let _ = self
                    .rpc_client
                    .request(
                        "session.permissions.handlePendingPermissionRequest",
                        unavailable,
                        None,
                    )
                    .await;
                return;
            }
        };
        // A `{ "success": false }` answer (another client answered first) is not an error.
        if let Err(e) = self
            .rpc_client
            .request(
                "session.permissions.handlePendingPermissionRequest",
                params,
                None,
            )
            .await
        {
            if self.is_disconnected() {
                return;
            }
            tracing::warn!(
                "Permission decision for request {} was not delivered: {}",
                request_id,
                e
            );
            let _ = self
                .rpc_client
                .request(
                    "session.permissions.handlePendingPermissionRequest",
                    unavailable,
                    None,
                )
                .await;
        }
    }

    /// `elicitation.requested`: asks the elicitation handler and answers with
    /// `session.ui.handlePendingElicitation` (`cancel` when the handler fails). Ignored while
    /// no handler is registered.
    fn on_elicitation_requested(self: &Arc<Self>, data: &Value) {
        let Some(handler) = lock_std(&self.elicitation_handler).clone() else {
            return;
        };
        let Some(request_id) = str_field(data, "requestId") else {
            return;
        };
        let context = ElicitationContext {
            session_id: self.session_id.clone(),
            message: str_field(data, "message").unwrap_or_default().to_string(),
            requested_schema: data
                .get("requestedSchema")
                .and_then(Value::as_object)
                .map(|schema| schema.clone().into_iter().collect()),
            mode: str_field(data, "mode").map(str::to_string),
            elicitation_source: str_field(data, "elicitationSource").map(str::to_string),
            url: str_field(data, "url").map(str::to_string),
        };
        let session = Arc::clone(self);
        let request_id = request_id.to_string();
        tokio::spawn(async move {
            let outcome = tokio::task::spawn_blocking(move || (handler.0)(context)).await;
            if session.is_disconnected() {
                return;
            }
            let cancel = serde_json::json!({
                "sessionId": session.session_id,
                "requestId": request_id,
                "result": { "action": "cancel" },
            });
            let params = match outcome {
                Ok(Ok(result)) => {
                    let mut answer = serde_json::json!({ "action": result.action });
                    if let Some(content) = result.content {
                        answer["content"] = Value::Object(content.into_iter().collect());
                    }
                    serde_json::json!({
                        "sessionId": session.session_id,
                        "requestId": request_id,
                        "result": answer,
                    })
                }
                _ => cancel.clone(),
            };
            if session
                .rpc_client
                .request("session.ui.handlePendingElicitation", params, None)
                .await
                .is_err()
                && !session.is_disconnected()
            {
                let _ = session
                    .rpc_client
                    .request("session.ui.handlePendingElicitation", cancel, None)
                    .await;
            }
        });
    }

    /// `command.execute`: runs the registered slash command handler and answers with
    /// `session.commands.handlePendingCommand` (with `error` when it fails or when no
    /// handler is registered for the command).
    fn on_command_execute(self: &Arc<Self>, data: &Value) {
        let Some(request_id) = str_field(data, "requestId") else {
            return;
        };
        let command_name = str_field(data, "commandName").unwrap_or_default().to_string();
        let handler = lock_std(&self.command_handlers).get(&command_name).cloned();
        let context = CommandContext {
            session_id: self.session_id.clone(),
            command: str_field(data, "command").unwrap_or_default().to_string(),
            command_name: command_name.clone(),
            args: str_field(data, "args").unwrap_or_default().to_string(),
        };
        let session = Arc::clone(self);
        let request_id = request_id.to_string();
        tokio::spawn(async move {
            let error = match handler {
                None => Some(format!("Unknown command: {}", command_name)),
                Some(handler) => {
                    match tokio::task::spawn_blocking(move || (handler.0)(context)).await {
                        Ok(Ok(())) => None,
                        Ok(Err(e)) => Some(error_text(e.to_string())),
                        Err(e) => Some(error_text(e.to_string())),
                    }
                }
            };
            if session.is_disconnected() {
                return;
            }
            let mut params = serde_json::json!({
                "sessionId": session.session_id,
                "requestId": request_id,
            });
            if let Some(error) = error {
                params["error"] = Value::String(error);
            }
            if let Err(e) = session
                .rpc_client
                .request("session.commands.handlePendingCommand", params, None)
                .await
            {
                tracing::warn!("Command result for request {} was not delivered: {}", request_id, e);
            }
        });
    }

    /// `mcp.oauth_required`: asks the MCP auth handler for a token and answers with
    /// `session.mcp.oauth.handlePendingRequest` (`cancelled` when it fails or returns an
    /// empty token). Ignored while no handler is registered.
    fn on_mcp_oauth_required(self: &Arc<Self>, data: &Value) {
        let Some(handler) = lock_std(&self.mcp_auth_handler).clone() else {
            return;
        };
        let Some(request_id) = str_field(data, "requestId") else {
            return;
        };
        let args = ProviderTokenArgs {
            session_id: self.session_id.clone(),
        };
        let session = Arc::clone(self);
        let request_id = request_id.to_string();
        tokio::spawn(async move {
            let outcome = tokio::task::spawn_blocking(move || (handler.0)(args)).await;
            if session.is_disconnected() {
                return;
            }
            let cancelled = serde_json::json!({
                "sessionId": session.session_id,
                "requestId": request_id,
                "result": { "kind": "cancelled" },
            });
            let params = match outcome {
                Ok(Ok(token)) if !token.is_empty() => serde_json::json!({
                    "sessionId": session.session_id,
                    "requestId": request_id,
                    "result": { "kind": "token", "accessToken": token },
                }),
                _ => cancelled.clone(),
            };
            if session
                .rpc_client
                .request("session.mcp.oauth.handlePendingRequest", params, None)
                .await
                .is_err()
                && !session.is_disconnected()
            {
                let _ = session
                    .rpc_client
                    .request("session.mcp.oauth.handlePendingRequest", cancelled, None)
                    .await;
            }
        });
    }

    // ========================================================================
    // Tool Registration
    // ========================================================================

    /// Registers a tool handler. It answers the runtime's `external_tool.requested` events
    /// for this tool name.
    pub async fn register_tool(&self, name: &str, handler: ToolHandler) {
        let mut handlers = self.tool_handlers.lock().await;
        handlers.insert(name.to_string(), handler);
    }

    /// Registers multiple tool handlers.
    pub async fn register_tools(&self, tools: Vec<(String, ToolHandler)>) {
        let mut handlers = self.tool_handlers.lock().await;
        handlers.clear();
        for (name, handler) in tools {
            handlers.insert(name, handler);
        }
    }

    /// Gets a registered tool handler by name.
    pub(crate) async fn get_tool_handler(&self, name: &str) -> Option<ToolHandler> {
        let handlers = self.tool_handlers.lock().await;
        handlers.get(name).cloned()
    }

    // ========================================================================
    // Permission Handler
    // ========================================================================

    /// Registers a permission request handler. It answers the runtime's
    /// `permission.requested` events.
    ///
    /// The runtime only sends permission prompts to a session created with
    /// `permissions.request: true`: set `on_permission_request` (or `request_permission:
    /// Some(true)`) on the session config when you register the handler after creation.
    pub async fn register_permission_handler(&self, handler: PermissionHandlerFn) {
        let mut h = self.permission_handler.lock().await;
        *h = Some(handler);
    }

    // ========================================================================
    // Elicitation, Commands, MCP OAuth, Host Policy (installed from the config)
    // ========================================================================

    /// Installs the elicitation handler declared on the session config.
    pub(crate) fn set_elicitation_handler(&self, handler: ElicitationHandlerFn) {
        *lock_std(&self.elicitation_handler) = Some(handler);
    }

    /// Installs the slash command handlers declared on the session config.
    pub(crate) fn set_command_handlers(&self, commands: &[CommandDefinition]) {
        let mut handlers = lock_std(&self.command_handlers);
        for command in commands {
            handlers.insert(command.name.clone(), command.handler.clone());
        }
    }

    /// Installs the MCP OAuth handler declared on the session config.
    pub(crate) fn set_mcp_auth_handler(&self, handler: McpAuthHandlerFn) {
        *lock_std(&self.mcp_auth_handler) = Some(handler);
    }

    /// Installs the host policy pre-check callback declared on the session config.
    pub(crate) fn set_host_policy_pre_check(&self, handler: HostPolicyPreCheckHandlerFn) {
        *lock_std(&self.host_policy_pre_check) = Some(handler);
    }

    /// Answers a `hostPolicy.preCheck` request with the session's pre-check callback.
    /// Without a callback the request fails with JSON-RPC error -32600; a disconnect ends
    /// a pending callback.
    pub(crate) async fn handle_host_policy_pre_check(
        &self,
        params: Value,
    ) -> Result<Value, CopilotError> {
        let handler = lock_std(&self.host_policy_pre_check).clone();
        let Some(handler) = handler.filter(|_| !self.is_disconnected()) else {
            return Err(host_policy_owner_unavailable());
        };
        let request: HostPolicyPreCheckRequest = serde_json::from_value(params)
            .map_err(|e| CopilotError::Serialization(e.to_string()))?;
        let result = tokio::select! {
            result = (handler.0)(request) => result.map_err(|e| {
                CopilotError::SessionError(format!("Host policy pre-check failed: {}", e))
            })?,
            _ = self.wait_disconnected() => {
                return Err(CopilotError::SessionError(
                    "Host policy pre-check ended: the session disconnected".to_string(),
                ));
            }
        };
        serde_json::to_value(result).map_err(|e| CopilotError::Serialization(e.to_string()))
    }

    // ========================================================================
    // User Input Handler
    // ========================================================================

    /// Registers a user input request handler.
    pub async fn register_user_input_handler(&self, handler: UserInputHandlerFn) {
        let mut h = self.user_input_handler.lock().await;
        *h = Some(handler);
    }

    /// Installs the image-capable user input handler declared on the session config
    /// (`on_user_input_request_with_images`).
    pub(crate) async fn set_user_input_image_handler(&self, handler: UserInputImageHandlerFn) {
        *self.user_input_image_handler.lock().await = Some(handler);
    }

    /// Handles an incoming user input request from the server.
    ///
    /// The image-capable handler takes precedence; a plain handler's answer is sent
    /// without attachments.
    pub(crate) async fn handle_user_input_request(
        &self,
        request: Value,
    ) -> Result<UserInputImageResponse, CopilotError> {
        let image_handler = self.user_input_image_handler.lock().await.clone();
        if let Some(handler) = image_handler {
            let input_request: UserInputRequest = serde_json::from_value(request)
                .map_err(|e| CopilotError::Serialization(e.to_string()))?;
            return (handler.0)(input_request, self.session_id.clone())
                .await
                .map_err(|e| {
                    CopilotError::SessionError(format!("User input handler failed: {}", e))
                });
        }
        let handler = self.user_input_handler.lock().await;
        if let Some(ref h) = *handler {
            let input_request: UserInputRequest = serde_json::from_value(request)
                .map_err(|e| CopilotError::Serialization(e.to_string()))?;
            h(input_request, self.session_id.clone())
                .await
                .map(UserInputImageResponse::from)
        } else {
            Err(CopilotError::NoHandler(
                "User input requested but no handler registered".to_string(),
            ))
        }
    }

    // ========================================================================
    // Hooks Handler
    // ========================================================================

    /// Registers a hooks handler for all hook types.
    pub async fn register_hooks_handler(&self, handler: HooksHandlerFn) {
        let mut h = self.hooks_handler.lock().await;
        *h = Some(handler);
    }

    /// Handles an incoming hooks invocation from the server.
    pub(crate) async fn handle_hooks_invoke(
        &self,
        hook_type: &str,
        input: Value,
    ) -> Result<Option<Value>, CopilotError> {
        let handler = self.hooks_handler.lock().await;
        if let Some(ref h) = *handler {
            h(hook_type.to_string(), input, self.session_id.clone()).await
        } else {
            Ok(None)
        }
    }

    // ========================================================================
    // Shell Authentication Handler
    // ========================================================================

    /// Installs the shell authentication handler declared on the session config.
    pub(crate) async fn set_shell_authentication_handler(
        &self,
        handler: ShellAuthenticationHandlerFn,
    ) {
        *self.shell_authentication_handler.lock().await = Some(handler);
    }

    /// Answers a `shellAuthentication.request` from the server.
    ///
    /// The handler future is dropped (and `cancel` answered) when the runtime sends
    /// `shellAuthentication.cancel` for the same request ID.
    pub(crate) async fn handle_shell_authentication_request(
        &self,
        params: Value,
    ) -> Result<ShellAuthenticationResponse, CopilotError> {
        let handler = self
            .shell_authentication_handler
            .lock()
            .await
            .clone()
            .ok_or_else(|| {
                CopilotError::NoHandler(
                    "Shell authentication requested but no handler registered".to_string(),
                )
            })?;
        let request: ShellAuthenticationRequest = serde_json::from_value(params)
            .map_err(|e| CopilotError::Serialization(e.to_string()))?;
        let request_id = request.request_id.clone();

        let (cancel_tx, cancel_rx) = oneshot::channel::<()>();
        self.pending_shell_authentications
            .lock()
            .await
            .insert(request_id.clone(), cancel_tx);

        let answer = (handler.0)(request, self.session_id.clone());
        let result = tokio::select! {
            result = answer => result.map_err(|e| {
                CopilotError::SessionError(format!("Shell authentication handler failed: {}", e))
            }),
            _ = cancel_rx => Ok(ShellAuthenticationResponse::Cancel),
        };

        self.pending_shell_authentications
            .lock()
            .await
            .remove(&request_id);
        result
    }

    /// Cancels a pending shell authentication request (`shellAuthentication.cancel`).
    /// Unknown or already-answered request IDs are ignored.
    pub(crate) async fn cancel_shell_authentication(&self, request_id: &str) {
        if let Some(cancel) = self
            .pending_shell_authentications
            .lock()
            .await
            .remove(request_id)
        {
            let _ = cancel.send(());
        }
    }

    // ========================================================================
    // Memory Store
    // ========================================================================

    /// Installs the memory store callback declared on the session config.
    pub(crate) async fn set_memory_store(&self, store: MemoryStoreHandlerFn) {
        *self.memory_store.lock().await = Some(store);
    }

    /// Stores a memory through the application callback (`memoryStore.store`).
    pub(crate) async fn handle_memory_store(&self, params: Value) -> Result<(), CopilotError> {
        let store = self.memory_store.lock().await.clone().ok_or_else(|| {
            CopilotError::NoHandler("Memory store requested but no store registered".to_string())
        })?;
        let memory: StoredMemory = serde_json::from_value(params)
            .map_err(|e| CopilotError::Serialization(e.to_string()))?;
        (store.0)(memory)
            .await
            .map_err(|e| CopilotError::SessionError(format!("Memory store failed: {}", e)))
    }

    // ========================================================================
    // Session Operations
    // ========================================================================

    /// Retrieves all events and messages from this session's history.
    pub async fn get_messages(&self) -> Result<Vec<SessionEvent>, CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        let response = self
            .rpc_client
            .request("session.getMessages", params, None)
            .await?;
        let events: Vec<SessionEvent> = serde_json::from_value(
            response
                .get("events")
                .cloned()
                .unwrap_or(Value::Array(vec![])),
        )
        .map_err(|e| CopilotError::Serialization(e.to_string()))?;
        Ok(events)
    }

    /// Retrieves metadata for this session.
    pub async fn get_metadata(&self) -> Result<Value, CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        let response = self
            .rpc_client
            .request("session.getMetadata", params, None)
            .await?;
        Ok(response)
    }

    /// Destroys this session and releases all associated resources.
    ///
    /// Sends `session.detach` (falling back to `session.destroy` on runtimes that
    /// don't implement it). Session state on disk is preserved, so the session can
    /// be resumed later. After calling this method, the session can no longer be used.
    pub async fn destroy(&self) -> Result<(), CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        match self
            .rpc_client
            .request("session.detach", params.clone(), None)
            .await
        {
            Ok(_) => {}
            Err(CopilotError::JsonRpc { code: -32601, .. }) => {
                self.rpc_client
                    .request("session.destroy", params, None)
                    .await?;
            }
            Err(e) => return Err(e),
        }

        // Drop this session's GitHub token provider registration
        self.release_github_token_registration().await;

        // Clear all handlers
        {
            let mut handlers = self.event_handlers.lock().await;
            handlers.clear();
        }
        {
            let mut handlers = self.typed_event_handlers.lock().await;
            handlers.clear();
        }
        {
            let mut handlers = self.tool_handlers.lock().await;
            handlers.clear();
        }
        {
            let mut handler = self.permission_handler.lock().await;
            *handler = None;
        }
        {
            let mut handler = self.user_input_handler.lock().await;
            *handler = None;
        }
        *self.user_input_image_handler.lock().await = None;
        *self.shell_authentication_handler.lock().await = None;
        for (_, cancel) in self.pending_shell_authentications.lock().await.drain() {
            let _ = cancel.send(());
        }
        *self.memory_store.lock().await = None;
        *lock_std(&self.elicitation_handler) = None;
        lock_std(&self.command_handlers).clear();
        *lock_std(&self.mcp_auth_handler) = None;
        self.mark_disconnected();

        Ok(())
    }

    /// Aborts the currently processing message in this session.
    pub async fn abort(&self) -> Result<(), CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        self.rpc_client
            .request("session.abort", params, None)
            .await?;
        Ok(())
    }

    /// Changes the Auto routing preference without changing the selected model
    /// (`session.model.switchAutoTier`). Experimental.
    ///
    /// Pass `None` to return to the provider's default Auto routing. Returns the
    /// runtime's acknowledgement (`status`, `effectiveAutoTier`, `pendingAutoTier`,
    /// `activatingAutoTier`, `supersededAutoTier`).
    pub async fn set_auto_tier(&self, auto_tier: Option<AutoTier>) -> Result<Value, CopilotError> {
        let params = serde_json::json!({
            "sessionId": self.session_id,
            "autoTier": auto_tier,
        });
        self.rpc_client
            .request("session.model.switchAutoTier", params, None)
            .await
    }

    /// Gets the managed (enterprise) settings in effect for this session
    /// (`session.managedSettings.get`).
    pub async fn get_managed_settings(&self) -> Result<Value, CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        self.rpc_client
            .request("session.managedSettings.get", params, None)
            .await
    }

    /// Re-runs the managed-settings policy helper for this session
    /// (`session.managedSettings.recheckPolicyHelper`).
    pub async fn recheck_policy_helper(&self) -> Result<Value, CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        self.rpc_client
            .request("session.managedSettings.recheckPolicyHelper", params, None)
            .await
    }

    /// Changes the session permission mode (`session.permissions.setMode`): `"manual"`,
    /// `"assisted"`, or `"allow-all"`. Experimental.
    ///
    /// A refused change returns `success: false` with the authoritative mode and, when
    /// known, a `reason` such as [`permission_mode_refusal::MANAGED_POLICY`].
    pub async fn set_permission_mode(
        &self,
        mode: &str,
    ) -> Result<PermissionsSetModeResult, CopilotError> {
        let params = serde_json::json!({
            "sessionId": self.session_id,
            "mode": mode,
        });
        let response = self
            .rpc_client
            .request("session.permissions.setMode", params, None)
            .await?;
        serde_json::from_value(response).map_err(|e| CopilotError::Serialization(e.to_string()))
    }

    /// Gets the session's permission capabilities (`session.permissions.getCapabilities`).
    /// Experimental.
    pub async fn get_permission_capabilities(
        &self,
    ) -> Result<PermissionsCapabilities, CopilotError> {
        let params = serde_json::json!({ "sessionId": self.session_id });
        let response = self
            .rpc_client
            .request("session.permissions.getCapabilities", params, None)
            .await?;
        serde_json::from_value(response).map_err(|e| CopilotError::Serialization(e.to_string()))
    }

    /// Applies a patch of permission policy fields (`session.permissions.configure`); only
    /// the fields that are set are sent. Experimental.
    pub async fn configure_permissions(
        &self,
        params: PermissionsConfigureParams,
    ) -> Result<PermissionsConfigureResult, CopilotError> {
        let mut params = serde_json::to_value(params)
            .map_err(|e| CopilotError::Serialization(e.to_string()))?;
        if let Some(params) = params.as_object_mut() {
            params.insert(
                "sessionId".to_string(),
                Value::String(self.session_id.clone()),
            );
        }
        let response = self
            .rpc_client
            .request("session.permissions.configure", params, None)
            .await?;
        serde_json::from_value(response).map_err(|e| CopilotError::Serialization(e.to_string()))
    }

    /// Records the GitHub token provider registration owned by this session.
    pub(crate) async fn set_github_token_registration(
        &self,
        registration_id: String,
        registry: GitHubTokenRegistry,
    ) {
        let mut registration = self.github_token_registration.lock().await;
        *registration = Some((registration_id, registry));
    }

    /// Removes this session's GitHub token provider registration, if any.
    pub(crate) async fn release_github_token_registration(&self) {
        let registration = self.github_token_registration.lock().await.take();
        if let Some((registration_id, registry)) = registration {
            registry.lock().await.remove(&registration_id);
        }
    }
}
