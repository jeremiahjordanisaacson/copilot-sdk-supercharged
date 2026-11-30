;;;; ---------------------------------------------------------------------------
;;;;  Copyright (c) Microsoft Corporation. All rights reserved.
;;;; ---------------------------------------------------------------------------
;;;;
;;;; Copilot Session - represents a single conversation session with the
;;;; Copilot CLI.

(ns copilot.session
  "A CopilotSession maintains conversation state, handles events, and manages
  tool execution.  Sessions are created via `copilot.client/create-session!`
  or resumed via `copilot.client/resume-session!`."
  (:require [cheshire.core :as json]
            [copilot.json-rpc :as rpc]
            [copilot.types :as types]))

;; ============================================================================
;; Session construction
;; ============================================================================

(defn create-session
  "Create a new session atom.  Internal -- use `copilot.client/create-session!`.

  Returns an atom containing the session state map."
  [session-id rpc-client workspace-path]
  (atom {:session-id         session-id
         :rpc-client         rpc-client
         :workspace-path     workspace-path
         :event-handlers     #{}      ;; set of (fn [event])
         :typed-handlers     {}       ;; {event-type #{(fn [event])}}
         :tool-handlers      {}       ;; {tool-name handler-fn}
         :permission-handler nil      ;; (fn [request invocation])
         :user-input-handler nil      ;; (fn [request invocation])
         :elicitation-handler nil     ;; (fn [context]) -> elicitation result map
         :command-handlers   {}       ;; {command-name (fn [command-context])}
         :mcp-auth-handler   nil      ;; (fn [request invocation]) -> token map
         :host-policy-pre-check nil   ;; (fn [request]) -> decision map
         :hooks              nil      ;; session-hooks map
         :session-fs-handler nil      ;; session filesystem provider map
         :shell-auth-handler nil      ;; (fn [request]) -> value string or nil
         :memory-store       nil      ;; (fn [memory])
         ;; request-id -> claim token of an external tool call in flight
         :pending-tools      (atom {})
         ;; host policy pre-check workers in flight, cancelled on disconnect
         :pending-pre-checks (atom #{})
         :disconnected?      false
         :cleanup-fns        []}))    ;; run once when the session is closed

;; ============================================================================
;; Event subscription
;; ============================================================================

(defn on!
  "Subscribe to all session events.

  `handler` - (fn [event]) called for every event.
  Returns a zero-arg unsubscribe function."
  [session-atom handler]
  (swap! session-atom update :event-handlers conj handler)
  (fn [] (swap! session-atom update :event-handlers disj handler)))

(defn on-type!
  "Subscribe to a specific event type.

  `event-type` - string, e.g. \"assistant.message\", \"session.idle\"
  `handler`    - (fn [event])
  Returns a zero-arg unsubscribe function."
  [session-atom event-type handler]
  (swap! session-atom update-in [:typed-handlers event-type]
         (fnil conj #{}) handler)
  (fn []
    (swap! session-atom update-in [:typed-handlers event-type] disj handler)))

(declare handle-broadcast-event!)

(defn dispatch-event!
  "Dispatch an event to all registered handlers.  Internal.

  Protocol 4 broadcast requests (external_tool.requested,
  permission.requested, elicitation.requested, command.execute,
  mcp.oauth_required) are answered first; their handlers run on worker
  threads, never on the transport's reader thread."
  [session-atom event]
  (handle-broadcast-event! session-atom event)
  (let [state @session-atom
        event-type (:type event)]
    ;; Typed handlers
    (when-let [handlers (get-in state [:typed-handlers event-type])]
      (doseq [h handlers]
        (try (h event) (catch Exception _))))
    ;; Wildcard handlers
    (doseq [h (:event-handlers state)]
      (try (h event) (catch Exception _)))))

;; ============================================================================
;; Tool registration
;; ============================================================================

(defn register-tools!
  "Register tool handlers for this session.

  `tools` - vector of tool maps (see `copilot.types/tool`)"
  [session-atom tools]
  (swap! session-atom assoc :tool-handlers
         (into {} (map (fn [t] [(:name t) (:handler t)])) tools)))

(defn get-tool-handler
  "Get the handler function for a named tool, or nil."
  [session-atom tool-name]
  (get-in @session-atom [:tool-handlers tool-name]))

(defn register-commands!
  "Register slash command handlers.

  `commands` - vector of command maps (see `copilot.types/command-definition`);
               each :handler is (fn [command-context]) and is run for the
               command.execute events of its :name."
  [session-atom commands]
  (swap! session-atom assoc :command-handlers
         (into {} (keep (fn [c] (when (:handler c) [(:name c) (:handler c)]))) commands)))

(defn register-elicitation-handler!
  "Register the elicitation handler (session option :on-elicitation-request).

  `handler` - (fn [context] -> elicitation result map), where `context` is a
              `copilot.types/elicitation-context` map plus :request-id and,
              when sent, :_meta.  Return `copilot.types/elicitation-result`
              ({:action \"accept\"|\"decline\"|\"cancel\" :content {...}})."
  [session-atom handler]
  (swap! session-atom assoc :elicitation-handler handler))

(defn register-mcp-auth-handler!
  "Register the MCP OAuth handler (session option :on-mcp-auth-request).

  `handler` - (fn [request invocation]) for mcp.oauth_required events.
              `request` is the event data (:requestId :serverName :serverUrl
              :reason ...).  Return {:accessToken s :tokenType s :expiresIn n}
              (or the kebab-case keys), {:kind \"runtimeRefresh\"} when the
              request has :runtimeRefreshSupported, or nil / :cancelled to
              cancel."
  [session-atom handler]
  (swap! session-atom assoc :mcp-auth-handler handler))

(defn register-host-policy-pre-check!
  "Register the host policy pre-check callback (experimental).  Internal --
  use the :host-policy-pre-check session option."
  [session-atom handler]
  (swap! session-atom assoc :host-policy-pre-check handler))

(defn run-host-policy-pre-check!
  "Answer a hostPolicy.preCheck request with `handler` on a worker that is
  cancelled when the session disconnects (the request is then answered with
  an error).  Returns the wire result.  Internal."
  [session-atom handler params]
  (let [pending (:pending-pre-checks @session-atom)
        worker  (future (types/host-policy-pre-check-result
                         (handler (types/host-policy-pre-check-request params))
                         (:policyRevision params)))]
    (swap! pending conj worker)
    (try
      ;; A disconnect that raced the start must still cancel the call.
      (when (:disconnected? @session-atom) (future-cancel worker))
      (try
        @worker
        (catch java.util.concurrent.ExecutionException e
          (throw (or (.getCause e) e)))
        (catch java.util.concurrent.CancellationException _
          (throw (ex-info "Host policy pre-check cancelled: the session disconnected"
                          {:session-id (:session-id @session-atom)}))))
      (finally
        (swap! pending disj worker)))))

;; ============================================================================
;; Permission handling
;; ============================================================================

(defn register-permission-handler!
  "Register a permission handler.

  `handler` - (fn [request invocation] -> permission-result-map), run for each
              permission.requested event.  `request` is the runtime's
              permission request (:kind \"custom-tool\", \"read\", \"write\",
              \"shell\", \"url\", \"mcp\", ... plus kind-specific keys);
              `invocation` has :session-id and :request-id, plus
              :prompt-request, :agent-mode, :permission-mode,
              :assisted-approval-assessment, :program-tool-call-id, and
              :owner-session-id when the runtime sends them.  Return
              {:kind k} with k one of \"approve-once\", \"approve-for-session\",
              \"approve-for-location\", \"reject\" (optional :feedback), or
              \"user-not-available\"; \"no-result\" leaves the request
              unanswered.  The legacy kinds \"approved\" and \"denied-...\"
              are sent as approve-once and reject.  A handler that throws
              answers user-not-available."
  [session-atom handler]
  (swap! session-atom assoc :permission-handler handler))

(defn handle-permission-request!
  "Handle an incoming permission request.  Internal."
  [session-atom request]
  (let [handler (:permission-handler @session-atom)]
    (if-not handler
      {:kind "denied-no-approval-rule-and-could-not-request-from-user"}
      (try
        (handler request {:session-id (:session-id @session-atom)})
        (catch Exception _
          {:kind "denied-no-approval-rule-and-could-not-request-from-user"})))))

;; ============================================================================
;; User input handling
;; ============================================================================

(defn register-user-input-handler!
  "Register a user input handler.

  `handler` - (fn [request invocation] -> {:answer str :wasFreeform bool})
              `request` has :question, :choices, :allowFreeform and, when the
              runtime sends them, :requestId, :_meta, and
              :imageAttachmentConstraints ({:allowedMimeTypes :maxBytesPerImage
              :maxCount}).  The reply may add :attachments (see
              `copilot.types/user-input-image-attachment`)."
  [session-atom handler]
  (swap! session-atom assoc :user-input-handler handler))

(defn handle-user-input-request!
  "Handle an incoming user input request.  Internal."
  [session-atom request]
  (let [handler (:user-input-handler @session-atom)]
    (if-not handler
      (throw (ex-info "User input requested but no handler registered" {}))
      (handler request {:session-id (:session-id @session-atom)}))))

;; ============================================================================
;; Hooks handling
;; ============================================================================

(defn register-hooks!
  "Register session hooks.

  `hooks` - map with optional keys:
    :on-pre-tool-use, :on-post-tool-use, :on-pre-mcp-tool-call,
    :on-user-prompt-submitted, :on-user-prompt-transformed,
    :on-session-start, :on-session-end, :on-error-occurred,
    :on-subagent-start, :on-subagent-stop"
  [session-atom hooks]
  (swap! session-atom assoc :hooks hooks))

(defn register-session-fs-handler!
  "Register a session filesystem handler.

  `handler` - map with function-valued keys:
    :read-file, :write-file, :append-file, :exists?, :stat,
    :mkdir, :readdir, :readdir-with-types, :rm, :rename"
  [session-atom handler]
  (swap! session-atom assoc :session-fs-handler handler))

(defn register-trace-context-provider!
  "Register a trace context provider.  `provider` is a zero-arg fn returning
  {:traceparent s :tracestate s} (see `copilot.types/trace-context`); the
  values are attached to every `send!`."
  [session-atom provider]
  (swap! session-atom assoc :trace-context-provider provider))

(defn register-exit-plan-mode-handler!
  "Register an exit plan mode handler.

  `handler` - (fn [request invocation] -> {:approved bool ...})"
  [session-atom handler]
  (swap! session-atom assoc :exit-plan-mode-handler handler))

(defn handle-exit-plan-mode!
  "Handle an incoming exitPlanMode.request.  Internal.  Approves when no
  handler is registered."
  [session-atom request]
  (if-let [handler (:exit-plan-mode-handler @session-atom)]
    (handler request {:session-id (:session-id @session-atom)})
    {:approved true}))

(defn register-shell-authentication-handler!
  "Register the shell authentication handler (session option
  :on-shell-authentication-request).

  `handler` - (fn [request] -> value string to accept, or nil to cancel);
              `request` is a `copilot.types/shell-authentication-request` map."
  [session-atom handler]
  (swap! session-atom assoc :shell-auth-handler handler))

(defn handle-shell-authentication-request!
  "Invoke the shell authentication handler and return the reply map.
  Internal.  Cancels when no handler is registered or the handler throws."
  [session-atom request]
  (if-let [handler (:shell-auth-handler @session-atom)]
    (try
      (types/shell-authentication-response (handler request))
      (catch Exception _
        {:action "cancel"}))
    {:action "cancel"}))

(defn register-memory-store!
  "Register the memory store callback (session option :store-memory).

  `store-fn` - (fn [memory]) where `memory` is a `copilot.types/stored-memory`
               map; throw to report a failed store."
  [session-atom store-fn]
  (swap! session-atom assoc :memory-store store-fn))

(defn handle-memory-store!
  "Invoke the memory store callback.  Internal."
  [session-atom memory]
  (if-let [store-fn (:memory-store @session-atom)]
    (do (store-fn memory) nil)
    (throw (ex-info "Memory store owner is unavailable"
                    {:session-id (:session-id @session-atom)}))))

(defn register-cleanup!
  "Register a zero-arg fn run once when the session is destroyed or
  detached.  Internal."
  [session-atom f]
  (swap! session-atom update :cleanup-fns conj f))

(defn- run-cleanup!
  "Run and clear the registered cleanup fns (each runs at most once)."
  [session-atom]
  (let [[old _] (swap-vals! session-atom assoc :cleanup-fns [])]
    (doseq [f (:cleanup-fns old)]
      (try (f) (catch Exception _)))))

(defn handle-hooks-invoke!
  "Handle an incoming hooks invoke request.  Internal."
  [session-atom hook-type input]
  (let [hooks (:hooks @session-atom)]
    (when hooks
      (let [handler-map {"preToolUse"            :on-pre-tool-use
                         "postToolUse"           :on-post-tool-use
                         "preMcpToolCall"        :on-pre-mcp-tool-call
                         "userPromptSubmitted"   :on-user-prompt-submitted
                         "userPromptTransformed" :on-user-prompt-transformed
                         "sessionStart"          :on-session-start
                         "sessionEnd"            :on-session-end
                         "errorOccurred"         :on-error-occurred
                         "subagentStart"         :on-subagent-start
                         "subagentStop"          :on-subagent-stop}
            hook-key    (get handler-map hook-type)
            handler     (when hook-key (get hooks hook-key))]
        (when handler
          (try
            (handler input {:session-id (:session-id @session-atom)})
            (catch Exception _ nil)))))))

;; ============================================================================
;; Protocol 4 broadcast requests
;; ============================================================================
;;
;; The runtime asks for custom tools, permission decisions, elicitation, slash
;; commands, and MCP OAuth tokens with session events broadcast to every
;; attached connection.  Each is answered with a session RPC.  A
;; {:success false} answer means another connection answered first (or the
;; request is gone); it is not an error.

(defn- error-message
  "A non-empty message describing a handler failure."
  [^Throwable e]
  (or (not-empty (.getMessage e)) (.getName (class e))))

(defn- answer!
  "Send a session RPC that answers a broadcast request.  Failures (lost
  connection, {:success false}) are not raised: the request is settled by
  another connection or no longer pending."
  [session-atom method params]
  (try
    (rpc/request! (:rpc-client @session-atom) method params)
    (catch Throwable _ nil)))

(defn- tool-result-object?
  "Check if a value looks like a ToolResultObject (duck-type check)."
  [v]
  (and (map? v)
       (contains? v :textResultForLlm)
       (string? (:textResultForLlm v))
       (contains? v :resultType)))

(defn- normalize-tool-result
  "Normalize a tool handler's return value to a ToolResultObject map."
  [result]
  (cond
    (nil? result)
    {:textResultForLlm "Tool returned no result"
     :resultType       "failure"
     :error            "tool returned no result"
     :toolTelemetry    {}}

    (tool-result-object? result)
    result

    (string? result)
    {:textResultForLlm result
     :resultType       "success"
     :toolTelemetry    {}}

    :else
    {:textResultForLlm (pr-str result)
     :resultType       "success"
     :toolTelemetry    {}}))

(defn report-tool-progress!
  "Send `session.tools.reportProgress` for the pending external tool call
  `request-id` (experimental raw wrapper).  Throws on RPC errors; runtimes
  without the method (CLI 1.0.113) answer method-not-found.  Tool handlers
  should call the best-effort :report-progress fn of their invocation map
  instead."
  [session-atom request-id message]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.tools.reportProgress"
                  {:sessionId (:session-id state)
                   :requestId request-id
                   :message   message})
    nil))

(defn- release-external-tool!
  "Stop tracking `request-id` when `token` still owns it.  Returns true when
  it did."
  [session-atom request-id token]
  (let [[old _] (swap-vals! (:pending-tools @session-atom)
                            (fn [m] (if (identical? token (get m request-id)) (dissoc m request-id) m)))]
    (identical? token (get old request-id))))

(defn- run-external-tool!
  "Run a tool handler for an external_tool.requested event and answer with
  session.tools.handlePendingToolCall.  The call is claimed before the
  answer is sent, so an external_tool.completed that arrives before the
  answer's response does not cancel it; a call completed elsewhere first is
  not answered."
  [session-atom handler data token]
  (let [{:keys [requestId toolCallId toolName arguments]} data
        session-id (:session-id @session-atom)
        reporting? (atom true)
        invocation (cond-> (assoc (types/tool-invocation session-id toolCallId toolName arguments)
                                  :request-id requestId
                                  :report-progress
                                  (fn report-progress [message]
                                    (when (and @reporting? (not (:disconnected? @session-atom)))
                                      (try
                                        (report-tool-progress! session-atom requestId message)
                                        (catch Throwable _ nil)))
                                    nil))
                     (:traceparent data) (assoc :traceparent (:traceparent data))
                     (:tracestate data)  (assoc :tracestate (:tracestate data)))
        outcome    (try
                     (let [result (handler arguments invocation)
                           result (if (and (instance? clojure.lang.IPending result)
                                           (instance? clojure.lang.IDeref result))
                                    @result
                                    result)
                           wire   (normalize-tool-result result)]
                       ;; A result that cannot be encoded as JSON would never reach the
                       ;; runtime and leave the call unanswered, so answer with the error.
                       (json/generate-string wire)
                       {:result wire})
                     (catch Throwable e
                       {:error (error-message e)})
                     (finally
                       ;; The handler can keep its invocation; progress ends with the call.
                       (reset! reporting? false)))]
    (when (and (release-external-tool! session-atom requestId token)
               (not (:disconnected? @session-atom)))
      (answer! session-atom "session.tools.handlePendingToolCall"
               (merge {:sessionId session-id :requestId requestId} outcome)))))

(defn- start-external-tool!
  "Track the request (ignoring duplicates) and run its handler on a worker."
  [session-atom handler data]
  (let [request-id (:requestId data)
        token      (Object.)
        [old _]    (swap-vals! (:pending-tools @session-atom)
                               (fn [m] (if (contains? m request-id) m (assoc m request-id token))))]
    (when-not (contains? old request-id)
      (future
        (try
          (run-external-tool! session-atom handler data token)
          (finally
            (release-external-tool! session-atom request-id token)))))))

(def ^:private legacy-permission-kinds
  "Legacy permission result kinds and the protocol 4 decision each maps to.
  The runtime fails a tool whose decision uses a legacy denial kind."
  {"approved"                                                "approve-once"
   "denied-by-rules"                                         "reject"
   "denied-no-approval-rule-and-could-not-request-from-user" "reject"
   "denied-interactively-by-user"                            "reject"
   "denied-by-content-exclusion-policy"                      "reject"
   "denied-by-permission-request-hook"                       "reject"})

(defn- permission-answer
  "The result (and decisionContext) of session.permissions.handlePendingPermissionRequest
  for a permission handler's return value, or nil for \"no-result\" (do not
  answer).  Legacy kinds map to approve-once / reject."
  [result]
  (let [result  (if (map? result) result {:kind result})
        kind    (some-> (:kind result) name)
        context (or (:decisionContext result) (:decision-context result))
        legacy  (or (get legacy-permission-kinds kind)
                    (when (and kind (.startsWith ^String kind "denied")) "reject"))]
    (when-not (= "no-result" kind)
      (cond-> {:result (cond
                         (nil? kind)
                         {:kind "user-not-available"}

                         (= "reject" legacy)
                         (cond-> {:kind "reject"}
                           (string? (:feedback result)) (assoc :feedback (:feedback result)))

                         legacy
                         {:kind legacy}

                         :else
                         (assoc (dissoc result :decisionContext :decision-context) :kind kind))}
        context (assoc :decisionContext context)))))

(defn- respond-to-permission!
  "Run the permission handler for a permission.requested event and answer
  with session.permissions.handlePendingPermissionRequest (user-not-available
  when the handler throws)."
  [session-atom handler data]
  (let [session-id (:session-id @session-atom)
        request-id (:requestId data)
        invocation (cond-> {:session-id session-id :request-id request-id}
                     (contains? data :promptRequest)
                     (assoc :prompt-request (:promptRequest data))
                     (contains? data :assistedApprovalAssessment)
                     (assoc :assisted-approval-assessment (:assistedApprovalAssessment data))
                     (contains? data :programToolCallId)
                     (assoc :program-tool-call-id (:programToolCallId data))
                     (contains? data :agentMode)      (assoc :agent-mode (:agentMode data))
                     (contains? data :permissionMode) (assoc :permission-mode (:permissionMode data))
                     (contains? data :ownerSessionId) (assoc :owner-session-id (:ownerSessionId data)))
        answer     (try
                     (permission-answer (handler (:permissionRequest data) invocation))
                     (catch Throwable _
                       {:result {:kind "user-not-available"}}))]
    (when (and answer (not (:disconnected? @session-atom)))
      (answer! session-atom "session.permissions.handlePendingPermissionRequest"
               (merge {:sessionId session-id :requestId request-id} answer)))))

(defn- elicitation-answer
  "The result of session.ui.handlePendingElicitation for an elicitation
  handler's return value."
  [result]
  (if-let [action (some-> (:action result) name)]
    (cond-> {:action action}
      (some? (:content result))   (assoc :content (:content result))
      (contains? result :_meta)   (assoc :_meta (:_meta result)))
    {:action "cancel"}))

(defn- respond-to-elicitation!
  "Run the elicitation handler for an elicitation.requested event and answer
  with session.ui.handlePendingElicitation ({:action \"cancel\"} when the
  handler throws)."
  [session-atom handler data]
  (let [session-id (:session-id @session-atom)
        request-id (:requestId data)
        context    (cond-> (types/elicitation-context
                            session-id (:message data)
                            :requested-schema (:requestedSchema data)
                            :mode (:mode data)
                            :elicitation-source (:elicitationSource data)
                            :url (:url data))
                     true                    (assoc :request-id request-id)
                     (contains? data :_meta) (assoc :_meta (:_meta data)))
        [result context-out] (try
                               (let [r (handler context)]
                                 [(elicitation-answer r)
                                  (when (map? r) (:decisionContext r))])
                               (catch Throwable _
                                 [{:action "cancel"} nil]))]
    (when-not (:disconnected? @session-atom)
      (answer! session-atom "session.ui.handlePendingElicitation"
               (cond-> {:sessionId session-id :requestId request-id :result result}
                 context-out (assoc :decisionContext context-out))))))

(defn- execute-command!
  "Run the registered handler for a command.execute event and answer with
  session.commands.handlePendingCommand (with :error when it throws or no
  handler is registered for the command name)."
  [session-atom data]
  (let [{:keys [requestId commandName command args]} data
        state      @session-atom
        session-id (:session-id state)
        handler    (get-in state [:command-handlers commandName])
        params     {:sessionId session-id :requestId requestId}]
    (if-not handler
      (answer! session-atom "session.commands.handlePendingCommand"
               (assoc params :error (str "Unknown command: " commandName)))
      (let [outcome (try
                      (handler (types/command-context session-id command commandName args))
                      nil
                      (catch Throwable e
                        {:error (error-message e)}))]
        (when-not (:disconnected? @session-atom)
          (answer! session-atom "session.commands.handlePendingCommand"
                   (merge params outcome)))))))

(defn- mcp-auth-answer
  "The result of session.mcp.oauth.handlePendingRequest for an MCP auth
  handler's return value."
  [result request]
  (let [result (if (map? result) result {:kind result})
        kind   (some-> (:kind result) name)
        token  (or (:accessToken result) (:access-token result))
        type   (or (:tokenType result) (:token-type result))
        expiry (or (:expiresIn result) (:expires-in result))]
    (cond
      (= "cancelled" kind)
      {:kind "cancelled"}

      (and (string? token) (seq token))
      (cond-> {:kind "token" :accessToken token}
        (string? type) (assoc :tokenType type)
        (number? expiry) (assoc :expiresIn expiry))

      (and (= "runtimeRefresh" kind) (true? (:runtimeRefreshSupported request)))
      {:kind "runtimeRefresh"}

      :else
      {:kind "cancelled"})))

(defn- respond-to-mcp-auth!
  "Run the MCP auth handler for an mcp.oauth_required event and answer with
  session.mcp.oauth.handlePendingRequest (cancelled when it throws)."
  [session-atom handler data]
  (let [session-id (:session-id @session-atom)
        result     (try
                     (mcp-auth-answer (handler data {:session-id session-id}) data)
                     (catch Throwable _
                       {:kind "cancelled"}))]
    (when-not (:disconnected? @session-atom)
      (answer! session-atom "session.mcp.oauth.handlePendingRequest"
               {:sessionId session-id :requestId (:requestId data) :result result}))))

(defn- handle-broadcast-event!
  "Answer the broadcast request carried by `event`, if any.  Requests this
  session cannot answer (a tool it does not own, no handler registered) are
  left to the other connections."
  [session-atom event]
  (let [state @session-atom
        data  (:data event)]
    (when (and (map? data) (string? (:requestId data)) (not (:disconnected? state)))
      (case (:type event)
        "external_tool.requested"
        (let [handler (get-in state [:tool-handlers (:toolName data)])]
          (when (and handler (not (false? (:hasHandler data))))
            (start-external-tool! session-atom handler data)))

        "external_tool.completed"
        (swap! (:pending-tools state) dissoc (:requestId data))

        "permission.requested"
        (when-let [handler (:permission-handler state)]
          (when-not (true? (:resolvedByHook data))
            (future (respond-to-permission! session-atom handler data))))

        "elicitation.requested"
        (when-let [handler (:elicitation-handler state)]
          (future (respond-to-elicitation! session-atom handler data)))

        "command.execute"
        (future (execute-command! session-atom data))

        "mcp.oauth_required"
        (when-let [handler (:mcp-auth-handler state)]
          (future (respond-to-mcp-auth! session-atom handler data)))

        nil))))

;; ============================================================================
;; Messaging
;; ============================================================================

(defn- response-schema-format
  "Wrap a ResponseSchema (JSON Schema map) as the json_schema responseFormat
  of session.send."
  [schema]
  {:type       "json_schema"
   :jsonSchema {:name "response" :strict true :schema schema}})

(defn send!
  "Send a message to this session.

  `options` - message options map with :prompt and optional :attachments, :mode,
              :response-format, :image-options, :agent-mode, :display-prompt,
              :request-headers, :source (\"user\", \"system\", or \"agent-<id>\";
              see `copilot.types/message-source`), :response-schema (JSON Schema
              map for structured output; takes precedence over :response-format),
              :client-turn-id (opaque caller-chosen turn identifier)

  Returns the message ID string."
  [session-atom options]
  (let [state      @session-atom
        rpc-client (:rpc-client state)
        trace      (when-let [provider (:trace-context-provider state)]
                     (try (provider) (catch Exception _ nil)))
        params     (cond-> {:sessionId   (:session-id state)
                            :prompt      (:prompt options)
                            :attachments (:attachments options)
                            :mode        (:mode options)}
                     (:response-format options)
                     (assoc :responseFormat (:response-format options))
                     (:response-schema options)
                     (assoc :responseFormat (response-schema-format (:response-schema options)))
                     (:image-options options)
                     (assoc :imageOptions (:image-options options))
                     (:agent-mode options)
                     (assoc :agentMode (:agent-mode options))
                     (:display-prompt options)
                     (assoc :displayPrompt (:display-prompt options))
                     (:request-headers options)
                     (assoc :requestHeaders (:request-headers options))
                     (:source options)
                     (assoc :source (:source options))
                     (:client-turn-id options)
                     (assoc :clientTurnId (:client-turn-id options))
                     (:traceparent trace)
                     (assoc :traceparent (:traceparent trace))
                     (:tracestate trace)
                     (assoc :tracestate (:tracestate trace)))
        response   (rpc/request! rpc-client "session.send" params)]
    (:messageId response)))

(defn send-and-wait!
  "Send a message and wait until the session becomes idle.

  Returns the last assistant.message event, or nil if none received.

  `options`    - message options map with :prompt
  `timeout-ms` - timeout in milliseconds (default 60000)"
  ([session-atom options]
   (send-and-wait! session-atom options 60000))
  ([session-atom options timeout-ms]
   (let [idle-promise     (promise)
         error-promise    (promise)
         last-msg         (atom nil)
         ;; Subscribe BEFORE sending to avoid race
         unsub (on! session-atom
                    (fn [event]
                      (case (:type event)
                        "assistant.message"
                        (reset! last-msg event)

                        "session.idle"
                        (deliver idle-promise true)

                        "session.error"
                        (deliver error-promise
                                 (ex-info (get-in event [:data :message] "Session error")
                                          {:event event}))
                        ;; default
                        nil)))]
     (try
       (send! session-atom options)
       ;; Wait for idle or error or timeout
       (let [result (deref idle-promise timeout-ms ::timeout)]
         (cond
           (realized? error-promise)
           (throw @error-promise)

           (= result ::timeout)
           (throw (ex-info (str "Timeout after " timeout-ms "ms waiting for session.idle")
                           {:timeout-ms timeout-ms}))

           :else
           @last-msg))
       (finally
         (unsub))))))

;; ============================================================================
;; Session management
;; ============================================================================

(defn session-id
  "Get the session ID."
  [session-atom]
  (:session-id @session-atom))

(defn workspace-path
  "Get the workspace path (when infinite sessions are enabled), or nil."
  [session-atom]
  (:workspace-path @session-atom))

(defn get-messages!
  "Retrieve all events/messages from this session's history."
  [session-atom]
  (let [state      @session-atom
        rpc-client (:rpc-client state)
        response   (rpc/request! rpc-client "session.getMessages"
                                 {:sessionId (:session-id state)})]
    (:events response)))

(defn get-metadata!
  "Retrieve metadata for this session."
  [session-atom]
  (let [state      @session-atom
        rpc-client (:rpc-client state)
        response   (rpc/request! rpc-client "session.getMetadata"
                                 {:sessionId (:session-id state)})]
    response))

(defn mark-disconnected!
  "Release this session's local state without an RPC: run the cleanup fns,
  forget pending tool calls, cancel in-flight host policy pre-checks, and
  clear every handler, so later broadcast requests and tool progress reports
  are ignored.  Internal; called by `destroy!`, `detach!`, and the client
  when it stops."
  [session-atom]
  (swap! session-atom assoc :disconnected? true)
  (run-cleanup! session-atom)
  (some-> (:pending-tools @session-atom) (reset! {}))
  (doseq [worker (some-> (:pending-pre-checks @session-atom) deref)]
    (future-cancel worker))
  (swap! session-atom assoc
         :event-handlers #{}
         :typed-handlers {}
         :tool-handlers {}
         :permission-handler nil
         :user-input-handler nil
         :elicitation-handler nil
         :command-handlers {}
         :mcp-auth-handler nil
         :host-policy-pre-check nil
         :hooks nil
         :session-fs-handler nil
         :shell-auth-handler nil
         :memory-store nil)
  nil)

(defn destroy!
  "Destroy this session and release resources.

  After calling this, the session can no longer be used."
  [session-atom]
  (let [state @session-atom
        rpc-client (:rpc-client state)]
    (try
      (rpc/request! rpc-client "session.destroy"
                    {:sessionId (:session-id state)})
      (finally
        (mark-disconnected! session-atom)))
    nil))

(defn detach!
  "Detach from this session (`session.detach`) without deleting it.  The
  server keeps the session state, so it can be resumed later; this client
  stops receiving its events and releases local resources."
  [session-atom]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.detach"
                  {:sessionId (:session-id state)})
    (mark-disconnected! session-atom)
    nil))

(defn switch-auto-tier!
  "Change the Auto routing preference without changing the selected model
  (`session.model.switchAutoTier`).  `tier` is \"fast\", \"efficiency\",
  \"balance\", or \"intelligence\" (see `copilot.types/auto-tiers`); nil
  returns to the provider's default Auto routing.  Returns the raw result."
  [session-atom tier]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.model.switchAutoTier"
                  {:sessionId (:session-id state)
                   :autoTier  (some-> tier name)})))

(defn get-managed-settings!
  "Get the managed (enterprise) settings snapshot in effect
  (`session.managedSettings.get`).  Use `copilot.types/policy-helper-failure`
  on the result to read a reported policy helper failure."
  [session-atom]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.managedSettings.get"
                  {:sessionId (:session-id state)})))

(defn recheck-policy-helper!
  "Re-run the managed-settings policy helper
  (`session.managedSettings.recheckPolicyHelper`).  Returns the raw result."
  [session-atom]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.managedSettings.recheckPolicyHelper"
                  {:sessionId (:session-id state)})))

(defn set-permission-mode!
  "Change the permission mode (`session.permissions.setMode`), for example
  \"manual\", \"assisted\", or \"allow-all\".  Returns
  {:success bool :mode str :reason str}; a refused change has :success false
  and, when known, :reason \"managed_policy\"
  (`copilot.types/permission-mode-refusals`)."
  [session-atom mode]
  (let [state @session-atom]
    (types/permissions-set-mode-result
     (rpc/request! (:rpc-client state) "session.permissions.setMode"
                   {:sessionId (:session-id state)
                    :mode      (name mode)}))))

(defn get-permission-capabilities!
  "Get the session's permission capabilities
  (`session.permissions.getCapabilities`, experimental).  Returns the raw
  result {:assistedApproval bool :bypassPermissions bool
  :hostPolicyPreCheck bool}; :hostPolicyPreCheck is absent on runtimes
  without the host policy pre-check."
  [session-atom]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.permissions.getCapabilities"
                  {:sessionId (:session-id state)})))

(defn configure-permissions!
  "Configure the session's permissions (`session.permissions.configure`,
  experimental).  `params` is a PermissionsConfigureParams map with camelCase
  wire keys, all optional, for example :hostPolicyPreCheck
  {:enabled true :policyRevision 1}, :approveAllToolPermissionRequests,
  :approveAllReadPermissionRequests, :assistedApprovalInstructions, and
  :hostPolicyPermissionHandler (see `copilot.types/permissions-configure-params`).
  Keys with nil values are not sent.  Returns the raw result {:success bool}."
  [session-atom params]
  (let [state @session-atom]
    (rpc/request! (:rpc-client state) "session.permissions.configure"
                  (assoc (into {} (remove (comp nil? val)) params)
                         :sessionId (:session-id state)))))

(defn abort!
  "Abort the currently processing message in this session."
  [session-atom]
  (let [state      @session-atom
        rpc-client (:rpc-client state)]
    (rpc/request! rpc-client "session.abort"
                  {:sessionId (:session-id state)})
    nil))
