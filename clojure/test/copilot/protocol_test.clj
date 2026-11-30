;;;; ---------------------------------------------------------------------------
;;;;  Copyright (c) Microsoft Corporation. All rights reserved.
;;;; ---------------------------------------------------------------------------
;;;;
;;;; Unit tests for the SDK protocol 4 dispatch (session event broadcasts
;;;; answered with session RPCs) and the v3.2.0 options, against a fake CLI.

(ns copilot.protocol-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [copilot.client :as client]
            [copilot.fake-cli :as fake]
            [copilot.session :as session]
            [copilot.types :as types]))

(defn- with-fake
  "Run (f fake client) with a client connected to a fake CLI."
  ([f] (with-fake (fn [_ _ _] nil) f))
  ([responder f]
   (let [cli (fake/start! responder)
         c   (client/create-client :cli-url (fake/url cli))]
     (try
       (client/start! c)
       (f cli c)
       (finally
         (client/force-stop! c)
         (fake/stop! cli))))))

(defn- params-of [cli method]
  (:params (first (fake/await-requests cli method))))

(defn- answers-by-request [cli method n]
  (into {} (map (juxt (comp :requestId :params) :params)) (fake/await-requests cli method n)))

(defn- event [type data & {:as envelope}]
  (merge {:type type :id (str (random-uuid)) :timestamp "2026-11-25T00:00:00Z" :data data}
         envelope))

(defn- tool-requested [request-id tool-name args & {:as extra}]
  (event "external_tool.requested"
         (merge {:requestId request-id :sessionId "session-1" :toolCallId (str "call-" request-id)
                 :toolName tool-name :arguments args}
                extra)))

(def ^:private schema
  {:type "object" :properties {:input {:type "string"}} :required ["input"]})

;; ============================================================================
;; Custom tools (external_tool.requested)
;; ============================================================================

(deftest external-tool-request-is-answered-with-handle-pending-tool-call
  (with-fake
    (fn [cli c]
      (let [seen (promise)
            tool (types/tool "encrypt_string" "Encrypts a string" schema
                             (fn [args invocation]
                               (deliver seen [args invocation])
                               (str/upper-case (:input args))))
            _    (client/create-session! c :tools [tool (types/tool "declared_only" "No handler" schema nil)])]
        (testing "the create payload declares which tools this client answers"
          (is (= [{:name "encrypt_string" :description "Encrypts a string" :parameters schema :hasHandler true}
                  {:name "declared_only" :description "No handler" :parameters schema :hasHandler false}]
                 (get-in (params-of cli "session.create") [:tools :definitions]))))
        (fake/send-event! cli "session-1" (tool-requested "req-1" "encrypt_string" {:input "Hello"}))
        (let [answer            (params-of cli "session.tools.handlePendingToolCall")
              [args invocation] (deref seen 5000 nil)]
          (is (= {:input "Hello"} args))
          (is (= "req-1" (:request-id invocation)))
          (is (= "call-req-1" (:tool-call-id invocation)))
          (is (= "encrypt_string" (:tool-name invocation)))
          (is (fn? (:report-progress invocation)))
          (is (= {:sessionId "session-1" :requestId "req-1"
                  :result    {:textResultForLlm "HELLO" :resultType "success" :toolTelemetry {}}}
                 answer)))))))

(deftest throwing-tool-handler-answers-with-error
  (with-fake
    (fn [cli c]
      (client/create-session! c :tools [(types/tool "boom" "Fails" schema
                                                    (fn [_ _] (throw (ex-info "kaboom" {}))))
                                        (types/tool "unencodable" "Returns a value JSON cannot encode" schema
                                                    (fn [_ _] {:textResultForLlm "x" :resultType "success"
                                                               :toolTelemetry {:value (Object.)}}))])
      (fake/send-event! cli "session-1" (tool-requested "req-1" "boom" {:input "x"}))
      (fake/send-event! cli "session-1" (tool-requested "req-2" "unencodable" {:input "x"}))
      (let [answers (answers-by-request cli "session.tools.handlePendingToolCall" 2)]
        (is (= {:sessionId "session-1" :requestId "req-1" :error "kaboom"} (get answers "req-1")))
        (testing "a result that cannot be sent is answered with the encoding error"
          (is (nil? (get-in answers ["req-2" :result])))
          (is (str/includes? (get-in answers ["req-2" :error]) "JSON encode")))))))

(deftest tool-requests-this-client-does-not-own-are-not-answered
  (with-fake
    (fn [cli c]
      (let [calls (atom 0)
            echo  (types/tool "echo" "Echo" schema (fn [args _] (swap! calls inc) (:input args)))]
        (client/create-session! c :tools [echo (types/tool "declared_only" "No handler" schema nil)])
        (fake/send-event! cli "session-1" (tool-requested "req-unknown" "someone_elses_tool" {:input "a"}))
        (fake/send-event! cli "session-1" (tool-requested "req-declared" "declared_only" {:input "b"}))
        (fake/send-event! cli "session-1" (tool-requested "req-other" "echo" {:input "c"} :hasHandler false))
        ;; Events are handled in order, so once this one is answered the others were dropped.
        (fake/send-event! cli "session-1" (tool-requested "req-mine" "echo" {:input "d"}))
        (fake/await-requests cli "session.tools.handlePendingToolCall")
        (Thread/sleep 200)
        (is (= ["req-mine"] (mapv (comp :requestId :params)
                                  (fake/requests cli "session.tools.handlePendingToolCall"))))
        (is (= 1 @calls))))))

(deftest duplicate-tool-requests-run-the-handler-once
  (with-fake
    (fn [cli c]
      (let [calls   (atom 0)
            release (promise)
            slow    (types/tool "slow" "Slow" schema (fn [_ _] (swap! calls inc) @release "done"))
            echo    (types/tool "echo" "Echo" schema (fn [args _] (:input args)))]
        (client/create-session! c :tools [slow echo])
        (fake/send-event! cli "session-1" (tool-requested "req-1" "slow" {:input "a"}))
        (fake/send-event! cli "session-1" (tool-requested "req-1" "slow" {:input "a"}))
        (fake/send-event! cli "session-1" (tool-requested "req-2" "echo" {:input "b"}))
        (fake/await-requests cli "session.tools.handlePendingToolCall")
        (deliver release true)
        (fake/await-requests cli "session.tools.handlePendingToolCall" 2)
        (Thread/sleep 200)
        (is (= 1 @calls))
        (is (= ["req-1" "req-2"] (sort (mapv (comp :requestId :params)
                                             (fake/requests cli "session.tools.handlePendingToolCall")))))))))

(deftest completed-tool-call-is-not-answered
  (with-fake
    (fn [cli c]
      (let [started  (promise)
            release  (promise)
            finished (promise)
            slow     (types/tool "slow" "Slow" schema
                                 (fn [_ _]
                                   (deliver started true)
                                   @release
                                   (deliver finished true)
                                   "late result"))
            echo     (types/tool "echo" "Echo" schema (fn [args _] (:input args)))]
        (client/create-session! c :tools [slow echo])
        (fake/send-event! cli "session-1" (tool-requested "req-1" "slow" {:input "a"}))
        (is (deref started 5000 false))
        (fake/send-event! cli "session-1" (event "external_tool.completed" {:requestId "req-1"}))
        (fake/send-event! cli "session-1" (tool-requested "req-2" "echo" {:input "b"}))
        (fake/await-requests cli "session.tools.handlePendingToolCall")
        (deliver release true)
        (is (deref finished 5000 false))
        (Thread/sleep 300)
        (is (= ["req-2"] (mapv (comp :requestId :params)
                               (fake/requests cli "session.tools.handlePendingToolCall"))))))))

(deftest completion-racing-the-answer-does-not-cancel-it
  ;; The runtime can broadcast external_tool.completed before it answers the
  ;; handlePendingToolCall request; it also answers {:success false} when
  ;; another connection answered first.  Neither is an error.
  (with-fake
    (fn [cli method params]
      (when (= method "session.tools.handlePendingToolCall")
        (fake/send-event! cli "session-1" (event "external_tool.completed" {:requestId (:requestId params)}))
        {:result {:success (= "req-1" (:requestId params))}}))
    (fn [cli c]
      (let [echo (types/tool "echo" "Echo" schema (fn [args _] (:input args)))]
        (client/create-session! c :tools [echo])
        (fake/send-event! cli "session-1" (tool-requested "req-1" "echo" {:input "first"}))
        (fake/send-event! cli "session-1" (tool-requested "req-2" "echo" {:input "second"}))
        (let [answers (answers-by-request cli "session.tools.handlePendingToolCall" 2)]
          (Thread/sleep 200)
          (is (= 2 (count (fake/requests cli "session.tools.handlePendingToolCall"))))
          (is (= "first" (get-in answers ["req-1" :result :textResultForLlm])))
          (is (= "second" (get-in answers ["req-2" :result :textResultForLlm]))))
        (testing "the session keeps answering after a {:success false} reply"
          (fake/send-event! cli "session-1" (tool-requested "req-3" "echo" {:input "third"}))
          (is (= 3 (count (fake/await-requests cli "session.tools.handlePendingToolCall" 3)))))))))

;; ============================================================================
;; Tool progress (session.tools.reportProgress)
;; ============================================================================

(deftest tool-progress-is-best-effort-and-ends-with-the-call
  (with-fake
    (fn [_ method _]
      (when (= method "session.tools.reportProgress")
        {:error {:code -32601 :message "Unhandled method session.tools.reportProgress"}}))
    (fn [cli c]
      (let [kept (promise)
            tool (types/tool "encrypt_string" "Encrypts a string" schema
                             (fn [args invocation]
                               (deliver kept invocation)
                               ((:report-progress invocation) "encrypting")
                               (str/upper-case (:input args))))]
        (client/create-session! c :tools [tool])
        (fake/send-event! cli "session-1" (tool-requested "req-1" "encrypt_string" {:input "Hello"}))
        (testing "progress is sent with the pending request id, and its failure does not fail the tool"
          (is (= {:sessionId "session-1" :requestId "req-1" :message "encrypting"}
                 (params-of cli "session.tools.reportProgress")))
          (is (= "HELLO" (get-in (params-of cli "session.tools.handlePendingToolCall")
                                 [:result :textResultForLlm]))))
        (testing "a report after the handler returned sends nothing"
          (is (nil? ((:report-progress (deref kept 1000 nil)) "too late")))
          (Thread/sleep 200)
          (is (= 1 (count (fake/requests cli "session.tools.reportProgress")))))))))

;; ============================================================================
;; Permissions (permission.requested)
;; ============================================================================

(deftest permission-requests-are-answered-with-protocol-4-decisions
  (with-fake
    (fn [cli c]
      (let [invocations (atom {})
            results     {"tc-approved"   {:kind "approved"}
                         "tc-denied"     (types/permission-result :denied-interactively-by-user :feedback "not now")
                         "tc-rules"      {:kind "denied-by-rules" :rules [{:kind "shell"}]}
                         "tc-unavail"    (types/permission-result :denied-no-approval-rule-and-could-not-request-from-user)
                         "tc-session"    (types/permission-result :approve-for-session :decision-context {:source "policy"})
                         "tc-no-result"  {:kind "no-result"}}
            handler     (fn [request invocation]
                          (swap! invocations assoc (:toolCallId request) invocation)
                          (if (= "tc-throws" (:toolCallId request))
                            (throw (ex-info "handler failed" {}))
                            (get results (:toolCallId request))))
            permission  (fn [request-id tool-call-id & {:as extra}]
                          (event "permission.requested"
                                 (merge {:requestId         request-id
                                         :permissionRequest {:kind "custom-tool" :toolCallId tool-call-id
                                                             :toolName "encrypt_string"}
                                         :promptRequest     {:kind "custom-tool" :toolCallId tool-call-id}
                                         :agentMode         "interactive"}
                                        extra)))]
        (client/create-session! c :on-permission-request handler)
        (testing "the create payload asks the runtime for permission requests"
          (is (= {:request true} (:permissions (params-of cli "session.create")))))
        (doseq [[request-id tool-call-id] [["p1" "tc-approved"] ["p2" "tc-denied"] ["p3" "tc-rules"]
                                           ["p4" "tc-unavail"] ["p5" "tc-session"] ["p6" "tc-throws"]
                                           ["p7" "tc-no-result"]]]
          (fake/send-event! cli "session-1" (permission request-id tool-call-id)))
        (fake/send-event! cli "session-1" (permission "p8" "tc-approved" :resolvedByHook true))
        (let [answers (answers-by-request cli "session.permissions.handlePendingPermissionRequest" 6)]
          (Thread/sleep 300)
          (is (= {:kind "approve-once"} (get-in answers ["p1" :result])))
          (is (= {:kind "reject" :feedback "not now"} (get-in answers ["p2" :result])))
          (is (= {:kind "reject"} (get-in answers ["p3" :result])))
          (is (= {:kind "reject"} (get-in answers ["p4" :result])))
          (is (= {:kind "approve-for-session"} (get-in answers ["p5" :result])))
          (is (= {:source "policy"} (get-in answers ["p5" :decisionContext])))
          (is (= {:kind "user-not-available"} (get-in answers ["p6" :result])))
          (is (= "session-1" (get-in answers ["p1" :sessionId])))
          (testing "no-result and requests resolved by a hook are not answered"
            (is (= #{"p1" "p2" "p3" "p4" "p5" "p6"}
                   (set (map (comp :requestId :params)
                             (fake/requests cli "session.permissions.handlePendingPermissionRequest"))))))
          (testing "the handler receives the request id and the optional fields"
            (is (= {:session-id "session-1" :request-id "p1" :agent-mode "interactive"
                    :prompt-request {:kind "custom-tool" :toolCallId "tc-approved"}}
                   (get @invocations "tc-approved")))))))))

(deftest permission-events-are-ignored-without-a-handler
  (with-fake
    (fn [cli c]
      (let [echo (types/tool "echo" "Echo" schema (fn [args _] (:input args)))]
        (client/create-session! c :tools [echo])
        (is (nil? (:permissions (params-of cli "session.create"))))
        (fake/send-event! cli "session-1" (event "permission.requested"
                                                 {:requestId "p1" :permissionRequest {:kind "read"}}))
        (fake/send-event! cli "session-1" (tool-requested "req-1" "echo" {:input "x"}))
        (fake/await-requests cli "session.tools.handlePendingToolCall")
        (Thread/sleep 200)
        (is (empty? (fake/requests cli "session.permissions.handlePendingPermissionRequest")))))))

;; ============================================================================
;; Elicitation, slash commands, MCP OAuth
;; ============================================================================

(deftest elicitation-requests-are-answered
  (with-fake
    (fn [cli c]
      (let [contexts (atom [])]
        (client/create-session! c :on-elicitation-request
                                (fn [context]
                                  (swap! contexts conj context)
                                  (if (= "fail" (:message context))
                                    (throw (ex-info "no UI" {}))
                                    (types/elicitation-result "accept" {:name "Mona"}))))
        (is (true? (get-in (params-of cli "session.create") [:interaction :requestElicitation])))
        (fake/send-event! cli "session-1" (event "elicitation.requested"
                                                 {:requestId "e1" :message "Your name?" :mode "form"
                                                  :requestedSchema {:type "object"} :_meta {:k 1}}))
        (fake/send-event! cli "session-1" (event "elicitation.requested" {:requestId "e2" :message "fail"}))
        (let [answers (answers-by-request cli "session.ui.handlePendingElicitation" 2)]
          (is (= {:sessionId "session-1" :requestId "e1" :result {:action "accept" :content {:name "Mona"}}}
                 (get answers "e1")))
          (is (= {:action "cancel"} (get-in answers ["e2" :result])))
          (is (= {:session-id "session-1" :message "Your name?" :requested-schema {:type "object"}
                  :mode "form" :request-id "e1" :_meta {:k 1}}
                 (first (filter #(= "e1" (:request-id %)) @contexts)))))))))

(deftest command-execute-events-are-answered
  (with-fake
    (fn [cli c]
      (let [seen (promise)]
        (client/create-session! c :commands [(types/command-definition "deploy" "Deploy the app"
                                                                       (fn [context] (deliver seen context)))
                                             (types/command-definition "fail"
                                                                       (fn [_] (throw (ex-info "deploy failed" {}))))])
        (is (= [{:name "deploy" :description "Deploy the app"} {:name "fail" :description ""}]
               (get-in (params-of cli "session.create") [:interaction :commands])))
        (doseq [[request-id command-name] [["c1" "deploy"] ["c2" "fail"] ["c3" "unknown"]]]
          (fake/send-event! cli "session-1" (event "command.execute"
                                                   {:requestId request-id :commandName command-name
                                                    :command (str "/" command-name " prod") :args "prod"})))
        (let [answers (answers-by-request cli "session.commands.handlePendingCommand" 3)]
          (is (= {:sessionId "session-1" :requestId "c1"} (get answers "c1")))
          (is (= "deploy failed" (get-in answers ["c2" :error])))
          (is (= "Unknown command: unknown" (get-in answers ["c3" :error])))
          (is (= {:session-id "session-1" :command "/deploy prod" :command-name "deploy" :args "prod"}
                 (deref seen 1000 nil))))))))

(deftest mcp-oauth-requests-are-answered
  (with-fake
    (fn [cli c]
      (client/create-session! c :on-mcp-auth-request
                              (fn [request _]
                                (when (= "github" (:serverName request))
                                  {:access-token "tok" :token-type "Bearer" :expires-in 3600})))
      (is (= {:sessionId "session-1" :eventType "mcp.oauth_required"}
             (params-of cli "session.eventLog.registerInterest")))
      (fake/send-event! cli "session-1" (event "mcp.oauth_required"
                                               {:requestId "o1" :serverName "github" :serverUrl "https://x"
                                                :reason "initial"}))
      (fake/send-event! cli "session-1" (event "mcp.oauth_required"
                                               {:requestId "o2" :serverName "other" :serverUrl "https://y"
                                                :reason "initial"}))
      (let [answers (answers-by-request cli "session.mcp.oauth.handlePendingRequest" 2)]
        (is (= {:kind "token" :accessToken "tok" :tokenType "Bearer" :expiresIn 3600}
               (get-in answers ["o1" :result])))
        (is (= {:kind "cancelled"} (get-in answers ["o2" :result])))))))

;; ============================================================================
;; Server-to-client requests
;; ============================================================================

(deftest exit-plan-mode-answers-the-result-directly
  (with-fake
    (fn [cli c]
      (let [sess (client/create-session! c)]
        (session/register-exit-plan-mode-handler! sess (fn [_ _] {:approved false :feedback "keep planning"}))
        (is (= {:approved false :feedback "keep planning"}
               (:result (deref (fake/request! cli "exitPlanMode.request"
                                              {:sessionId "session-1" :summary "s" :actions [] :recommendedAction "a"})
                               5000 nil))))))))

;; ============================================================================
;; v3.2.0 session options
;; ============================================================================

(deftest extension-sources-and-paths-are-root-keys
  (with-fake
    (fn [cli c]
      (client/create-session! c :session-id "a" :extension-sources (types/extension-sources :plugins false)
                              :extension-paths [])
      (client/create-session! c :session-id "b")
      (client/resume-session! c "a" :extension-paths ["./ext/extension.mjs"]
                              :extension-sources {:user true :project nil})
      (let [[with-both without] (fake/await-requests cli "session.create" 2)
            resumed             (params-of cli "session.resume")]
        (is (= {:plugins false} (get-in with-both [:params :extensionSources])))
        (is (= [] (get-in with-both [:params :extensionPaths])))
        (is (not-any? #(contains? (:params without) %) [:extensionSources :extensionPaths]))
        (is (= ["./ext/extension.mjs"] (:extensionPaths resumed)))
        (is (= {:user true} (:extensionSources resumed)))))))

(deftest mcp-servers-carry-defer-tools-only-when-set
  (with-fake
    (fn [cli c]
      (client/create-session! c :mcp-servers
                              {"local"  (types/mcp-local-server-config "node" ["server.js"] ["*"] :defer-tools "never")
                               "remote" (types/mcp-remote-server-config :http "https://mcp.example" ["*"]
                                                                        :defer-tools :auto)
                               "plain"  (types/mcp-local-server-config "node" ["plain.js"] ["*"])})
      (let [servers (get-in (params-of cli "session.create") [:mcp :servers])]
        (is (= "never" (get-in servers [:local :deferTools])))
        (is (= "auto" (get-in servers [:remote :deferTools])))
        (is (not (contains? (:plain servers) :deferTools)))))))

(deftest host-policy-pre-check-is-configured-and-routed
  (with-fake
    (fn [_ method _]
      (when (= method "session.permissions.getCapabilities")
        {:result {:assistedApproval true :bypassPermissions true :hostPolicyPreCheck true}}))
    (fn [cli c]
      (let [seen (promise)]
        (client/create-session! c :host-policy-pre-check
                                (types/host-policy-pre-check-options
                                 7 (fn [request] (deliver seen request) {:decision "approve" :policy-revision 7})))
        (is (= {:sessionId "session-1"} (params-of cli "session.permissions.getCapabilities")))
        (is (= {:sessionId "session-1" :hostPolicyPreCheck {:enabled true :policyRevision 7}}
               (params-of cli "session.permissions.configure")))
        (is (not (str/includes? (pr-str (params-of cli "session.create")) "ostPolicy")))
        (let [response (deref (fake/request! cli "hostPolicy.preCheck"
                                             {:sessionId "session-1" :requestId "hp-1" :policyRevision 7
                                              :permissionRequest {:kind "read" :path "a.txt"}
                                              :promptRequest {:kind "read"} :agentMode "autopilot"})
                              5000 nil)]
          (is (= {:decision "approve" :policyRevision 7} (:result response)))
          (is (= {:session-id "session-1" :request-id "hp-1" :policy-revision 7
                  :permission-request {:kind "read" :path "a.txt"} :prompt-request {:kind "read"}
                  :agent-mode "autopilot"}
                 (deref seen 1000 nil))))))))

(deftest host-policy-pre-check-is-not-configured-without-the-capability
  (with-fake
    (fn [_ method _]
      (when (= method "session.permissions.getCapabilities")
        {:result {:assistedApproval true :bypassPermissions true}}))
    (fn [cli c]
      (client/create-session! c :host-policy-pre-check
                              (types/host-policy-pre-check-options 1 (fn [_] "defer")))
      (fake/await-requests cli "session.permissions.getCapabilities")
      (Thread/sleep 100)
      (is (empty? (fake/requests cli "session.permissions.configure"))))))

(deftest in-flight-host-policy-pre-check-is-cancelled-on-disconnect
  (with-fake
    (fn [_ method _]
      (when (= method "session.permissions.getCapabilities")
        {:result {:assistedApproval true :bypassPermissions true :hostPolicyPreCheck true}}))
    (fn [cli c]
      (let [started  (promise)
            sess     (client/create-session! c :host-policy-pre-check
                                             (types/host-policy-pre-check-options
                                              1 (fn [_] (deliver started true) (Thread/sleep 30000) "approve")))
            response (fake/request! cli "hostPolicy.preCheck"
                                    {:sessionId "session-1" :requestId "hp-1" :policyRevision 1
                                     :permissionRequest {} :promptRequest {}})]
        (is (deref started 5000 false))
        (session/detach! sess)
        (let [answer (deref response 5000 nil)]
          (is (= -32603 (get-in answer [:error :code])))
          (is (str/includes? (str (get-in answer [:error :message])) "cancelled")))))))

(deftest host-policy-pre-check-without-an-owner-is-an-invalid-request
  (with-fake
    (fn [cli c]
      (client/create-session! c)
      (doseq [session-id ["session-1" "unknown-session"]]
        (let [response (deref (fake/request! cli "hostPolicy.preCheck"
                                             {:sessionId session-id :requestId "hp" :policyRevision 1
                                              :permissionRequest {} :promptRequest {}})
                              5000 nil)]
          (is (= -32600 (get-in response [:error :code])))
          (is (= "Host policy pre-check owner is unavailable" (get-in response [:error :message])))))
      (is (empty? (fake/requests cli "session.permissions.getCapabilities"))))))

;; ============================================================================
;; Server-scoped v3.2.0 RPCs and the event envelope
;; ============================================================================

(deftest commands-list-and-context-board-prompt
  (with-fake
    (fn [_ method _]
      (case method
        "commands.list" {:result {:commands [{:name "help" :description "Help" :kind "runtime"
                                              :allowDuringAgentExecution true}]}}
        "contextBoard.getConsolidationPrompt" {:result {:prompt "Consolidate the board."}}
        nil))
    (fn [cli c]
      (is (= "help" (-> (client/list-commands! c :include-unavailable true) :commands first :name)))
      (client/list-commands! c)
      (is (= [{:includeUnavailable true} {}] (mapv :params (fake/requests cli "commands.list"))))
      (is (= "Consolidate the board." (client/get-context-board-consolidation-prompt! c)))
      (is (= {} (params-of cli "contextBoard.getConsolidationPrompt"))))))

(deftest events-keep-occurred-at
  (with-fake
    (fn [cli c]
      (let [sess   (client/create-session! c)
            events (atom [])]
        (session/on! sess #(swap! events conj %))
        (fake/send-event! cli "session-1" (event "assistant.message" {:content "copied"}
                                                 :occurredAt "2026-11-24T10:00:00Z"))
        (fake/send-event! cli "session-1" (event "assistant.message" {:content "live"}))
        (let [deadline (+ (System/currentTimeMillis) 5000)]
          (while (and (< (count @events) 2) (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10)))
        (is (= ["2026-11-24T10:00:00Z" nil] (mapv types/event-occurred-at @events)))))))
