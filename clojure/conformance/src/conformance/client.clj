;;;; ---------------------------------------------------------------------------
;;;;  Copyright (c) Microsoft Corporation. All rights reserved.
;;;; ---------------------------------------------------------------------------
;;;;
;;;; Conformance client for the Clojure SDK.  Implements the scenarios of
;;;; test/conformance/README.md with the SDK's public API only, so it also
;;;; shows how to use custom tools, tool progress, permissions, and user input.

(ns conformance.client
  "Runs one conformance scenario (CONFORMANCE_SCENARIO) against the CLI at
  COPILOT_CLI_PATH and prints one CONFORMANCE_RESULT line."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [copilot.client :as client]
            [copilot.session :as session]
            [copilot.types :as types]))

(def ^:private scenarios #{"tools" "permission-reject" "tool-progress" "ask-user"})

(def ^:private tool-prompt "Use encrypt_string to encrypt this string: Hello")

(def ^:private ask-user-prompt
  (str "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
       "Wait for my response before continuing."))

(def ^:private encrypt-parameters
  {:type       "object"
   :properties {:input {:type "string" :description "String to encrypt"}}
   :required   ["input"]})

(defn- wait-ms
  "Stop waiting about 20 seconds before the runner's per-scenario limit."
  []
  (let [limit (or (some-> (System/getenv "CONFORMANCE_TIMEOUT_SECONDS") parse-double) 180.0)]
    (long (* 1000 (max 10.0 (- limit 20.0))))))

(defn- run-scenario!
  [scenario result]
  (let [work-dir (System/getenv "CONFORMANCE_WORK_DIR")
        ;; Spawns the CLI over stdio with the inherited environment; no token is configured.
        c        (client/create-client :cli-path (System/getenv "COPILOT_CLI_PATH") :cwd work-dir)]
    (client/start! c)
    (try
      (let [encrypt       (types/tool
                           "encrypt_string" "Encrypts a string" encrypt-parameters
                           (fn [args invocation]
                             (swap! result update :toolCalls conj {:name      (:tool-name invocation)
                                                                   :arguments args})
                             (when (= "tool-progress" scenario)
                               ;; Best-effort: never throws, also on runtimes without the method.
                               ((:report-progress invocation) "encrypting"))
                             (str/upper-case (:input args))))
            on-permission (fn [request _invocation]
                            (swap! result update :permissionRequests conj {:kind (:kind request)})
                            {:kind (if (= "permission-reject" scenario) "reject" "approve-once")})
            on-user-input (fn [request _invocation]
                            (swap! result update :userInputRequests conj {:question (:question request)})
                            {:answer "Option A" :wasFreeform false})
            sess          (if (= "ask-user" scenario)
                            (client/create-session! c
                                                    :model "claude-sonnet-4.5"
                                                    :working-directory work-dir
                                                    :on-permission-request on-permission
                                                    :on-user-input-request on-user-input)
                            (client/create-session! c
                                                    :model "claude-sonnet-4.5"
                                                    :working-directory work-dir
                                                    :on-permission-request on-permission
                                                    :tools [encrypt]))
            idle          (promise)
            sent?         (atom false)
            last-text     (atom "")]
        (session/on! sess
                     (fn [event]
                       ;; Sub-agent events never end the main turn.
                       (when (str/blank? (:agentId event))
                         (case (:type event)
                           "assistant.message"
                           (reset! last-text (or (get-in event [:data :content]) ""))

                           "tool.execution_progress"
                           (swap! result update :progressMessages conj (get-in event [:data :progressMessage]))

                           "session.error"
                           (swap! result update :error
                                  #(or % (str "session.error: " (get-in event [:data :message]))))

                           "session.idle"
                           (when @sent? (deliver idle true))

                           nil))))
        (reset! sent? true)
        (session/send! sess {:prompt (if (= "ask-user" scenario) ask-user-prompt tool-prompt)})
        (let [timeout (wait-ms)]
          (when-not (deref idle timeout false)
            (swap! result update :error
                   #(or % (str "timed out after " (quot timeout 1000) "s waiting for session.idle")))))
        (swap! result assoc :finalMessage @last-text)
        (session/detach! sess))
      (finally
        (client/stop! c)))))

(defn -main
  [& _args]
  (let [scenario (or (System/getenv "CONFORMANCE_SCENARIO") "")
        result   (atom {:scenario           scenario
                        :toolCalls          []
                        :permissionRequests []
                        :progressMessages   []
                        :userInputRequests  []
                        :finalMessage       ""
                        :error              nil})]
    (if-not (contains? scenarios scenario)
      (swap! result assoc :error (str "unknown scenario " (pr-str scenario)
                                      "; expected one of " (str/join ", " (sort scenarios))))
      (try
        (run-scenario! scenario result)
        (catch Throwable e
          (.printStackTrace e)
          (swap! result update :error #(or % (str (.getName (class e)) ": " (.getMessage e)))))))
    (println (str "CONFORMANCE_RESULT " (json/generate-string @result)))
    (flush)
    (shutdown-agents)
    (System/exit 0)))
