;;;; ---------------------------------------------------------------------------
;;;;  Copyright (c) Microsoft Corporation. All rights reserved.
;;;; ---------------------------------------------------------------------------
;;;;
;;;; A scripted stand-in for the Copilot CLI used by the unit tests.

(ns copilot.fake-cli
  "A TCP JSON-RPC server that plays the Copilot CLI for unit tests.  The SDK
  connects to it with :cli-url.  It records every request the SDK sends,
  answers them with a responder fn, and can push notifications (session
  events) and server-to-client requests to the SDK."
  (:require [cheshire.core :as json])
  (:import [java.io BufferedInputStream InputStream OutputStream]
           [java.net ServerSocket Socket SocketException]
           [java.nio.charset StandardCharsets]))

(defn- read-frame
  "Read one Content-Length framed JSON message, or nil at end of stream."
  [^InputStream in]
  (let [header (loop [sb (StringBuilder.)]
                 (let [b (.read in)]
                   (cond
                     (neg? b) nil
                     (and (= b 10) (.endsWith (str sb) "\r")) (str sb)
                     :else (recur (.append sb (char b))))))]
    (when header
      (let [length (Long/parseLong (.trim (subs header (count "Content-Length:") (dec (count header)))))]
        ;; The blank line that ends the headers.
        (.read in)
        (.read in)
        (let [buf (byte-array length)]
          (loop [off 0]
            (when (< off length)
              (let [n (.read in buf off (- length off))]
                (when (pos? n) (recur (+ off n))))))
          (json/parse-string (String. buf StandardCharsets/UTF_8) true))))))

(defn- write-frame!
  [fake msg]
  (let [^OutputStream out @(:out fake)
        payload (.getBytes ^String (json/generate-string msg) StandardCharsets/UTF_8)]
    (locking (:write-lock fake)
      (.write out (.getBytes (str "Content-Length: " (alength payload) "\r\n\r\n") StandardCharsets/UTF_8))
      (.write out payload)
      (.flush out))))

(defn default-responder
  "Answers ping with protocol version 4, session.create / session.resume
  with a session id, and every other method with {:success true}."
  [method params]
  (case method
    "ping"           {:result {:message "pong" :timestamp "2026-01-01T00:00:00Z" :protocolVersion 4}}
    "session.create" {:result {:sessionId (or (:sessionId params) "session-1")}}
    "session.resume" {:result {:sessionId (:sessionId params)}}
    {:result {:success true}}))

(defn start!
  "Start a fake CLI.  `responder` is (fn [fake method params]) returning
  {:result x}, {:error {:code c :message m}}, or nil (fall back to
  `default-responder`).  It runs on the fake's reader thread before the
  response is written, so it can push messages that precede the response."
  ([] (start! (fn [_ _ _] nil)))
  ([responder]
   (let [server (ServerSocket. 0)
         fake   {:server     server
                 :port       (.getLocalPort server)
                 :out        (promise)
                 :write-lock (Object.)
                 :requests   (atom [])
                 :pending    (atom {})
                 :next-id    (atom 0)}]
     (doto (Thread.
            (fn []
              (try
                (let [^Socket socket (.accept server)
                      in             (BufferedInputStream. (.getInputStream socket))]
                  (deliver (:out fake) (.getOutputStream socket))
                  (loop []
                    (when-let [msg (read-frame in)]
                      (cond
                        (and (:method msg) (contains? msg :id))
                        (let [answer (or (responder fake (:method msg) (:params msg))
                                         (default-responder (:method msg) (:params msg)))]
                          (swap! (:requests fake) conj {:method (:method msg) :params (:params msg)})
                          (write-frame! fake (merge {:jsonrpc "2.0" :id (:id msg)} answer)))

                        (:method msg)
                        (swap! (:requests fake) conj {:method (:method msg) :params (:params msg)})

                        :else
                        (when-let [p (get @(:pending fake) (:id msg))]
                          (deliver p msg)))
                      (recur))))
                (catch SocketException _ nil)))
            "fake-copilot-cli")
       (.setDaemon true)
       (.start))
     fake)))

(defn url
  "The :cli-url of the fake."
  [fake]
  (str "localhost:" (:port fake)))

(defn stop!
  [fake]
  (.close ^ServerSocket (:server fake)))

(defn notify!
  "Send a notification to the SDK."
  [fake method params]
  (write-frame! fake {:jsonrpc "2.0" :method method :params params}))

(defn send-event!
  "Push a session.event notification."
  [fake session-id event]
  (notify! fake "session.event" {:sessionId session-id :event event}))

(defn request!
  "Send a server-to-client request with a numeric id (as the CLI does);
  returns a promise of the SDK's response message."
  [fake method params]
  (let [id (swap! (:next-id fake) inc)
        p  (promise)]
    (swap! (:pending fake) assoc id p)
    (write-frame! fake {:jsonrpc "2.0" :id id :method method :params params})
    p))

(defn requests
  "The recorded requests (and notifications) the SDK sent with `method`."
  [fake method]
  (filterv #(= method (:method %)) @(:requests fake)))

(defn await-requests
  "Wait until at least `n` requests with `method` were recorded; returns them
  (possibly fewer after `timeout-ms`)."
  ([fake method] (await-requests fake method 1 5000))
  ([fake method n] (await-requests fake method n 5000))
  ([fake method n timeout-ms]
   (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
     (loop []
       (let [found (requests fake method)]
         (if (or (>= (count found) n) (> (System/currentTimeMillis) deadline))
           found
           (do (Thread/sleep 10) (recur))))))))
