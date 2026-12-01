(ns cch.control.mcp
  "PluMCP stdio facade for cch's native session directory and router."
  (:require [cch.control.codex :as codex]
            [cch.control.codex-binding :as codex-binding]
            [cch.control.contracts :as contracts]
            [cch.control.core :as control]
            [cch.control.mcp-idle :as idle]
            [cheshire.core :as json]
            [clojure.string :as str]
            [plumcp.core.api.entity-gen :as eg]
            [plumcp.core.api.entity-support :as es]
            [plumcp.core.api.mcp-server :as ms]
            [plumcp.core.deps.runtime :as rt]
            [plumcp.core.impl.var-support :as vs]
            [plumcp.core.server.server-support :as ss]
            [plumcp.core.support.traffic-logger :as stl]))

(defn- tool-result [value]
  (-> value json/generate-string eg/make-text-content vector
      eg/make-call-tool-result))

(def ^:dynamic *caller-override*
  "Per-request caller identity for the shared HTTP transport. The stdio child
  identifies its caller via the CCH_MCP_CALLER env var (one process per
  caller); the shared /mcp endpoint instead binds this per request from the
  authenticated bearer token. nil falls back to the env var."
  nil)

(def runtime-caller-key
  "Key under which the HTTP transport stashes the resolved caller in plumcp's
  per-request runtime bag. Carried as data (not a thread-local), so it survives
  plumcp dispatching the tool on a session-worker thread — where a transport
  thread `binding` would be lost."
  ::caller)

(defn caller-agent []
  (or *caller-override* (System/getenv "CCH_MCP_CALLER")))

(defn caller-binding-methods-wrapper
  "plumcp :mcp-methods-wrapper: wrap every request-method handler to bind
  *caller-override* from the per-request runtime, on the handler's own thread.
  Absent runtime key (the stdio transport) leaves the env-var path untouched."
  [methods]
  (update-vals
    methods
    (fn [handler]
      (fn [message]
        (let [caller (when (rt/has-runtime? message)
                       (get (rt/get-runtime message) runtime-caller-key))]
          (if caller
            (binding [*caller-override* caller] (handler message))
            (handler message)))))))

(def ^:private hook-bound-callers
  "Caller kinds whose trusted PreToolUse hook injects a source proof: the
  Codex binding hook, and the dispatcher's control-source hook for Claude."
  #{"codex" "claude" "agy"})

(defn- claude-source
  "A Claude caller's route. Over HTTP the MCP server shares no environment
  with the session, so the dispatcher's hook proof is the only identity; a
  stdio child without one still inherits the session's environment."
  [claim! request]
  (if (str/blank? (:source-proof request))
    (let [inferred (control/inferred-source)]
      (when-not (= "operator" inferred) inferred))
    (claim! (assoc request :agent "claude"))))

(defn- runtime-key?
  "Recognize only the internal metadata field attached by Codex's code-mode
  MCP bridge. Depending on the bridge path it may retain a namespace or arrive
  as a non-keyword named key. Its value is always discarded."
  [key]
  (and (or (keyword? key) (symbol? key) (string? key))
       (= "runtime" (name key))))

(defn- strip-runtime [arguments]
  (if (map? arguments)
    (apply dissoc arguments (filter runtime-key? (keys arguments)))
    arguments))

(defn- reject-duplicate-aliases!
  [tool-name arguments aliases label]
  (when (< 1 (count (filter #(contains? arguments %) aliases)))
    (throw (ex-info (str tool-name " accepts exactly one " label " field")
                    {:type :unsupported-control-input
                     :fields (mapv name aliases)}))))

(defn- validate-send-arguments!
  "Fail closed when a client attempts to smuggle a second protocol through
  the generic message tool. Provider credentials, permission replies, raw
  frames, and command input are not fields in this capability."
  [arguments caller]
  (when-not (map? arguments)
    (throw (ex-info "send_message arguments must be a map"
                    {:type :unsupported-control-input})))
  (reject-duplicate-aliases! "send_message" arguments
                             [:target :route] "destination")
  (reject-duplicate-aliases! "send_message" arguments
                             [:message_id :message-id] "message id")
  (reject-duplicate-aliases! "send_message" arguments
                             [:in_reply_to :in-reply-to] "in-reply-to id")
  (reject-duplicate-aliases! "send_message" arguments
                             [:source_proof :source-proof] "source proof")
  (when (and (not (contains? hook-bound-callers caller))
             (some #(contains? arguments %) [:source_proof :source-proof]))
    (throw (ex-info "source_proof is reserved for trusted provider hooks"
                    {:type :unsupported-control-input
                     :fields ["source_proof"]})))
  (let [canonical (cond-> (dissoc (strip-runtime arguments)
                                  :route :message-id :in-reply-to :source-proof)
                    (contains? arguments :route)
                    (assoc :target (:route arguments))
                    (contains? arguments :message-id)
                    (assoc :message_id (:message-id arguments))
                    (contains? arguments :in-reply-to)
                    (assoc :in_reply_to (:in-reply-to arguments))
                    (contains? arguments :source-proof)
                    (assoc :source_proof (:source-proof arguments)))]
    (contracts/validate-mcp-send-message! canonical)))

(defn- validate-alias-arguments! [arguments caller]
  (when-not (map? arguments)
    (throw (ex-info "set_session_alias arguments must be a map"
                    {:type :unsupported-control-input})))
  (reject-duplicate-aliases! "set_session_alias" arguments
                             [:source_proof :source-proof] "source proof")
  (when (and (not (contains? hook-bound-callers caller))
             (some #(contains? arguments %) [:source_proof :source-proof]))
    (throw (ex-info "source_proof is reserved for trusted provider hooks"
                    {:type :unsupported-control-input
                     :fields ["source_proof"]})))
  (let [canonical (cond-> (dissoc (strip-runtime arguments) :source-proof)
                    (contains? arguments :source-proof)
                    (assoc :source_proof (:source-proof arguments)))]
    (contracts/validate-mcp-set-alias! canonical)))

(defn- validate-get-session-arguments! [arguments]
  (when-not (map? arguments)
    (throw (ex-info "get_session arguments must be a map"
                    {:type :unsupported-control-input})))
  (reject-duplicate-aliases! "get_session" arguments
                             [:session_id :session-id] "session id")
  (let [canonical (cond-> (dissoc (strip-runtime arguments) :session-id)
                    (contains? arguments :session-id)
                    (assoc :session_id (:session-id arguments)))]
    (contracts/validate-mcp-get-session! canonical)))

(defn ^{:mcp-name "list_sessions" :mcp-type :tool}
  list-sessions
  "List active native Claude, Codex, and AGY sessions. Credentials and transcript
  content are never returned. Adapter failures appear in the errors array."
  [{:as arguments}]
  (contracts/validate-mcp-list-sessions! (strip-runtime (or arguments {})))
  (tool-result (control/list-sessions)))

#_{:clj-kondo/ignore [:unused-binding]}
(defn ^{:mcp-name "get_session" :mcp-type :tool}
  get-session
  "Get sanitized presence metadata for one cch route id."
  [{:keys [^{:doc "Route id such as claude:<uuid> or codex:<uuid>"
             :type "string"}
           session_id]
    :as arguments}]
  (let [{:keys [session_id]} (validate-get-session-arguments! arguments)]
    (tool-result {:session (control/get-session session_id)})))

#_{:clj-kondo/ignore [:unused-binding]}
(defn ^{:mcp-name "send_message" :mcp-type :tool}
  send-message
  "Send plain text to a native agent inbox. This API cannot carry approval,
  permission, control, or arbitrary transport frames. Reusing message_id with
  the same request is idempotent. Each message gets the next sequence number
  on its sender->recipient channel, shown as seq in the header the recipient
  sees; set in_reply_to to the id of the message you are answering."
  [{:keys [^{:doc "Destination route id" :type "string"}
           target
           ^{:doc "Plain-text message (maximum 32768 UTF-8 bytes)" :type "string"}
           message
           ^{:doc "Stable UUID-like id for retries" :type "string" :required? false}
           message_id
           ^{:doc "Id of the cch message this one answers, from its header"
             :type "string" :required? false}
           in_reply_to
           ^{:doc "Reserved hook proof; callers must not supply this field"
             :type "string" :required? false}
           source_proof]
    :as arguments}]
  (let [caller (caller-agent)
        arguments (validate-send-arguments! arguments caller)
        {:keys [target message message_id in_reply_to source_proof]} arguments
        source (case caller
                 "agy" (codex-binding/claim-source!
                         {:agent "agy" :source-proof source_proof :target target
                          :message-id message_id :message message})
                 "codex" (codex-binding/claim-source!
                           {:source-proof source_proof
                            :target target
                            :message-id message_id
                            :message message})
                 "claude" (claude-source codex-binding/claim-source!
                                         {:source-proof source_proof
                                          :target target
                                          :message-id message_id
                                          :message message})
                 ;; Unknown/manual callers retain the explicit operator path.
                 nil)]
    (tool-result
      (control/send-message! (cond-> {:target target :message message
                                      :message-id message_id :source source}
                               in_reply_to (assoc :in-reply-to in_reply_to))))))

#_{:clj-kondo/ignore [:unused-binding]}
(defn ^{:mcp-name "set_session_alias" :mcp-type :tool}
  set-session-alias
  "Set or clear a short broker-visible alias for your current session. This is
  presentation metadata only; never use secrets, filesystem paths, repository
  names, client names, or other private context. Pass an empty string to clear."
  [{:keys [^{:doc "Short broker-visible alias; empty text clears it"
             :type "string"}
           alias
           ^{:doc "Reserved hook proof; callers must not supply this field"
             :type "string" :required? false}
           source_proof]
    :as arguments}]
  (let [caller (caller-agent)
        arguments (validate-alias-arguments! arguments caller)
        {:keys [alias source_proof]} arguments
        route-id (case caller
                   "agy" (codex-binding/claim-alias-source!
                           {:agent "agy" :source-proof source_proof :alias alias})
                   "codex" (codex-binding/claim-alias-source!
                             {:source-proof source_proof :alias alias})
                   "claude" (or (claude-source codex-binding/claim-alias-source!
                                               {:source-proof source_proof
                                                :alias alias})
                                (throw (ex-info "Claude caller identity is unavailable"
                                                {:type :unbound-session-source})))
                   (throw (ex-info "Session aliases require a native agent caller"
                                   {:type :unbound-session-source})))]
    (tool-result (control/set-session-alias! {:route-id route-id
                                              :alias alias}))))

(def tools
  [(vs/make-tool-from-var #'list-sessions)
   (vs/make-tool-from-var #'get-session)
   (vs/make-tool-from-var #'send-message)
   (vs/make-tool-from-var #'set-session-alias)])

(defn tool-signatures
  "This build's tool signatures, for checking what a provider actually loaded."
  []
  (into {} (map (juxt :name codex/tool-signature)) tools))

(defn build-server-options
  "Build the plumcp server options, optionally overriding the traffic logger
  (used to attach the idle watchdog's activity tap). The caller-binding methods
  wrapper is always installed so the shared HTTP transport can recover the
  per-request caller identity."
  ([] (build-server-options nil))
  ([traffic-logger]
   (ss/make-server-options
     (cond-> {:primitives {:tools tools}
              :info (es/make-info "cch native control plane" "0.2.0"
                                  "Local native Claude/Codex/AGY session routing")
              :mcp-methods-wrapper caller-binding-methods-wrapper}
       traffic-logger (assoc :traffic-logger traffic-logger)))))

(def server-options (build-server-options))

(defn -main [& _]
  ;; A per-thread stdio child that its provider never reaps would leak a whole
  ;; JVM per dead thread. Every child exits when its launching process does;
  ;; Codex children also exit after a bounded idle window, since Codex keeps
  ;; a dead thread's stdin open but relaunches on demand. Claude does not
  ;; relaunch, so its children skip the idle exit. See cch.control.mcp-idle /
  ;; claude-code-hooks-9qz / claude-code-hooks-ei6.
  (idle/start-orphan-watchdog!
    {:parent-alive? (idle/parent-alive-fn)
     :on-orphaned (fn []
                    (binding [*out* *err*]
                      (println "cch control mcp: exiting because its launching process exited"))
                    (System/exit 0))})
  (let [timeout-ms (idle/idle-timeout-for
                     (caller-agent)
                     (idle/parse-timeout-ms (System/getenv "CCH_MCP_IDLE_TIMEOUT_MS")))
        options (if timeout-ms
                  (let [activity (atom (System/currentTimeMillis))]
                    (idle/start-watchdog!
                      {:activity activity
                       :timeout-ms timeout-ms
                       :on-idle (fn []
                                  (binding [*out* *err*]
                                    (println "cch control mcp: exiting after"
                                             (quot timeout-ms 1000)
                                             "s idle with no client traffic"))
                                  (System/exit 0))})
                    (build-server-options
                      (idle/activity-logger stl/compact-server-traffic-logger
                                            #(reset! activity (System/currentTimeMillis)))))
                  server-options)]
    (ms/run-mcp-server (merge {:transport :stdio} options))))
