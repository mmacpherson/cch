(ns cch.control.agy
  "Interactive Antigravity presence and bounded, memory-only hook inboxes."
  (:require [cch.control.agy-registration :as registration]
            [cch.control.envelope :as envelope]
            [cch.control.store :as store]
            [cch.subprocess :as subprocess]
            [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.client :as http])
  (:import [java.lang ProcessHandle]))

(def startup-instruction
  "cch messaging startup: before replying, run `cch-agy-register` once with run_command and BypassSandbox=false. It only writes a private credential handoff file; the host PostToolUse hook verifies and consumes it. Do not bypass the sandbox if registration fails. This enables incoming cch messages to start a turn while you are idle. If registration fails, continue; passive inbox delivery remains available.")

(defonce inboxes (atom {}))
(defonce delivery-lock (Object.))
(def ^:const inbox-ttl-ms (* 30 60 1000))

(defn executable-path
  "Linux reports a binary replaced on disk (a package upgrade) as
  \"<path> (deleted)\"; the running process is still the same program."
  [command]
  (str/replace command #" \(deleted\)$" ""))

(defn process-info [pid]
  (when-let [p (when pid (.orElse (ProcessHandle/of (long pid)) nil))]
    (when (.isAlive p)
      {:command (executable-path (.orElse (.command (.info p)) ""))
       :args (vec (.orElse (.arguments (.info p)) (make-array String 0)))})))

(defn interactive-process? [pid]
  (when-let [{:keys [command args]} (process-info pid)]
    (and (re-find #"(?:^|/)agy$" command)
         (not-any? #(or (#{"-p" "--print" "--prompt" "acp"} %)
                        (re-find #"^--(?:print|prompt)=" %)) args))))

(defn sessions []
  (->> (store/agy-sessions)
       (filter #(interactive-process? (:pid %)))
       (mapv (fn [{:keys [route_id native_id cwd state]}]
               {:id route_id :agent "agy" :native-id native_id :cwd cwd
                :status state :available true :location "local"}))))

(defn- pending! [route]
  (let [now (System/currentTimeMillis)
        [before _] (swap-vals! inboxes dissoc route)]
    (->> (get before route)
         (filter #(< (- now (:at %)) inbox-ttl-ms))
         (map :text)
         (str/join "\n\n")
         not-empty)))

(defn- registration-command? [input]
  (and (= "run_command" (:tool_name input))
       (re-find #"(?:^|[\s;&|])(?:[^\s;&|]*/)?cch-agy-register(?:\s|$)"
                (or (get-in input [:tool_input :CommandLine]) ""))))

(defn hook!
  "Consume original hook metadata without adding credentials to logged input.
  PID comes from the hook shell's parent, never from model-written arguments."
  [event input headers]
  (locking delivery-lock
    (let [sid (:session_id input)
          route (str "agy:" sid)
          pid (some-> (get headers "x-cch-pid") parse-long)]
      (when (and (not (str/blank? sid))
                 (interactive-process? pid))
        ;; Process argv identifies new interactive sessions before the first
        ;; typed prompt is recorded in history.jsonl. Never scan/register the
        ;; historical headless conversation collection.
        (let [bootstrap? (and (= "PostToolUse" event) (registration-command? input))
              credentials (when bootstrap? (registration/consume! sid pid))]
          (store/upsert-agy! {:session-id sid
                              :cwd (or (:cwd input) (:cwd (store/agy-session route)))
                              :pid pid
                              :ls-address (:ls-address credentials)
                              :csrf-token (:csrf-token credentials)
                              :state (if (= event "Stop") "idle" "running")}))
        (cond
          (and (= "PreToolUse" event) (registration-command? input)
               (true? (get-in input [:tool_input :BypassSandbox])))
          {:decision :deny :reason "cch-agy-register only writes a handoff file; run it with BypassSandbox=false."}
          (= "SessionStart" event) {:context startup-instruction}
          (#{"PreInvocation" "Stop"} event)
          (when-let [text (pending! route)] {:context text}))))))

(defn deliver!
  "Runs only in the dispatcher process, where PreInvocation drains the inbox.
  Stop and delivery serialize, so a message cannot be stranded at turn end."
  [{:keys [route-id message-id source] :as request}]
  (locking delivery-lock
    (let [{:keys [native_id pid state ls_address csrf_token]} (store/agy-session route-id)
          text (envelope/render request)]
      (when-not (and native_id (interactive-process? pid))
        (throw (ex-info "AGY session is not active; start an interactive session with cch hooks installed"
                        {:type :unknown-session :target route-id})))
      (if (and (= "idle" state)
               (not (str/blank? ls_address)) (not (str/blank? csrf_token)))
        (do
          (let [result (subprocess/run
                         [(str (System/getProperty "user.home") "/.gemini/antigravity-cli/bin/agentapi")
                          "send-message" native_id text]
                         {:timeout-ms 10000
                          :env {"ANTIGRAVITY_LS_ADDRESS" ls_address
                                "ANTIGRAVITY_CSRF_TOKEN" csrf_token}})]
            (when-not (zero? (:exit result))
              (throw (ex-info "AGY agentapi could not submit the message"
                              {:type :agy-delivery-failed}))))
          {:message-id message-id :source source :target route-id
           :transport "agy-agentapi" :status "submitted" :delivery "queued"})
        (do
          (swap! inboxes
                 (fn [queues]
                   (let [now (System/currentTimeMillis)
                         queues (into {} (keep (fn [[route entries]]
                                                (let [fresh (filterv #(< (- now (:at %)) inbox-ttl-ms) entries)]
                                                  (when (seq fresh) [route fresh])))) queues)]
                     (when (>= (reduce + 0 (map count (vals queues))) 256)
                       (throw (ex-info "AGY hook inbox is full" {:type :agy-inbox-full})))
                     (update queues route-id (fnil conj []) {:text text :at now}))))
          {:message-id message-id :source source :target route-id
           :transport "agy-hook-inbox"
           :status (if (= "idle" state) "queued" "submitted")
           :delivery (if (= "idle" state) "waiting-for-turn" "steered")})))))

(defn send!
  "Bridge runner/CLI JVMs to the dispatcher's memory-only inbox."
  [request]
  (let [url ((requiring-resolve 'cch.control.mcp-http/endpoint-url))
        tokens ((requiring-resolve 'cch.control.mcp-http/load-tokens))
        token (some (fn [[token caller]] (when (= "agy" caller) token)) tokens)
        response @(http/request {:method :post
                                  :url (str (str/replace url #"/mcp/?$" "") "/control/agy/inbox")
                                  :headers {"authorization" (str "Bearer " token)
                                            "content-type" "application/json"}
                                  :body (json/generate-string request)
                                  :timeout 15000})]
    (when (= 409 (:status response))
      (let [{:keys [error type]} (try (json/parse-string (:body response) true)
                                      (catch Exception _ nil))]
        (throw (ex-info (or error "AGY delivery failed")
                        {:type (if type (keyword type) :agy-delivery-failed)}))))
    (when-not (= 200 (:status response))
      (throw (ex-info "AGY dispatcher inbox unavailable; check cch serve and run cch control install"
                      {:type :agy-inbox-unavailable})))
    (json/parse-string (:body response) true)))
