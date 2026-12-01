(ns cch.control.agy-test
  (:require [babashka.fs :as fs]
            [cch.agents.agy :as adapter]
            [cch.control.agy :as agy]
            [cch.control.agy-registration :as registration]
            [cch.control.core :as control]
            [cch.control.mcp :as mcp]
            [cch.control.mcp-http :as mcp-http]
            [cch.control.store :as store]
            [cch.subprocess :as subprocess]
            [cheshire.core :as json]
            [clojure.test :refer [deftest is use-fixtures]]
            [hooks.control-source :as source]
            [org.httpkit.client :as http]))

(use-fixtures :each
  (fn [f]
    (let [dir (str (fs/create-temp-dir {:prefix "cch-agy-"}))]
      (try
        (reset! agy/inboxes {})
        (with-redefs [store/db-path (constantly (str dir "/control.db"))
                      registration/directory (constantly (str dir "/register"))
                      registration/claims-directory (constantly (str dir "/claims"))]
          (f))
        (finally (reset! agy/inboxes {}) (fs/delete-tree dir))))))

(def headers {"x-cch-pid" "123"})
(def input {:session_id "interactive" :cwd "/tmp"})
(def request {:route-id "agy:interactive" :source "codex:sender"
              :message-id "m1" :seq 2 :in-reply-to "earlier" :message "Test message"})

(defn bootstrap! []
  (registration/ensure-directory!)
  (let [path (str (registration/directory) "/interactive")]
    (spit path (json/generate-string {:conversationId "interactive"
                                      :lsAddress "localhost:1234"
                                      :csrfToken "synthetic-secret"}))
    (fs/set-posix-file-permissions path "rw-------")
    (with-redefs [registration/listener-owned-by? (constantly true)
                  registration/metadata-valid? (constantly true)]
      (agy/hook! "PostToolUse"
                 (assoc input :tool_name "run_command"
                              :tool_input {:CommandLine "cch-agy-register"}) headers))))

(deftest interactive-registration-excludes-headless-and-dead-processes
  (doseq [args [["-p" "prompt"] ["--print" "prompt"] ["acp"]]]
    (with-redefs [agy/process-info (constantly {:command "/usr/bin/agy" :args args})]
      (agy/hook! "SessionStart" input headers)
      (is (empty? (store/agy-sessions)))))
  (with-redefs [agy/process-info (constantly {:command "/usr/bin/agy" :args []})]
    (agy/hook! "SessionStart" input headers)
    (is (= ["agy:interactive"] (mapv :id (agy/sessions))))
    (is (not (.contains (json/generate-string (agy/sessions)) "synthetic-secret"))))
  (with-redefs [agy/process-info (constantly nil)]
    (is (empty? (agy/sessions)))))

(deftest upgraded-binary-keeps-session-interactive
  (is (= "/usr/bin/agy" (agy/executable-path "/usr/bin/agy (deleted)")))
  (is (= "/usr/bin/agy" (agy/executable-path "/usr/bin/agy")))
  (with-redefs [agy/process-info (constantly {:command (agy/executable-path "/usr/bin/agy (deleted)")
                                              :args []})]
    (agy/hook! "SessionStart" input headers)
    (is (= ["agy:interactive"] (mapv :id (agy/sessions))))))

(deftest send-surfaces-the-dispatcher-delivery-reason
  (letfn [(send-with [response]
            (with-redefs [http/request (fn [& _] (delay response))
                          mcp-http/endpoint-url (constantly "http://localhost:1/mcp")
                          mcp-http/load-tokens (constantly {"t" "agy"})]
              (try (agy/send! request) nil
                   (catch clojure.lang.ExceptionInfo e [(ex-message e) (:type (ex-data e))]))))]
    (is (= ["AGY session is not active" :unknown-session]
           (send-with {:status 409 :body (json/generate-string {:error "AGY session is not active"
                                                                 :type "unknown-session"})})))
    (is (= ["AGY delivery failed" :agy-delivery-failed]
           (send-with {:status 409 :body "not json"})))
    (is (= :agy-inbox-unavailable (second (send-with {:status 401 :body "Unauthorized"}))))))

(deftest running-inbox-injects-once-in-order-and-stop-catches-final-message
  (with-redefs [agy/interactive-process? (constantly true)]
    (agy/hook! "SessionStart" input headers)
    (is (= "steered" (:delivery (agy/deliver! request))))
    (agy/deliver! (assoc request :message-id "m2" :message "Second message" :seq 3))
    (let [context (:context (agy/hook! "PreInvocation" input headers))
          response (json/parse-string (adapter/->hook-response "PreInvocation" {:context context}) true)]
      (is (.contains context "seq 2; re earlier"))
      (is (< (.indexOf context "Test message") (.indexOf context "Second message")))
      (is (= context (get-in response [:injectSteps 0 :userMessage]))))
    (is (nil? (agy/hook! "PreInvocation" input headers)))
    (agy/deliver! (assoc request :message-id "m3"))
    (let [result (agy/hook! "Stop" input headers)]
      (is (= "continue" (:decision (json/parse-string (adapter/->hook-response "Stop" result) true)))))
    (is (nil? (agy/hook! "Stop" input headers)))))

(deftest idle-delivery-uses-hook-credentials-and-fails-on-provider-error
  (let [called (atom nil)]
    (with-redefs [agy/interactive-process? (constantly true)
                  subprocess/run (fn [argv options] (reset! called [argv options]) {:exit 0})]
      (agy/hook! "SessionStart" input headers)
      (bootstrap!)
      (agy/hook! "Stop" input headers)
      (is (= "queued" (:delivery (agy/deliver! request))))
      (is (= "send-message" (nth (first @called) 1)))
      (is (= "synthetic-secret" (get-in @called [1 :env "ANTIGRAVITY_CSRF_TOKEN"])))
      (is (empty? @agy/inboxes))
      (with-redefs [subprocess/run (fn [& _] {:exit 1})]
        (is (thrown? clojure.lang.ExceptionInfo (agy/deliver! request)))))))

(deftest agy-wrapped-mcp-send-is-attributed-and-single-use
  (let [payload (-> (adapter/normalize-event-payload
                     "PreToolUse"
                     {:conversationId "interactive" :cwd "/correct" :workspacePaths ["/other"]
                      :toolCall {:id "agy-tool-call" :name "call_mcp_tool"
                                 :args {:ServerName "cch" :ToolName "send_message"
                                        :Arguments {:target "codex:target" :message "Test"}}}})
                    (assoc :cch/agent "agy"))
        result #_{:clj-kondo/ignore [:unresolved-var]} (source/handler-fn payload)
        overwrite (:overwrite (json/parse-string (adapter/->hook-response "PreToolUse" result) true))
        sent (atom nil)]
    (is (= "/correct" (:cwd payload)))
    (is (= "cch" (:ServerName overwrite)))
    (with-redefs [mcp/caller-agent (constantly "agy")
                  control/send-message! #(do (reset! sent %) {:status "submitted"})]
      (mcp/send-message (:Arguments overwrite))
      (is (= "agy:interactive" (:source @sent)))
      (is (thrown? clojure.lang.ExceptionInfo (mcp/send-message (:Arguments overwrite)))))))

(deftest mcp-install-preserves-boswell-and-protects-credentials
  (let [dir (str (fs/create-temp-dir {:prefix "agy-mcp-"}))
        path (str dir "/mcp_config.json")]
    (try
      (spit path "{\"mcpServers\":{\"boswell\":{\"command\":\"keep\"}}}")
      (adapter/install-mcp! {:config-path path :url "http://localhost:8888/mcp" :token "secret"})
      (is (= "keep" (get-in (json/parse-string (slurp path) true) [:mcpServers :boswell :command])))
      (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions path))))
      (adapter/uninstall-mcp! :config-path path)
      (is (= {:mcpServers {:boswell {:command "keep"}}} (json/parse-string (slurp path) true)))
      (finally (fs/delete-tree dir)))))

(deftest idle-without-bootstrap-waits-for-next-turn
  (with-redefs [agy/interactive-process? (constantly true)]
    (agy/hook! "Stop" input {"x-cch-pid" "123"})
    (let [result (agy/deliver! request)]
      (is (= "waiting-for-turn" (:delivery result)))
      (is (= "queued" (:status result))))
    (is (.contains (:context (agy/hook! "PreInvocation" input headers)) "Test message"))
    (is (nil? (agy/hook! "PreInvocation" input headers)))))

(deftest lifecycle-hooks-preserve-bootstrap-credentials-only-for-the-same-process
  (with-redefs [agy/interactive-process? (constantly true)]
    (agy/hook! "SessionStart" input {"x-cch-pid" "123"})
    (bootstrap!)
    (agy/hook! "Stop" input {"x-cch-pid" "123"})
    (is (= "synthetic-secret" (:csrf_token (store/agy-session "agy:interactive"))))
    (agy/hook! "SessionStart" input {"x-cch-pid" "124"})
    (is (nil? (:csrf_token (store/agy-session "agy:interactive"))))))

(deftest hook-inbox-expires-bodies-and-rejects-unbounded-backlog
  (with-redefs [agy/interactive-process? (constantly true)]
    (agy/hook! "PreInvocation" input headers)
    (reset! agy/inboxes {"agy:interactive" [{:text "expired" :at 0}]})
    (is (nil? (agy/hook! "PreInvocation" input headers)))
    (reset! agy/inboxes {"agy:interactive"
                         (vec (repeat 256 {:text "pending" :at (System/currentTimeMillis)}))})
    (is (thrown? clojure.lang.ExceptionInfo (agy/deliver! request)))))

(deftest startup-instructs-only-interactive-sessions-and-grants-one-command
  (with-redefs [agy/interactive-process? (constantly true)]
    (let [result (agy/hook! "SessionStart" input headers)
          response (json/parse-string (adapter/->hook-response "SessionStart" result) true)]
      (is (.contains (get-in response [:injectSteps 0 :systemMessage :systemMessage])
                     "BypassSandbox=false"))))
  (with-redefs [agy/interactive-process? (constantly false)]
    (is (nil? (agy/hook! "SessionStart" input headers))))
  (let [dir (str (fs/create-temp-dir {:prefix "agy-grant-"}))
        path (str dir "/settings.json")]
    (try
      (spit path "{\"permissions\":{\"allow\":[\"command(ls)\"]}}")
      (dotimes [_ 2] (adapter/install-registration-permission! :config-path path))
      (is (= (into ["command(ls)"] (adapter/registration-permissions))
             (get-in (json/parse-string (slurp path) true) [:permissions :allow])))
      (adapter/uninstall-registration-permission! :config-path path)
      (is (= ["command(ls)"]
             (get-in (json/parse-string (slurp path) true) [:permissions :allow])))
      (finally (fs/delete-tree dir)))))


(deftest bootstrap-cannot-request-a-sandbox-bypass
  (with-redefs [agy/interactive-process? (constantly true)]
    (is (= :deny (:decision
                   (agy/hook! "PreToolUse"
                              (assoc input :tool_name "run_command"
                                           :tool_input {:CommandLine "cch-agy-register" :BypassSandbox true})
                              headers))))))
