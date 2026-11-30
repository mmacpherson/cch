(ns cch.control.agy-test
  (:require [babashka.fs :as fs]
            [cch.agents.agy :as adapter]
            [cch.control.agy :as agy]
            [cch.control.core :as control]
            [cch.control.mcp :as mcp]
            [cch.control.store :as store]
            [cch.subprocess :as subprocess]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
            [hooks.control-source :as source]))

(use-fixtures :each
  (fn [f]
    (let [dir (str (fs/create-temp-dir {:prefix "cch-agy-"}))]
      (try
        (reset! agy/inboxes {})
        (with-redefs [store/db-path (constantly (str dir "/control.db"))]
          (f))
        (finally (reset! agy/inboxes {}) (fs/delete-tree dir))))))

(def headers {"x-cch-pid" "123" "x-cch-ls-address" "localhost:1234"
              "x-cch-csrf-token" "synthetic-secret"})
(def input {:session_id "interactive" :cwd "/tmp"})
(def request {:route-id "agy:interactive" :source "codex:sender"
              :message-id "m1" :seq 2 :in-reply-to "earlier" :message "Test message"})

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
    (agy/hook! "RegisterAgy" input headers)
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
                     "cch-agy-register"))))
  (with-redefs [agy/interactive-process? (constantly false)]
    (is (nil? (agy/hook! "SessionStart" input headers))))
  (let [dir (str (fs/create-temp-dir {:prefix "agy-grant-"}))
        path (str dir "/settings.json")]
    (try
      (spit path "{\"permissions\":{\"allow\":[\"command(ls)\"]}}")
      (dotimes [_ 2] (adapter/install-registration-permission! :config-path path))
      (is (= ["command(ls)" adapter/registration-permission]
             (get-in (json/parse-string (slurp path) true) [:permissions :allow])))
      (adapter/uninstall-registration-permission! :config-path path)
      (is (= ["command(ls)"]
             (get-in (json/parse-string (slurp path) true) [:permissions :allow])))
      (finally (fs/delete-tree dir)))))

(deftest bootstrap-refuses-to-send-credentials-away-from-loopback
  (let [result (subprocess/run
                 ["sh" (str (io/file (io/resource "cch-agy-register")))]
                 {:timeout-ms 1000
                  :env {"ANTIGRAVITY_CONVERSATION_ID" "test-session"
                        "ANTIGRAVITY_LS_ADDRESS" "127.0.0.1:9999"
                        "ANTIGRAVITY_CSRF_TOKEN" "private-test-token"
                        "CCH_MCP_URL" "https://example.invalid/mcp"}})]
    (is (= 1 (:exit result)))
    (is (.contains (:err result) "loopback"))
    (is (not (.contains (str (:out result) (:err result)) "private-test-token")))))
