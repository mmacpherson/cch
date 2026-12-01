(ns cch.control.contracts-test
  (:require [cch.control.broker :as broker]
            [cch.control.broker-http :as broker-http]
            [cch.control.contracts :as contracts]
            [cch.control.envelope :as envelope]
            [cch.control.mcp :as mcp]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- ex-type [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defn- assert-sanitized-error! [f expected-type secret]
  (let [err (try (f) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (some? err) "expected validation to reject input")
    (is (= expected-type (:type (ex-data err))))
    (is (not (str/includes? (str err) secret))
        "rejected value must never leak into exception text")
    (is (not (str/includes? (pr-str (ex-data err)) secret))
        "rejected value must never leak into ex-data")))

(deftest mcp-argument-contracts-reject-unknown-fields-and-bad-types
  (let [secret "sk-ant-synthetic-secret-value"]
    (testing "list_sessions rejects unexpected fields while stripping runtime"
      (with-redefs [cch.control.core/list-sessions (constantly {:sessions [] :errors []})]
        (is (some? (mcp/list-sessions nil)))
        (is (some? (mcp/list-sessions {:runtime {:internal true}}))))
      (assert-sanitized-error!
        #(mcp/list-sessions {:credentials secret})
        :unsupported-control-input secret))

    (testing "get_session accepts session_id/session-id and rejects unknown fields or non-strings"
      (with-redefs [cch.control.core/get-session (fn [id] {:id id})]
        (is (some? (mcp/get-session {:session_id "claude:abc"})))
        (is (some? (mcp/get-session {:session-id "claude:abc" :runtime {}}))))
      (assert-sanitized-error!
        #(mcp/get-session {:session_id "claude:abc" :token secret})
        :unsupported-control-input secret)
      (assert-sanitized-error!
        #(mcp/get-session {:session_id 12345})
        :unsupported-control-input "12345"))

    (testing "send_message rejects non-string fields without echoing values"
      (with-redefs [mcp/caller-agent (constantly "claude")]
        (assert-sanitized-error!
          #(mcp/send-message {:target "codex:1" :message {:nested secret}})
          :unsupported-control-input secret)
        (assert-sanitized-error!
          #(mcp/send-message {:target "codex:1" :message "hi" :transcript secret})
          :unsupported-control-input secret)))

    (testing "set_session_alias rejects non-string alias and unknown fields"
      (with-redefs [mcp/caller-agent (constantly "claude")]
        (assert-sanitized-error!
          #(mcp/set-session-alias {:alias 42})
          :unsupported-control-input "42")
        (assert-sanitized-error!
          #(mcp/set-session-alias {:alias "ok" :cwd secret})
          :unsupported-control-input secret)))))

(deftest auth-claim-and-runner-token-contracts
  (let [secret "super-secret-value"]
    (testing "access claims accept valid closed map and reject extra/malformed fields"
      (let [valid {:subject "sub-1" :email "user@example.com"
                   :issued-at 1000 :expires-at 2000}]
        (is (= valid (contracts/validate-access-claims! valid))))
      (assert-sanitized-error!
        #(contracts/validate-access-claims!
           {:subject "sub-1" :email "user@example.com"
            :issued-at 1000 :expires-at 2000 :raw-token secret})
        :invalid-access-token secret)
      (assert-sanitized-error!
        #(contracts/validate-access-claims!
           {:subject "   " :email "user@example.com"
            :issued-at 1000 :expires-at 2000})
        :invalid-access-token "   "))

    (testing "runner-tokens-from-env rejects empty/blank token entries without leaking values"
      (assert-sanitized-error!
        #(broker-http/runner-tokens-from-env
           {"CCH_CONTROL_RUNNER_TOKENS" (json/generate-string {"r1" "" "r2" secret})})
        :invalid-broker-config secret))))

(deftest broker-http-rejects-smuggled-fields-at-every-endpoint
  (let [b (broker/new-broker {"runner-a" "tok-a"})
        h (broker-http/handler b)
        secret "private-credential-leak-test"
        post (fn [uri body]
               (h {:request-method :post
                   :uri uri
                   :headers {"authorization" "Bearer tok-a"
                             "x-cch-runner-id" "runner-a"}
                   :body (java.io.StringReader. (json/generate-string body))}))]
    (doseq [[uri payload]
            [["/v1/runners/register" {:sessions [] :provider-token secret}]
             ["/v1/sessions/alias" {:route-id "claude:1" :alias "pair" :cwd secret}]
             ["/v1/messages" {:source "operator" :target "claude:1" :message "hi"
                              :message-id "m1" :credentials secret}]
             ["/v1/runners/poll" {:limit 10 :prompt secret}]
             ["/v1/messages/ack" {:message-id "m1" :status "delivered" :transcript secret}]
             ["/v1/messages/status" {:message-id "m1" :extra secret}]
             ["/v1/usage-observations" {:observations [] :cwd secret}]
             ["/v1/usage-observations/read" {:after-cursor 0 :limit 10 :token secret}]
             ["/v1/activity-observations" {:observations [] :prompt secret}]]]
      (let [resp (post uri payload)]
        (is (= 400 (:status resp)) (str uri " must reject smuggled field"))
        (is (= "invalid-request" (:type (json/parse-string (:body resp) true))))
        (is (not (str/includes? (:body resp) secret))
            (str uri " error body must not echo rejected value"))))))

(deftest registration-delivery-and-agy-handoff-contracts
  (let [secret "secret-leak-check"]
    (testing "sanitized session contract rejects private fields"
      (is (= {:id "claude:1" :agent "claude" :status "idle" :available true}
             (broker/sanitize-session
               {:id "claude:1" :agent "claude" :status "idle" :available true
                :cwd "/private/path" :token secret})))
      (assert-sanitized-error!
        #(contracts/validate-sanitized-session!
           {:id "claude:1" :agent "claude" :status "idle" :available true
            :cwd secret})
        :invalid-session secret))

    (testing "enqueue, ack, and delivery envelope contracts enforce boundaries"
      (is (= :command-mode-not-allowed
             (ex-type #(contracts/validate-enqueue-envelope!
                         {:source "claude:1" :target "codex:2"
                          :message-id "m1" :message "/reset"}))))
      (is (= :invalid-message
             (ex-type #(contracts/validate-enqueue-envelope!
                         {:source "claude:1" :target "codex:2"
                          :message-id "m1" :message "hi" :seq 0}))))
      (is (= :invalid-ack
             (ex-type #(contracts/validate-ack-status! "unknown"))))
      (is (= "[cch message from claude:1; id m1; seq 2]\nhello"
             (envelope/render {:source "claude:1" :message-id "m1"
                               :seq 2 :message "hello"})))
      (assert-sanitized-error!
        #(envelope/render {:source "bad\nctrl" :message-id "m1" :message secret})
        :invalid-message secret))

    (testing "AGY handoff contract is closed and rejects smuggled fields"
      (is (true? (contracts/valid-agy-handoff?
                   {:conversationId "conv-123"
                    :lsAddress "127.0.0.1:41234"
                    :csrfToken "tok_abc-123"})))
      (is (false? (contracts/valid-agy-handoff?
                    {:conversationId "conv-123"
                     :lsAddress "127.0.0.1:41234"
                     :csrfToken "tok_abc-123"
                     :extra "smuggled"})))
      (is (false? (contracts/valid-agy-handoff?
                    {:conversationId "conv-123"
                     :lsAddress "evil.example:41234"
                     :csrfToken "tok_abc-123"}))))))
