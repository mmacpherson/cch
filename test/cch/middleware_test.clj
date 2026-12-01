(ns cch.middleware-test
  (:require [clojure.test :refer [deftest is testing]]
            [cch.middleware :as mw]
            [cch.core :as core]
            [cch.log]
            [cheshire.core :as json]
            [cch.events :as events]
            [clojure.string]))

(deftest test-wrap-timing
  (let [handler  (fn [_] {:decision :allow :reason "ok"})
        wrapped  (mw/wrap-timing handler)
        result   (wrapped {:tool_name "Edit"})]
    (is (= :allow (:decision result)))
    (is (number? (:cch/elapsed-ms (meta result))))
    (is (< (:cch/elapsed-ms (meta result)) 100))))

(deftest test-wrap-timing-nil-result
  (testing "timing wraps nil result in empty map with elapsed-ms metadata"
    (let [handler (fn [_] nil)
          wrapped (mw/wrap-timing handler)
          result  (wrapped {})]
      (is (= {} result))
      (is (number? (:cch/elapsed-ms (meta result)))))))

(deftest test-wrap-error-handler
  (testing "catches exceptions and returns deny"
    (let [handler (fn [_] (throw (ex-info "boom" {})))
          wrapped (mw/wrap-error-handler handler)
          result  (wrapped {})]
      (is (= :deny (:decision result)))
      (is (re-find #"boom" (:reason result))))))

(deftest test-wrap-error-handler-passthrough
  (testing "passes through normal results"
    (let [handler (fn [_] {:decision :ask :reason "hmm"})
          wrapped (mw/wrap-error-handler handler)
          result  (wrapped {})]
      (is (= :ask (:decision result))))))

(deftest test-compose-middleware
  (testing "middleware composes in correct order"
    (let [handler  (fn [_] {:decision :allow :reason "ok"})
          composed (core/compose-middleware handler mw/default-middleware)
          result   (composed {:tool_name "Edit"})]
      (is (= :allow (:decision result)))
      (is (number? (:cch/elapsed-ms (meta result)))))))

(deftest test-wrap-logging-non-blocking
  (testing "wrap-logging adds < 30ms p95 to the hot path on the per-call
            fallback path (no writer running). Regression guard: if this
            fails, the INSERT is no longer fire-and-forget — check
            ProcessBuilder.start behavior and that :out/:err are :discard."
    (let [handler (fn [_] {:decision :allow :reason "ok"})
          wrapped (mw/wrap-logging handler)
          input   {:hook_event_name "PreToolUse"
                   :tool_name       "Edit"
                   :tool_input      {:file_path "/tmp/t"}
                   :session_id      "test"
                   :cch/hook-name   "regression"}
          _ (dotimes [_ 5] (wrapped input))
          samples (vec (repeatedly 20
                         #(let [start (System/nanoTime)]
                            (wrapped input)
                            (/ (- (System/nanoTime) start) 1e6))))
          sorted  (vec (sort samples))
          p95     (nth sorted 18)]
      (is (< p95 30.0)
          (format "wrap-logging p95 = %.2fms (samples: %s)"
                  p95 (vec (map #(format "%.1f" %) sorted)))))))

(deftest test-wrap-logging-with-writer-is-fast
  (testing "with the background writer running, wrap-logging adds <2ms p95
            (queue offer + memory work — no per-call fork+exec)."
    (cch.log/start-writer!)
    (try
      (let [handler (fn [_] {:decision :allow :reason "ok"})
            wrapped (mw/wrap-logging handler)
            input   {:hook_event_name "PreToolUse"
                     :tool_name       "Edit"
                     :tool_input      {:file_path "/tmp/t"}
                     :session_id      "test"
                     :cch/hook-name   "regression-queued"}
            _ (dotimes [_ 10] (wrapped input))
            samples (vec (repeatedly 50
                           #(let [start (System/nanoTime)]
                              (wrapped input)
                              (/ (- (System/nanoTime) start) 1e6))))
            sorted  (vec (sort samples))
            p95     (nth sorted (int (* (count sorted) 0.95)))]
        (is (< p95 2.0)
            (format "queued wrap-logging p95 = %.3fms (samples: %s)"
                    p95 (vec (map #(format "%.2f" %) (take 10 sorted))))))
      (finally
        (cch.log/stop-writer!)))))

;; --- payload pruning ---

(deftest truncate-long-strings-respects-limit
  (testing "short strings pass through untouched"
    (is (= {:a "short"} (mw/truncate-long-strings {:a "short"} 10))))
  (testing "long strings keep their head and say what was dropped"
    (let [out (:a (mw/truncate-long-strings {:a (apply str (repeat 30 "x"))} 10))]
      (is (clojure.string/starts-with? out "xxxxxxxxxx"))
      (is (clojure.string/includes? out "truncated 20 chars"))))
  (testing "walks nested maps and vectors, since tool responses vary in shape"
    (let [long-s (apply str (repeat 30 "y"))
          out    (mw/truncate-long-strings
                   {:file {:content long-s} :items [{:base64 long-s}]} 10)]
      (is (clojure.string/includes? (get-in out [:file :content]) "truncated"))
      (is (clojure.string/includes? (get-in out [:items 0 :base64]) "truncated"))))
  (testing "non-strings are left alone"
    (is (= {:n 42 :b true :nil nil}
           (mw/truncate-long-strings {:n 42 :b true :nil nil} 1)))))

(deftest prune-payload-scope
  (let [big  (apply str (repeat (* 2 mw/max-response-chars) "z"))
        base {:tool_input {:file_path "/tmp/x"} :session_id "s"}]
    (testing "tool_response is pruned"
      (is (clojure.string/includes?
            (:tool_response (mw/prune-payload (assoc base :tool_name "Edit"
                                                          :tool_response big)))
            "truncated")))
    (testing "Bash is exempt — command output is the only record of it"
      (is (= big (:tool_response (mw/prune-payload (assoc base :tool_name "Bash"
                                                               :tool_response big))))))
    (testing "everything outside tool_response is untouched"
      (let [out (mw/prune-payload (assoc base :tool_name "Edit"
                                              :tool_response big
                                              :prompt big))]
        (is (= big (:prompt out)))
        (is (= {:file_path "/tmp/x"} (:tool_input out)))))
    (testing "a payload with no tool_response is returned unchanged"
      (is (= base (mw/prune-payload base))))))

(deftest duplicate-prompts-only-change-the-diagnostic-copy
  (let [prompt (apply str (repeat 100000 "synthetic prompt "))
        input {:hook_event_name "UserPromptSubmit" :session_id "synthetic"
               :cch/hook-name "context-governor" :prompt prompt}
        seen (atom nil)
        stored (atom nil)
        published (atom nil)
        decision {:decision :deny :reason "synthetic decision"}]
    (with-redefs [cch.log/log-event! #(reset! stored %)
                  events/publish! #(reset! published %)]
      (is (= decision ((mw/wrap-logging #(do (reset! seen %) decision)) input))))
    (is (= input @seen) "policy execution receives the raw, complete input")
    (is (= prompt (:prompt input)))
    (let [diagnostic (json/parse-string (:extra @stored) true)]
      (is (clojure.string/starts-with? (:prompt diagnostic) (subs prompt 0 512)))
      (is (clojure.string/includes? (:prompt diagnostic) "cch truncated"))
      (is (= (count prompt) (get-in diagnostic [:cch_prompt_preview :original_chars])))
      (is (< (count (:prompt diagnostic)) 600)
          "a useful preview survives even without an observer row"))
    (is (= (:extra @stored) (:extra @published)))
    (is (= :deny (:decision @stored)))
    (is (= prompt (:prompt (mw/diagnostic-payload (assoc input :cch/hook-name "event-log")))))
    (is (= prompt (:prompt (mw/diagnostic-payload (dissoc input :cch/hook-name)))))
    (is (= prompt (:prompt (mw/diagnostic-payload (assoc input :hook_event_name "Stop")))))))

(deftest short-prompts-stay-available-in-policy-diagnostics
  (let [input {:hook_event_name "UserPromptSubmit" :cch/hook-name "policy"
               :prompt "synthetic short prompt"}]
    (is (= (:prompt input) (:prompt (mw/diagnostic-payload input))))
    (is (not (contains? (mw/diagnostic-payload input) :cch_prompt_preview)))))

(deftest prompt-preview-keeps-supplementary-characters-whole
  (doseq [ascii-count [510 511]]
    (let [ascii (apply str (repeat ascii-count "a"))
          prompt (str ascii "😀tail")
          input {:hook_event_name "UserPromptSubmit" :cch/hook-name "policy"
                 :prompt prompt}
          preview (:prompt (mw/diagnostic-payload input))
          head (if (= 510 ascii-count) (str ascii "😀") ascii)
          expected (str head "…[cch truncated " (- (count prompt) (count head)) " chars]")
          ;; UTF-8 encoding replaces an isolated surrogate. Verify the
          ;; diagnostic survives its real persistence encoding unchanged.
          roundtrip (String. (.getBytes (json/generate-string {:prompt preview})
                                         java.nio.charset.StandardCharsets/UTF_8)
                             java.nio.charset.StandardCharsets/UTF_8)]
      (is (= expected preview))
      (is (= preview (:prompt (json/parse-string roundtrip true))))
      (is (= prompt (:prompt input))))))

(deftest diagnostic-failure-preserves-policy
  (doseq [decision [:deny :ask]
          failure [:encode :store :publish]]
    (let [result {:decision decision :reason "policy"}
          handler (mw/wrap-logging (constantly result))]
      (with-redefs [json/generate-string (if (= failure :encode)
                                          (fn [_] (throw (ex-info "private" {})))
                                          json/generate-string)
                    cch.log/log-event! (if (= failure :store)
                                         (fn [_] (throw (ex-info "private" {})))
                                         (constantly nil))
                    events/publish! (fn [_] (when (= failure :publish)
                                             (throw (ex-info "private" {}))))]
        (is (= result (handler {:tool_name "Edit"})))))))
