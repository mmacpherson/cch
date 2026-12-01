(ns cch.event-payload-test
  (:require [clojure.test :refer [deftest is]]
            [cch.event-payload :as payload]
            [cch.activity-trace :as trace]
            [cheshire.core :as json]))

(deftest storage-settings
  (is (= 65536 (payload/settings nil)))
  (doseq [v [0 -1 "large" 0.5 1000]]
    (is (= 65536 (payload/settings {:log {:max-payload-bytes v}}))))
  (is (= 131072 (payload/settings {:log {:max-payload-bytes 131072}}))))

(deftest small-events-are-byte-for-byte-unchanged
  (doseq [extra [nil "" "not JSON" "{ \"session_id\": \"s\", \"prompt\": \"hi\" }"]]
    (is (= extra (payload/cap-extra extra)))))

(deftest bounds-adversarial-structures
  (doseq [body [(vec (repeat 10000 "medium-length diagnostic string"))
                (into {} (map #(vector (str "field-" %) "medium-length diagnostic string") (range 10000)))
                (apply str (repeat 100000 "😀é\\\"\n"))]]
    (let [input {:session_id "session-1" :hook_event_name "PostToolUse"
                 :tool_name "Bash" :tool_use_id "tool-1" :turn_id "turn-1"
                 :cwd "/repo" :tool_response body}
          original (json/generate-string input)
          extra (payload/cap-extra original)
          stored (json/parse-string extra true)]
      (is (<= (payload/encoded-bytes extra) payload/max-payload-bytes))
      (is (= (select-keys input [:session_id :hook_event_name :tool_name :tool_use_id :turn_id :cwd])
             (select-keys stored [:session_id :hook_event_name :tool_name :tool_use_id :turn_id :cwd])))
      (is (= (payload/encoded-bytes original)
             (get-in stored [:cch_payload_truncation :original_bytes])))
      (is (re-find #"cch truncated" extra)))))

(deftest byte-limit-includes-syntax-and-markers
  (doseq [body [(apply str (repeat 10000 "😀"))
                (vec (repeat 10000 "é"))
                (into {} (map #(vector (str %) (apply str (repeat 100 "é"))) (range 100)))]]
    (let [extra (payload/cap-extra (json/generate-string {:prompt body}) 1024)]
      (is (<= (payload/encoded-bytes extra) 1024))
      (is (= 1024 (get-in (json/parse-string extra true) [:cch_payload_truncation :limit_bytes])))
      (is (not (.contains extra "�"))))))

(deftest malformed-and-non-object-diagnostics-still-get-capped
  (doseq [extra [(apply str (repeat 100000 "x"))
                (json/generate-string (vec (repeat 100000 "x")))]]
    (let [out (payload/cap-extra extra)]
      (is (<= (payload/encoded-bytes out) payload/max-payload-bytes))
      (is (:cch_payload_truncation (json/parse-string out true))))))

(deftest many-top-level-fields-and-expensive-keys
  (doseq [input [(assoc (into {} (map #(vector (str "field-" %) "small") (range 10000)))
                        "session_id" "synthetic")
                {"session_id" "synthetic" (apply str (repeat 70000 "k")) "value"}
                {"session_id" "synthetic" "items" (vec (repeat 100000 nil))}]]
    (let [extra (payload/cap-extra (json/generate-string input))]
      (is (<= (payload/encoded-bytes extra) payload/max-payload-bytes))
      (is (= "synthetic" (get (json/parse-string extra) "session_id")))
      (is (= extra (payload/cap-extra extra))))))

(deftest nested-outcomes-survive-output-truncation
  (doseq [flags [{:exit_code 1 :is_error true}
                 {:exit_code 1 :is_error false}
                 {:exit_code 0 :isError true}]]
    (let [input {:hook_event_name "PostToolUse" :session_id "synthetic-session"
                 :tool_name "Bash" :tool_use_id "synthetic-tool"
                 ;; Preserve the adversarial order through JSON parsing.
                 :tool_response (into (array-map :stdout (apply str (repeat 70000 "x"))) flags)}
          original (json/generate-string input)
          capped (payload/cap-extra original)
          slim-original (trace/slim-payload original)
          slim-capped (trace/slim-payload capped)
          row {:timestamp "2026-01-01T00:00:00" :hook_name "event-log"
               :event_type "PostToolUse" :session_id "synthetic-session"
               :tool_name "Bash"}
          outcomes (fn [extra]
                     (mapv :outcome (mapcat :steps (trace/turns [(assoc row :extra extra)]))))]
      (is (= flags (:tool_response slim-capped)))
      (is (= slim-original slim-capped))
      (is (= [:failed] (outcomes original) (outcomes capped)))
      (is (<= (payload/encoded-bytes capped) payload/max-payload-bytes))
      (is (= capped (payload/cap-extra capped))))))

(deftest metadata-priority-applies-through-nested-maps-and-arrays
  (let [nested (array-map :stdout (apply str (repeat 70000 "😀"))
                          :tool_use_id "synthetic-tool" :exit_code 1 :isError true)
        original (json/generate-string {:items [{:response nested}]})
        capped (payload/cap-extra original 1024)
        stored (json/parse-string capped true)]
    (is (= {:tool_use_id "synthetic-tool" :exit_code 1 :isError true}
           (select-keys (get-in stored [:items 0 :response]) [:tool_use_id :exit_code :isError])))
    (is (<= (payload/encoded-bytes capped) 1024))
    (is (= capped (payload/cap-extra capped 1024)))
    (is (not (.contains capped "�")))))

(deftest response-outcome-precedes-large-root-diagnostics
  (let [large (apply str (repeat 70000 "x"))
        ;; array-map retains this explicit insertion order even beyond the
        ;; small-map threshold, unlike building through repeated assoc.
        input (apply array-map
                     (concat (mapcat #(vector (str "diagnostic-" %) large) (range 12))
                             ["session_id" "synthetic-session"
                              "hook_event_name" "PostToolUse"
                              "tool_name" "Bash" "tool_use_id" "synthetic-tool"
                              "tool_response" (array-map "stdout" large "exit_code" 1 "is_error" true)]))
        original (json/generate-string input)
        capped (payload/cap-extra original)
        stored (json/parse-string capped true)
        row {:timestamp "2026-01-01T00:00:00" :hook_name "event-log"
             :event_type "PostToolUse" :session_id "synthetic-session" :tool_name "Bash"}
        outcomes (fn [extra]
                   (mapv :outcome (mapcat :steps (trace/turns [(assoc row :extra extra)]))))]
    (is (= {:exit_code 1 :is_error true} (:tool_response (trace/slim-payload capped))))
    (is (= [:failed] (outcomes original) (outcomes capped)))
    (is (= "synthetic-session" (:session_id stored)))
    (is (= "synthetic-tool" (:tool_use_id stored)))
    (is (<= (payload/encoded-bytes capped) payload/max-payload-bytes))
    (is (= capped (payload/cap-extra capped)))))
