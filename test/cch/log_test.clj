(ns cch.log-test
  (:require [clojure.test :refer [deftest is testing]]
            [cch.db :as db]
            [cch.log :as log]
            [cch.stats :as stats]
            [cch.event-payload :as payload]
            [honey.sql :as sql]
            [cheshire.core :as json]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.set]
            [clojure.string]
            [next.jdbc]
            [next.jdbc.result-set]))

(deftest test-ensure-db
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-test-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (testing "creates database and schema"
        (log/ensure-db! db-path)
        (is (fs/exists? db-path))
        ;; Verify tables exist
        (let [result (p/sh ["sqlite3" db-path ".tables"])]
          (is (re-find #"events" (:out result)))
          (is (re-find #"usage_observations" (:out result)))
          (is (re-find #"usage_sync_state" (:out result)))
          (is (re-find #"usage_backfill_state" (:out result)))))

      (testing "idempotent — second call doesn't error"
        (log/ensure-db! db-path))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest test-log-and-query
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-test-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (log/ensure-db! db-path)

      (testing "can insert and query events"
        ;; Insert directly via sqlite3 to avoid fire-and-forget timing
        (p/sh ["sqlite3" db-path
               "INSERT INTO events (session_id, hook_name, event_type, tool_name, file_path, cwd, decision, reason) VALUES ('sess1', 'scope-lock', 'PreToolUse', 'Edit', '/repo/foo.py', '/repo', 'allow', 'in scope');"])
        (p/sh ["sqlite3" db-path
               "INSERT INTO events (session_id, hook_name, event_type, tool_name, file_path, cwd, decision, reason) VALUES ('sess1', 'scope-lock', 'PreToolUse', 'Write', '/etc/passwd', '/repo', 'ask', 'outside worktree');"])

        (let [result (p/sh ["sqlite3" "-json" db-path
                            "SELECT * FROM events ORDER BY id;"])
              events (json/parse-string (:out result) true)]
          (is (= 2 (count events)))
          (is (= "allow" (:decision (first events))))
          (is (= "ask" (:decision (second events))))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest test-nil-fields-become-sql-null
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-null-test-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (log/ensure-db! db-path)

      (testing "nil values are stored as SQL NULL, not string 'null'"
        ;; Insert with nil session_id and tool_name via sql-value
        (p/sh ["sqlite3" db-path
               "INSERT INTO events (session_id, hook_name, event_type, tool_name, file_path, cwd, decision, reason) VALUES (NULL, 'scope-lock', 'PreToolUse', NULL, '/repo/foo.py', '/repo', 'allow', NULL);"])

        (let [result (p/sh ["sqlite3" "-json" db-path
                            "SELECT session_id, tool_name, reason FROM events LIMIT 1;"])
              event  (first (json/parse-string (:out result) true))]
          ;; JSON null, not the string "null"
          (is (nil? (:session_id event)))
          (is (nil? (:tool_name event)))
          (is (nil? (:reason event)))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest agent-column-exists-after-ensure-db
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-agent-test-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (log/ensure-db! db-path)
      (let [out (p/sh ["sqlite3" db-path "PRAGMA table_info(events);"])]
        (is (re-find #"agent" (:out out)) "events table has agent column"))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest migration-adds-agent-to-pre-existing-events-table
  (testing "DBs created before the agent column was introduced get migrated"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-migrate-test-"}))
          db-path (str tmp-dir "/test.db")]
      (try
        ;; Build the pre-migration events table by hand, with one row.
        (p/sh ["sqlite3" db-path
               (str "CREATE TABLE events (id INTEGER PRIMARY KEY AUTOINCREMENT, "
                    "timestamp TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now')), "
                    "session_id TEXT, hook_name TEXT NOT NULL, event_type TEXT NOT NULL, "
                    "tool_name TEXT, file_path TEXT, cwd TEXT, decision TEXT, reason TEXT, "
                    "elapsed_ms REAL, extra TEXT); "
                    "INSERT INTO events (hook_name, event_type) VALUES ('legacy', 'PreToolUse');")])
        ;; Now run ensure-db! — should migrate the column in, keeping legacy row intact.
        (log/ensure-db! db-path)
        (let [out (p/sh ["sqlite3" "-json" db-path
                         "SELECT agent FROM events WHERE hook_name='legacy';"])
              rows (json/parse-string (:out out) true)]
          (is (= 1 (count rows)))
          (is (= "claude-code" (:agent (first rows)))
              "pre-existing row defaults to claude-code"))
        (finally
          (fs/delete-tree tmp-dir))))))

(deftest agent-column-accepts-distinct-values
  (testing "agent column round-trips claude-code, codex, gemini values"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-agent-roundtrip-"}))
          db-path (str tmp-dir "/test.db")]
      (try
        (log/ensure-db! db-path)
        (p/sh ["sqlite3" db-path
               (str "INSERT INTO events (hook_name, event_type) VALUES ('default-agent', 'X');"
                    "INSERT INTO events (hook_name, event_type, agent) VALUES ('explicit-codex', 'X', 'codex');"
                    "INSERT INTO events (hook_name, event_type, agent) VALUES ('explicit-gemini', 'X', 'gemini');")])
        (let [out (p/sh ["sqlite3" "-json" db-path
                         "SELECT hook_name, agent FROM events ORDER BY id;"])
              rows (json/parse-string (:out out) true)]
          (is (= ["claude-code" "codex" "gemini"] (mapv :agent rows))
              "rows without explicit agent default to claude-code; explicit agents preserved"))
        (finally
          (fs/delete-tree tmp-dir))))))

(deftest query-events-filters-by-agent
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-agent-query-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (p/sh ["sqlite3" db-path
               (str "INSERT INTO events (hook_name, event_type) VALUES ('h1', 'X');"
                    "INSERT INTO events (hook_name, event_type, agent) VALUES ('h2', 'X', 'codex');"
                    "INSERT INTO events (hook_name, event_type, agent) VALUES ('h3', 'X', 'codex');")])
        (let [claude (log/query-events :agent "claude-code")
              codex  (log/query-events :agent "codex")]
          (is (= 1 (count claude)))
          (is (= 2 (count codex)))
          (is (every? #(= "codex" (:agent %)) codex))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest recent-sessions-uses-newest-distinct-event
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-recent-sessions-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (p/sh ["sqlite3" db-path
               (str "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd)"
                    " VALUES ('2026-01-01T00:00:01', 's1', 'h', 'X', '/repo-a');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd)"
                    " VALUES ('2026-01-01T00:00:02', 's2', 'h', 'X', '/repo-b');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd)"
                    " VALUES ('2026-01-01T00:00:03', 's1', 'h', 'X', '/repo-a/subdir');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd)"
                    " VALUES ('2026-01-01T00:00:04', NULL, 'h', 'X', '/repo-a');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd)"
                    " VALUES ('2026-01-01T00:00:05', 's3', 'h', 'X', '/repo-a');")])
        (testing "unfiltered results are distinct and newest-first"
          (is (= ["s3" "s1" "s2"]
                 (mapv :session_id (log/recent-sessions :limit 30)))))
        (testing "cwd-filtered results remain exact"
          (is (= ["s3" "s1"]
                 (mapv :session_id
                       (log/recent-sessions :limit 30
                                            :cwd-prefix "/repo-a"))))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest filtered-decision-counts-and-cwd-prefix-use-covering-indexes
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-dc-idx-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (p/sh ["sqlite3" db-path
               (str "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd, decision)"
                    " VALUES ('2026-01-01T00:00:01', 's1', 'event-log', 'PostToolUse', '/work/my_repo', NULL);"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd, decision)"
                    " VALUES ('2026-01-02T00:00:01', 's2', 'command-guard', 'PreToolUse', '/work/my_repo/sub', 'allow');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd, decision)"
                    " VALUES ('2026-01-02T00:00:02', 's2', 'command-guard', 'PreToolUse', '/work/my_repo/sub', 'deny');"
                    "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd, decision)"
                    " VALUES ('2026-01-02T00:00:03', 's3', 'event-log', 'PreToolUse', '/work/myXrepo', NULL);")])
        (testing "exact decision counts across all common filters"
          (is (= {:observe 2 "allow" 1 "deny" 1} (stats/decision-counts)))
          (is (= {:observe 2} (stats/decision-counts :hook "event-log")))
          (is (= {"allow" 1 "deny" 1} (stats/decision-counts :hook "command-guard")))
          (is (= {"allow" 1 "deny" 1 :observe 1} (stats/decision-counts :since "2026-01-02T00:00:00")))
          (is (= {:observe 1 "allow" 1 "deny" 1} (stats/decision-counts :cwd-prefix "/work/my_repo"))
              "underscore in cwd-prefix must be matched literally, not as a LIKE wildcard")
          (is (= {"allow" 1 "deny" 1 :observe 1} (stats/decision-counts :event "PreToolUse"))))
        (testing "filtered decision-counts and cwd recent-sessions use covering/prefix indexes"
          (let [plan (fn [q]
                       (apply str (map :detail (db/query (str "EXPLAIN QUERY PLAN " q)))))]
            (is (re-find #"COVERING INDEX idx_events_hook"
                         (plan "SELECT COUNT(*) AS n, decision FROM events WHERE hook_name = 'event-log' GROUP BY decision")))
            (is (re-find #"COVERING INDEX idx_events_timestamp"
                         (plan "SELECT COUNT(*) AS n, decision FROM events INDEXED BY idx_events_timestamp WHERE timestamp > '2026-01-02T00:00:00' GROUP BY decision")))
            (is (re-find #"COVERING INDEX idx_events_cwd"
                         (plan (first (sql/format {:select [[:%count.* :n] :decision]
                                                   :from [:events]
                                                   :where (db/cwd-prefix-clause "/work/my_repo")
                                                   :group-by [:decision]}
                                                  {:inline true})))))
            (is (re-find #"COVERING INDEX idx_events_event"
                         (plan "SELECT COUNT(*) AS n, decision FROM events WHERE event_type = 'PreToolUse' GROUP BY decision")))
            (is (re-find #"INDEX idx_events_cwd"
                         (plan (first (sql/format {:select [:session-id [[:max :timestamp] :timestamp]]
                                                   :from [:events]
                                                   :where [:and [:is-not :session-id nil]
                                                           (db/cwd-prefix-clause "/work/my_repo")]
                                                   :group-by [:session-id]
                                                   :order-by [[:timestamp :desc]]
                                                   :limit 30}
                                                  {:inline true})))))))
        (testing "since-only decision-counts emits INDEXED BY idx_events_timestamp"
          (let [captured (atom [])]
            (with-redefs [db/query (fn [q] (swap! captured conj (if (vector? q) (first q) q)) nil)]
              (stats/decision-counts :since "2026-01-02T00:00:00")
              (stats/decision-counts :since "2026-01-02T00:00:00" :hook "event-log"))
            (is (clojure.string/includes? (first @captured) "FROM events INDEXED BY idx_events_timestamp "))
            (is (not (clojure.string/includes? (second @captured) "INDEXED BY")))))
        (testing "cch.db surfaces SQLExceptions instead of swallowing them, and returns nil on missing DB"
          (is (thrown? java.sql.SQLException (db/query "SELECT * FROM nonexistent_table_xyz")))
          (is (thrown? java.sql.SQLException (db/reduce-query conj [] "SELECT * FROM nonexistent_table_xyz")))
          (is (= [{:n 4}] (db/query ["SELECT COUNT(*) AS n FROM events WHERE id > ?" 0])))
          (let [missing (str tmp-dir "/does-not-exist.db")]
            (with-redefs [db/db-path (constantly missing)]
              (is (nil? (db/query "SELECT 1")))
              (is (= :init (db/reduce-query conj :init "SELECT 1")))
              (is (not (fs/exists? missing)) "reading a missing DB must not create an empty file")))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest cwd-prefix-clause-handles-unicode-scalar-boundaries-and-wildcards
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-unicode-prefix-"}))
        db-path (str tmp-dir "/test.db")
        ds {:dbtype "sqlite" :dbname db-path}
        cp (fn [^long code] (String. (Character/toChars (int code))))
        u-d7ff   (str "/u/" (cp 0xD7FF))
        u-e000   (str "/u/" (cp 0xE000))
        u-ffff   (str "/u/" (cp 0xFFFF))
        u-10000  (str "/u/" (cp 0x10000))
        u-1ffff  (str "/u/" (cp 0x1FFFF))
        u-20000  (str "/u/" (cp 0x20000))
        u-10ffff (str "/u/" (cp 0x10FFFF))
        u-max    (cp 0x10FFFF)
        wild     "/w/100%_Mix"]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (doseq [[idx cwd]
                (map-indexed
                  vector
                  [u-d7ff (str u-d7ff "/child") u-e000
                   u-ffff (str u-ffff "/child") u-10000
                   u-1ffff (str u-1ffff "/child") u-20000
                   u-10ffff (str u-10ffff "/child") "/u0"
                   u-max (str u-max "/child")
                   wild (str wild "/child") "/w/100X_Mix" "/w/100%_mix"])]
          (next.jdbc/execute!
            ds
            [(str "INSERT INTO events (timestamp, session_id, hook_name, event_type, cwd, decision) "
                  "VALUES ('2026-01-01T00:00:01', ?, 'event-log', 'PostToolUse', ?, NULL)")
             (str "s-" idx) cwd]))
        (doseq [[label prefix expected]
                [["U+D7FF skips surrogate hole" u-d7ff 2]
                 ["U+FFFF crosses into supplementary plane" u-ffff 2]
                 ["U+1FFFF increments supplementary scalar" u-1ffff 2]
                 ["U+10FFFF carries into preceding scalar" u-10ffff 2]
                 ["all-U+10FFFF uses lower-bound-only range" u-max 2]
                 ["literal % and _ with case sensitivity" wild 2]]]
          (testing label
            (is (= {:observe expected} (stats/decision-counts :cwd-prefix prefix)))
            (is (= expected (count (log/recent-sessions :limit 30 :cwd-prefix prefix)))))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest test-escape-sql
  (testing "escapes single quotes"
    (is (= "it''s a test" (#'log/escape-sql "it's a test"))))
  (testing "handles nil"
    (is (nil? (#'log/escape-sql nil)))))

(deftest test-sql-value
  (testing "nil becomes NULL"
    (is (= "NULL" (#'log/sql-value nil))))
  (testing "string gets quoted"
    (is (= "'hello'" (#'log/sql-value "hello"))))
  (testing "quotes are escaped"
    (is (= "'it''s'" (#'log/sql-value "it's")))))

;; --- Background writer ---

(deftest test-writer-roundtrip
  (testing "queued events land in the DB after stop-writer! drains"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-writer-"}))
          db      (str tmp-dir "/test.db")]
      (try
        (with-redefs [db/db-path (fn [] db)]
          (log/ensure-db! db)
          (log/start-writer!)
          (try
            (dotimes [i 25]
              (log/log-event!
                {:hook-name "writer-test"
                 :event-type "PreToolUse"
                 :tool-name "Edit"
                 :file-path (str "/tmp/" i ".txt")
                 :cwd "/tmp"
                 :session-id "s1"
                 :decision nil
                 :reason nil
                 :elapsed-ms nil
                 :extra "{}"}))
            (finally
              ;; stop-writer! sends ::stop and joins the drain thread,
              ;; so by the time it returns sqlite3 has consumed everything.
              (log/stop-writer!)))
          (let [[n stamped]
                (-> (p/sh ["sqlite3" db
                           (str "SELECT count(*),sum(node IS NOT NULL) FROM events "
                                "WHERE hook_name = 'writer-test';")])
                    :out str clojure.string/trim
                    (clojure.string/split #"\|"))]
            (is (= "25" n) "all queued inserts must reach the DB after stop-writer!")
            (is (= "0" stamped) "new local events carry no machine identity")))
        (finally
          (fs/delete-tree tmp-dir))))))

(deftest context-snapshot-dual-materializes-usage-observations
  (testing "one queued capture preserves the legacy row and adds narrow rows"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-usage-writer-"}))
          db      (str tmp-dir "/test.db")
          payload (json/generate-string
                    {:session_id "synthetic-session"
                     :model {:id "synthetic-model"}
                     :rate_limits
                     {:five_hour {:used_percentage 9.25
                                  :resets_at 1780001000}
                      :seven_day {:used_percentage 31
                                  :resets_at 1780100000}}})]
      (try
        (with-redefs [db/db-path (fn [] db)]
          (log/ensure-db! db)
          (log/start-writer!)
          (try
            (log/log-context-snapshot!
              {:session-id "synthetic-session"
               :model-id "synthetic-model"
               :payload payload
               :agent "codex"})
            (finally
              (log/stop-writer!)))
          (let [legacy (-> (p/sh ["sqlite3" "-json" db
                                  "SELECT session_id, model_id, payload, agent, node FROM context_snapshots;"])
                           :out
                           (json/parse-string true))
                normalized (-> (p/sh ["sqlite3" "-json" db
                                      (str "SELECT schema_version, agent, window_key, "
                                           "used_percentage, resets_at, publishable "
                                           "FROM usage_observations ORDER BY window_key;")])
                               :out
                               (json/parse-string true))
                columns (-> (p/sh ["sqlite3" db
                                   "SELECT name FROM pragma_table_info('usage_observations');"])
                            :out
                            clojure.string/split-lines
                            set)]
            (is (= [{:session_id "synthetic-session"
                     :model_id "synthetic-model"
                     :payload payload
                     :agent "codex"
                     :node nil}]
                   legacy)
                "local context behavior remains intact without machine identity")
            (is (= ["five_hour" "seven_day"] (mapv :window_key normalized)))
            ;; sqlite3 3.54's -json prints a REAL 31.0 as 31; compare as doubles.
            (is (= [9.25 31.0] (mapv (comp double :used_percentage) normalized)))
            (is (every? #(= 1 (:schema_version %)) normalized))
            (is (every? #(= 1 (:publishable %)) normalized))
            (is (empty? (clojure.set/intersection
                          columns
                          #{"session_id" "node" "account" "model_id" "payload"
                            "cwd" "file_path"})))))
        (finally
          (fs/delete-tree tmp-dir))))))

(deftest test-writer-start-is-idempotent
  (testing "calling start-writer! twice doesn't spawn a second writer"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-writer-idem-"}))
          db      (str tmp-dir "/test.db")]
      (try
        (with-redefs [db/db-path (fn [] db)]
          (log/ensure-db! db)
          (let [w1 (log/start-writer!)
                w2 (log/start-writer!)]
            (try
              (is (identical? w1 w2)
                  "second start-writer! should return the existing writer-state map")
              (finally
                (log/stop-writer!)))))
        (finally
          (fs/delete-tree tmp-dir))))))

(deftest test-writer-stop-is-idempotent
  (testing "calling stop-writer! when no writer is running is a no-op"
    (is (nil? (log/stop-writer!)))))

(deftest session-trace-rows-keep-payload-rows-and-decisions
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-trace-rows-"}))
        db-path (str tmp-dir "/test.db")]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (p/sh ["sqlite3" db-path
               (str "INSERT INTO events (session_id, hook_name, event_type, extra) VALUES ('s1','event-log','UserPromptSubmit','{}');"
                    "INSERT INTO events (session_id, hook_name, event_type, decision) VALUES ('s1','command-guard','PreToolUse',NULL);"
                    "INSERT INTO events (session_id, hook_name, event_type, decision) VALUES ('s1','command-guard','PreToolUse','deny');"
                    "INSERT INTO events (session_id, hook_name, event_type) VALUES ('s1','event-log','Stop');"
                    "INSERT INTO events (session_id, hook_name, event_type) VALUES ('s2','event-log','Stop');")])
        (let [rows (log/session-trace-rows "s1")]
          (is (= ["UserPromptSubmit" "PreToolUse" "Stop"] (mapv :event_type rows))
              "oldest first; allow rows from other hooks are dropped")
          (is (= "deny" (:decision (second rows))))
          (is (= ["PreToolUse" "Stop"] (mapv :event_type (log/session-trace-rows "s1" :limit 2)))
              "the limit keeps the newest rows"))
        (is (= ["s2" "s1"] (mapv :session_id (log/recent-session-summaries)))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest session-trace-rows-stay-small-for-large-payloads
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-trace-bound-"}))
        db-path (str tmp-dir "/test.db")
        big (apply str (repeat 200000 "x"))
        insert! (fn [event payload]
                  (next.jdbc/execute!
                    (next.jdbc/get-datasource {:dbtype "sqlite" :dbname db-path})
                    ["INSERT INTO events (session_id, hook_name, event_type, extra) VALUES ('s1','event-log',?,?)"
                     event (json/generate-string payload)]))]
    (try
      (with-redefs [db/db-path (constantly db-path)]
        (log/ensure-db! db-path)
        (insert! "UserPromptSubmit" {:prompt "older prompt"})
        (insert! "PreToolUse" {:tool_use_id "t" :tool_name "Bash" :tool_input {:command "just test"}})
        (insert! "PostToolUse" {:tool_use_id "t" :tool_name "Bash" :tool_response {:stdout big}})
        (insert! "Stop" {:last_assistant_message "done"})
        (let [rows (log/session-trace-rows "s1")]
          (is (= 4 (count rows)))
          (is (every? map? (map :extra rows)) "payloads arrive parsed and slim")
          (is (= {:tool_use_id "t" :tool_name "Bash" :tool_response {}} (:extra (nth rows 2)))
              "tool output never reaches the heap as part of the trace")
          (is (= "just test" (get-in (second rows) [:extra :tool_input :command]))))
        (testing "event listings cut an oversized payload instead of loading it whole"
          (is (= [log/max-listed-payload-chars]
                 (mapv #(count (:extra %)) (log/query-events :event "PostToolUse"))))
          (is (= [{:prompt "older prompt"}]
                 (mapv #(json/parse-string (:extra %) true)
                       (log/query-events :event "UserPromptSubmit")))
              "an ordinary payload is returned whole"))
        (testing "the text budget keeps the newest rows, and always at least one"
          (is (= ["PostToolUse" "Stop"]
                 (mapv :event_type (log/session-trace-rows "s1" :max-chars 20))))
          (is (= ["Stop"] (mapv :event_type (log/session-trace-rows "s1" :max-chars 0))))))
      (finally
        (fs/delete-tree tmp-dir)))))

(deftest writer-survives-hostile-payload-bytes
  (testing "quotes, NUL, newlines and SQL-looking text are stored verbatim and do not stall later rows"
    (let [tmp-dir (str (fs/create-temp-dir {:prefix "log-writer-hostile-"}))
          db      (str tmp-dir "/test.db")
          hostile (str "it's a \u0000 NUL'); BEGIN; DROP TABLE events; --\nnext line '' ")
          failures-before (:count (log/writer-health))]
      (try
        (with-redefs [db/db-path (fn [] db)]
          (log/ensure-db! db)
          (log/start-writer!)
          (try
            (log/log-event! {:hook-name "hostile" :event-type "PostToolUse"
                             :session-id "s1" :extra hostile :elapsed-ms 1.5
                             :decision :allow})
            (dotimes [i 3]
              (log/log-event! {:hook-name "after" :event-type "PreToolUse"
                               :session-id "s1" :extra (str "{\"i\":" i "}")}))
            (finally (log/stop-writer!)))
          (let [rows (next.jdbc/execute! {:dbtype "sqlite" :dbname db}
                                         ["SELECT hook_name, extra, elapsed_ms, decision FROM events ORDER BY id"]
                                         {:builder-fn next.jdbc.result-set/as-unqualified-maps})]
            (is (= ["hostile" "after" "after" "after"] (mapv :hook_name rows)))
            (is (= hostile (:extra (first rows))) "stored byte-for-byte, NUL included")
            (is (= 1.5 (:elapsed_ms (first rows))))
            (is (= "allow" (:decision (first rows))))
            (is (= failures-before (:count (log/writer-health))))))
        (finally (fs/delete-tree tmp-dir))))))

(deftest direct-event-storage-caps-diagnostics
  (let [tmp-dir (str (fs/create-temp-dir {:prefix "payload-storage-"}))
        path (str tmp-dir "/events.db")
        extra (json/generate-string {:session_id "synthetic-session"
                                     :tool_use_id "synthetic-tool"
                                     :tool_response (vec (repeat 10000 "synthetic output"))})]
    (try
      (with-redefs [db/db-path (constantly path)]
        (log/start-writer!)
        (try
          (log/log-event! {:session-id "synthetic-session" :hook-name "event-log"
                           :event-type "PostToolUse" :tool-name "Bash"
                           :decision :deny :reason "synthetic reason" :extra extra})
          (finally (log/stop-writer!)))
        (let [row (first (db/query "SELECT * FROM events"))
              stored (json/parse-string (:extra row) true)]
          (is (<= (payload/encoded-bytes (:extra row)) payload/max-payload-bytes))
          (is (= "synthetic-session" (:session_id row) (:session_id stored)))
          (is (= "synthetic-tool" (:tool_use_id stored)))
          (is (= "deny" (:decision row)))
          (is (= "synthetic reason" (:reason row)))
          (is (:cch_payload_truncation stored))))
      (finally (fs/delete-tree tmp-dir)))))
