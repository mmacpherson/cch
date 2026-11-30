(ns cch.control.store
  "SQLite persistence for the local half of the native control plane.

  Native inbox credentials are deliberately machine-local. Public APIs return
  sanitized session maps, and delivery history stores a content hash rather
  than message text."
  (:require [babashka.fs :as fs]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [java.math BigInteger]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]))

(def ^:const path-property "cch.control.db.path")

(defn db-path
  "Separate operational store; intentionally outside the local hook event DB."
  []
  (or (System/getProperty path-property)
      (str (or (System/getenv "XDG_DATA_HOME")
               (str (System/getProperty "user.home") "/.local/share"))
           "/cch/control.db")))

(defn- datasource []
  {:dbtype "sqlite" :dbname (db-path)})

(def ^:private schema
  [(str "CREATE TABLE IF NOT EXISTS control_agy_sessions ("
        "route_id TEXT PRIMARY KEY, native_id TEXT NOT NULL, cwd TEXT, pid INTEGER,"
        "ls_address TEXT, csrf_token TEXT, state TEXT NOT NULL, updated_at INTEGER NOT NULL)")
   (str "CREATE TABLE IF NOT EXISTS control_sessions ("
        "route_id TEXT PRIMARY KEY, agent TEXT NOT NULL, native_id TEXT NOT NULL,"
        "cwd TEXT, name TEXT, socket_path TEXT, auth_token TEXT, pid INTEGER,"
        "transcript_path TEXT, native_url TEXT,"
        "registered_at INTEGER NOT NULL, updated_at INTEGER NOT NULL)")
   (str "CREATE UNIQUE INDEX IF NOT EXISTS idx_control_sessions_native "
        "ON control_sessions(agent, native_id)")
   (str "CREATE TABLE IF NOT EXISTS control_deliveries ("
        "message_id TEXT PRIMARY KEY, source TEXT NOT NULL, target TEXT NOT NULL,"
        "content_sha256 TEXT NOT NULL, status TEXT NOT NULL, created_at INTEGER NOT NULL,"
        "seq INTEGER, in_reply_to TEXT)")
   (str "CREATE TABLE IF NOT EXISTS control_message_seqs ("
        "message_id TEXT PRIMARY KEY, source TEXT NOT NULL, target TEXT NOT NULL,"
        "seq INTEGER NOT NULL, created_at INTEGER NOT NULL)")
   (str "CREATE UNIQUE INDEX IF NOT EXISTS idx_control_message_seqs_channel "
        "ON control_message_seqs(source, target, seq)")
   (str "CREATE TABLE IF NOT EXISTS control_codex_bindings ("
        "tool_use_id TEXT PRIMARY KEY, source TEXT NOT NULL, target TEXT NOT NULL,"
        "message_id TEXT, content_sha256 TEXT NOT NULL, created_at INTEGER NOT NULL,"
        "consumed_at INTEGER)")
   (str "CREATE TABLE IF NOT EXISTS control_codex_alias_bindings ("
        "tool_use_id TEXT PRIMARY KEY, source TEXT NOT NULL,"
        "alias_sha256 TEXT NOT NULL, created_at INTEGER NOT NULL,"
        "consumed_at INTEGER)")
   ;; Model-written, scrubbed summaries. Never raw provider content.
   (str "CREATE TABLE IF NOT EXISTS control_session_summaries ("
        "route_id TEXT PRIMARY KEY, status TEXT, auto_name TEXT, repo TEXT,"
        "turn_key TEXT, updated_at INTEGER NOT NULL)")
   (str "CREATE TABLE IF NOT EXISTS control_summarizer_usage ("
        "day TEXT PRIMARY KEY, calls INTEGER NOT NULL, input_tokens INTEGER NOT NULL,"
        "output_tokens INTEGER NOT NULL, cost_usd REAL NOT NULL)")
   (str "CREATE TABLE IF NOT EXISTS control_summarizer_state ("
        "singleton_id INTEGER PRIMARY KEY CHECK (singleton_id = 1),"
        "last_event_id INTEGER NOT NULL)")])

(defonce ^:private ensured-paths (atom #{}))

(defn- ensure-column! [ds table-name column-name column-ddl]
  (let [columns (jdbc/execute! ds [(str "PRAGMA table_info(" table-name ")")]
                               {:builder-fn rs/as-unqualified-maps})]
    (when-not (some #(= column-name (:name %)) columns)
      (jdbc/execute! ds [(str "ALTER TABLE " table-name
                              " ADD COLUMN " column-ddl)]))))

(defn- restrict-db-permissions! [path]
  (when-not (= "Windows" (System/getProperty "os.name"))
    (try
      (java.nio.file.Files/setPosixFilePermissions
        (java.nio.file.Path/of path (make-array String 0))
        (java.util.Set/of java.nio.file.attribute.PosixFilePermission/OWNER_READ
                          java.nio.file.attribute.PosixFilePermission/OWNER_WRITE))
      (catch UnsupportedOperationException _ nil))))

(defn ensure-db!
  "Create the local operational DB and restrict the file to its owner."
  []
  (let [path (db-path)]
    (when-not (contains? @ensured-paths path)
      (when-let [parent (fs/parent path)]
        (fs/create-dirs parent))
      (let [ds (jdbc/get-datasource (datasource))]
        (doseq [ddl schema]
          (jdbc/execute! ds [ddl]))
        ;; control.db predates migration bookkeeping. These additive, nullable
        ;; columns safely upgrade existing owner-local stores in place.
        (ensure-column! ds "control_sessions" "transcript_path"
                        "transcript_path TEXT")
        (ensure-column! ds "control_sessions" "native_url"
                        "native_url TEXT")
        ;; Envelope metadata for the trace page. Receiving runners have no
        ;; control_message_seqs row, so the delivery row carries both.
        (ensure-column! ds "control_deliveries" "seq" "seq INTEGER")
        (ensure-column! ds "control_deliveries" "in_reply_to" "in_reply_to TEXT"))
      (restrict-db-permissions! path)
      (swap! ensured-paths conj path))
    path))

(defn- execute! [sql-params]
  (ensure-db!)
  (jdbc/execute! (jdbc/get-datasource (datasource)) sql-params
                 {:builder-fn rs/as-unqualified-maps}))

(defn content-digest
  "SHA-256 for dedupe and source-binding records. Message bodies are never
  persisted in the operational database."
  [value]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes ^String value StandardCharsets/UTF_8))]
    (format "%064x" (BigInteger. 1 digest))))

(defn upsert-claude!
  [{:keys [session-id cwd name socket-path auth-token pid transcript-path]}]
  (let [now (System/currentTimeMillis)
        route-id (str "claude:" session-id)]
    (execute!
      [(str "INSERT INTO control_sessions "
            "(route_id, agent, native_id, cwd, name, socket_path, auth_token, pid, transcript_path, registered_at, updated_at) "
            "VALUES (?, 'claude', ?, ?, ?, ?, ?, ?, ?, ?, ?) "
            "ON CONFLICT(route_id) DO UPDATE SET "
            "cwd=excluded.cwd, name=COALESCE(excluded.name, control_sessions.name), "
            "socket_path=excluded.socket_path, auth_token=excluded.auth_token, "
            "pid=excluded.pid, "
            "transcript_path=COALESCE(excluded.transcript_path, control_sessions.transcript_path), "
            "updated_at=excluded.updated_at")
       route-id session-id cwd name socket-path auth-token pid transcript-path now now])
    route-id))

(defn set-claude-native-url!
  "Cache one provider-validated deep link in the owner-local operational DB."
  [route-id native-url]
  (execute!
    ["UPDATE control_sessions SET native_url=?, updated_at=? WHERE route_id=? AND agent='claude'"
     native-url (System/currentTimeMillis) route-id])
  native-url)

(defn claude-sessions []
  (or (execute!
        ["SELECT route_id, agent, native_id, cwd, name, socket_path, pid, transcript_path, native_url, registered_at, updated_at FROM control_sessions WHERE agent='claude' ORDER BY updated_at DESC"])
      []))

(defn claude-session
  "Return the internal row for a route, including its local inbox credential."
  [route-id]
  (first
    (execute!
      ["SELECT * FROM control_sessions WHERE route_id=? AND agent='claude'" route-id])))

(defn claude-route-for-socket [socket-path]
  (some->
    (first
      (execute!
        ["SELECT route_id FROM control_sessions WHERE agent='claude' AND socket_path=?"
         socket-path]))
    :route_id))

(defn delivery [message-id]
  (first
    (execute!
      ["SELECT message_id, source, target, content_sha256, status, created_at FROM control_deliveries WHERE message_id=?"
       message-id])))

(defn record-delivery!
  "Record one delivery's routing metadata. seq and in-reply-to are the
  envelope's; the body is never stored."
  [{:keys [message-id source target content-sha256 status seq in-reply-to]}]
  (execute!
    [(str "INSERT OR IGNORE INTO control_deliveries (message_id, source, target, content_sha256,"
          " status, created_at, seq, in_reply_to) VALUES (?, ?, ?, ?, ?, ?, ?, ?)")
     message-id source target content-sha256 status (System/currentTimeMillis)
     seq in-reply-to])
  (delivery message-id))

(defn deliveries-for-route
  "Messages this runner recorded to or from one route, newest first, with
  their channel sequence numbers and in-reply-to ids. Bodies are never
  stored, so there are none."
  [route-id limit]
  (execute!
    [(str "SELECT d.message_id, d.source, d.target, d.status, d.created_at,"
          " COALESCE(s.seq, d.seq) AS seq, d.in_reply_to "
          "FROM control_deliveries d "
          "LEFT JOIN control_message_seqs s ON s.message_id = d.message_id "
          "WHERE d.source = ? OR d.target = ? "
          "ORDER BY d.created_at DESC LIMIT ?")
     route-id route-id limit]))

(defn session-summaries
  "Stored summaries keyed by route: {route {:status :auto-name :repo
  :turn-key :updated-at}}."
  []
  (into {}
        (map (fn [{:keys [route_id status auto_name repo turn_key updated_at]}]
               [route_id {:status status :auto-name auto_name :repo repo
                          :turn-key turn_key :updated-at updated_at}]))
        (execute! ["SELECT route_id, status, auto_name, repo, turn_key, updated_at FROM control_session_summaries"])))

(defn save-session-summary!
  [{:keys [route-id status auto-name repo turn-key]}]
  (execute! [(str "INSERT INTO control_session_summaries "
                  "(route_id, status, auto_name, repo, turn_key, updated_at) VALUES (?,?,?,?,?,?) "
                  "ON CONFLICT(route_id) DO UPDATE SET status=excluded.status, "
                  "auto_name=excluded.auto_name, repo=excluded.repo, "
                  "turn_key=excluded.turn_key, updated_at=excluded.updated_at")
             route-id status auto-name repo turn-key (System/currentTimeMillis)]))

(defn summarizer-usage
  "Usage recorded for one UTC day (yyyy-MM-dd), zeros when none."
  [day]
  (or (first (execute! ["SELECT day, calls, input_tokens, output_tokens, cost_usd FROM control_summarizer_usage WHERE day=?" day]))
      {:day day :calls 0 :input_tokens 0 :output_tokens 0 :cost_usd 0.0}))

(defn record-summarizer-usage!
  [day {:keys [input-tokens output-tokens cost-usd]}]
  (execute! [(str "INSERT INTO control_summarizer_usage (day, calls, input_tokens, output_tokens, cost_usd) "
                  "VALUES (?, 1, ?, ?, ?) ON CONFLICT(day) DO UPDATE SET calls=calls+1, "
                  "input_tokens=input_tokens+excluded.input_tokens, "
                  "output_tokens=output_tokens+excluded.output_tokens, "
                  "cost_usd=cost_usd+excluded.cost_usd")
             day (long input-tokens) (long output-tokens) (double cost-usd)]))

(defn summarizer-cursor
  "The last event id the summarizer has looked at, or nil before its first run."
  []
  (:last_event_id (first (execute! ["SELECT last_event_id FROM control_summarizer_state WHERE singleton_id=1"]))))

(defn save-summarizer-cursor!
  "Advance the cursor. It never moves backwards, so a slow pass cannot undo a
  later one."
  [event-id]
  (execute! [(str "INSERT INTO control_summarizer_state (singleton_id, last_event_id) VALUES (1, ?) "
                  "ON CONFLICT(singleton_id) DO UPDATE SET "
                  "last_event_id=MAX(last_event_id, excluded.last_event_id)")
             (long event-id)]))

(defn assign-seq!
  "Return the channel sequence number for one outgoing message: the next
  integer on its (source, target) channel, or the number already assigned when
  the same message id is sent again. The single INSERT ... SELECT keeps the
  increment atomic within SQLite. Two processes racing on one channel collide
  on the unique channel index; the loser's insert is ignored and it retries."
  [{:keys [message-id source target]}]
  (loop [attempt 1]
    (execute!
      [(str "INSERT OR IGNORE INTO control_message_seqs"
            " (message_id, source, target, seq, created_at)"
            " SELECT ?, ?, ?, COALESCE(MAX(seq), 0) + 1, ? FROM control_message_seqs"
            " WHERE source=? AND target=?")
       message-id source target (System/currentTimeMillis) source target])
    (let [assigned (:seq (first (execute!
                                  ["SELECT seq FROM control_message_seqs WHERE message_id=?"
                                   message-id])))]
      (if (or assigned (>= attempt 5))
        assigned
        (recur (inc attempt))))))

(defn record-codex-binding!
  "Record the trusted hook observation that precedes one cch MCP call. agent
  names the provider family whose hook observed it (codex by default) and
  prefixes the recorded source route. Only routing metadata and a message
  digest cross this boundary."
  [{:keys [tool-use-id session-id target message-id message agent]
    :or {agent "codex"}}]
  (let [now (System/currentTimeMillis)]
    ;; Binding rows are immutable: replaying a hook event must never make a
    ;; consumed proof valid again.
    (execute! ["DELETE FROM control_codex_bindings WHERE created_at<?"
               (- now (* 24 60 60 1000))])
    (let [result (first
                   (execute!
                     [(str "INSERT OR IGNORE INTO control_codex_bindings "
                           "(tool_use_id, source, target, message_id, content_sha256, created_at, consumed_at) "
                           "VALUES (?, ?, ?, ?, ?, ?, NULL)")
                      tool-use-id (str agent ":" session-id) target message-id
                      (content-digest message) now]))]
      (if (= 1 (:next.jdbc/update-count result))
        tool-use-id
        (throw (ex-info "Codex source binding already exists"
                        {:type :duplicate-codex-binding}))))))

(defn claim-codex-binding!
  "Atomically consume a recent binding matching the MCP envelope. Returns the
  authoritative Codex route, or nil for a missing, expired, mismatched, or
  replayed proof."
  [{:keys [tool-use-id target message-id message max-age-ms]
    :or {max-age-ms (* 30 60 1000)}}]
  (let [now (System/currentTimeMillis)
        result (first
                 (execute!
                   [(str "UPDATE control_codex_bindings SET consumed_at=? "
                         "WHERE tool_use_id=? AND target=? "
                         "AND ((message_id IS NULL AND ? IS NULL) OR message_id=?) "
                         "AND content_sha256=? AND consumed_at IS NULL AND created_at>=?")
                    now tool-use-id target message-id message-id
                    (content-digest message) (- now max-age-ms)]))]
    (when (= 1 (:next.jdbc/update-count result))
      (:source
        (first
          (execute!
            ["SELECT source FROM control_codex_bindings WHERE tool_use_id=?"
             tool-use-id]))))))

(defn record-codex-alias-binding!
  "Record one trusted hook observation for a self-alias MCP call. Alias text
  is represented only by its digest in the one-time local proof record."
  [{:keys [tool-use-id session-id alias agent] :or {agent "codex"}}]
  (let [now (System/currentTimeMillis)]
    (execute! ["DELETE FROM control_codex_alias_bindings WHERE created_at<?"
               (- now (* 24 60 60 1000))])
    (let [result (first
                   (execute!
                     [(str "INSERT OR IGNORE INTO control_codex_alias_bindings "
                           "(tool_use_id,source,alias_sha256,created_at,consumed_at) "
                           "VALUES (?,?,?,?,NULL)")
                      tool-use-id (str agent ":" session-id)
                      (content-digest (or alias "")) now]))]
      (if (= 1 (:next.jdbc/update-count result))
        tool-use-id
        (throw (ex-info "Codex alias binding already exists"
                        {:type :duplicate-codex-binding}))))))

(defn claim-codex-alias-binding!
  "Consume a recent alias proof and return its authoritative Codex route."
  [{:keys [tool-use-id alias max-age-ms]
    :or {max-age-ms (* 30 60 1000)}}]
  (let [now (System/currentTimeMillis)
        result (first
                 (execute!
                   [(str "UPDATE control_codex_alias_bindings SET consumed_at=? "
                         "WHERE tool_use_id=? AND alias_sha256=? "
                         "AND consumed_at IS NULL AND created_at>=?")
                    now tool-use-id (content-digest (or alias ""))
                    (- now max-age-ms)]))]
    (when (= 1 (:next.jdbc/update-count result))
      (:source
        (first
          (execute!
            ["SELECT source FROM control_codex_alias_bindings WHERE tool_use_id=?"
             tool-use-id]))))))

(defn upsert-agy! [{:keys [session-id cwd pid ls-address csrf-token state]}]
  (let [route (str "agy:" session-id)]
    (execute! [(str "INSERT INTO control_agy_sessions VALUES (?,?,?,?,?,?,?,?) "
                   "ON CONFLICT(route_id) DO UPDATE SET cwd=excluded.cwd, pid=excluded.pid, "
                   "ls_address=CASE WHEN control_agy_sessions.pid=excluded.pid "
                   "THEN COALESCE(excluded.ls_address,control_agy_sessions.ls_address) ELSE excluded.ls_address END, "
                   "csrf_token=CASE WHEN control_agy_sessions.pid=excluded.pid "
                   "THEN COALESCE(excluded.csrf_token,control_agy_sessions.csrf_token) ELSE excluded.csrf_token END, "
                   "state=excluded.state, updated_at=excluded.updated_at")
               route session-id cwd pid ls-address csrf-token state (System/currentTimeMillis)])
    route))

(defn agy-sessions []
  (execute! ["SELECT route_id, native_id, cwd, pid, state, updated_at FROM control_agy_sessions"]))

(defn agy-session [route]
  (first (execute! ["SELECT * FROM control_agy_sessions WHERE route_id=?" route])))
