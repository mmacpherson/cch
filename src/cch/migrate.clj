(ns cch.migrate
  "Tiny in-code migration registry for the SQLite events DB.

  Why not migratus / honeysql-migrations? cch's schema fits on one page,
  and we already shell out to the `sqlite3` CLI for every write. A 50-line
  in-process registry keeps the dependency footprint at zero and the
  control flow obvious.

  Contract:

    - `schema.sql` is the source of truth for what a fresh table looks
      like — CREATE TABLE IF NOT EXISTS is run on every `ensure-db!`.
    - `migrations` carries ordered deltas that upgrade pre-existing DBs
      to match the current schema.sql. Append-only.
    - Each migration runs at most once per DB; `schema_migrations`
      tracks which `:id`s have been applied.
    - `:baseline-probe` exists so DBs that pre-date this registry — and
      already received the effect via ad-hoc DDL — get marked applied
      without re-running ALTER (which would fail with 'duplicate column').

  Adding a migration:
    1. Update schema.sql so fresh installs get the new shape.
    2. Append `{:id \"NNNN-slug\" :up \"...SQL...\"}` to `migrations`.
       Omit `:baseline-probe` — only the registry-predating ones need it."
  (:require [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- ds-for [path]
  (jdbc/get-datasource {:dbtype "sqlite" :dbname path}))

(defn- column-exists?
  "True if the named column exists on the given table in this DB."
  [path table col]
  (boolean
    (some #(= col (:name %))
          (jdbc/execute! (ds-for path)
                         [(format "PRAGMA table_info('%s')" table)]
                         {:builder-fn rs/as-unqualified-maps}))))

(def ^:private migrations
  "Ordered. Append-only."
  [{:id "0001-events-agent"
    :up (str "ALTER TABLE events ADD COLUMN agent TEXT NOT NULL DEFAULT 'claude-code';"
             "CREATE INDEX IF NOT EXISTS idx_events_agent ON events(agent);")
    :baseline-probe (fn [path] (column-exists? path "events" "agent"))}
   {:id "0002-context-snapshots-agent"
    :up (str "ALTER TABLE context_snapshots ADD COLUMN agent TEXT NOT NULL DEFAULT 'claude-code';"
             "CREATE INDEX IF NOT EXISTS idx_ctx_agent ON context_snapshots(agent);")
    :baseline-probe (fn [path] (column-exists? path "context_snapshots" "agent"))}
   ;; 0003/0004 add columns that schema.sql also creates for fresh installs,
   ;; so a fresh DB already has them — the baseline-probe records the
   ;; migration as applied without re-running the ALTER (which would fail
   ;; with 'duplicate column name').
   {:id "0003-events-federation"
    :up (str "ALTER TABLE events ADD COLUMN node TEXT;"
             "ALTER TABLE events ADD COLUMN origin_id INTEGER;"
             "CREATE INDEX IF NOT EXISTS idx_events_node ON events(node);"
             "CREATE UNIQUE INDEX IF NOT EXISTS idx_events_node_origin ON events(node, origin_id);")
    :baseline-probe (fn [path] (column-exists? path "events" "node"))}
   {:id "0004-context-snapshots-federation"
    :up (str "ALTER TABLE context_snapshots ADD COLUMN node TEXT;"
             "ALTER TABLE context_snapshots ADD COLUMN origin_id INTEGER;"
             "CREATE INDEX IF NOT EXISTS idx_ctx_node ON context_snapshots(node);"
             "CREATE UNIQUE INDEX IF NOT EXISTS idx_ctx_node_origin ON context_snapshots(node, origin_id);")
    :baseline-probe (fn [path] (column-exists? path "context_snapshots" "node"))}
   {:id "0005-federation-offsets"
    :up (str "CREATE TABLE IF NOT EXISTS federation_offsets ("
             "  table_name      TEXT PRIMARY KEY,"
             "  last_shipped_id INTEGER NOT NULL DEFAULT 0,"
             "  updated_at      TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now'))"
             ");")}
   {:id "0006-usage-observations"
    :up (str "CREATE TABLE IF NOT EXISTS usage_observations ("
             "  id INTEGER PRIMARY KEY AUTOINCREMENT,"
             "  event_id TEXT NOT NULL UNIQUE,"
             "  schema_version INTEGER NOT NULL,"
             "  observed_at INTEGER NOT NULL,"
             "  agent TEXT NOT NULL,"
             "  window_key TEXT NOT NULL CHECK (window_key IN ('five_hour','seven_day')),"
             "  used_percentage REAL NOT NULL CHECK (used_percentage >= 0 AND used_percentage <= 100),"
             "  resets_at INTEGER NOT NULL,"
             "  publishable INTEGER NOT NULL DEFAULT 1 CHECK (publishable IN (0,1)),"
             "  received_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now'))"
             ");"
             "CREATE INDEX IF NOT EXISTS idx_usage_observations_forecast "
             "ON usage_observations(agent, window_key, resets_at, observed_at);"
             "CREATE INDEX IF NOT EXISTS idx_usage_observations_publish "
             "ON usage_observations(publishable, id);")}
   {:id "0007-usage-sync-state"
    :up (str "CREATE TABLE IF NOT EXISTS usage_sync_state ("
             "  direction TEXT PRIMARY KEY CHECK (direction IN ('publish','pull')),"
             "  cursor INTEGER NOT NULL DEFAULT 0 CHECK (cursor >= 0),"
             "  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now'))"
             ");")}
   {:id "0008-usage-backfill-state"
    :up (str "CREATE TABLE IF NOT EXISTS usage_backfill_state ("
             "  singleton_id INTEGER PRIMARY KEY CHECK (singleton_id = 1),"
             "  last_context_id INTEGER NOT NULL DEFAULT 0 CHECK (last_context_id >= 0),"
             "  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now'))"
             ");")}
   ;; Early dogfooding advanced the cursor while historical SQLite timestamps
   ;; (UTC without a trailing Z) were not yet parseable. Replay once after the
   ;; parser fix; deterministic event ids make this safe on every database.
   {:id "0009-replay-usage-backfill-with-sqlite-timestamps"
    :up (str "UPDATE usage_backfill_state SET last_context_id=0,"
             "updated_at=strftime('%Y-%m-%dT%H:%M:%f','now') "
             "WHERE singleton_id=1;")}
   ;; The learned prior consumes twelve completed seven-day windows. Replay
   ;; after widening the normalized retention horizon from 35 to 91 days.
   {:id "0010-replay-usage-backfill-for-prior-horizon"
    :up (str "UPDATE usage_backfill_state SET last_context_id=0,"
             "updated_at=strftime('%Y-%m-%dT%H:%M:%f','now') "
             "WHERE singleton_id=1;")}
   ;; Prospective forecast ledger (cch.usage-ledger): frozen model ids record
   ;; hourly forecasts, scored after each window ends.
   {:id "0011-usage-forecast-ledger"
    :up (str "CREATE TABLE IF NOT EXISTS usage_forecast_ledger ("
             "  id INTEGER PRIMARY KEY AUTOINCREMENT,"
             "  model TEXT NOT NULL,"
             "  agent TEXT NOT NULL,"
             "  window_key TEXT NOT NULL CHECK (window_key IN ('five_hour','seven_day')),"
             "  resets_at INTEGER NOT NULL,"
             "  hour INTEGER NOT NULL,"
             "  recorded_at INTEGER NOT NULL,"
             "  current_pct REAL NOT NULL,"
             "  quantiles TEXT NOT NULL,"
             "  p_cap REAL,"
             "  UNIQUE (model, agent, window_key, resets_at, hour)"
             ");")}
   ;; Covering indexes for normalized /usage and forecast queries
   ;; (claude-code-hooks-dl3). idx_usage_observations_window is a strict
   ;; superset of idx_usage_observations_forecast (adding used_percentage),
   ;; so drop the redundant index to avoid extra write overhead.
   {:id "0012-usage-observations-covering-indexes"
    :up (str "CREATE INDEX IF NOT EXISTS idx_usage_observations_window "
             "ON usage_observations(agent, window_key, resets_at, observed_at, used_percentage);"
             "CREATE INDEX IF NOT EXISTS idx_usage_observations_time "
             "ON usage_observations(agent, window_key, observed_at, used_percentage, resets_at);"
             "DROP INDEX IF EXISTS idx_usage_observations_forecast;")}
   ;; Upgrade four existing single-column indexes on events to covering
   ;; indexes for filtered /events decision-counts and top-hooks
   ;; (claude-code-hooks-46v). Net index count stays unchanged (9).
   {:id "0013-events-covering-indexes"
    :up (str "DROP INDEX IF EXISTS idx_events_timestamp;"
             "CREATE INDEX idx_events_timestamp ON events(timestamp, decision, hook_name);"
             "DROP INDEX IF EXISTS idx_events_hook;"
             "CREATE INDEX idx_events_hook ON events(hook_name, decision);"
             "DROP INDEX IF EXISTS idx_events_cwd;"
             "CREATE INDEX idx_events_cwd ON events(cwd, decision);"
             "DROP INDEX IF EXISTS idx_events_event;"
             "CREATE INDEX idx_events_event ON events(event_type, decision);")}])

(defn migration-ids
  "Ordered ids of every defined migration. Public so tests and
  introspection don't hardcode the set."
  []
  (mapv :id migrations))

(defn- split-sql-statements
  "Split a semicolon-delimited migration string into individual non-blank
  SQL statements."
  [sql]
  (->> (str/split (or sql "") #";")
       (map str/trim)
       (remove str/blank?)))

(defn- ensure-tracking-table! [ds]
  (jdbc/execute!
    ds
    [(str "CREATE TABLE IF NOT EXISTS schema_migrations ("
          "  id         TEXT PRIMARY KEY,"
          "  applied_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%f','now'))"
          ")")]))

(defn applied-ids
  "Set of migration `:id`s already recorded in `schema_migrations`."
  [path]
  (try
    (->> (jdbc/execute! (ds-for path)
                        ["SELECT id FROM schema_migrations"]
                        {:builder-fn rs/as-unqualified-maps})
         (map :id)
         (remove str/blank?)
         set)
    (catch java.sql.SQLException _ #{})))

(defn- record! [ds id]
  (jdbc/execute!
    ds
    ["INSERT OR IGNORE INTO schema_migrations(id) VALUES(?)" id]))

(defn apply-migration!
  "Execute one migration's statements and record its id in `schema_migrations`
  atomically inside a single SQLite transaction. Any failure rolls back the
  entire migration and rethrows without recording the migration as applied."
  [ds id up]
  (jdbc/with-transaction [tx ds]
    (doseq [stmt (split-sql-statements up)]
      (jdbc/execute! tx [stmt]))
    (record! tx id)))

(defn apply-all!
  "Bring `path`'s schema up to current. Idempotent — runs each unapplied
  migration once inside a checked transaction. Pre-existing DBs whose effects
  already match a migration are baselined (recorded without re-running) via
  `:baseline-probe`."
  [path]
  (let [ds (ds-for path)]
    (ensure-tracking-table! ds)
    (let [applied (applied-ids path)]
      (doseq [{:keys [id up baseline-probe]} migrations
              :when (not (applied id))]
        (if (and baseline-probe (baseline-probe path))
          (record! ds id)
          (apply-migration! ds id up))))))
