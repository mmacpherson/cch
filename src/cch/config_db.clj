(ns cch.config-db
  "CRUD for the hook_config table.

  Rows describe whether a given hook is enabled at a given scope:
    hook_name  — matches a cli.registry entry
    scope      — 'global' or 'repo:<abs-path>'
    enabled    — 0 / 1
    options    — JSON blob, hook-specific (nullable)

  Writes (upsert!, delete!) use the sqlite3 CLI. Reads (list-all,
  list-for-scope, get-row) go through cch.db/query (next.jdbc).

  Repo scope format: 'repo:<abs-path>'. The absolute path must already
  be canonicalized by the caller (fs/canonicalize) so equality checks
  don't split hairs on symlinks."
  (:require [cch.db :as db]
            [cch.log :as log]
            [cheshire.core :as json]
            [clojure.string :as str]
            [honey.sql :as sql]))

(def ^:const global-scope "global")

(defn repo-scope
  "Build the scope string for a repo root path."
  [repo-root]
  (str "repo:" repo-root))

(defn upsert!
  "Insert or update a row for (hook-name, scope). Options is a Clojure
  map serialized to JSON. Synchronous; returns nil.

  Callers should pre-canonicalize repo paths (not done here to keep
  this fn pure about I/O)."
  [{:keys [hook-name scope enabled options]}]
  (let [path    (db/db-path)
        opts    (when options (json/generate-string options))
        enabled (if enabled 1 0)]
    (log/ensure-db! path)
    (db/execute!
      [(str "INSERT INTO hook_config (hook_name, scope, enabled, options) VALUES (?, ?, ?, ?)"
            " ON CONFLICT(hook_name, scope) DO UPDATE SET"
            " enabled=excluded.enabled, options=excluded.options,"
            " updated_at=strftime('%Y-%m-%dT%H:%M:%f','now')")
       hook-name scope enabled opts])
    nil))

(defn delete!
  "Remove a config row. No-op if not present."
  [hook-name scope]
  (let [path (db/db-path)]
    (log/ensure-db! path)
    (db/execute!
      ["DELETE FROM hook_config WHERE hook_name = ? AND scope = ?"
       hook-name scope])
    nil))

(defn- parse-row
  "Decode JSON options and normalize enabled to a boolean."
  [{:keys [hook_name scope enabled options updated_at]}]
  {:hook-name  hook_name
   :scope      scope
   :enabled    (= 1 enabled)
   :options    (when (and options (not (str/blank? options)))
                 (try (json/parse-string options true)
                      (catch Exception _ nil)))
   :updated-at updated_at})

(def ^:private cols [:hook-name :scope :enabled :options :updated-at])

(defn list-all
  "All rows, ordered by hook then scope. Returns a seq of maps."
  []
  (some->> (db/query (sql/format {:select cols :from [:hook-config]
                                  :order-by [[:hook-name :asc] [:scope :asc]]}))
           (map parse-row)))

(defn list-for-scope
  "Rows belonging to one scope."
  [scope]
  (some->> (db/query (sql/format {:select cols :from [:hook-config]
                                  :where [:= :scope scope]
                                  :order-by [[:hook-name :asc]]}))
           (map parse-row)))

(defn get-row
  "Look up a single row. Returns nil if absent."
  [hook-name scope]
  (some-> (db/query (sql/format {:select cols :from [:hook-config]
                                 :where [:and [:= :hook-name hook-name] [:= :scope scope]]
                                 :limit 1}))
          first
          parse-row))
