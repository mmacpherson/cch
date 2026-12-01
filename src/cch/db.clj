(ns cch.db
  "SQLite read access for server-context callers (forecast, log queries,
  config-db reads). Uses next.jdbc against a read-only connection to
  events.db. SQLite WAL mode means this read path coexists with the
  cch.log writer subprocess without locking contention.

  --- SQL style: raw strings vs HoneySQL ---

  `query` takes a finished SQL string; how you build that string is a
  deliberate, per-query choice, not an accident of who wrote it:

    * RAW SQL STRINGS for complex, STATIC analytic queries — the forecast
      window CTEs (window functions, monotone/bucketing passes), the
      recent-session NOT EXISTS walk. These are hand-tuned and read far more
      clearly as SQL than as nested HoneySQL data; there is nothing dynamic to
      compose. Interpolate only trusted, escaped values (see agent-clause /
      escape-sql-literal) — never raw user input.

    * HONEYSQL (`honey.sql/format`) for DYNAMIC queries assembled from a
      variable set of filters — cch.stats/stat-counts and cch.log/query-events
      bolt on optional WHERE clauses with `cond->`. Building those by string
      concatenation is exactly the injection-prone tedium HoneySQL removes.

  Rule of thumb: if the SQL shape is fixed, write SQL; if the shape varies with
  the arguments, build it with HoneySQL. Don't port the forecast CTEs into
  HoneySQL (it's worse), and don't hand-concatenate dynamic WHERE clauses."
  (:require [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:const path-property
  "System property overriding the database location.

  A property rather than an environment variable because the JVM cannot
  set its own env, so a test run has no way to redirect itself — and
  relying on the caller to export XDG_DATA_HOME first means any
  invocation that skips the wrapper writes to the real database. The
  test alias sets this in :jvm-opts, so isolation holds however tests
  are started."
  "cch.db.path")

(defn db-path
  "Returns the SQLite database path.

  Precedence: the cch.db.path system property, then XDG_DATA_HOME, then
  ~/.local/share."
  []
  (or (System/getProperty path-property)
      (str (or (System/getenv "XDG_DATA_HOME")
               (str (System/getProperty "user.home") "/.local/share"))
           "/cch/events.db")))

(defn- jdbc-spec
  "Build a fresh spec on each call so tests that redef db-path see the
   change. SQLite JDBC datasources are cheap to construct."
  []
  ;; mode=rwc lets the spec also work for a not-yet-created DB during
  ;; test setup before any writer has run; the writer subprocess in
  ;; cch.log remains the actual schema-creator at the application level.
  {:dbtype "sqlite" :dbname (db-path)})

(defn open-db!
  "Reserved for future explicit init (e.g. when this becomes a pooled
   datasource). Currently a no-op — datasources are created per query."
  [])

(defn close-db!
  "Symmetric counterpart to open-db!; also a no-op today."
  [])

(defn- db-file-exists? []
  (.exists (java.io.File. ^String (db-path))))

(defn- normalize-sql [sql-or-params]
  (if (vector? sql-or-params) sql-or-params [sql-or-params]))

(defn execute!
  "Execute a parameterized SQL statement (`[sql & params]` or raw SQL string)
  against the local SQLite database. Surfaces SQLExceptions directly."
  [sql-or-params]
  (jdbc/execute! (jdbc/get-datasource (jdbc-spec))
                 (normalize-sql sql-or-params)
                 {:builder-fn rs/as-unqualified-maps}))

(defn query
  "Run a SQL query (either a raw SQL string or a parameterized `[sql & params]`
  vector) and return rows as a vector of unqualified keyword-keyed maps.
  Returns nil on empty results or when the DB file does not yet exist;
  operational SQL/schema errors surface as SQLExceptions."
  [sql-or-params]
  (when (db-file-exists?)
    (let [rows (jdbc/execute! (jdbc/get-datasource (jdbc-spec))
                              (normalize-sql sql-or-params)
                              {:builder-fn rs/as-unqualified-maps})]
      (when (seq rows) (vec rows)))))

(defn reduce-query
  "Reduce `f` over the rows of a SQL query (`sql` string or `[sql & params]`
  vector) one at a time, without holding the result set in memory. Rows are
  unqualified keyword-keyed maps, as `query` returns. `f` may return `reduced`
  to stop reading early. Returns `init` when the DB file does not yet exist;
  operational SQL/schema errors surface as SQLExceptions."
  [f init sql-or-params]
  (if-not (db-file-exists?)
    init
    (let [ds (jdbc/get-datasource (jdbc-spec))
          opts {:builder-fn rs/as-unqualified-maps}]
      (reduce (fn [acc row] (f acc (rs/datafiable-row row ds opts)))
              init
              (jdbc/plan ds (normalize-sql sql-or-params) opts)))))

(defn- unicode-prefix-upper-bound
  "Return the smallest valid Unicode string strictly greater than every valid
  UTF-8 string starting with `s`, or nil when every scalar in `s` is U+10FFFF
  (or `s` is empty). Returns ::invalid when `s` contains an unpaired surrogate."
  [^String s]
  (let [n (.length s)]
    (loop [i 0
           cps (transient [])]
      (if (< i n)
        (let [cp (.codePointAt s i)
              step (Character/charCount cp)]
          (if (<= 0xD800 cp 0xDFFF)
            ::invalid
            (recur (+ i step) (conj! cps cp))))
        (let [scalars (persistent! cps)
              idx (loop [j (dec (count scalars))]
                    (cond
                      (< j 0) -1
                      (< (nth scalars j) 0x10FFFF) j
                      :else (recur (dec j))))]
          (when (>= idx 0)
            (let [cp (nth scalars idx)
                  next-cp (if (= cp 0xD7FF) 0xE000 (inc cp))
                  sb (StringBuilder.)]
              (dotimes [k idx]
                (.appendCodePoint sb (int (nth scalars k))))
              (.appendCodePoint sb (int next-cp))
              (.toString sb))))))))

(defn cwd-prefix-clause
  "Case-sensitive range predicate for prefix matching on `cwd`. Unlike
  `LIKE 'prefix%'` (case-insensitive by default in SQLite, forcing a full
  table scan), `cwd >= prefix AND cwd < upper` uses `idx_events_cwd`
  directly and treats `_` and `%` in paths literally. Uses a Unicode-scalar
  successor (skipping surrogates, carrying across U+10FFFF) so boundary code
  points like U+D7FF, U+FFFF, and U+1FFFF match exact descendants."
  [prefix]
  (let [s (str prefix)
        upper (unicode-prefix-upper-bound s)]
    (cond
      (= ::invalid upper) [:= [:substr :cwd [:inline 1] [:inline (count s)]] s]
      (some? upper)       [:and [:>= :cwd s] [:< :cwd upper]]
      :else               [:>= :cwd s])))
