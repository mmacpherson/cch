(ns cch.usage-interval-cache
  "Experimental pure cache for data-derived interval inputs/posteriors.

  The owner supplies an immutable raw snapshot and a durable cursor which
  changes on insertion, correction, deletion or reordering. Cache builders
  receive only the strict visible prefix. Clock-dependent lookback/refit
  bounds belong in the key; future paths and live anchors must not be mixed
  with a posterior from another snapshot. No DB, threads or production use.
  Published values, including arrays, must be treated as immutable.
  Cache capacity bounds entries, not the size of caller-supplied values.")

(defn- finite-number? [x]
  (and (number? x) (Double/isFinite (double x))))

(defn source
  "Build one sorted raw snapshot. Rows retain their original precision.
  Cursor identity must cover all content changes, including late arrivals
  and retention; a maximum timestamp alone is insufficient. Scope cell/cursor
  identities to the concrete source if independent sources share a cache."
  [cell cursor rows]
  (when (or (nil? cell) (nil? cursor)
            (not-every? #(and (sequential? %) (finite-number? (first %))) rows))
    (throw (ex-info "A cell, durable cursor and finite raw timestamps are required" {})))
  {:cell cell :cursor cursor :rows (vec (sort-by first rows))})

(defn visible-prefix [snapshot cutoff]
  (when-not (finite-number? cutoff)
    (throw (ex-info "A finite strict origin cutoff is required" {})))
  (let [rows (:rows snapshot)
        end (loop [lo 0 hi (count rows)]
              (if (< lo hi)
                (let [mid (quot (+ lo hi) 2)]
                  (if (< (first (rows mid)) cutoff)
                    (recur (inc mid) hi) (recur lo mid)))
                lo))]
    (subvec rows 0 end)))

(defn request
  "Key a data-only calculation. Versions require explicit model, profile
  and parameters identifiers; use an explicit sentinel for an unused stage.
  Bounds include any clock-dependent :since/refit/exposure range. Builders
  must not depend on an unkeyed wall clock, forecast endpoint or live sample."
  [snapshot cutoff versions bounds]
  (when-not (and (map? versions)
                 (every? #(some? (get versions %)) [:model :profile :parameters])
                 (map? bounds))
    (throw (ex-info "Explicit model/profile/parameter versions and data bounds are required" {})))
  (let [prefix (visible-prefix snapshot cutoff)]
    {:key [(:cell snapshot) (:cursor snapshot) (count prefix) versions bounds]
     :prefix prefix}))

(defn cache
  "Empty least-recently-used cache. Callers own publication/concurrency."
  [capacity]
  (when-not (pos-int? capacity)
    (throw (ex-info "Cache capacity must be a positive integer" {})))
  {:capacity capacity :clock 0 :entries {}})

(defn lookup [state request]
  (if-let [entry (get-in state [:entries (:key request)])]
    (let [clock (inc (:clock state))]
      [(-> state (assoc :clock clock)
           (assoc-in [:entries (:key request) :access] clock))
       {:hit? true :value (:value entry)}])
    [state {:hit? false}]))

(defn store
  "Publish under the calculation's own immutable key. An older asynchronous
  result never becomes a globally current value; readers select their key."
  [state request value]
  (let [clock (inc (:clock state))
        entries (assoc (:entries state) (:key request) {:access clock :value value})
        entries (if (> (count entries) (:capacity state))
                  (dissoc entries (key (apply min-key (comp :access val) entries)))
                  entries)]
    (assoc state :clock clock :entries entries)))

(defn get-or-build
  "Synchronous convenience for a pure prefix builder. Production owners
  should compute outside locks and publish with store under the original
  key; values must carry their own accepted-reading anchor. Nil is cached."
  [state request build]
  (let [[state {:keys [hit? value]}] (lookup state request)]
    (if hit?
      [state {:hit? true :value value}]
      (let [value (build (:prefix request))]
        [(store state request value) {:hit? false :value value}]))))
