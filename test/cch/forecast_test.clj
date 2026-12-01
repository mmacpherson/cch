(ns cch.forecast-test
  (:require [babashka.fs :as fs]
            [cch.db :as db]
            [cch.forecast :refer [weighted-prior-params
                                   start-bg-refresh! stop-bg-refresh!
                                   statusline-stats cached-fit]]
            [cch.log :as log]
            [cch.usage-summary :as summary]
            [cch.usage-ledger :as ledger]
            [cch.usage :as usage]
            [cch.projections]
            [cheshire.core :as json]
            [clojure.test :refer [deftest testing is]]
            [next.jdbc :as jdbc]))

;; ---------------------------------------------------------------------------
;; weighted-prior-params — pure fn, no DB required
;; ---------------------------------------------------------------------------

(deftest weighted-prior-params-requires-two-windows
  (testing "nil with zero windows"
    (is (nil? (weighted-prior-params []))))
  (testing "nil with one window"
    (is (nil? (weighted-prior-params [{:final_pct 80.0}])))))

(deftest weighted-prior-params-two-identical-weeks
  (testing "mu is the common rate; sigma is at the floor"
    (let [{:keys [mu sigma]} (weighted-prior-params [{:final_pct 92.4}
                                                     {:final_pct 92.4}])
          expected-mu (/ 92.4 (* 7.0 24.0))]
      (is (< (Math/abs (- mu expected-mu)) 1e-6))
      ;; variance is zero → clamped to prior-sigma-floor
      (is (= sigma 0.03)))))

(deftest weighted-prior-params-recency-weighting
  (testing "most-recent week (index 0) is weighted highest"
    ;; Two weeks: recent=100%, older=0%. With decay 0.85, recent has weight 1,
    ;; older has weight 0.85. Weighted mean should be closer to 100%/hr.
    (let [{:keys [mu]} (weighted-prior-params [{:final_pct 100.0}
                                               {:final_pct 0.0}])
          unweighted-mean (/ (/ (+ 100.0 0.0) 2.0) (* 7.0 24.0))]
      (is (> mu unweighted-mean) "recent 100% week should pull mu above unweighted mean"))))

(deftest weighted-prior-params-sigma-reflects-spread
  (testing "wider spread → larger sigma"
    (let [tight (weighted-prior-params [{:final_pct 90.0} {:final_pct 88.0}
                                        {:final_pct 91.0} {:final_pct 89.0}])
          wide  (weighted-prior-params [{:final_pct 100.0} {:final_pct 50.0}
                                        {:final_pct 95.0}  {:final_pct 40.0}])]
      (is (< (:sigma tight) (:sigma wide))))))

(deftest weighted-prior-params-mu-in-plausible-range
  (testing "typical 75-95% weeks produce a mu near 0.5-0.6 %/hr"
    (let [{:keys [mu sigma]}
          (weighted-prior-params [{:final_pct 92.0} {:final_pct 85.0}
                                  {:final_pct 78.0} {:final_pct 90.0}
                                  {:final_pct 95.0}])]
      (is (< 0.4 mu 0.7))
      (is (pos? sigma)))))

(deftest weighted-prior-params-up-to-12-weeks
  (testing "accepts and processes 12 rows without error"
    (let [rows (repeat 12 {:final_pct 88.0})
          {:keys [mu sigma]} (weighted-prior-params rows)]
      (is (some? mu))
      (is (= sigma 0.03)))))

;; ---------------------------------------------------------------------------
;; bg-refresh: fixed-cadence timer gated on a snapshot watermark.
;;
;; The refresh no longer wakes per snapshot (that pinned a core at a busy box's
;; snapshot rate); it recomputes at most once per cadence tick, and only when
;; context_snapshots has grown. These tests drive the pure gate (maybe-refresh!)
;; directly where possible, and keep one lenient timing test for the loop.
;; ---------------------------------------------------------------------------

(def ^:private maybe-refresh!   #'cch.forecast/maybe-refresh!)
(def ^:private snapshot-watermark #'cch.forecast/snapshot-watermark)
(def ^:private do-refresh!      #'cch.forecast/do-refresh!)
(def ^:private safe-refresh!    #'cch.forecast/safe-refresh!)

(defn- insert-snapshot! []
  (db/query "INSERT INTO context_snapshots (session_id) VALUES ('bg-test')"))

(defn- with-fresh-bg
  "Run `f` against a throw-away SQLite DB, then stop the bg thread and
  reset global atoms so tests don't bleed into each other."
  [f]
  (let [tmp     (str (fs/create-temp-dir {:prefix "forecast-bg-test-"}))
        db-path (str tmp "/events.db")]
    (with-redefs [db/db-path (fn [] db-path)]
      (log/ensure-db! db-path)
      (reset! @#'cch.forecast/last-watermark nil)
      (try
        (f)
        (finally
          (stop-bg-refresh!)
          (reset! @#'cch.forecast/forecast-cache nil)
          (reset! @#'cch.forecast/last-watermark nil)
          (fs/delete-tree tmp))))))

(deftest bg-refresh-seeds-cache-on-startup
  (with-fresh-bg
    (fn []
      (start-bg-refresh! :interval-ms 10000) ; long — we only want the startup seed
      (Thread/sleep 300)
      (testing "statusline-stats returns a map immediately after startup"
        (is (map? (statusline-stats))
            "cache should be a map (windows may be nil-valued on empty DB)")))))

(deftest maybe-refresh-gates-on-watermark
  (with-fresh-bg
    (fn []
      (testing "first call refreshes (watermark moves from nil)"
        ;; empty DB: MAX(id) is nil, last-watermark is nil → no change → skip
        (is (nil? (snapshot-watermark)))
        (is (not (maybe-refresh!)) "no rows, no movement → no refresh"))
      (testing "a new snapshot moves the watermark → one refresh"
        (insert-snapshot!)
        (is (some? (snapshot-watermark)))
        (is (maybe-refresh!) "new row → refresh")
        (is (map? (statusline-stats))))
      (testing "no further rows → gate skips, however many ticks"
        (is (not (maybe-refresh!)))
        (is (not (maybe-refresh!))))
      (testing "another snapshot re-opens the gate"
        (insert-snapshot!)
        (is (maybe-refresh!))))))

(deftest safe-refresh-swallows-throwable
  ;; Regression: a Throwable (Error, not Exception) escaping do-refresh! used
  ;; to kill the bg thread, freezing /forecast on a stale snapshot. safe-refresh!
  ;; must swallow it so the loop survives.
  (with-fresh-bg
    (fn []
      (with-redefs [cch.forecast/do-refresh! (fn [] (throw (Error. "simulated fatal")))]
        (is (nil? (safe-refresh!)) "must not propagate the Error")
        ;; and the gate, which calls safe-refresh!, also must not throw
        (insert-snapshot!)
        (is (true? (maybe-refresh!)) "gate still reports it attempted a refresh")))))

(deftest timer-drives-refresh-on-new-data
  ;; One lenient timing test: with a short cadence, a snapshot inserted after
  ;; startup must be picked up by a subsequent tick.
  (with-fresh-bg
    (fn []
      (start-bg-refresh! :interval-ms 80)
      (Thread/sleep 150) ; startup seed + at least one tick on the empty DB
      (let [updates (atom 0)
            cache   @#'cch.forecast/forecast-cache]
        (add-watch cache ::tick (fn [_ _ _ _] (swap! updates inc)))
        (try
          (insert-snapshot!)
          (Thread/sleep 300) ; several 80ms ticks — one must catch the new row
          (is (pos? @updates) "a tick must recompute after new data arrives")
          (finally
            (remove-watch cache ::tick)))))))

(deftest normalized-and-legacy-query-paths-produce-the-same-forecast
  (with-fresh-bg
    (fn []
      (let [path (db/db-path)
            ds {:dbtype "sqlite" :dbname path}
            now (-> (java.time.Instant/now) .getEpochSecond)
            current-5h (+ now 7200)
            current-7d (+ now (* 3 86400))
            samples
            [{:ts (- now 600) :five [current-5h 10] :seven [current-7d 20]}
             {:ts (- now 300) :five [current-5h 12] :seven [current-7d 21]}
             {:ts (- now 60) :five [current-5h 14] :seven [current-7d 22]}
             {:ts (- now (* 2 3600)) :five [(- now 3600) 70]
              :seven [(- now 86400) 80]}
             {:ts (- now (* 7 3600)) :five [(- now (* 6 3600)) 60]
              :seven [(- now (* 8 86400)) 75]}]]
        (doseq [[index {:keys [ts five seven]}] (map-indexed vector samples)]
          (let [[reset-5h pct-5h] five
                [reset-7d pct-7d] seven
                timestamp (str (java.time.Instant/ofEpochSecond ts))
                payload (json/generate-string
                          {:rate_limits
                           {:five_hour {:used_percentage pct-5h
                                        :resets_at reset-5h}
                            :seven_day {:used_percentage pct-7d
                                        :resets_at reset-7d}}})]
            (jdbc/execute!
              ds
              [(str "INSERT INTO context_snapshots "
                    "(timestamp,agent,session_id,payload) VALUES "
                    "(?,'claude-code','synthetic-parity',?)")
               timestamp payload])
            (doseq [[window reset pct] [["five_hour" reset-5h pct-5h]
                                        ["seven_day" reset-7d pct-7d]]]
              (jdbc/execute!
                ds
                [(str "INSERT INTO usage_observations "
                      "(event_id,schema_version,observed_at,agent,window_key,"
                      "used_percentage,resets_at,publishable) "
                      "VALUES (?,1,?,'claude-code',?,?,?,1)")
                 (format "synthetic-%d-%s" index window)
                 (* ts 1000) window pct reset]))))
        (let [legacy (#'cch.forecast/source-forecast :legacy)
              normalized (#'cch.forecast/source-forecast :normalized)
              ;; Each source reads the clock, so secs_left can differ by a
              ;; second when the two computations straddle a tick (the
              ;; production parity check tolerates 2s for the same reason).
              without-clock (fn [f] (into {} (map (fn [[k v]] [k (dissoc v :secs_left :computed_at :age_secs)]) f)))]
          (is (= (without-clock legacy) (without-clock normalized)))
          (doseq [k [:five_hour :seven_day]]
            (is (<= (Math/abs (- (get-in legacy [k :secs_left])
                                 (get-in normalized [k :secs_left])))
                    1))))))))

(deftest current-window-is-not-used-as-a-historical-final
  (with-fresh-bg
    (fn []
      (let [path (db/db-path)
            ds {:dbtype "sqlite" :dbname path}
            now (-> (java.time.Instant/now) .getEpochSecond)
            completed (- now 60)
            current (+ now 3600)]
        (doseq [[index reset pct] [[0 completed 72] [1 current 99]]]
          (let [timestamp (str (java.time.Instant/ofEpochSecond (- now index)))
                payload (json/generate-string
                          {:rate_limits
                           {:five_hour {:used_percentage pct
                                        :resets_at reset}}})]
            (jdbc/execute!
              ds
              [(str "INSERT INTO context_snapshots "
                    "(timestamp,agent,session_id,payload) VALUES "
                    "(?,'claude-code','synthetic-history',?)")
               timestamp payload])
            (jdbc/execute!
              ds
              [(str "INSERT INTO usage_observations "
                    "(event_id,schema_version,observed_at,agent,window_key,"
                    "used_percentage,resets_at,publishable) "
                    "VALUES (?,1,?,'claude-code','five_hour',?,?,1)")
               (str "synthetic-history-" index) (* (- now index) 1000)
               pct reset])))
        (doseq [source [:legacy :normalized]]
          (is (= [72.0]
                 (binding [cch.forecast/*usage-source* source]
                   (#'cch.forecast/historical-final-pcts
                     "claude-code" :five-hour)))))))))

(deftest latest-reset-follows-observation-time-not-replay-insert-order
  (with-fresh-bg
    (fn []
      (let [ds {:dbtype "sqlite" :dbname (db/db-path)}
            now (-> (java.time.Instant/now) .getEpochSecond)
            observations [[now (+ now 7200) 31]
                          [(- now 3600) (+ now 3600) 12]]]
        ;; Insert newest first, then replay an older row. The older row has the
        ;; larger local id but must not replace the current reset.
        (doseq [[index [observed reset pct]] (map-indexed vector observations)]
          (jdbc/execute!
            ds
            [(str "INSERT INTO context_snapshots "
                  "(timestamp,agent,session_id,payload) VALUES "
                  "(?,'claude-code','synthetic-replay-order',?)")
             (str (java.time.Instant/ofEpochSecond observed))
             (json/generate-string
               {:rate_limits
                {:five_hour {:used_percentage pct :resets_at reset}}})])
          (jdbc/execute!
            ds
            [(str "INSERT INTO usage_observations "
                  "(event_id,schema_version,observed_at,agent,window_key,"
                  "used_percentage,resets_at,publishable) "
                  "VALUES (?,1,?,'claude-code','five_hour',?,?,1)")
             (str "synthetic-replay-order-" index) (* observed 1000)
             pct reset]))
        (doseq [source [:legacy :normalized]]
          (is (= (+ now 7200)
                 (binding [cch.forecast/*usage-source* source]
                   (#'cch.forecast/latest-resets-at
                     "claude-code" :five-hour)))))))))

;; ---------------------------------------------------------------------------
;; window-priors — both /usage and /forecast (statusline) MUST share this so
;; their projections agree. Regression: /usage used to call rate-bayes-
;; projection without window-info priors, falling back to its hardcoded 7d
;; defaults (μ=0.42) for the 5h window. Net effect: a 5h chart projection
;; that barely moved, even when /forecast's 5h projected ~22 pts above
;; current. (claude-code-hooks-z3w)
;; ---------------------------------------------------------------------------

(deftest window-priors-distinct-per-window
  (testing "5h seed prior is much larger than 7d (μ in %/hr units)"
    (with-redefs [cch.forecast/learned-prior (fn [_ _] nil)]
      (let [seven-day (#'cch.forecast/window-priors "claude-code" :seven-day)
            five-hour (#'cch.forecast/window-priors "claude-code" :five-hour)]
        (is (= 0.42 (:prior-mu seven-day)))
        (is (= 3.75 (:prior-mu five-hour))
            "5h prior must NOT silently default to the 7d rate — that was z3w")
        (is (< (:prior-mu seven-day) (:prior-mu five-hour)))))))

(deftest window-priors-applies-learned-when-available
  ;; The learned empirical-Bayes prior (per agent, per window) MUST reach the
  ;; projection as :prior-mu/:prior-sigma, replacing the cold-start seed.
  ;; Regression: window-priors used to `(merge base learned)`, leaving learned
  ;; under :mu/:sigma where downstream :prior-mu/:prior-sigma consumers dropped
  ;; it — the learned prior was dead code.
  (with-redefs [cch.forecast/learned-prior
                (fn [_ window-key]
                  (case window-key
                    :seven-day {:mu 0.99 :sigma 0.01}
                    :five-hour {:mu 5.5  :sigma 0.7}))]
    (let [seven-day (#'cch.forecast/window-priors "claude-code" :seven-day)
          five-hour (#'cch.forecast/window-priors "claude-code" :five-hour)]
      (is (= 0.99 (:prior-mu seven-day)) "learned prior reaches 7d as :prior-mu")
      (is (= 0.01 (:prior-sigma seven-day)))
      (is (= 5.5 (:prior-mu five-hour)) "learned prior reaches 5h as :prior-mu")
      (is (= 0.7 (:prior-sigma five-hour))))))

(deftest window-priors-falls-back-to-seed-without-history
  (testing "no learned prior → window-config cold-start seed is used"
    (with-redefs [cch.forecast/learned-prior (fn [_ _] nil)]
      (let [five-hour (#'cch.forecast/window-priors "claude-code" :five-hour)]
        (is (= 3.75 (:prior-mu five-hour)))
        (is (= 1.3 (:prior-sigma five-hour)))))))

(deftest build-current-window-projection-uses-window-specific-prior
  ;; Reproduce z3w. Build-current-window's projection bundle must carry the
  ;; same prior-mu/prior-sigma that compute-window-stats would pass — so the
  ;; /usage chart and the /forecast statusline agree.
  (let [captured (atom [])
        now (.getEpochSecond (java.time.Instant/now))
        reset (+ now 3600)]
    (with-redefs [cch.forecast/learned-prior          (fn [_ _] nil)
                  cch.forecast/latest-resets-at       (fn [_ _] reset)
                  cch.forecast/filtered-samples       (fn [& _] [{:ts now :pct 10.0 :resets-at reset}])
                  cch.forecast/raw-sample-count       (fn [_ _ _] 0)
                  cch.forecast/historical-final-pcts  (fn [_ _] nil)
                  cch.projections/rate-bayes-projection
                  (fn [_observed window-info]
                    (swap! captured conj (select-keys window-info
                                                     [:prior-mu :prior-sigma]))
                    {:proj 0.0})]
      (#'cch.forecast/build-current-window "claude-code" :five-hour)
      (let [pi (last @captured)]
        (is (= 3.75 (:prior-mu pi))
            "/usage's 5h projection must use the 5h prior, not the 7d default")
        (is (= 1.3 (:prior-sigma pi)))))))

(deftest cached-fit-serves-stale-fits-while-refitting-in-the-background
  (let [cache (atom {})
        calls (atom [])
        gate (promise)
        fit-fn (fn [previous]
                 (swap! calls conj (:gen previous))
                 (when previous @gate)
                 {:fitted-at 1000 :gen (inc (or (:gen previous) 0))})]
    (testing "the first fit is synchronous"
      (is (= 1 (:gen (cached-fit cache :k 1000 fit-fn)))))
    (testing "a fresh fit is reused"
      (is (= 1 (:gen (cached-fit cache :k 2000 fit-fn))))
      (is (= [nil] @calls)))
    (testing "an expired fit is served immediately; one refit starts"
      (let [later (+ 1000 86400 1)]
        (is (= 1 (:gen (cached-fit cache :k later fit-fn))))
        (is (= 1 (:gen (cached-fit cache :k later fit-fn))) "still the old fit")
        (deliver gate true)
        (loop [i 0]
          (when (and (< i 1000) (not= 2 (:gen (get @cache :k))))
            (Thread/sleep 10)
            (recur (inc i))))
        (is (= 2 (:gen (get @cache :k))) "the background refit replaced it")
        (is (= [nil 1] @calls) "exactly one background refit, warm-started")))))

(deftest statusline-and-local-web-use-the-same-window-summary
  (let [data (summary/build
               {:agent "claude-code" :window-key :seven-day
                :span-secs 604800 :resets-at 20000 :now 10000 :scope :local
                :observed [{:ts 8800 :pct 65.0} {:ts 10000 :pct 67.0}]
                :project (fn [_ _] {:proj 92.0 :p-cap 0.3})})]
    (with-redefs [cch.forecast/current-window (fn [_ _] data)
                  ledger/due? (constantly false)]
      (let [compact (#'cch.forecast/compute-window-stats "claude-code" :seven-day)
            web (usage/json-view (usage/build-data "claude-code" :seven-day)
                                 "claude-code" :seven-day)]
        (is (= 6.0 (:local_rate_phr compact) (:rate_phr web)))
        (is (= (:projected_pct compact) (get-in web [:projection :proj])))
        (is (= (:current_pct compact) (long (:last_pct web))))
        (is (= (:computed_at compact) (:now web)))
        (is (= (:observed_at compact) (:observed_at web)))
        (is (= (:scope compact) (:scope web)))
        (is (= (:age_secs compact) (:age_secs web)))))))

(deftest scoped-filtered-samples-matches-unscoped-filter-and-uses-covering-indexes
  (with-fresh-bg
    (fn []
      (let [ds {:dbtype "sqlite" :dbname (db/db-path)}
            now (* 360 (quot (.getEpochSecond (java.time.Instant/now)) 360))
            r1 (- now 7200)
            r2 (+ now 7200)
            since (str (java.time.Instant/ofEpochSecond (- r2 (* 7 86400))))
            rows [[(- now 9000) r1 20.0]
                  [(- now 8000) r1 35.0]
                  [(- now 3000) r2 10.0]
                  [(- now 2400) r2 8.0]   ;; stale dip — dropped by monotone filter
                  [(- now 1800) r2 15.0]
                  [(- now 1700) r2 16.0]  ;; same 360s bucket as -1800
                  [(- now 600)  r2 22.0]]]
        (doseq [[idx [ts reset pct]] (map-indexed vector rows)]
          (jdbc/execute!
            ds
            [(str "INSERT INTO usage_observations "
                  "(event_id,schema_version,observed_at,agent,window_key,"
                  "used_percentage,resets_at,publishable) "
                  "VALUES (?,1,?,'claude-code','seven_day',?,?,1)")
             (str "scoped-sample-" idx) (* ts 1000) pct reset]))
        (binding [cch.forecast/*usage-source* :normalized]
          (let [unscoped (->> (#'cch.forecast/filtered-samples "claude-code" since :seven-day)
                              (filterv #(= (:resets-at %) r2)))
                scoped   (#'cch.forecast/filtered-samples "claude-code" since :seven-day r2)]
            (is (= unscoped scoped)
                "resets_at pushdown must return identical monotone/bucketed samples")
            (is (= [10.0 15.0 22.0] (mapv :pct scoped))))
          (testing "normalized forecast queries use covering indexes"
            (let [plan-str (fn [sql]
                             (apply str (map :detail (db/query (str "EXPLAIN QUERY PLAN " sql)))))]
              (is (re-find #"COVERING INDEX idx_usage_observations_time"
                           (plan-str "SELECT resets_at FROM usage_observations WHERE window_key='seven_day' AND used_percentage>0 AND agent='claude-code' ORDER BY observed_at DESC, id DESC LIMIT 1")))
              (is (re-find #"COVERING INDEX idx_usage_observations_time"
                           (plan-str "SELECT COUNT(*) FROM usage_observations WHERE observed_at >= 0 AND window_key='seven_day' AND agent='claude-code'")))
              (is (re-find #"COVERING INDEX idx_usage_observations_window"
                           (plan-str (#'cch.forecast/historical-finals-sql "claude-code" :seven-day)))))))))))

(deftest build-current-window-fetches-historical-finals-once
  (let [finals-calls (atom 0)
        now (.getEpochSecond (java.time.Instant/now))
        reset (+ now 3600)]
    (with-redefs [cch.forecast/latest-resets-at      (fn [_ _] reset)
                  cch.forecast/filtered-samples      (fn [& _] [{:ts now :pct 10.0 :resets-at reset}])
                  cch.forecast/raw-sample-count      (fn [_ _ _] 1)
                  cch.forecast/model-projection      (fn [& _] nil)
                  cch.forecast/historical-final-pcts (fn [_ _]
                                                       (swap! finals-calls inc)
                                                       [80.0 90.0])]
      (let [bundle (#'cch.forecast/build-current-window "claude-code" :seven-day)]
        (is (= 1 @finals-calls) "build-current-window should query historical finals once, not twice")
        (is (some? bundle))))))

(deftest fleet-profile-cache-respects-ttl-and-clock-rollback
  (let [fits (atom 0)
        fake-db (str "/tmp/fleet-profile-cache-test-" (System/nanoTime) ".db")]
    (with-redefs [db/db-path (constantly fake-db)
                  cch.forecast/hourly-rows (fn [_ _] [])
                  cch.usage-model/fleet-harmonic-profile
                  (fn [_ _]
                    (swap! fits inc)
                    {:fit @fits})]
      (is (= {:fit 1} (#'cch.forecast/fleet-profile 10000)))
      (is (= {:fit 1} (#'cch.forecast/fleet-profile 13599))
          "within 3600s TTL reuses cached profile")
      (is (= {:fit 2} (#'cch.forecast/fleet-profile 13600))
          "at TTL boundary recomputes profile")
      (is (= {:fit 3} (#'cch.forecast/fleet-profile 12000))
          "clock rollback (now < cached ts) invalidates and recomputes"))))
