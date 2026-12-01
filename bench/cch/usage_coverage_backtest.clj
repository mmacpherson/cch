(ns cch.usage-coverage-backtest
  "Experimental paired native-reading replay. No production imports of candidates.

  Run with bench on the classpath. SQLite access requires an explicit snapshot
  path and opens mode=ro. Results contain raw targets and exclusion reasons;
  terminal readings are never described as unobserved reset-time truth."
  (:require [cch.numeric :as num]
            [cch.usage-baselines :as base]
            [cch.usage-eval :as ev]
            [cch.usage-model :as model])
  (:import [java.sql DriverManager]
           [java.time ZoneId]))

(def policy
  "Near-reset means <=2h for 7d, <=15m
  for 5h; horizons are forecast lead times, independently of elapsed strata."
  {:seven-day {:step-secs 43200 :near-reset-secs 7200 :min-train-windows 5}
   :five-hour {:step-secs 1800 :near-reset-secs 900 :min-train-windows 20}})

(defn snapshot-readings [path]
  (when-not (.isFile (java.io.File. path))
    (throw (ex-info "An existing read-only SQLite snapshot is required" {})))
  (Class/forName "org.sqlite.JDBC")
  (with-open [connection (DriverManager/getConnection (str "jdbc:sqlite:file:" path "?mode=ro"))
              statement (.createStatement connection)
              result (.executeQuery statement
                        (str "SELECT agent,window_key,observed_at/1000.0,used_percentage,resets_at "
                             "FROM usage_observations ORDER BY observed_at,id"))]
    (loop [cells {} excluded {}]
      (if-not (.next result)
        {:cells cells :excluded excluded}
        (let [cell [(.getString result 1) ({"seven_day" :seven-day "five_hour" :five-hour}
                                           (.getString result 2))]
              row [(.getDouble result 3) (.getDouble result 4) (.getDouble result 5)]
              reason (cond
                       (not (#{"claude-code" "codex" "agy"} (first cell))) :unsupported-agent
                       (nil? (second cell)) :unsupported-window
                       (not (every? #(Double/isFinite (double %)) row)) :nonfinite
                       (not (<= 0.0 (second row) 100.0)) :percentage-outside-meter)]
          (if reason
            (recur cells (update excluded reason (fnil inc 0)))
            (recur (update cells cell (fnil conj []) row) excluded)))))))

(defn raw-before
  "Strict cutoff; a reading learned at the origin is not yet available."
  [rows cutoff]
  (let [rows (vec rows)
        index (loop [lo 0 hi (count rows)]
                (if (< lo hi)
                  (let [mid (quot (+ lo hi) 2)]
                    (if (< (double (first (rows mid))) cutoff)
                      (recur (inc mid) hi) (recur lo mid))) lo))]
    (subvec rows 0 index)))

(defn observed-before [observations agent rows spec cutoff]
  ;; Rebuild on the prefix. Future reset clustering/positive readings must not
  ;; retroactively activate zeros or determine an uncertain start at this origin.
  (let [data (observations agent (raw-before rows cutoff) spec)]
    (doseq [{:keys [known t1] :as interval} (:intervals data)]
      (when-not (and (number? known) (< known cutoff) (<= t1 known))
        (throw (ex-info "Observation adapter leaked a future interval" {:interval interval :cutoff cutoff}))))
    (when-not (every? #(< (:ts %) cutoff) (:readings data))
      (throw (ex-info "Observation adapter leaked a future reading" {:cutoff cutoff})))
    data))

(defn hourly-before [rows cutoff]
  (->> (raw-before rows cutoff)
       (reduce (fn [out [ts pct reset]]
                 (update out [reset (* 3600 (long (Math/floor (/ ts 3600.0))))]
                         (fnil max 0.0) pct)) {})
       (map (fn [[[reset hour] pct]] {:resets-at reset :hour hour :pct pct}))
       (sort-by :hour) vec))

(defn- series-before [rows spec cutoff]
  (model/hour-series (model/windows (hourly-before rows cutoff) spec) cutoff))

(defn horizon-stratum [seconds]
  (cond (<= seconds 3600) :up-to-1h (<= seconds 21600) :1-to-6h
        (<= seconds 86400) :6-to-24h (<= seconds 259200) :1-to-3d :else :over-3d))

(defn terminal-gap-stratum [seconds]
  (cond (neg? seconds) :after-advertised-reset (<= seconds 900) :up-to-15m
        (<= seconds 7200) :15m-to-2h (<= seconds 86400) :2-to-24h :else :over-24h))

(def ^:private native-cap-predicate
  (delay (requiring-resolve 'cch.usage-intervals/capped?)))

(defn capped-meter?
  "Share the native model's representation policy without eagerly importing
  the experimental candidate. Fractional and unknown laws stay strictly raw."
  [pct measurement]
  (if (= :native-integer (:kind measurement))
    (@native-cap-predicate measurement pct)
    (>= pct 100.0)))

(defn- terminal-reading [readings measurement]
  (or (first (filter #(capped-meter? (:pct %) measurement) readings)) (last readings)))

(defn- window-origins [readings step measurement]
  (range (* step (inc (long (Math/floor (/ (:ts (first readings)) step)))))
         (:ts (terminal-reading readings measurement)) step))

(defn native-cases
  "Terminal native-reading endpoints with a fixed origin grid. Full data chooses
  evaluation endpoints only; every origin's available counter/reset is rebuilt.
  All attempted origins survive as eligible cases or explicit exclusions.
  Optional cell/window/origin budgets select bounded feasibility pilots and
  report omitted origin counts. Omit budgets for the full requested cohorts."
  [observations cells & {:keys [now min-train-windows only max-windows max-origins-per-window]
                         :or {now Double/POSITIVE_INFINITY}}]
  (reduce
    (fn [out [[agent window-key :as cell] rows]]
      (if (and only (not (only cell)))
        (update out :excluded conj {:cell cell :reason :outside-selected-cells :raw-readings (count rows)})
        (let [spec (model/specs window-key)
              {:keys [step-secs near-reset-secs] :as p} (policy window-key)
              full (try {:data (observations agent (raw-before rows now) spec)}
                        (catch Exception error {:unsupported (.getMessage error)}))
              ;; Cache only small counts, not every large historical view.
              training-count (memoize
                               (fn [refit]
                                 (let [data (observed-before observations agent rows spec refit)]
                                   (count (set (map :reset (filter #(< (:reset %) refit) (:readings data))))))))]
          (if-let [reason (:unsupported full)]
            (update out :excluded conj {:cell cell :reason :unsupported-observation-contract :detail reason
                                        :raw-readings (count rows)})
            (let [groups (vec (sort-by key (group-by :reset (:readings (:data full)))))
                  selected (if max-windows (vec (take-last max-windows groups)) groups)
                  skipped (take (- (count groups) (count selected)) groups)
                  out (-> out
                          (assoc-in [:diagnostics cell] (:diagnostics (:data full)))
                          (update :excluded into
                                  (for [[reset readings] skipped]
                                    {:cell cell :reset reset :reason :pilot-window-budget
                                     :origin-count (count (window-origins readings step-secs (:measurement (:data full))))})))
                  out (cond-> out (empty? groups)
                        (update :excluded conj {:cell cell :reason :no-accepted-readings :raw-readings (count rows)}))]
              (reduce
                (fn [out [reset readings]]
                  (let [terminal (terminal-reading readings (:measurement (:data full)))
                        start (- reset (:span-secs spec))
                        all-origins (window-origins readings step-secs (:measurement (:data full)))
                        origins (if max-origins-per-window (take-last max-origins-per-window all-origins) all-origins)
                        omitted (- (count all-origins) (count origins))
                        out (cond-> out (pos? omitted)
                              (update :excluded conj {:cell cell :reset reset :reason :pilot-origin-budget :origin-count omitted}))]
                    (if (empty? origins)
                      (update out :excluded conj {:cell cell :reset reset :reason :no-origin-before-terminal})
                      (reduce
                        (fn [out origin]
                          (let [available (observed-before observations agent rows spec origin)
                                current (last (:readings available))
                                refit (* 86400 (long (Math/floor (/ origin 86400.0))))
                                required (or min-train-windows (:min-train-windows p))
                                ntrain (if (zero? required) 0 (training-count refit))
                                base-case {:cell cell :win [cell reset] :reset reset :start start
                                           :week (long (Math/floor (/ start 604800.0)))
                                           :origin origin :refit refit :target-ts (:ts terminal) :target-pct (:pct terminal)
                                           :measurement (:measurement (:data full))
                                           :hours (/ (- origin start) 3600.0) :endpoint :terminal-native-reading
                                           :capped-terminal? (capped-meter? (:pct terminal) (:measurement (:data full)))
                                           :terminal-gap-secs (- reset (:ts terminal))
                                           :near-reset? (<= 0 (- reset (:ts terminal)) near-reset-secs)
                                           :horizon-stratum (horizon-stratum (- (:ts terminal) origin))
                                           :terminal-gap-stratum (terminal-gap-stratum (- reset (:ts terminal)))}
                                reason (cond
                                         (nil? current) :no-known-reading
                                         (> (Math/abs (- (:reset current) reset)) (:cluster-secs spec)) :other-counter-at-origin
                                         (capped-meter? (:pct current) (:measurement available)) :already-capped
                                         (> (:ts terminal) (:reset current)) :target-after-origin-advertised-reset
                                         (< ntrain required) :insufficient-training)]
                            (if reason
                              (update out :excluded conj (assoc base-case :reason reason))
                              (update out :cases conj (assoc base-case :id [cell origin (:ts terminal)]
                                                            :current-pct (:pct current) :origin-reset (:reset current))))))
                        out origins))))
                out selected))))))
    {:cases [] :excluded [] :diagnostics {} :input-readings (reduce + (map count (vals cells)))
     :selection {:only only :max-windows max-windows :max-origins-per-window max-origins-per-window}}
    (sort-by key cells)))

(defn forecast-seed [master arm case-id]
  (bit-and Long/MAX_VALUE (long (hash [master arm case-id]))))

(defn- boundary-tolerance [a b]
  (* 4.0 (Math/ulp (double (max 1.0 (Math/abs (double a)) (Math/abs (double b)))))))

(defn- covered? [lo y hi]
  (<= (- lo (boundary-tolerance lo y)) y (+ hi (boundary-tolerance hi y))))

(defn score
  "Score raw observed percentages, with predictive meters capped at 100. No ±1%
  coverage widening or rounding of AGY outcomes. Four ULPs handle only floating
  boundary representation error. Returned draws are omitted."
  ([forecast y] (score forecast y nil))
  ([forecast y measurement]
  (let [draws (double-array (sort (map #(min 100.0 (double %)) (:draws forecast))))
        n (alength draws)]
    (when (or (zero? n) (not (every? #(Double/isFinite (double %)) draws)))
      (throw (ex-info "Forecast has no finite draws" {:reason :invalid-forecast})))
    (let [q #(num/quantile draws %) median (q 0.5)
          p-cap (/ (double (count (filter #(capped-meter? % measurement) draws))) n)
          cap (if (capped-meter? y measurement) 1.0 0.0)]
      {:crps (model/crps draws y 100.0) :mae (Math/abs (- median y))
       :cov50 (if (covered? (q 0.25) y (q 0.75)) 1.0 0.0)
       :cov90 (if (covered? (q 0.05) y (q 0.95)) 1.0 0.0)
       :brier (Math/pow (- p-cap cap) 2) :p-cap p-cap :target-pct y
       :target-capped? (pos? cap)}))))

(defn- fit-convergence [diagnostics]
  (cond
    (not (contains? diagnostics :converged?)) :unknown
    (false? (:converged? diagnostics)) :nonconverged
    (not (true? (:converged? diagnostics))) :unknown
    (and (number? (:objective diagnostics))
         (or (not (Double/isFinite (double (:objective diagnostics))))
             (>= (double (:objective diagnostics)) 1e299))) :invalid-objective
    :else :converged))

(defn legacy-adapter []
  {:fit (fn [{:keys [train-raw spec train-profile zone refit]}]
          ;; This harness is serial. Capture the existing optimizer's result
          ;; without changing R8's objective, options, or fitted parameters;
          ;; restore its Var before another arm runs, including on exceptions.
          (let [optimizer num/nelder-mead diagnostics (atom nil)
                fitted (with-redefs
                         [num/nelder-mead
                          (fn [objective initial & options]
                            (let [evaluations (volatile! 0)
                                  result (apply optimizer
                                                (fn [x] (vswap! evaluations inc) (objective x))
                                                initial options)
                                  opts (apply hash-map options)]
                              (reset! diagnostics {:iterations (:iterations result) :objective (:fx result)
                                                   :evaluations @evaluations :max-iter (:max-iter opts)
                                                   :tolerance (:tol opts)
                                                   :converged? (< (:iterations result) (:max-iter opts))})
                              result))]
                         (base/fit-drift (base/training-blocks (series-before train-raw spec refit)
                                                             refit train-profile zone spec (:fit-lookback-secs spec))))]
            (assoc fitted :diagnostics @diagnostics)))
   :predict (fn [params {:keys [origin-raw spec profile zone origin target-ts current-pct origin-reset]} seed n]
              (let [series (series-before origin-raw spec origin)
                    [_ cur] (base/blocks-so-far series (- origin-reset (:span-secs spec)) origin profile zone spec)
                    hist (base/training-blocks series origin profile zone spec (:fit-lookback-secs spec))
                    done (if (seq cur) (pop hist) hist)]
                (base/forecast-drift params profile zone spec done cur origin target-ts current-pct :seed seed :n n)))})

(defn interval-adapter
  "Resolve the experimental candidate only when explicitly requested."
  [& {:keys [max-iter coarse-phase-policy] :or {max-iter 3000}}]
  (let [prepare (requiring-resolve 'cch.usage-intervals/prepare)
        fit (requiring-resolve 'cch.usage-intervals/fit)
        forecast (requiring-resolve 'cch.usage-intervals/forecast-path)]
    {:fit (fn [{:keys [train-data train-profile zone spec refit]}]
            (fit (prepare train-data train-profile zone spec
                          :since (when-let [lookback (:fit-lookback-secs spec)] (- refit lookback)))
                 :max-iter max-iter))
     :predict (fn [params {:keys [origin-data profile zone spec origin target-ts current-pct]} seed n]
                (let [path (forecast params profile zone spec (prepare origin-data profile zone spec
                                                              :since (when-let [lookback (:fit-lookback-secs spec)] (- origin lookback)))
                                     origin target-ts current-pct :seed seed :n n :path? false
                                     :coarse-phase-policy coarse-phase-policy)]
                  (if (map? path) path (last path))))}))

(defn replay
  "Both arms get identical raw prefixes/profile/refit/origin/endpoints. Adapter
  failures are retained; only complete paired cases enter aggregate comparison.
  No pmap: tiny pilots must establish fit/runtime feasibility first."
  [observations cells cases adapters & {:keys [zone seed n profile-at]
                                       :or {zone (ZoneId/systemDefault) seed 17 n 1000}}]
  (let [profiles (memoize (or profile-at
                            (fn [t] (model/fleet-harmonic-profile
                                      (into {} (for [[cell rows] cells]
                                                 [cell (series-before rows (model/specs (second cell)) t)])) zone))))
        fits (atom {})]
    (mapv
      (fn [{:keys [cell origin refit target-pct id] :as case}]
        (let [[agent window-key] cell rows (cells cell) spec (model/specs window-key)
              context (merge case {:spec spec :zone zone :profile (profiles origin) :train-profile (profiles refit)
                                   :train-raw (raw-before rows refit) :origin-raw (raw-before rows origin)
                                   :train-data (when-not (every? #(contains? @fits [% cell refit]) (keys adapters))
                                                 (observed-before observations agent rows spec refit))
                                   :origin-data (observed-before observations agent rows spec origin)})]
          (assoc case :arms
                 (into {}
                       (for [[arm {:keys [fit predict]}] (sort-by key adapters)]
                         [arm (try
                                (let [key [arm cell refit]
                                      fitted (if (contains? @fits key) (@fits key)
                                                 (let [started (System/nanoTime) value (fit context)
                                                       entry {:params value :fit-ms (/ (- (System/nanoTime) started) 1e6)}]
                                                   (swap! fits assoc key entry) entry))
                                      arm-seed (forecast-seed seed arm id)
                                      started (System/nanoTime)
                                      result (predict (:params fitted) context arm-seed n)]
                                  (assoc (score result target-pct (or (:measurement case) (get-in context [:origin-data :measurement]))) :status :ok :seed arm-seed
                                         :fit-ms (:fit-ms fitted) :fit-diagnostics (:diagnostics (:params fitted))
                                         :fit-convergence (fit-convergence (:diagnostics (:params fitted)))
                                         :forecast-ms (/ (- (System/nanoTime) started) 1e6)
                                         :phase-policy (:phase-policy result)
                                         :measurement (get-in context [:origin-data :measurement])))
                                (catch Exception error
                                  {:status :unsupported :reason (or (:reason (ex-data error)) :adapter-failure)
                                   :detail (.getMessage error)}))])))))
      cases)))

(defn summarize
  "Convergence-gated window/week clustered estimates with fixed agent weights.
  Execution-only scores stay separate; unknown convergence is never accepted.
  Paired deltas align by case id, never positional zip after an arm fails."
  [rows arms]
  (let [paired (filterv #(every? (fn [arm] (= :ok (get-in % [:arms arm :status]))) arms) rows)
        converged (filterv #(every? (fn [arm] (= :converged (fit-convergence (get-in % [:arms arm :fit-diagnostics])))) arms) paired)
        groups (group-by #(second (:cell %)) converged)
        estimator (ev/agent-weighted ev/agent-weights)
        summarize-group
        (fn [window-key rows]
          (let [scored (into {} (for [arm arms]
                                 [arm (mapv #(merge % {:agent (first (:cell %))} (get-in % [:arms arm])) rows)]))]
            {:n-cases (count rows) :n-windows (count (distinct (map :win rows)))
             :calendar-weeks (count (distinct (map :week rows)))
             :present-agents (set (map #(first (:cell %)) rows))
             :levels (into {} (for [arm arms]
                                [arm (into {} (for [metric [:crps :mae :cov50 :cov90 :brier]]
                                               [metric (ev/level (scored arm) window-key metric :estimator estimator)]))]))
             :paired-deltas (when (= 2 (count arms))
                              (into {} (for [metric [:crps :mae :cov50 :cov90 :brier]]
                                         [metric (ev/paired (scored (second arms)) (scored (first arms))
                                                            window-key metric :estimator estimator)])))}))]
    {:attempted (count rows) :paired (count paired) :paired-excluded (- (count rows) (count paired))
     :converged-paired (count converged) :convergence-excluded (- (count paired) (count converged))
     :aggregate-eligibility :all-arms-explicitly-converged
     :fit-convergence-counts (frequencies (for [row rows arm arms]
                                           [arm (if (= :ok (get-in row [:arms arm :status]))
                                                  (fit-convergence (get-in row [:arms arm :fit-diagnostics]))
                                                  :unavailable)]))
     :execution-only-groups (into {} (for [[window-key rs] (group-by #(second (:cell %)) paired)]
                                      [window-key (summarize-group window-key rs)]))
     :primary :seven-day :guardrail :five-hour :arm-order arms :delta-convention :second-minus-first
     :uncertainty {:method :calendar-week-moving-block-bootstrap :block-weeks 2 :minimum-weeks-for-interval 6}
     :comparison {:baseline :r8-hourly-endpoint :candidate :intervals-with-legacy-fleet-profile
                  :refits :shared-daily-floor :profile :legacy-fleet-recomputed-at-origin
                  :outcome :terminal-native-reading :coverage :observed-meter-with-four-ulp-boundary-tolerance} :fixed-agent-weights ev/agent-weights
     :agents (frequencies (map #(first (:cell %)) converged))
     :execution-agents (frequencies (map #(first (:cell %)) paired))
     :arm-status-counts (frequencies (for [row rows arm arms]
                                      [arm (get-in row [:arms arm :status]) (get-in row [:arms arm :reason])]))
     :groups (into {} (for [[window-key rs] groups]
                       [window-key (assoc (summarize-group window-key rs)
                                          :near-reset (summarize-group window-key (filterv :near-reset? rs))
                                          :by-horizon (into {} (for [[h xs] (group-by :horizon-stratum rs)] [h (summarize-group window-key xs)]))
                                          :by-terminal-gap (into {} (for [[gap xs] (group-by :terminal-gap-stratum rs)] [gap (summarize-group window-key xs)])))]))}))

(defn observation-inventory
  "One observation-layer pass per cell, without fitting or forecasting."
  [observations cells]
  (into {}
        (for [[[agent window-key :as cell] rows] (sort-by key cells)]
          [cell (try
                  (let [started (System/nanoTime)
                        data (observations agent rows (model/specs window-key))
                        terminals (for [[reset rs] (group-by :reset (:readings data))
                                        :let [r (terminal-reading rs (:measurement data))]]
                                    {:reset reset :ts (:ts r) :pct (:pct r)})]
                    {:raw-readings (count rows) :accepted-readings (count (:readings data))
                     :intervals (count (:intervals data)) :windows (count terminals)
                     :measurement (:measurement data) :diagnostics (:diagnostics data)
                     :fractional-readings (count (filter #(not (== (second %) (Math/rint (double (second %))))) rows))
                     :capped-windows (count (filter #(capped-meter? (:pct %) (:measurement data)) terminals))
                     :terminal-gap-counts (frequencies (map #(terminal-gap-stratum (- (:reset %) (:ts %))) terminals))
                     :observation-ms (/ (- (System/nanoTime) started) 1e6)})
                  (catch Exception error {:raw-readings (count rows) :status :unsupported
                                          :detail (.getMessage error)}))])))


(defn evaluate
  "Run an explicitly selected plan and retain cases, all exclusions, seeds,
  timing and clustered summaries. Reports belong under /tmp, outside the repo."
  [observations cells plan adapters & {:as options}]
  (let [started (System/nanoTime)
        rows (apply replay observations cells (:cases plan) adapters (mapcat identity options))]
    {:cohorts policy :selection (:selection plan)
     :options {:seed (get options :seed 17) :n (get options :n 1000)
               :zone (str (get options :zone (ZoneId/systemDefault)))}
     :input-readings (:input-readings plan) :observation-diagnostics (:diagnostics plan)
     :excluded (:excluded plan)
     :excluded-record-counts (frequencies (map :reason (:excluded plan)))
     :excluded-origin-counts (reduce (fn [out {:keys [origin origin-count reason]}]
                                      (update out reason (fnil + 0) (or origin-count (if origin 1 0))))
                                    {} (:excluded plan))
     :rows rows :summary (summarize rows (vec (keys adapters)))
     :runtime-ms (/ (- (System/nanoTime) started) 1e6)}))
