(ns cch.usage-stan-interval
  "Experimental contract-v1 interval export for Stan's continuous R8 candidate.

  This does not replace cch.usage-stan, the legacy Gamma resource, the weekly
  job, or production forecasting. The authoritative observation/clock layer
  is cch.usage-intervals. No hourly count allocation or delta rounding occurs."
  (:require [cch.usage-intervals :as intervals]
            [cheshire.core :as json]
            [cch.usage-model :as model]
            [cch.usage-model-context :as context]))

(def ^:private uniform-profile (vec (repeat 168 1.0)))
(def ^:private type-index {:seven-day 1 :five-hour 2})

(def ^:private default-centers
  {:seven-day {:c 1.0 :kappa 1.0 :pi 0.5 :s 0.5 :h 7.0}
   :five-hour {:c 1.0 :kappa 1.0 :pi 0.5 :s 0.5 :h 7.0}})

(defn- unconstrained [{:keys [c kappa pi s h]}]
  (when-not (and (every? #(and (number? %) (Double/isFinite (double %)) (pos? %)) [c kappa s h])
                 (number? pi) (< 0 pi 1))
    (throw (ex-info "Invalid R8 prior center" {})))
  [(Math/log c) (Math/log kappa) (Math/log (/ pi (- 1.0 pi))) (Math/log s) (Math/log h)])

(defn- csr [groups]
  (vec (reductions + 1 (map count groups))))

(defn- boundary-at? [zone spec t]
  (and (zero? (mod (double t) 3600.0)) (model/block-start? zone spec (long t))))

(defn- continuation-context [cell data zone spec]
  (let [last-interval (peek (:intervals data))
        filter-time (:t1 last-interval)
        reading (or (peek (:readings data))
                    (when (and (:raw-end-pct last-interval) (:reset last-interval))
                      {:ts filter-time :pct (:raw-end-pct last-interval) :reset (:reset last-interval)}))
        anchor (when reading
                 (assoc (select-keys reading [:ts :pct :reset])
                        :level (when (= :native-integer (get-in data [:measurement :kind]))
                                 (intervals/resolved-native-level (:pct reading)))))
        bounds {:first-time (:t0 (first (:intervals data))) :filter-time filter-time
                :last-reading-time (:ts reading) :reset (:reset reading)}]
    {:cell cell :measurement (:measurement data) :anchor anchor :filter-time filter-time
     :filter-phase (if (boundary-at? zone spec filter-time) :before-boundary-transition :inside-block)
     :zone-id (.getId ^java.time.ZoneId zone)
     :spec (select-keys spec [:block-hours :anchor-hour :span-secs :path-step-secs])
     :input-context (context/input-context data bounds)}))

(defn- prepare-cell [cell observation-data zone spec order]
  (let [ivs (vec (:intervals observation-data))
        unit (get-in observation-data [:measurement :unit-pct])]
    (when-not (and (= 1 (:version observation-data))
                   (#{:native-integer :cumulative-floor} (get-in observation-data [:measurement :kind]))
                   (number? unit) (= 1.0 (double unit)))
      (throw (ex-info "Stan interval export requires observation contract v1 with 1% cumulative levels"
                      {:cell cell})))
    (doseq [{:keys [t0 t1 count censor start-range]} ivs]
      (when-not (and (every? #(and (number? %) (Double/isFinite (double %))) [t0 t1])
                     (< t0 t1) (integer? count) (<= 0 count 100) (#{:exact :at-least} censor)
                     (or (nil? start-range)
                         (and (= 2 (clojure.core/count start-range))
                              (every? #(and (number? %) (Double/isFinite (double %))) start-range)
                              (= t0 (first start-range))
                              (< (first start-range) (second start-range))
                              (<= (second start-range) t1))))
        (throw (ex-info "Invalid interval count constraint" {:cell cell}))))
    (doseq [[a b] (partition 2 1 ivs)]
      (when (> (:t1 a) (:t0 b))
        (throw (ex-info "Overlapping interval constraints" {:cell cell}))))
    (let [clock (intervals/block-pieces uniform-profile zone spec (:t0 (first ivs)) (:t1 (peek ivs)))
          starts (double-array (map :t0 clock))
          block-of (fn [t]
                     (let [i (java.util.Arrays/binarySearch starts (double t))]
                       (if (neg? i) (- (- i) 2) i)))
          observations
          (mapv (fn [{:keys [t0 t1 start-range] :as iv}]
                  (let [branches (if start-range
                                   (intervals/quadrature-branches uniform-profile zone spec start-range t1 :order order)
                                   [{:weight 1.0 :start t0 :observed-pieces
                                     (intervals/block-pieces uniform-profile zone spec t0 t1)}])]
                    (assoc iv :branches
                           (mapv (fn [branch]
                                   (update branch :observed-pieces
                                           #(mapv (fn [piece] (assoc piece :clock-block (block-of (:t0 piece)))) %)))
                                 branches))))
                ivs)
          used-blocks (vec (sort (distinct (for [iv observations branch (:branches iv)
                                                piece (:observed-pieces branch)] (:clock-block piece)))))
          compact (zipmap used-blocks (range 1 (inc (count used-blocks))))]
      (doseq [iv observations]
        (when-not (< (Math/abs (- 1.0 (reduce + (map :weight (:branches iv))))) 1e-9)
          (throw (ex-info "Reset quadrature weights do not sum to one" {:cell cell}))))
      {:cell cell :continuation (continuation-context cell observation-data zone spec)
       :block-gap (vec (cons 1 (map - (rest used-blocks) used-blocks)))
       :observations
       (mapv (fn [iv]
               (assoc iv :end-block (compact (block-of (Math/nextDown (double (:t1 iv)))))
                      :branches
                      (mapv (fn [branch]
                              (update branch :observed-pieces
                                      #(mapv (fn [piece] (assoc piece :block (compact (:clock-block piece)))) %)))
                            (:branches iv)))) observations)})))

(defn fit-data
  "Export already cutoff-safe observation-v1 maps keyed by [agent window].
  Caller owns origin filtering and supplies window specs. The optional
  :prior-centers are natural R8 maps by window type, not legacy Gamma theta.
  :initial-profile centers the shared daily harmonic profile; it is refit by
  Stan. All reset branches share the same latent pace at a given clock block.
  Unobserved blocks are analytically marginalized through AR1 gap powers."
  [observations-by-cell zone specs & {:keys [quadrature-order prior-centers initial-profile n-daily]
                                    :or {quadrature-order 5 prior-centers default-centers
                                         initial-profile uniform-profile n-daily 4}}]
  (when-not (and (#{3 5 9} quadrature-order) (= 168 (count initial-profile))
                 (every? #(and (number? %) (pos? %) (Double/isFinite (double %))) initial-profile)
                 (integer? n-daily) (<= 1 n-daily 11))
    (throw (ex-info "Invalid interval export profile or quadrature settings" {})))
  (let [prepared (mapv (fn [[cell obs]]
                         (when-not (and (type-index (second cell)) (get specs (second cell)))
                           (throw (ex-info "Unknown interval window type" {:cell cell})))
                         (prepare-cell cell obs zone (get specs (second cell)) quadrature-order))
                       (sort-by key (filter #(seq (:intervals (val %))) observations-by-cell)))
        _ (when (empty? prepared) (throw (ex-info "No interval observations to export" {})))
        block-starts (vec (butlast (reductions + 1 (map #(count (:block-gap %)) prepared))))
        prepared (mapv (fn [p start]
                         (update p :observations
                                 (fn [ivs]
                                   (mapv (fn [iv]
                                           (-> iv (update :end-block + (dec start))
                                               (update :branches
                                                       #(mapv (fn [branch]
                                                                (update branch :observed-pieces
                                                                        (fn [pieces]
                                                                          (mapv (fn [piece] (update piece :block + (dec start))) pieces)))) %)))) ivs))))
                       prepared block-starts)
        obs-groups (mapv :observations prepared)
        observations (vec (mapcat identity obs-groups))
        branch-groups (mapv :branches observations)
        branches (vec (mapcat identity branch-groups))
        piece-groups (mapv :observed-pieces branches)
        pieces (vec (mapcat identity piece-groups))
        hour-groups (mapv :hours pieces)
        hours (vec (mapcat identity hour-groups))]
    {:model :r8-continuous-interval-v1 :observation-contract 1
     :quadrature-order quadrature-order
     :cells (mapv :cell prepared)
     :state-model :continuous-ar1-negative-binomial
     :cell-contexts (mapv :continuation prepared)
     :data {:C (count prepared) :T 2
            :ctype (mapv #(type-index (second (:cell %))) prepared)
            :x0 (mapv #(unconstrained (get prior-centers %)) [:seven-day :five-hour])
            :B (reduce + (map #(count (:block-gap %)) prepared))
            :cell_block_start block-starts
            :cell_block_len (mapv #(count (:block-gap %)) prepared)
            :block_gap (vec (mapcat :block-gap prepared))
            :N (count observations) :cell_obs_start (vec (butlast (csr obs-groups)))
            :cell_obs_len (mapv count obs-groups)
            :observed_count (mapv :count observations)
            :censored (mapv #(if (= :at-least (:censor %)) 1 0) observations)
            :end_block (mapv :end-block observations)
            :Q (count branches) :branch_ptr (csr branch-groups)
            :branch_weight (mapv :weight branches)
            :P (count pieces) :piece_ptr (csr piece-groups)
            :piece_block (mapv :block pieces)
            :H (count hours) :hour_ptr (csr hour-groups)
            :hbin (mapv #(inc (first %)) hours) :live (mapv second hours)
            :n_daily n-daily :g_init (mapv #(Math/log %) initial-profile)
            :likelihood_enabled 1}}))

(defn write-fit-data
  "Write only to an explicitly supplied experimental path. No default or
  scheduled destination is used, and no production model is replaced."
  [path observations-by-cell zone specs & options]
  (let [export (apply fit-data observations-by-cell zone specs options)]
    (spit path (json/generate-string (:data export)))
    (dissoc export :data)))
