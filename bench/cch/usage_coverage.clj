(ns cch.usage-coverage
  "Experimental observation layer for R8; never loaded by production.

  Run fixtures with clojure -Sdeps '{:paths [\"src\" \"bench\" \"test\"]}'
  -M -e '(require (quote cch.usage-coverage-test))
         (clojure.test/run-tests (quote cch.usage-coverage-test))'.

  Cumulative readings constrain totals over intervals, including gaps in
  reading presence. Outside those intervals demand is unobserved, not zero.
  The exact count filter is a feasibility experiment, not a fitted candidate:
  AGY fractional increments, cap censoring, uncertain starts/early resets,
  profile fitting, numerical stabilization and rolling replay remain open."
  (:require [cch.numeric :as num]
            [cch.usage-baselines :as base]
            [cch.usage-model :as model]))

(defn observations
  "Raw readings [[epoch-second pct resets-at] ...] to interval constraints.

  Reset jitter is canonicalized as in model/windows. Below-maximum readings
  are stale and never become interval endpoints. Equal-valued readings are
  retained: they establish a zero *total* over their interval. No exposure is
  inferred after the last reading or between resets. First counts are from
  the nominal accounting start and explicitly marked :scheduled-start;
  their true start needs auditing before production use. Each accepted raw
  endpoint is retained separately as :readings, not collector uptime.

  A total reaching the cap is a lower bound on latent demand and marked
  :censored?. Fractional totals are preserved (AGY), never rounded."
  [readings {:keys [span-secs cluster-secs]}]
  (let [canon (loop [[r & more] (sort (distinct (map #(nth % 2) readings)))
                     prev nil first-r nil out {}]
                (if (nil? r) out
                    (let [c (if (and prev (<= (- r prev) cluster-secs)) first-r r)]
                      (recur more r c (assoc out r c)))))
        by-window (group-by #(canon (nth % 2)) readings)]
    (->> by-window
         (mapcat
           (fn [[reset rows]]
             (let [start (- reset span-secs)]
               (:out
                 (reduce
                   (fn [{:keys [prev out] :as state} [ts pct _]]
                     (let [pct (double pct)]
                       (if (or (< ts start) (>= ts reset)
                               (and prev (< pct (second prev))))
                         state
                         {:prev [ts pct]
                          :out (conj out
                                     {:reset reset :ts ts :pct pct
                                      :interval (when (and (<= (or (first prev) start) ts)
                                                           (< (or (second prev) 0.0) 100.0))
                                                  {:t0 (or (first prev) start) :t1 ts
                                                   :total (- pct (or (second prev) 0.0))
                                                   :known ts :reset reset
                                                   :baseline (if prev :reading :scheduled-start)
                                                   :censored? (>= pct 100.0)})})})))
                   {:prev nil :out []} (sort-by first rows))))))
         (sort-by (juxt :ts :reset))
         ((fn [xs] {:readings (mapv #(dissoc % :interval) xs)
                     :intervals (vec (keep :interval xs))})))))

(defn- segments
  "Block pieces, including whether a new R8 block begins at the right edge.
  Profile mass integrates over hours, then pools exactly within each block."
  [prof zone spec t0 t1]
  (loop [t t0 out []]
    (if (>= t t1) out
        (let [end (min t1 (* 3600 (inc (quot t 3600))))
              piece {:mass (model/mass prof zone t end)
                     :boundary? (and (zero? (mod end 3600))
                                     (model/block-start? zone spec end))}
              out (if (or (empty? out) (:boundary? (peek out)))
                    (conj out piece)
                    (conj (pop out) (update piece :mass + (:mass (peek out)))))]
          (recur end out)))))

(defn- emissions
  "NB pmfs for 0..limit given pace, with zero mass a point mass at zero."
  [mass limit {:keys [c kappa pi]}]
  (let [r (* kappa mass)]
    (mapv (fn [u]
            (if (zero? mass)
              (double-array (into [1.0] (repeat limit 0.0)))
              (let [ct (* (/ c pi) (Math/exp u))
                    lp (- (Math/log ct) (Math/log (+ kappa ct)))
                    lq (- (Math/log kappa) (Math/log (+ kappa ct)))]
                (double-array
                  (map (fn [y]
                         (Math/exp (+ (- (num/log-gamma (+ y r))
                                        (num/log-gamma r) (num/log-gamma (inc y)))
                                      (* r lq) (* y lp))))
                       (range (inc limit)))))))
          base/drift-grid)))

(defn- switch
  "Block boundary: transition pace and draw the next block's on/off state."
  [states kern pi]
  (mapv (fn [[^doubles off ^doubles on]]
          (let [p (base/transition (double-array (map + off on)) kern)]
            [(double-array (map #(* (- 1.0 pi) %) p))
             (double-array (map #(* pi %) p))])) states))

(defn- advance
  "Propagate without observing counts; within a block no state changes."
  [posterior pieces kern pi]
  (reduce (fn [p {:keys [boundary?]}]
            (if boundary? (first (switch [p] kern pi)) p)) posterior pieces))

(defn- constrain
  "Count-augmented recursion; truncated counts are exact for this endpoint.
  Counts greater than the known total cannot return to it."
  [posterior pieces total params kern]
  (let [n (alength ^doubles base/drift-grid)
        empty-state (fn [] [(double-array n) (double-array n)])
        states (into [posterior] (repeatedly total empty-state))
        final (reduce
                (fn [states {:keys [mass boundary?]}]
                  (let [pmfs (emissions mass total params)
                        on-by-count (object-array (map second states))
                        next (mapv
                               (fn [y]
                                 (let [on (double-array n)]
                                   (dotimes [j n]
                                     (let [^doubles pmf (nth pmfs j)]
                                       (aset on j
                                             (loop [k 0 acc 0.0]
                                               (if (> k y) acc
                                                   (recur (inc k)
                                                          (+ acc (* (aget ^doubles (aget on-by-count (- y k)) j)
                                                                    (aget pmf k)))))))))
                                   [(aclone ^doubles (first (nth states y))) on]))
                               (range (inc total)))]
                    (if boundary? (switch next kern (:pi params)) next)))
                states pieces)
        [off on] (nth final total)
        z (+ (reduce + off) (reduce + on))]
    (when-not (pos? z)
      (throw (ex-info "Experimental interval likelihood underflowed" {:total total})))
    {:posterior [(double-array (map #(/ % z) off))
                 (double-array (map #(/ % z) on))]
     :loglik (Math/log z)}))

(defn filter-intervals
  "Exact R8 likelihood for non-overlapping, uncensored integer totals.
  Uses production's finite pace grid/kernel and block clock. Reading gaps
  within a total stay in its likelihood; wholly unobserved spans only evolve
  latent states. Empty blocks therefore consume real elapsed transitions.

  The posterior includes the current block's on/off state, required when
  multiple readings constrain the same block. This dense prototype is
  intentionally unsuitable for production fitting without benchmarking."
  [intervals params prof zone spec]
  (doseq [{:keys [t0 t1 total censored?]} intervals]
    (when-not (and (< t0 t1) (<= 0 total 100) (== total (Math/rint (double total)))
                   (not censored?))
      (throw (ex-info "Exact count experiment requires uncensored integer totals <=100"
                      {:t0 t0 :t1 t1 :total total :censored? censored?}))))
  (let [{:keys [s h pi]} params
        phi (Math/pow 2.0 (/ -1.0 h))
        kern (base/kernel phi (max 1e-3 (* s (Math/sqrt (- 1.0 (* phi phi))))))
        prior (base/stationary s)
        initial [(double-array (map #(* (- 1.0 pi) %) prior))
                 (double-array (map #(* pi %) prior))]]
    (loop [[iv & more] intervals posterior initial time nil loglik 0.0]
      (if (nil? iv)
        {:posterior posterior :loglik loglik :time time}
        (let [{:keys [t0 t1 total]} iv]
          (when (and time (< t0 time))
            (throw (ex-info "Overlapping interval constraints require a joint observation design"
                            {:previous-end time :next-start t0})))
          (let [posterior (if time (advance posterior (segments prof zone spec time t0) kern pi) posterior)
                result (constrain posterior (segments prof zone spec t0 t1) (long total) params kern)]
            (recur more (:posterior result) t1 (+ loglik (:loglik result)))))))))
