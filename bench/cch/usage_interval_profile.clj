(ns cch.usage-interval-profile
  "Separate experimental nuisance-profile candidate: shared daily harmonics
  and per-cell scales fit to Poisson interval observations. This is NOT
  joint R8 maximum likelihood. Known totals stay interval totals; missing
  time adds no exposure; caps and uncertain starts remain observations.
  Compare against the identical-legacy-profile replay as a separate arm."
  (:require [cch.numeric :as num]
            [cch.usage-intervals :as interval]
            [cch.usage-model :as model]))

(defn- exposure [pieces]
  (let [out (double-array 24)]
    (doseq [{:keys [hours]} pieces [bin amount] hours :let [h (mod bin 24)]]
      (aset out h (+ (aget out h) (double amount))))
    out))

(defn prepare
  "Profile-only sufficient inputs from v1 observations, keyed by cell
  [agent window-key]. Exact zero exposure combines by daily bin; every
  positive total, cap, and uncertain-reset mixture remains an observation."
  [by-cell zone & {:keys [quadrature-order] :or {quadrature-order 5}}]
  (let [flat (vec (repeat 168 1.0))]
    (mapv (fn [[cell data]]
            (let [spec (model/specs (second cell)) zeros (double-array 24)
                  bin-usage (double-array 24) bin-exposure (double-array 24) constant (volatile! 0.0)
                  observations
                  (vec (keep
                         (fn [{:keys [t0 t1 count censor start-range]}]
                           (when-not (and (< t0 t1) (integer? count) (<= 0 count))
                             (throw (ex-info "Poisson profile requires integer interval counts" {:cell cell})))
                           (let [branches (if start-range
                                            (mapv (fn [{:keys [weight observed-pieces]}]
                                                    {:weight weight :exposure (exposure observed-pieces)})
                                                  (interval/quadrature-branches flat zone spec start-range t1 :order quadrature-order))
                                            [{:weight 1.0 :exposure (exposure (interval/block-pieces flat zone spec t0 t1))}])
                                   ^doubles hours (:exposure (first branches))
                                   bins (keep-indexed (fn [h a] (when (pos? a) h)) hours)]
                               (cond
                                 (and (zero? count) (= :exact censor) (nil? start-range))
                                 (do (dotimes [h 24] (aset zeros h (+ (aget zeros h) (aget hours h)))) nil)
                                 (and (= :exact censor) (nil? start-range) (= 1 (clojure.core/count bins)))
                                 (let [h (first bins) amount (aget hours h)]
                                   (aset bin-usage h (+ (aget bin-usage h) (double count)))
                                   (aset bin-exposure h (+ (aget bin-exposure h) amount))
                                   (vswap! constant + (- (* count (Math/log amount)) (num/log-gamma (double (inc count)))))
                                   nil)
                                 :else {:count count :censor censor :branches branches})))
                         (:intervals data)))]
              {:cell cell :zero-exposure zeros :bin-usage bin-usage :bin-exposure bin-exposure
               :constant @constant :observations observations}))
          (sort-by key by-cell))))

(defn profile
  "Normalized daily profile from harmonic coefficients (no intercept)."
  [beta]
  (let [k (quot (count beta) 2)
        values (mapv (fn [h] (Math/exp (reduce + (map * beta (rest (model/harmonic-design k h :weekday? false)))))) (range 24))
        mean (/ (reduce + values) 24.0)]
    (vec (take 168 (cycle (map #(/ % mean) values))))))

(defn- mass ^double [^doubles exposure profile]
  (loop [h 0 a 0.0]
    (if (= h 24) a
        (recur (inc h) (+ a (* (aget exposure h) (double (nth profile h))))))))

(defn poisson-logprob
  "Poisson exact-count or >=K log probability. Cap survival uses the
  regularized LOWER gamma directly, avoiding cancellation of 1-CDF."
  ^double [count censor mu]
  (let [mu (double mu) count (long count)]
    (cond
      (and (= :at-least censor) (zero? count)) 0.0
      (zero? mu) (if (zero? count) 0.0 Double/NEGATIVE_INFINITY)
      (= :at-least censor) (Math/log (num/gamma-inc (double count) mu))
      :else (- (* count (Math/log mu)) mu (num/log-gamma (double (inc count)))))))

(defn log-likelihood
  "Observed interval likelihood under the Poisson working model. Scales
  are a map cell->mean count per unit profile exposure."
  [prepared profile scales]
  (reduce + 0.0
          (for [{:keys [cell zero-exposure observations bin-usage bin-exposure constant]} prepared
                :let [c (double (get scales cell))]]
            (+ (- (* c (mass zero-exposure profile))) (double constant)
               (reduce + 0.0 (for [h (range 24)
                                   :let [y (aget ^doubles bin-usage h) exposure (aget ^doubles bin-exposure h)
                                         rate (* c (double (nth profile h)))]]
                               (- (* y (Math/log rate)) (* exposure rate))))
               (reduce + 0.0
                       (for [{:keys [count censor branches]} observations
                             :let [terms (mapv (fn [{:keys [weight exposure]}]
                                                 (+ (Math/log (double weight)) (poisson-logprob count censor (* c (mass exposure profile))))) branches)
                                   shift (reduce max terms)]]
                         (if (Double/isFinite shift)
                           (+ shift (Math/log (reduce + (map #(Math/exp (- % shift)) terms))))
                           shift)))))))

(defn fit
  "Fit the separate interval-aware working profile with weak harmonic ridge.
  The best penalized objective cannot worsen from the initial flat profile.
  `max-iter` bounds experiments; a limit hit is reported as unconverged."
  [prepared & {:keys [harmonics ridge max-iter tol] :or {harmonics 4 ridge 1e-3 max-iter 4000 tol 1e-7}}]
  (let [prepared (vec (filter #(pos? (+ (reduce + (:bin-usage %)) (reduce + 0 (map :count (:observations %))))) prepared))
        cells (mapv :cell prepared) d (* 2 harmonics)
        flat (vec (repeat 168 1.0))
        rates (mapv (fn [{:keys [zero-exposure observations bin-usage bin-exposure]}]
                      (/ (double (+ (reduce + bin-usage) (reduce + (map :count observations))))
                         (max 1e-9 (+ (mass zero-exposure flat) (mass bin-exposure flat)
                                      (reduce + (for [{:keys [branches]} observations b branches]
                                                  (* (:weight b) (mass (:exposure b) flat)))))))) prepared)
        start (into (vec (repeat d 0.0)) (map #(Math/log (max 1e-9 %)) rates))
        unpack (fn [x] {:profile (profile (subvec x 0 d)) :scales (zipmap cells (map #(Math/exp %) (subvec x d)))})
        objective (fn [x]
                    (let [{:keys [profile scales]} (unpack x)
                          ll (log-likelihood prepared profile scales)
                          penalty (* 0.5 ridge (reduce + (map #(* % %) (subvec x 0 d))))
                          value (+ (- ll) penalty)]
                      (if (Double/isFinite value) value 1e300)))
        initial-objective (objective start)
        result (num/nelder-mead objective start :step 0.2 :max-iter max-iter :tol tol)
        fit (unpack (:x result))]
    (assoc fit :method :poisson-interval-profile-v1 :harmonics harmonics
           :diagnostics {:iterations (:iterations result) :converged? (< (:iterations result) max-iter)
                         :initial-objective initial-objective :objective (:fx result)
                         :loglik (log-likelihood prepared (:profile fit) (:scales fit))})))
