(ns cch.usage-continuous-prediction
  "Posterior-only prediction for the full-precision CP/exponential candidate.
  It never loads observations or invokes a numerical likelihood. Callers
  must supply a validated posterior and the exact matching last raw reading."
  (:require [cch.numeric :as num]
            [cch.usage-baselines :as base]
            [cch.usage-continuous :as continuous]
            [cch.usage-model :as model]
            [cch.usage-model-context :as context]))

(defn forecast-path
  "Simulate from {:validated? true :posterior [off on] :time t
                 :last-reading {:ts t :pct raw-pct}}. Validation is an
  explicit caller assertion about the likelihood's independent numerical
  gates; normalization/anchor checks here do not replace those gates.
  Includes unobserved usage from the last reading through now, preserves all
  fractional current usage, and emits only path points at/after now. The
  final point carries sorted :draws for CRPS. No integer phase is invented."
  [params prof zone spec filtered now end raw-pct
   & {:keys [n seed path? expected-input-context] :or {n 3000 seed 1 path? true}}]
  (when-not (and (true? (:validated? filtered)) (pos-int? n)
                 (every? #(and (number? %) (Double/isFinite (double %))) [(:time filtered) now end raw-pct])
                 (<= (:time filtered) now end) (<= 0.0 raw-pct 100.0)
                 (= (:time filtered) (get-in filtered [:last-reading :ts]))
                 (number? (get-in filtered [:last-reading :pct]))
                 (== raw-pct (get-in filtered [:last-reading :pct])))
    (throw (ex-info "Continuous prediction requires a validated posterior with its matching raw last-reading anchor"
                    {:time (:time filtered) :last-reading (:last-reading filtered) :raw-pct raw-pct})))
  (when-not (and (= (:model-key filtered) (context/model-key params prof zone spec))
                 (map? expected-input-context) (some? (:data-key expected-input-context))
                 (map? (:bounds expected-input-context))
                 (= expected-input-context (:input-context filtered)))
    (throw (ex-info "Continuous posterior validation belongs to another model, data prefix, or bound"
                    {:model-key (:model-key filtered) :input-context (:input-context filtered)
                     :expected-input-context expected-input-context})))
  (when-not (and (every? #(and (number? %) (Double/isFinite (double %)) (pos? %))
                         (map params [:c :kappa :pi :s :h]))
                 (<= (:pi params) 1.0))
    (throw (ex-info "Invalid continuous predictive parameters" {})))
  (let [{:keys [c kappa pi s h]} params
        [^doubles off ^doubles on] (:posterior filtered)
        g (alength ^doubles base/drift-grid)
        _ (when-not (and (= g (alength off) (alength on))
                         (every? #(and (Double/isFinite (double %)) (<= 0.0 %)) (concat off on))
                         (< (Math/abs (- 1.0 (+ (reduce + off) (reduce + on)))) 1e-8))
            (throw (ex-info "Invalid continuous prediction posterior" {})))
        start (min end (:time filtered))
        pieces (vec (model/future-pieces prof zone spec start end (:path-step-secs spec)))
        pieces (if (seq pieces) pieces [[end 0.0 0]])
        count-pieces (count pieces)
        indices (if path? (vec (keep-indexed (fn [j [t]] (when (>= t now) j)) pieces)) [(dec count-pieces)])
        indices (if (seq indices) indices [(dec count-pieces)])
        cols (into {} (map #(vector % (double-array n)) indices))
        cdf (double-array (* 2 g))
        total (loop [j 0 acc 0.0]
                (if (= j (* 2 g)) acc
                    (let [acc (+ acc (if (< j g) (aget off j) (aget on (- j g))))]
                      (aset cdf j acc) (recur (inc j) acc))))
        rng (num/rng seed)
        phi (Math/pow 2.0 (/ -1.0 h))
        innovation (max 1e-3 (* s (Math/sqrt (- 1.0 (* phi phi)))))]
    (dotimes [i n]
      (let [target (* total (.nextDouble rng))
            q (java.util.Arrays/binarySearch cdf target)
            q (min (dec (* 2 g)) (if (neg? q) (- (inc q)) q))
            u (aget ^doubles base/drift-grid (mod q g))]
        (loop [j 0 previous-block 0 u u on? (>= q g) value (double raw-pct)]
          (when (< j count-pieces)
            (let [[_ mass block] (nth pieces j)
                  new-block? (not= previous-block block)
                  u (if new-block? (+ (* phi u) (* innovation (.nextGaussian rng))) u)
                  on? (if new-block? (< (.nextDouble rng) pi) on?)
                  use (if (and (< raw-pct 100.0) on? (pos? mass))
                        (continuous/sample-increment rng (* kappa mass) (/ (* kappa pi) (* c (Math/exp u))))
                        0.0)
                  value (+ value use)]
              (when-let [^doubles col (get cols j)] (aset col i value))
              (recur (inc j) block u on? value))))))
    (mapv (fn [j]
            (let [^doubles col (get cols j)]
              (java.util.Arrays/sort col)
              (cond-> {:ts (first (nth pieces j)) :mean (/ (reduce + col) n)
                       :lo (num/quantile col 0.05) :q25 (num/quantile col 0.25) :median (num/quantile col 0.5)
                       :q75 (num/quantile col 0.75) :hi (num/quantile col 0.95)
                       :quantiles (mapv #(num/quantile col (/ % 20.0)) (range 1 20))
                       :p-cap (/ (double (count (filter #(>= % 100.0) col))) n)
                       :simulation-law :compound-poisson-exponential :raw-anchor raw-pct}
                (= j (dec count-pieces)) (assoc :draws col)))) indices)))
