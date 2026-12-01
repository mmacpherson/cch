(ns cch.usage-continuous-buckets
  "Conservative product-integration experiment for continuous interval sums.
  Stores zero atom, positive-bin probabilities, exact endpoint-density
  channel, and absorbing cap probability separately. Positive source bins
  represent uniform density; transitions integrate the increment law using
  interval probabilities and first moments, so narrow mass is never inferred
  from sampled density heights. This is numerical allocation integration,
  not quantization of the observed raw endpoint."
  (:require [cch.usage-continuous :as continuous]))

(defn- valid-probability! [value context]
  (when-not (and (Double/isFinite (double value)) (<= 0.0 value 1.0))
    (throw (ex-info "Invalid conservative integration probability; no clamp applied" (assoc context :value value))))
  value)

(defn- log-positive-difference [a b context]
  (cond
    (= b Double/NEGATIVE_INFINITY) a
    (= a b) Double/NEGATIVE_INFINITY
    (< b a) (+ a (Math/log (- (Math/expm1 (- b a)))))
    :else (throw (ex-info "Inconsistent positive interval moment; no clamp applied"
                         (assoc context :log-positive a :log-subtract b)))))

(defn- triangle-weights
  "Subtract before exponentiating: P and M may both be subnormal while
  their stable logarithms still identify a nonnegative centered moment."
  [kernel lo hi dx]
  (let [logp (if-let [f (:log-interval-probability kernel)] (f lo hi) (Math/log ((:interval-probability kernel) lo hi)))
        logm (if-let [f (:log-interval-first-moment kernel)] (f lo hi) (Math/log ((:interval-first-moment kernel) lo hi)))
        l (log-positive-difference logm (if (zero? lo) Double/NEGATIVE_INFINITY (+ (Math/log lo) logp)) {:lo lo :hi hi :part :left})
        r (log-positive-difference (+ (Math/log hi) logp) logm {:lo lo :hi hi :part :right})]
    [(Math/exp logp) (Math/exp (- l (Math/log dx))) (Math/exp (- r (Math/log dx)))]))

(defn prepare-kernel
  "Kernel callbacks describe the positive continuous part, excluding atom:
  :interval-probability, :interval-first-moment, :positive-density, :survival.
  Positive triangular weights integrate a uniform source bin exactly."
  [kernel amount resolution]
  (let [n (long resolution) dx (/ (double amount) n)
        p (double-array n) left (double-array n) right (double-array n)
        q (double-array n) cap (double-array n)
        atom (valid-probability! (:atom kernel) {:part :atom})]
    (dotimes [i n]
      (let [lo (* dx i) hi (* dx (inc i))
            [probability l r] (triangle-weights kernel lo hi dx)]
        (valid-probability! probability {:part :positive-bin :bin i})
        (valid-probability! l {:part :left-triangle :bin i :probability probability})
        (valid-probability! r {:part :right-triangle :bin i :probability probability})
        (aset p i probability) (aset left i l) (aset right i r)
        (aset q i (+ r (if (zero? i) atom (aget left (dec i)))))
        ;; Average survival over this threshold interval. Its two terms are
        ;; nonnegative; neither is a complement of a nearly-one CDF.
        (aset cap i (+ (double ((:survival kernel) hi)) l))))
    (let [tail (valid-probability! ((:survival kernel) amount) {:part :tail})
          initial-mass (+ atom (reduce + p) tail)]
      (when (> (Math/abs (- initial-mass 1.0)) 1e-8)
        (throw (ex-info "Increment law does not conserve mass" {:mass initial-mass :resolution n})))
      (loop [i 0 total 0.0]
        (when (< i n)
          (let [total (+ total (aget q i)) row-mass (+ total (aget cap i))]
            (valid-probability! (aget q i) {:part :uniform-bin-transition :bin i})
            (valid-probability! (aget cap i) {:part :averaged-survival :bin i})
            (when (> (Math/abs (- row-mass 1.0)) 1e-8)
              (throw (ex-info "Uniform-bin transition does not conserve mass" {:row i :mass row-mass})))
            (recur (inc i) total))))
      {:atom atom :p p :q q :cap cap :tail tail :density ((:positive-density kernel) amount) :dx dx})))

(defn conditional-product
  "Conditional-on-states proof path, supplied positive-law callbacks.
  Observed amount stays exact. Raw positive amounts use the endpoint-density
  channel; cap survival uses absorbed probability. :mass-error is checked,
  never corrected by renormalizing or clamping invalid quadrature output."
  [kernels amount censor resolution]
  (when-not (and (pos-int? resolution) (>= resolution 2) (number? amount)
                 (Double/isFinite (double amount)) (<= 0 amount) (contains? #{:exact :at-least} censor))
    (throw (ex-info "Invalid conservative integration constraint" {:amount amount :resolution resolution})))
  (if (zero? amount)
    {:loglik (if (= :at-least censor) 0.0 (reduce + (map #(or (:log-atom %) (Math/log (:atom %))) kernels))) :resolution resolution}
    (let [n (long resolution)]
      (loop [[kernel & more] kernels atom 1.0 bins (double-array n) density 0.0 tail 0.0]
        (if (nil? kernel)
          (let [mass (+ atom (reduce + bins) tail)
                likelihood (if (= :at-least censor) tail density)]
            (when (> (Math/abs (- mass 1.0)) 1e-8)
              (throw (ex-info "Continuous product integration lost mass" {:mass mass :resolution resolution})))
            (when (= :at-least censor) (valid-probability! likelihood {:part :result-cap}))
            (when (and (zero? likelihood) (some #(= :nonnegative-unbounded (:support %)) kernels))
              (throw (ex-info "Positive continuous likelihood underflowed; log-space channels required"
                              {:reason :probability-underflow :amount amount :censor censor :resolution resolution})))
            {:loglik (Math/log likelihood) :resolution resolution :atom atom :cap-tail tail
             :density density :mass-error (- mass 1.0)})
          (let [{p0 :atom ^doubles p :p ^doubles q :q ^doubles cap :cap sf :tail g :density dx :dx}
                (prepare-kernel kernel amount resolution)
                next (double-array n)
                next-density (+ (* p0 density) (* atom g)
                                (loop [k 0 total 0.0]
                                  (if (= k n) total
                                      (recur (inc k) (+ total (* (/ (aget bins k) dx) (aget p (- n k 1))))))))
                next-tail (+ tail (* atom sf)
                             (loop [k 0 total 0.0]
                               (if (= k n) total
                                   (recur (inc k) (+ total (* (aget bins k) (aget cap (- n k 1))))))))]
            (dotimes [j n]
              (aset next j (+ (* atom (aget p j))
                              (loop [k 0 total 0.0]
                                (if (> k j) total
                                    (recur (inc k) (+ total (* (aget bins k) (aget q (- j k))))))))))
            (recur more (* atom p0) next next-density next-tail)))))))

(defn compound-poisson-kernel
  "Adapter for the separately proved CP/exponential scalar laws. New moment
  helpers must pass their independent oracle gates before use in fitting."
  [lambda beta]
  {:atom (Math/exp (continuous/log-atom lambda)) :log-atom (continuous/log-atom lambda)
   :support (if (pos? lambda) :nonnegative-unbounded :zero-only)
   :log-interval-probability #(continuous/log-positive-interval-probability lambda beta %1 %2)
   :log-interval-first-moment #(continuous/log-positive-interval-first-moment lambda beta %1 %2)
   :interval-probability #(continuous/positive-interval-probability lambda beta %1 %2)
   :interval-first-moment #(Math/exp (continuous/log-positive-interval-first-moment lambda beta %1 %2))
   :survival #(Math/exp (continuous/log-tail lambda beta %))
   :positive-density #(Math/exp (continuous/positive-log-density lambda beta %))})
