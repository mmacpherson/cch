(ns cch.usage-continuous
  "Experimental B: finite-activity compound-Poisson/exponential usage.

  Conditional on a block being on and its log pace u:
    N ~ Poisson(kappa * profile-mass)
    jumps ~ Exponential(rate=kappa*pi/(c*exp(u)))
  This preserves the R8 conditional mean, but kappa is now a burst-arrival
  frequency, not NB dispersion. It has an actual zero atom and continuous
  positive demand. Full raw increments/cap thresholds are the caller's
  responsibility; this kernel never floors or rounds a percentage.

  This is an analytic/reference kernel, not a fitted or production model.
  The convolution oracle is deliberately expensive; latent-state integration
  and replay acceptance belong to later candidate work."
  (:require [cch.numeric :as num]))

(def ^:private tolerance 1e-13)
(def ^:private max-terms 100000)

(defn- log-add [a b]
  (cond (= a Double/NEGATIVE_INFINITY) b
        (= b Double/NEGATIVE_INFINITY) a
        :else (let [hi (max a b)] (+ hi (Math/log1p (Math/exp (- (min a b) hi)))))))

(defn- log-one-minus-exp [x]
  (if (< x (Math/log 0.5)) (Math/log1p (- (Math/exp x))) (Math/log (- (Math/expm1 x)))))

(defn- valid-parameters! [lambda beta]
  (when-not (and (number? lambda) (Double/isFinite (double lambda)) (<= 0 lambda)
                 (number? beta) (Double/isFinite (double beta)) (pos? beta))
    (throw (ex-info "Invalid compound-Poisson parameters" {}))))

(defn- validate-y! [y]
  (when-not (and (number? y) (Double/isFinite (double y)) (<= 0 y))
    (throw (ex-info "Usage amount must be finite and nonnegative" {}))))

(defn- bessel-series-log
  "log sum z^n/(n! (n-offset)!), offset=0 or 1, summed around its mode.
  Ratio bounds certify the discarded series mass relative to the sum."
  [z offset]
  (if (zero? z)
    (if (zero? offset) 0.0 Double/NEGATIVE_INFINITY)
    (let [mode (long (Math/floor (/ (+ offset (Math/sqrt (+ (* offset offset) (* 4.0 z)))) 2.0)))
          mode (max (long offset) mode)]
      (when (> mode max-terms)
        (throw (ex-info "Compound-Poisson series exceeds reference budget" {:reason :reference-budget})))
      (let [center (- (* mode (Math/log z)) (num/log-gamma (inc mode)) (num/log-gamma (inc (- mode offset))))
            below (loop [n mode term 1.0 total 1.0]
                    (if (<= n offset) total
                        (let [ratio (/ (* n (- n offset)) z)
                              next (* term ratio)]
                          (if (and (< ratio 1.0) (< (/ next (- 1.0 ratio)) (* tolerance total))) total
                              (recur (dec n) next (+ total next))))))
            total (loop [n mode term 1.0 total below steps 0]
                    (when (>= steps max-terms)
                      (throw (ex-info "Compound-Poisson series did not converge" {:reason :reference-budget})))
                    (let [ratio (/ z (* (inc n) (- (inc n) offset)))
                          next (* term ratio)]
                      (if (and (< ratio 1.0) (< (/ next (- 1.0 ratio)) (* tolerance total))) total
                          (recur (inc n) next (+ total next) (inc steps)))))]
        (+ center (Math/log total))))))

(defn log-atom [lambda]
  (when-not (and (number? lambda) (Double/isFinite (double lambda)) (<= 0 lambda))
    (throw (ex-info "Invalid compound-Poisson arrival mean" {})))
  (- (double lambda)))

(defn positive-log-density
  "Lebesgue density on the positive half-line. At y=0 returns its right
  limit lambda*beta*exp(-lambda), for convolution quadrature only. An exact
  observed zero must instead use log-atom."
  [lambda beta y]
  (valid-parameters! lambda beta) (validate-y! y)
  (cond
    (zero? lambda) Double/NEGATIVE_INFINITY
    (zero? y) (+ (Math/log lambda) (Math/log beta) (- lambda))
    :else (let [x (* beta y) z (* lambda x)]
            (when-not (Double/isFinite (double z))
              (throw (ex-info "Compound-Poisson reference range exceeded" {:reason :reference-budget})))
            (if (zero? z)
              (+ (Math/log lambda) (Math/log beta) (- lambda) (- x))
              (+ (- lambda) (- x) (- (Math/log y)) (bessel-series-log z 1))))))

(defn- poisson-gap-log-prob
  "log P(A>=B+gap), A~Poisson(a), B~Poisson(b), gap positive integer.
  Sum Poisson(A=n)*P(B<=n-gap), with a decreasing-ratio remainder bound."
  [a b gap]
  (when-not (and (Double/isFinite (double a)) (Double/isFinite (double b))
                 (<= 0 a) (<= 0 b) (pos-int? gap))
    (throw (ex-info "Invalid Poisson comparison" {:reason :reference-budget})))
  (if (zero? a) Double/NEGATIVE_INFINITY
      (loop [n gap log-poisson (+ (- a) (* gap (Math/log a))
                                  (- (if (= gap 1) 0.0 (num/log-gamma (inc gap)))))
             log-mass-b (- b) log-q (- b) previous Double/NEGATIVE_INFINITY
             total Double/NEGATIVE_INFINITY]
        (when (>= n max-terms)
          (throw (ex-info "Poisson comparison exceeds reference budget" {:reason :reference-budget})))
        (let [term (+ log-poisson log-q) total (log-add total term) log-ratio (- term previous)]
          (if (and (neg? log-ratio)
                   (< (+ term log-ratio (- (log-one-minus-exp log-ratio)) (- total)) (Math/log tolerance)))
            (min 0.0 total)
            (let [next-mass (+ log-mass-b (Math/log b) (- (Math/log (inc (- n gap)))))]
              (recur (inc n) (+ log-poisson (Math/log a) (- (Math/log (inc n))))
                     next-mass (log-add log-q next-mass) term total)))))))

(defn- strict-log-tail-unit [lambda x]
  (cond (zero? lambda) Double/NEGATIVE_INFINITY
        (zero? x) (log-one-minus-exp (- lambda))
        :else (poisson-gap-log-prob lambda x 1)))

(defn strict-log-tail
  "log P(Y>y), with P(Y>0)=1-exp(-lambda)."
  [lambda beta y]
  (valid-parameters! lambda beta) (validate-y! y)
  (strict-log-tail-unit lambda (* beta y)))

(defn log-tail
  "log P(Y>=threshold). Threshold zero is uninformative, including the atom.
  Positive thresholds use the direct survival series, never an exact endpoint."
  [lambda beta threshold]
  (valid-parameters! lambda beta) (validate-y! threshold)
  (if (zero? threshold) 0.0 (strict-log-tail-unit lambda (* beta threshold))))

(defn log-cdf
  "log P(Y<=y), including the zero atom. Use the smaller direct Poisson
  tail; the equal-count Bessel term protects the lower CDF near the atom."
  [lambda beta y]
  (valid-parameters! lambda beta) (validate-y! y)
  (cond
    (zero? lambda) 0.0
    (zero? y) (- lambda)
    :else (let [x (* beta y) sf (strict-log-tail-unit lambda x)]
            (if (< sf (Math/log 0.5))
              (log-one-minus-exp sf)
              (let [equal (+ (- lambda) (- x) (bessel-series-log (* lambda x) 0))]
                (min 0.0 (log-add (strict-log-tail-unit x lambda) equal)))))))

(declare integrate-relative characteristic-knots)

(defn- interval-quadrature-log [lambda beta lo hi moment?]
  (let [knots (filter #(< lo % hi)
                      (characteristic-knots (/ lambda beta) (/ (* 2.0 lambda) (* beta beta)) (/ 1.0 beta)))
        value-log (fn [x] (+ (positive-log-density lambda beta x)
                              (if moment? (if (zero? x) Double/NEGATIVE_INFINITY (Math/log x)) 0.0)))
        shift (reduce max (map value-log (concat [lo hi (* 0.5 (+ lo hi))] knots)))
        integral (integrate-relative #(Math/exp (- (value-log %) shift)) lo hi knots)]
    (when-not (and (pos? integral) (Double/isFinite integral))
      (throw (ex-info "Positive interval reference quadrature failed" {:reason :reference-quadrature})))
    (+ shift (Math/log integral))))

(defn- stable-interval-difference [a b fallback]
  ;; Equal/incorrectly ordered tails cannot justify a negative or zero
  ;; interval mass. Near cancellation use a positive, seeded integral.
  (if (> (- a b) 1e-3)
    (+ a (log-one-minus-exp (- b a)))
    (fallback)))

(defn log-positive-interval-probability
  "log P(lo<Y<=hi), excluding the atom when lo=0. Choose smaller tails;
  near cancellation falls back to positive seeded quadrature, never clamping
  a negative CDF difference. Endpoint amounts remain exact raw values."
  [lambda beta lo hi]
  (valid-parameters! lambda beta) (validate-y! lo) (validate-y! hi)
  (when (> lo hi) (throw (ex-info "Reversed positive interval" {})))
  (if (or (= lo hi) (zero? lambda)) Double/NEGATIVE_INFINITY
      (let [sf-lo (strict-log-tail lambda beta lo) sf-hi (strict-log-tail lambda beta hi)
            fallback #(interval-quadrature-log lambda beta lo hi false)]
        (if (or (< sf-lo (Math/log 0.5)) (> (- sf-lo sf-hi) 0.1))
          (stable-interval-difference sf-lo sf-hi fallback)
          (stable-interval-difference (log-cdf lambda beta hi) (log-cdf lambda beta lo) fallback)))))

(defn positive-interval-probability [lambda beta lo hi]
  (Math/exp (log-positive-interval-probability lambda beta lo hi)))

(defn- log-moment-complement-probability [lambda x]
  ;; P(M<=N+1)=P(N>M)+P(N=M)+P(M=N+1). These are all positive terms.
  (if (zero? x) 0.0
      (log-add (strict-log-tail-unit lambda x)
               (log-add (+ (- lambda) (- x) (bessel-series-log (* lambda x) 0))
                        (+ (positive-log-density lambda 1.0 x) (Math/log x) (- (Math/log lambda)))))))

(defn log-truncated-first-moment
  "log E[Y*1(Y<=y)]. CP identity: (lambda/beta)*P(M>=N+2),
  M~Poisson(beta*y), N~Poisson(lambda). No endpoint coarsening."
  [lambda beta y]
  (valid-parameters! lambda beta) (validate-y! y)
  (if (or (zero? lambda) (zero? y)) Double/NEGATIVE_INFINITY
      (let [x (* beta y) log-mean (- (Math/log lambda) (Math/log beta))]
        (cond
          (zero? x) (+ (Math/log lambda) (Math/log beta) (* 2.0 (Math/log y)) (- lambda) (- (Math/log 2.0)))
          (<= x (+ lambda 16.0)) (+ log-mean (poisson-gap-log-prob x lambda 2))
          :else (let [complement (log-moment-complement-probability lambda x)]
                  (+ log-mean (if (< complement (Math/log 0.5)) (log-one-minus-exp complement)
                                  (poisson-gap-log-prob x lambda 2))))))))

(defn log-tail-first-moment
  "log E[Y*1(Y>y)], evaluated directly on the small complementary side."
  [lambda beta y]
  (valid-parameters! lambda beta) (validate-y! y)
  (if (zero? lambda) Double/NEGATIVE_INFINITY
      (let [log-mean (- (Math/log lambda) (Math/log beta)) x (* beta y)]
        (if (or (zero? y) (zero? x)) log-mean
            (+ log-mean (log-moment-complement-probability lambda x))))))

(defn truncated-first-moment [lambda beta y]
  (Math/exp (log-truncated-first-moment lambda beta y)))

(defn tail-first-moment [lambda beta y]
  (Math/exp (log-tail-first-moment lambda beta y)))

(defn log-positive-interval-first-moment
  "log E[Y*1(lo<Y<=hi)], using the smaller first-moment tail."
  [lambda beta lo hi]
  (valid-parameters! lambda beta) (validate-y! lo) (validate-y! hi)
  (when (> lo hi) (throw (ex-info "Reversed positive interval" {})))
  (if (or (= lo hi) (zero? lambda)) Double/NEGATIVE_INFINITY
      (let [hi-moment (log-truncated-first-moment lambda beta hi)
            log-mean (- (Math/log lambda) (Math/log beta))
            fallback #(interval-quadrature-log lambda beta lo hi true)]
        (if (< (- hi-moment log-mean) (Math/log 0.5))
          (stable-interval-difference hi-moment (log-truncated-first-moment lambda beta lo) fallback)
          (stable-interval-difference (log-tail-first-moment lambda beta lo)
                                      (log-tail-first-moment lambda beta hi) fallback)))))

(defn log-emission
  "Mixed observation law: exact zero is atom probability, positive exact
  amount is density, and cap censoring is P(Y>=remaining raw threshold)."
  [lambda beta amount censor]
  (case censor
    :exact (if (zero? amount) (do (valid-parameters! lambda beta) (log-atom lambda))
               (positive-log-density lambda beta amount))
    :at-least (log-tail lambda beta amount)
    (throw (ex-info "Unknown continuous observation constraint" {}))))

(defn block-parameters
  "Conditional on the block on/off value and u, return [arrival-mean jump-rate]."
  [{:keys [c kappa pi]} mass u on?]
  (when-not (and (every? #(and (number? %) (Double/isFinite (double %)) (pos? %)) [c kappa pi])
                 (<= pi 1.0) (number? mass) (Double/isFinite (double mass)) (<= 0 mass)
                 (number? u) (Double/isFinite (double u)))
    (throw (ex-info "Invalid continuous candidate rate/profile/pace" {})))
  (let [lambda (if on? (* kappa mass) 0.0)
        beta (/ (* kappa pi) (* c (Math/exp u)))]
    (valid-parameters! lambda beta)
    [lambda beta]))

(defn state-log-emissions
  "[off,on] log emissions for one interval confined to one latent block.
  Amount is an exact raw increment, or remaining raw cap threshold. This
  supplies the mixed-measure update needed by the grid filter; applying a
  density to exact zero would erase the finite-activity atom."
  [params mass u amount censor]
  (mapv (fn [on?]
          (let [[lambda beta] (block-parameters params mass u on?)]
            (log-emission lambda beta amount censor))) [false true]))

(defn sample-increment
  "Exact compound-Poisson draw, with a true zero atom. No meter quantization."
  [rng lambda beta]
  (valid-parameters! lambda beta)
  (when (> lambda max-terms)
    (throw (ex-info "Exact compound-Poisson sampler exceeds reference budget" {:reason :reference-budget})))
  ;; numeric/poisson-sample switches to a normal approximation above 500.
  ;; Independent small Poisson draws avoid that approximation in this proof.
  (let [chunks (max 1 (long (Math/ceil (/ lambda 25.0))))
        n (reduce + (repeatedly chunks #(num/poisson-sample rng (/ lambda chunks))))]
    (if (zero? n) 0.0 (num/gamma-sample rng (double n) beta))))

(defn- integrate-relative
  "Adaptive Simpson reference integration with a relative local error
  estimate. Seeded intervals expose narrow component peaks; local error
  estimates alone cannot certify arbitrary rate-separated mixtures. Depth
  exhaustion raises a diagnostic failure. All integrands are nonnegative."
  [f a b knots]
  (if (= a b) 0.0
      (letfn [(simpson [lo hi flo fmid fhi] (* (/ (- hi lo) 6.0) (+ flo (* 4.0 fmid) fhi)))
              (refine [lo hi flo fmid fhi whole depth]
                (let [mid (* 0.5 (+ lo hi)) lmid (* 0.5 (+ lo mid)) rmid (* 0.5 (+ mid hi))
                      fl (f lmid) fr (f rmid)
                      left (simpson lo mid flo fl fmid) right (simpson mid hi fmid fr fhi)
                      fine (+ left right) error (- fine whole)]
                  (cond
                    (<= (Math/abs error) (* 15.0 1e-8 (max 1e-300 (Math/abs fine))))
                    (+ fine (/ error 15.0))
                    (zero? depth)
                    (throw (ex-info "Continuous convolution quadrature did not converge" {:reason :reference-quadrature}))
                    :else (+ (refine lo mid flo fl fmid left (dec depth))
                             (refine mid hi fmid fr fhi right (dec depth))))))]
        (reduce + 0.0
                (for [[lo hi] (partition 2 1 (sort (distinct (concat [a b] (filter #(< a % b) knots)))))
                      :let [fa (f lo) fm (f (* 0.5 (+ lo hi))) fb (f hi)]]
                  (refine lo hi fa fm fb (simpson lo hi fa fm fb) 24))))))

(defn- characteristic-knots [mean variance scale]
  (let [sd (Math/sqrt variance)]
    (vec (distinct (concat [0.0 mean]
                           (map #(+ mean (* % sd)) [-8.0 -4.0 -2.0 -1.0 1.0 2.0 4.0 8.0])
                           (map #(* % scale) [0.25 0.5 1.0 2.0 4.0 8.0 16.0]))))))

(defn distribution
  "Conditional-on-states distribution of independent on-block pieces.
  Each piece is [lambda beta]. Return log atom/density/tail/CDF evaluators.
  Equal-rate pieces combine analytically. Unequal rates use an adaptive
  atom-aware convolution oracle, retaining all pieces and cap-tail mass.
  This is a proof/reference path, not an efficient latent-grid likelihood."
  [pieces]
  (doseq [[lambda beta] pieces] (valid-parameters! lambda beta))
  (let [pieces (->> pieces (filter #(pos? (first %)))
                    (group-by second) (mapv (fn [[beta xs]] [(reduce + (map first xs)) beta])))]
    (if (<= (count pieces) 1)
      (let [[lambda beta] (or (first pieces) [0.0 1.0])]
        {:log-atom (- lambda) :density-bound beta
         :mean (/ lambda beta) :variance (/ (* 2.0 lambda) (* beta beta))
         :integration-knots (characteristic-knots (/ lambda beta) (/ (* 2.0 lambda) (* beta beta)) (/ 1.0 beta))
         :positive-log-density #(positive-log-density lambda beta %)
         :strict-log-tail #(strict-log-tail lambda beta %)
         :log-tail #(log-tail lambda beta %)
         :log-cdf #(log-cdf lambda beta %)})
      (let [a (distribution [(first pieces)]) b (distribution (rest pieces))
            atom (+ (:log-atom a) (:log-atom b))
            density-bound (max (:density-bound a) (:density-bound b))
            mean (+ (:mean a) (:mean b)) variance (+ (:variance a) (:variance b))
            knots (vec (concat (:integration-knots a) (:integration-knots b)
                               (characteristic-knots mean variance (/ 1.0 density-bound))))
            convolution-knots (fn [y] (concat (:integration-knots a) (map #(- y %) (:integration-knots b))))
            log-density
            (fn [y]
              (validate-y! y)
              (let [shift (+ (Math/log (:density-bound a)) (Math/log (:density-bound b)))
                    integral (integrate-relative
                               (fn [x] (Math/exp (- (+ ((:positive-log-density a) x)
                                                       ((:positive-log-density b) (- y x))) shift))) 0.0 y (convolution-knots y))
                    continuous (if (pos? integral) (+ shift (Math/log integral)) Double/NEGATIVE_INFINITY)]
                (log-add (log-add (+ (:log-atom a) ((:positive-log-density b) y))
                                  (+ (:log-atom b) ((:positive-log-density a) y))) continuous)))
            strict-tail
            (fn [y]
              (validate-y! y)
              (if (zero? y) (log-one-minus-exp atom)
                  (let [shift (Math/log (:density-bound a))
                        integral (integrate-relative
                                   (fn [x] (Math/exp (- (+ ((:positive-log-density a) x)
                                                           ((:strict-log-tail b) (- y x))) shift))) 0.0 y (convolution-knots y))
                        continuous (if (pos? integral) (+ shift (Math/log integral)) Double/NEGATIVE_INFINITY)]
                    (min 0.0 (log-add (log-add ((:strict-log-tail a) y)
                                              (+ (:log-atom a) ((:strict-log-tail b) y))) continuous)))))
            cdf
            (fn [y]
              (validate-y! y)
              (if (zero? y) atom
                  (let [shift (Math/log (:density-bound a))
                        integral (integrate-relative
                                   (fn [x] (Math/exp (- (+ ((:positive-log-density a) x)
                                                           ((:log-cdf b) (- y x))) shift))) 0.0 y (convolution-knots y))
                        continuous (if (pos? integral) (+ shift (Math/log integral)) Double/NEGATIVE_INFINITY)]
                    (min 0.0 (log-add (+ (:log-atom a) ((:log-cdf b) y)) continuous)))))]
        {:log-atom atom :density-bound density-bound :mean mean :variance variance :integration-knots knots
         :positive-log-density log-density
         :strict-log-tail strict-tail :log-tail #(if (zero? %) 0.0 (strict-tail %)) :log-cdf cdf}))))
