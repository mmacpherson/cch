(ns cch.usage-continuous-filter
  "Numerical integration experiment for the full-precision continuous arm.
  The observed amount remains an exact raw endpoint. A grid approximates
  only the unobserved allocation among blocks. Zero atoms are separate from
  right-hand densities; cap tails accumulate positively, never as 1-CDF.
  Resolution convergence against the independent adaptive oracle is required
  before this numerical method may be used for fitting."
  (:require [cch.usage-continuous :as continuous]
            [cch.usage-intervals :as interval]
            [cch.usage-baselines :as base]))

(defn positive-log-density
  "Same analytic CP/exponential density as the proved reference kernel.
  A direct small-z Bessel series avoids log-gamma calls; the decreasing-term
  geometric bound certifies discarded relative mass. Larger z uses the
  independent mode-centered reference implementation."
  [lambda beta y]
  (let [lambda (double lambda) beta (double beta) y (double y)
        z (* lambda beta y)]
    (cond
      (not (and (Double/isFinite lambda) (Double/isFinite beta) (Double/isFinite y)
                 (<= 0.0 lambda) (pos? beta) (<= 0.0 y)))
      (throw (ex-info "Invalid continuous convolution parameters" {}))
      (zero? lambda) Double/NEGATIVE_INFINITY
      (> z 64.0) (continuous/positive-log-density lambda beta y)
      :else
      (let [s (loop [m 0 term 1.0 total 1.0]
                (let [ratio (/ z (* (inc m) (+ m 2))) next (* term ratio)]
                  (if (and (< ratio 1.0) (< (/ next (- 1.0 ratio)) (* 1e-13 total)))
                    total
                    (recur (inc m) next (+ total next)))))]
        (+ (- lambda) (- (* beta y)) (Math/log lambda) (Math/log beta) (Math/log s))))))

(defn- quadrature-weights
  "Positive composite Simpson weights, with a final 3/8 panel for odd n.
  The one-cell case uses the trapezoid; it affects later convolutions only
  through an interval of shrinking width. No interpolated negative masses."
  [n]
  (let [out (double-array (inc n)) even-end (if (odd? n) (- n 3) n)]
    (cond
      (zero? n) out
      (= n 1) (do (aset out 0 0.5) (aset out 1 0.5) out)
      :else
      (do
        (when (pos? even-end)
          (dotimes [j (inc even-end)]
            (aset out j (/ (cond (or (zero? j) (= j even-end)) 1.0 (odd? j) 4.0 :else 2.0) 3.0))))
        (when (odd? n)
          (doseq [[offset weight] [[0 0.375] [1 1.125] [2 1.125] [3 0.375]]
                  :let [j (+ even-end offset)]]
            (aset out j (+ (aget out j) weight))))
        out))))

(defn- integral
  ^double [^doubles values ^doubles weights dx]
  (* (double dx) (loop [j 0 total 0.0]
                   (if (= j (alength values)) total
                       (recur (inc j) (+ total (* (aget values j) (aget weights j))))))))

(defn conditional-convolution
  "Conditional-on-pace/on-off positive-total likelihood, as a tiny gate for
  the later latent-grid recursion. Pieces are [arrival-mean jump-rate].
  `amount` is never rounded or binned. Numerical nodes span [0,amount],
  including that exact endpoint. :mass-check is the quadrature CDF (exact
  observation) or total atom+density+tail mass (cap), not a probability clamp."
  [pieces amount censor resolution]
  (when-not (and (pos-int? resolution) (>= resolution 2) (<= 0 amount)
                 (contains? #{:exact :at-least} censor))
    (throw (ex-info "Invalid continuous allocation grid" {:amount amount :resolution resolution :censor censor})))
  (if (zero? amount)
    {:loglik (if (= :at-least censor) 0.0 (- (reduce + (map first pieces)))) :resolution resolution}
    (let [n (long resolution) dx (/ (double amount) n)
          quadrature (mapv quadrature-weights (range (inc n)))]
      (loop [[[lambda beta] & more] pieces atom 1.0 density (double-array (inc n)) tail 0.0]
        (if (nil? lambda)
          {:loglik (Math/log (if (= :at-least censor) tail (aget density n)))
           :resolution resolution :atom atom :density (aget density n) :cap-tail tail
           :mass-check (+ atom (integral density (nth quadrature n) dx) (if (= :at-least censor) tail 0.0))}
          (let [lambda (double lambda) beta (double beta) p0 (Math/exp (- lambda))
                g (double-array (map #(Math/exp (positive-log-density lambda beta (* dx %))) (range (inc n))))
                sf (when (= :at-least censor)
                     (double-array (map #(Math/exp (continuous/strict-log-tail lambda beta (max 0.0 (- amount (* dx %))))) (range (inc n)))))
                next (double-array (inc n))]
            (dotimes [j (inc n)]
              (let [^doubles weights (nth quadrature j)
                    convolution (* dx (loop [k 0 sum 0.0]
                                        (if (> k j) sum
                                            (recur (inc k) (+ sum (* (aget weights k) (aget density k) (aget g (- j k))))))))]
                (aset next j (+ (* p0 (aget density j)) (* atom (aget g j)) convolution))))
            (let [next-tail (if sf
                              (+ tail (* atom (aget ^doubles sf 0))
                                 (integral (double-array (map * density sf)) (nth quadrature n) dx))
                              0.0)]
              (recur more (* atom p0) next next-tail))))))))

(defn observations
  "Full-precision version-1 amounts, with the same reset provenance and
  exposure policy as native intervals. Raw fractions are never coarsened;
  :amount is the raw endpoint difference or raw remaining cap threshold."
  [readings spec]
  (let [data (interval/observations "agy" readings spec)]
    (-> data
        (assoc :measurement {:kind :continuous-compound-poisson :unit-pct 1.0})
        (update :readings #(mapv (fn [reading] (dissoc reading :level)) %))
        (update :intervals #(mapv (fn [iv]
                                   (-> iv (dissoc :count)
                                       (assoc :amount (- (:raw-end-pct iv) (:raw-start-pct iv))))) %)))))

(defn- append-block [events piece amount censor]
  (let [event {:type :continuous-block :zero-mass (if (and (zero? amount) (= :exact censor)) (:mass piece) 0.0)
               :terms (if (and (zero? amount) (= :exact censor)) [] [[(:mass piece) amount censor]])
               :boundary? (:boundary? piece)}
        previous (peek events)]
    (if (and (= :continuous-block (:type previous)) (not (:boundary? previous)))
      (conj (pop events) (-> event (update :zero-mass + (:zero-mass previous))
                            (update :terms #(into (:terms previous) %))))
      (conj events event))))

(defn prepare
  "Compile full-precision observations. The allocation resolution is a
  numerical integration setting, not meter quantization. Same-block raw
  increments remain separate density terms; exact zeros combine by exposure.
  Spanning positive totals retain all pieces and the exact raw amount."
  [data prof zone spec & {:keys [resolution since quadrature-order] :or {resolution 64 quadrature-order 5}}]
  (when-not (and (pos-int? resolution) (>= resolution 2))
    (throw (ex-info "Invalid continuous allocation resolution" {:resolution resolution})))
  (loop [[iv & more] (cond->> (:intervals data) since (filter #(>= (:known %) since))) time nil events []]
    (if (nil? iv)
      (let [last-reading (peek (:readings data)) last-time (or (:ts last-reading) time)
            tail (if (and time last-time (< time last-time))
                   (filter :boundary? (interval/block-pieces prof zone spec time last-time)) [])]
        {:events (cond-> events (seq tail) (conj {:type :advance :steps (count tail)}))
         :time last-time :last-reading last-reading :resolution resolution :measurement (:measurement data)})
      (let [{:keys [t0 t1 amount censor start-range]} iv]
        (when-not (and (< t0 t1) (number? amount) (Double/isFinite (double amount)) (<= 0 amount))
          (throw (ex-info "Invalid full-precision observation" {:observation iv})))
        (when (and time (< t0 time))
          (throw (ex-info "Full-precision constraints overlap" {:previous-end time :observation iv})))
        (let [missing (if time (filter :boundary? (interval/block-pieces prof zone spec time t0)) [])
              events (cond-> events (seq missing) (conj {:type :advance :steps (count missing)}))
              pieces (interval/block-pieces prof zone spec t0 t1)
              events (cond
                       start-range (conj events {:type :uncertain-continuous :amount amount :censor censor
                                                :branches (interval/quadrature-branches prof zone spec start-range t1 :order quadrature-order)})
                       (and (zero? amount) (= :exact censor)) (reduce #(append-block %1 %2 0.0 :exact) events pieces)
                       (= 1 (count pieces)) (append-block events (first pieces) amount censor)
                       :else (conj events {:type :continuous-interval :pieces pieces :amount amount :censor censor}))]
          (recur more t1 events))))))

(defn- normalize [[^doubles off ^doubles on] shift]
  (#'interval/normalize [off on] shift))

(defn- advance [posterior pieces ctx]
  (reduce (fn [p piece] (if (:boundary? piece) (#'interval/transition p ctx) p)) posterior pieces))

(defn- block-update [[^doubles off ^doubles on] {:keys [zero-mass terms boundary?]} ctx]
  (let [n (long (:n ctx)) kappa (double (:kappa ctx))
        logs (double-array n)
        off-log (if (some (fn [[_ amount _]] (pos? amount)) terms) Double/NEGATIVE_INFINITY 0.0)]
    (dotimes [j n]
      (let [u (aget ^doubles base/drift-grid j)
            beta (/ (* kappa (double (:pi ctx))) (* (double (:c ctx)) (Math/exp u)))]
        (aset logs j
              (reduce + (- (* kappa (double zero-mass)))
                      (map (fn [[mass amount censor]]
                             (if (and (= :exact censor) (pos? amount))
                               (positive-log-density (* kappa mass) beta amount)
                               (continuous/log-emission (* kappa mass) beta amount censor))) terms)))))
    (let [weighted-off (double-array n) weighted-on (double-array n)
          _ (dotimes [j n]
              (aset weighted-off j (+ off-log (Math/log (aget off j))))
              (aset weighted-on j (+ (aget logs j) (Math/log (aget on j)))))
          shift (max (areduce weighted-off j m Double/NEGATIVE_INFINITY (max m (aget weighted-off j)))
                     (areduce weighted-on j m Double/NEGATIVE_INFINITY (max m (aget weighted-on j))))
          post-off (double-array n) post-on (double-array n)]
      (when-not (Double/isFinite shift)
        (throw (ex-info "Continuous block has no representable posterior support" {:reason :posterior-support-underflow})))
      (dotimes [j n]
        (aset post-off j (Math/exp (- (aget weighted-off j) shift)))
        (aset post-on j (Math/exp (- (aget weighted-on j) shift))))
      (let [result (normalize [post-off post-on] shift)]
        (if boundary? (update result :posterior #'interval/transition ctx) result)))))

(defn- interval-update
  "Atom+density/tail recursion on the observed endpoint grid. Uses the same
  proved finite pace-grid transition as native R8. This experimental bridge
  to private native numerical helpers should become shared runtime code only
  after independent convergence checks justify a production candidate."
  [posterior {:keys [pieces amount censor]} ctx resolution]
  (if (zero? amount)
    (if (= censor :at-least)
      {:posterior (advance posterior pieces ctx) :loglik 0.0}
      (reduce (fn [{:keys [posterior loglik]} piece]
                (update (block-update posterior {:zero-mass (:mass piece) :terms [] :boundary? (:boundary? piece)} ctx)
                        :loglik + loglik)) {:posterior posterior :loglik 0.0} pieces))
    (let [n (long resolution) g (long (:n ctx)) dx (/ (double amount) n) censored? (= :at-least censor)
          size (+ n (if censored? 3 2)) tail-index (+ n 2)
          weights (mapv quadrature-weights (range (inc n)))
          states (object-array size)]
      (dotimes [k size] (aset states k (if (zero? k) posterior [(double-array g) (double-array g)])))
      (loop [[piece & more] pieces states states logscale 0.0]
        (if (nil? piece)
          (let [endpoint (aget states (if censored? tail-index (inc n)))]
            (assoc (normalize endpoint logscale) :resolution resolution))
          (let [lambda (* (double (:kappa ctx)) (double (:mass piece))) p0 (Math/exp (- lambda))
                pmfs (object-array g) tails (when censored? (object-array g))
                next (object-array size)
                [^doubles atom-off ^doubles atom-on] (aget states 0)]
            (dotimes [j g]
              (let [beta (/ (* (double (:kappa ctx)) (double (:pi ctx)))
                            (* (double (:c ctx)) (Math/exp (aget ^doubles base/drift-grid j))))]
                (aset pmfs j (double-array (map #(Math/exp (positive-log-density lambda beta (* dx %))) (range (inc n)))))
                (when censored?
                  (aset tails j (double-array (map #(Math/exp (continuous/strict-log-tail lambda beta (max 0.0 (- amount (* dx %)))))
                                                  (range (inc n))))))))
            (aset next 0 [(aclone atom-off) (double-array (map #(* p0 %) atom-on))])
            (dotimes [x (inc n)]
              (let [old (aget states (inc x)) off (aclone ^doubles (first old)) on (double-array g)
                    ^doubles w (nth weights x)]
                (dotimes [j g]
                  (let [^doubles density (aget pmfs j)
                        convolution (* dx (loop [k 0 acc 0.0]
                                            (if (> k x) acc
                                                (recur (inc k) (+ acc (* (aget w k)
                                                                        (aget ^doubles (second (aget states (inc k))) j)
                                                                        (aget density (- x k))))))))]
                    (aset on j (+ (* p0 (aget ^doubles (second old) j)) (* (aget atom-on j) (aget density x)) convolution))))
                (aset next (inc x) [off on])))
            (when censored?
              (let [[^doubles old-off ^doubles old-on] (aget states tail-index)
                    on (double-array g) ^doubles w (nth weights n)]
                (dotimes [j g]
                  (let [^doubles sf (aget tails j)
                        convolution (* dx (loop [k 0 acc 0.0]
                                            (if (> k n) acc
                                                (recur (inc k) (+ acc (* (aget w k)
                                                                        (aget ^doubles (second (aget states (inc k))) j)
                                                                        (aget sf k)))))))]
                    (aset on j (+ (aget old-on j) (* (aget atom-on j) (aget sf 0)) convolution))))
                (aset next tail-index [(aclone old-off) on])))
            (let [^objects next (if (:boundary? piece) (#'interval/transition-states next ctx) next)
                  scale (reduce max 0.0 (for [k (range size) ^doubles a (aget next k)]
                                         (areduce a j m 0.0 (max m (aget a j)))))]
              (when-not (pos? scale) (throw (ex-info "Continuous allocation recursion underflow" {:amount amount})))
              (dotimes [k size] (doseq [^doubles a (aget next k)] (dotimes [j g] (aset a j (/ (aget a j) scale)))))
              (recur more next (+ logscale (Math/log scale))))))))))

(declare uncertain-update)

(defn- run-events [events posterior ctx resolution]
  (reduce (fn [{:keys [posterior loglik]} event]
            (let [result (case (:type event)
                           :continuous-block (block-update posterior event ctx)
                           :continuous-interval (interval-update posterior event ctx resolution)
                           :advance {:posterior (nth (iterate #(#'interval/transition % ctx) posterior) (:steps event)) :loglik 0.0}
                           :uncertain-continuous (uncertain-update posterior event ctx resolution))]
              (update result :loglik + loglik))) {:posterior posterior :loglik 0.0} events))

(defn run-filter
  "Full-precision candidate likelihood on the production finite pace grid.
  Same-block emissions are analytic; spanning positive totals use declared
  positive quadrature. Compare resolutions before fitting or adoption."
  [prepared params]
  (let [ctx (#'interval/context params) prior (base/stationary (:s params))
        initial [(double-array (map #(* (- 1.0 (:pi params)) %) prior))
                 (double-array (map #(* (:pi params) %) prior))]]
    (assoc (run-events (:events prepared) initial ctx (:resolution prepared)) :time (:time prepared)
           :method :continuous-interval-drift-v1 :resolution (:resolution prepared))))

(defn- uncertain-update [posterior {:keys [branches amount censor]} ctx resolution]
  (let [results (mapv (fn [{:keys [weight missing-pieces observed-pieces]}]
                        (assoc (interval-update (advance posterior missing-pieces ctx)
                                                {:pieces observed-pieces :amount amount :censor censor} ctx resolution)
                               :weight weight)) branches)
        shift (reduce max (map :loglik results))
        weights (mapv #(* (:weight %) (Math/exp (- (:loglik %) shift))) results)
        z (reduce + weights) n (:n ctx) off (double-array n) on (double-array n)]
    (doseq [[result weight] (map vector results weights)
            :let [[^doubles poff ^doubles pon] (:posterior result) weight (/ weight z)]]
      (dotimes [j n]
        (aset off j (+ (aget off j) (* weight (aget poff j))))
        (aset on j (+ (aget on j) (* weight (aget pon j))))))
    {:posterior [off on] :loglik (+ shift (Math/log z))}))
