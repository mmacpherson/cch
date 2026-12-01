(ns cch.usage-intervals
  "Candidate interval observation layer for the count-process R8 model.
  This namespace is experimental and is not on the production classpath.

  The shared data contract is version 1. Percentages are always retained.
  Native integer meters use their integer cumulative levels; the declared
  AGY candidate floors cumulative percentages to 1% levels, then differences
  those levels. This does not round individual increments. Cap observations
  are lower bounds on latent counts. Uncertain reset starts use an explicitly
  declared uniform prior, never an invented precise exposure."
  (:require [cch.numeric :as num]
            [cch.usage-baselines :as base]
            [cch.usage-model :as model]))

(defn- canonical-resets [readings cluster]
  (loop [[r & more] (sort (distinct (map #(nth % 2) readings))) prev nil first-r nil out {}]
    (if (nil? r) out
        (let [c (if (and prev (<= (- r prev) cluster)) first-r r)]
          (recur more r c (assoc out r c))))))

(def native-representation-tolerance
  "Absolute percent tolerance for binary representation of native integers.
  This repairs values such as 28.999999999999996, not fractional meter data."
  1e-9)

(defn resolved-native-level
  "Repair only binary representation noise around an integer percentage.
  Shared by native counter increments and zero/cap classification."
  [pct]
  (let [nearest (Math/rint (double pct))]
    (when-not (and (Double/isFinite (double pct))
                   (<= (Math/abs (- (double pct) nearest)) native-representation-tolerance))
      (throw (ex-info "Native integer meter reported a fractional percentage"
                      {:pct pct :tolerance native-representation-tolerance})))
    (long nearest)))

(defn capped?
  "Measurement-aware cap event, preserving the raw value for scoring/UI.
  Native binary representations within the declared integer tolerance resolve
  to their integer level. Genuine AGY fractions are compared without repair."
  [measurement pct]
  (if (= :native-integer (:kind measurement))
    (>= (resolved-native-level pct) 100)
    (>= pct 100.0)))

(defn observations
  "Contract v1 from raw [[seconds pct reset] ...] available at an origin.
  Fractions of seconds are retained. No future readings may be passed.

  Zero-only reset groups are uninitialized counters, retained as presence
  diagnostics. Once a newer positive-bearing reset is seen, older reset
  reports are stale. Reports at the same timestamp/reset use their maximum.
  New counter starts before the last accepted old-counter reading are
  uncertain. A first zero anchors the counter without inventing prior zero
  exposure; a first positive count has a uniform start range between that
  last old reading and its first reading. Those are modeling assumptions,
  recorded in provenance and requiring replay/sensitivity validation."
  [agent readings {:keys [span-secs cluster-secs]}]
  (let [coarsened? (= "agy" agent)
        level (fn [p]
                (if coarsened? (long (Math/floor (double p))) (resolved-native-level p)))
        state-pct (fn [p] (if coarsened? p (level p)))
        canon (canonical-resets readings cluster-secs)
        grouped (group-by #(canon (nth % 2)) readings)
        active (set (for [[r xs] grouped :when (some #(pos? (state-pct (second %))) xs)] r))
        row-index (reduce (fn [index [ts p raw-reset]]
                            (let [r (canon raw-reset) k [ts r]]
                              (cond
                                (not (active r)) (update index :uninitialized-readings inc)
                                (< ts (- r span-secs)) (update index :before-nominal-start inc)
                                (>= ts r) (update index :at-or-after-reset inc)
                                :else (cond-> (update-in index [:rows k] (fnil max 0.0) (double p))
                                        (contains? (:rows index) k) (update :duplicate-timestamp-reset inc)))))
                          {:rows {} :before-nominal-start 0 :at-or-after-reset 0
                           :duplicate-timestamp-reset 0 :uninitialized-readings 0} readings)
        rows (->> (:rows row-index) (map (fn [[[ts r] p]] [ts p r])) (sort-by (juxt first #(nth % 2))))]
    (loop [[[ts pct reset] & more] rows prev nil out [] accepted []
           diagnostics (merge (dissoc row-index :rows)
                              {:input (count readings) :stale 0 :zero-anchors 0 :uncertain-starts 0
                               :native-representation-adjustments 0})]
      (if (nil? ts)
        {:version 1 :measurement (cond-> {:kind (if coarsened? :cumulative-floor :native-integer) :unit-pct 1.0}
                                  (not coarsened?) (assoc :representation-tolerance native-representation-tolerance))
         :readings accepted :intervals out :diagnostics (assoc diagnostics :accepted (count accepted))}
        (let [same? (= reset (:reset prev))
              stale? (or (and prev (< reset (:reset prev)))
                         (and same? (if coarsened? (< pct (:pct prev)) (< (level pct) (:level prev)))))]
          (if stale?
            (recur more prev out accepted (update diagnostics :stale inc))
            (let [nominal (- reset span-secs)
                  overlap? (and prev (not same?) (< nominal (:ts prev)))
                  zero-anchor? (and overlap? (zero? (state-pct pct)))
                  start (if same? (:ts prev) (if overlap? (:ts prev) nominal))
                  start-pct (if same? (:pct prev) 0.0)
                  count (- (level pct) (level start-pct))
                  provenance (when overlap?
                               {:reason :nominal-start-overlap :nominal-start nominal
                                :previous-reset (:reset prev) :previous-reading (:ts prev)
                                :start-prior :uniform})
                  reading (cond-> {:ts ts :pct pct :level (level pct) :reset reset}
                            zero-anchor? (assoc :baseline :zero-anchor :provenance provenance))
                  interval (when (and (not zero-anchor?) (< (state-pct start-pct) 100.0)
                                      (or (< start ts) (pos? count)))
                             (cond-> {:t0 start :t1 ts :count count
                                      :censor (if (>= (state-pct pct) 100.0) :at-least :exact)
                                      :raw-start-pct start-pct :raw-end-pct pct
                                      :known ts :reset reset
                                      :baseline (cond same? :reading overlap? :uncertain-reset :else :nominal-start)}
                               overlap? (assoc :start-range [start ts] :provenance provenance)))]
              (recur more reading (cond-> out interval (conj interval)) (conj accepted reading)
                     (cond-> diagnostics zero-anchor? (update :zero-anchors inc)
                       (and (not coarsened?) (not (== pct (Math/rint (double pct))))) (update :native-representation-adjustments inc)
                       (and overlap? (not zero-anchor?)) (update :uncertain-starts inc))))))))))

(defn block-pieces
  "Clock/profile exposure in each latent block of [t0,t1). :hours entries
  are [zero-based hour-of-week bin, hours] for Stan/profile parity. A right
  edge on a block boundary transitions the latent states after its emission."
  [prof zone spec t0 t1]
  (loop [t t0 out []]
    (if (>= t t1) out
        (let [end (min t1 (* 3600 (inc (long (Math/floor (/ (double t) 3600.0))))))
              bin (model/hour-of-week zone (long t))
              exposure (/ (double (- end t)) 3600.0)
              boundary? (and (zero? (mod end 3600)) (model/block-start? zone spec (long end)))
              piece {:t0 t :t1 end :mass (* exposure (nth prof bin)) :hours [[bin exposure]] :boundary? boundary?}
              out (if (or (empty? out) (:boundary? (peek out)))
                    (conj out piece)
                    (conj (pop out) (-> piece (assoc :t0 (:t0 (peek out)))
                                       (update :mass + (:mass (peek out)))
                                       (update :hours #(into (:hours (peek out)) %)))))]
          (recur end out)))))

(defn- append-block [events piece count]
  (let [event {:type :block :mass (:mass piece) :count count
               :terms (if (pos? count) [[(:mass piece) count]] [])
               :boundary? (:boundary? piece)}
        previous (peek events)]
    (if (and (= :block (:type previous)) (not (:boundary? previous)))
      (conj (pop events) (-> event (update :mass + (:mass previous))
                            (update :count + (:count previous))
                            (update :terms #(into (:terms previous) %))))
      (conj events event))))

(def ^:private quadrature-rules
  {3 [[-0.7745966692414834 0.5555555555555556] [0.0 0.8888888888888888] [0.7745966692414834 0.5555555555555556]]
   5 [[-0.9061798459386640 0.2369268850561891] [-0.5384693101056831 0.4786286704993665]
      [0.0 0.5688888888888889] [0.5384693101056831 0.4786286704993665] [0.9061798459386640 0.2369268850561891]]
   9 [[-0.9681602395076261 0.0812743883615744] [-0.8360311073266358 0.1806481606948574]
      [-0.6133714327005904 0.2606106964029354] [-0.3242534234038089 0.3123470770400029]
      [0.0 0.3302393550012598] [0.3242534234038089 0.3123470770400029]
      [0.6133714327005904 0.2606106964029354] [0.8360311073266358 0.1806481606948574]
      [0.9681602395076261 0.0812743883615744]]})

(defn quadrature-branches
  "Uniform-reset-time quadrature, split at every profile hour (hence every
  model block). Each branch first evolves without an observation from lo
  to :start, then constrains a count over [:start,end). Weights sum to one.
  This is a declared reset-time prior and a numerical approximation, not
  knowledge of the provider. Compare orders 3/5/9 in sensitivity checks."
  [prof zone spec [lo hi] end & {:keys [order] :or {order 5}}]
  (when-not (and (< lo hi) (<= hi end) (contains? quadrature-rules order))
    (throw (ex-info "Invalid uniform reset-time range or quadrature order" {:range [lo hi] :end end :order order})))
  (vec (mapcat
         (fn [[a b]]
           (let [half (* 0.5 (- b a)) mid (* 0.5 (+ a b))]
             (for [[node weight] (quadrature-rules order)
                   :let [start (+ mid (* half node))]]
               {:weight (/ (* half weight) (- hi lo)) :start start
                :missing-pieces (block-pieces prof zone spec lo start)
                :observed-pieces (block-pieces prof zone spec start end)})))
         (loop [t lo out []]
           (if (>= t hi) out
               (let [end (min hi (* 3600 (inc (long (Math/floor (/ (double t) 3600.0))))))]
                 (recur end (conj out [t end]))))))))

(defn prepare
  "Compile the version-1 observations once for repeated parameter fitting.
  Exact observations within a latent block combine their NB sufficient
  statistics, keeping each positive increment's coefficient to identify
  kappa. Zero constraints across blocks split exactly; only positive totals
  spanning blocks need count augmentation. Unobserved spans only transition.
  The profile is held fixed during this compiled likelihood's optimization."
  [observation-data prof zone spec & {:keys [quadrature-order since] :or {quadrature-order 5}}]
  (loop [[iv & more] (cond->> (:intervals observation-data) since (filter #(>= (:known %) since))) time nil events [] retained 0]
    (if (nil? iv)
      (let [last-reading (peek (:readings observation-data))
            last-time (or (:ts last-reading) time)
            tail (if (and time last-time (< time last-time))
                   (filter :boundary? (block-pieces prof zone spec time last-time)) [])]
        {:version 1 :measurement (:measurement observation-data)
         :events (cond-> events (seq tail) (conj {:type :advance :steps (count tail)}))
         :time last-time :last-reading last-reading
         :n-input-observations (count (:intervals observation-data)) :n-observations retained})
      (let [{:keys [t0 t1 count censor start-range]} iv]
        (when-not (and (< t0 t1) (integer? count) (<= 0 count 100))
          (throw (ex-info "Invalid count/exposure constraint" {:observation iv})))
        (when (and time (< t0 time))
          (throw (ex-info "Observation constraints overlap" {:previous-end time :observation iv})))
        (let [missing (if time (filter :boundary? (block-pieces prof zone spec time t0)) [])
              events (cond-> events (seq missing) (conj {:type :advance :steps (clojure.core/count missing)}))
              pieces (block-pieces prof zone spec t0 t1)
              events (cond
                       start-range (conj events {:type :uncertain :count count :censor censor :observation iv
                                                :branches (quadrature-branches prof zone spec start-range t1
                                                                               :order quadrature-order)})
                       (= censor :at-least) (conj events {:type :interval :pieces pieces :count count :censor censor})
                       (zero? count) (reduce #(append-block %1 %2 0) events pieces)
                       (= 1 (clojure.core/count pieces)) (append-block events (first pieces) count)
                       :else (conj events {:type :interval :pieces pieces :count count :censor censor}))]
          (recur more t1 events (inc retained)))))))

(defn- context [{:keys [c kappa pi s h] :as params}]
  (let [phi (Math/pow 2.0 (/ -1.0 h))
        innov (max 1e-3 (* s (Math/sqrt (- 1.0 (* phi phi)))))
        n (alength ^doubles base/drift-grid)
        logp (double-array n) logq (double-array n)]
    (dotimes [j n]
      (let [ct (* (/ c pi) (Math/exp (aget ^doubles base/drift-grid j)))
            den (Math/log (+ kappa ct))]
        (aset logp j (- (Math/log ct) den))
        (aset logq j (- (Math/log kappa) den))))
    (let [kernel (base/kernel phi innov)]
      (assoc params :n n :logp logp :logq logq :kernel kernel
             :kernel-starts (long-array (map first kernel))
             :kernel-weights (object-array (map second kernel))))))

(defn- transition-states
  "Apply one shared banded kernel to every count bucket. Grid-major scratch
  arrays make the bucket dimension contiguous and avoid rebuilding vector
  kernel views for each bucket in a cross-block total."
  [^objects states {:keys [n pi ^longs kernel-starts ^objects kernel-weights]}]
  (let [n (long n) pi (double pi) m (alength states)
        source (double-array (* n m)) target (double-array (* n m))]
    (dotimes [k m]
      (let [[^doubles off ^doubles on] (aget states k)]
        (dotimes [j n] (aset source (+ (* j m) k) (+ (aget off j) (aget on j))))))
    (dotimes [j n]
      (let [lo (aget kernel-starts j) ^doubles weights (aget kernel-weights j) from (* j m)]
        (dotimes [b (alength weights)]
          (let [to (* (+ lo b) m) weight (aget weights b)]
            (dotimes [k m]
              (let [p (aget source (+ from k)) idx (+ to k)]
                (when (> p 1e-300)
                  (aset target idx (+ (aget target idx) (* weight p))))))))))
    (let [out (object-array m)]
      (dotimes [k m]
        (let [off (double-array n) on (double-array n)]
          (dotimes [j n]
            (let [p (aget target (+ (* j m) k))]
              (aset off j (* (- 1.0 pi) p)) (aset on j (* pi p))))
          (aset out k [off on])))
      out)))

(defn- transition [posterior ctx]
  (aget ^objects (transition-states (object-array [posterior]) ctx) 0))

(defn- array-sum ^double [^doubles a]
  (areduce a i total 0.0 (+ total (aget a i))))

(defn- normalize [[^doubles off ^doubles on] shift]
  (let [z (+ (array-sum off) (array-sum on))]
    (when-not (and (pos? z) (Double/isFinite z))
      (throw (ex-info "Interval likelihood normalization failed" {:normalizer z})))
    (dotimes [j (alength off)]
      (aset off j (/ (aget off j) z))
      (aset on j (/ (aget on j) z)))
    {:posterior [off on] :loglik (+ shift (Math/log z))}))

(defn- block-update [[^doubles off ^doubles on] {:keys [mass count terms boundary?]} ctx]
  (let [{:keys [n kappa ^doubles logp ^doubles logq]} ctx
        n (long n) kappa (double kappa) mass (double mass) count (double count)
        coefficient (double (reduce + 0.0 (for [[a y] terms :let [r (* kappa (double a))]]
                                            (- (num/log-gamma (+ r (double y))) (num/log-gamma r) (num/log-gamma (inc y))))))
        logs (double-array n)
        _ (dotimes [j n] (aset logs j (+ coefficient (* kappa mass (aget logq j)) (* count (aget logp j)))))
        shift (if (zero? count) 0.0 (areduce logs j m Double/NEGATIVE_INFINITY (max m (aget logs j))))
        post-off (double-array n) post-on (double-array n)]
    (dotimes [j n]
      (aset post-off j (if (zero? count) (aget off j) 0.0))
      (aset post-on j (* (aget on j) (Math/exp (- (aget logs j) shift)))))
    (let [result (normalize [post-off post-on] shift)]
      (if boundary? (update result :posterior transition ctx) result))))

(defn- count-pmfs
  "[pmf-by-grid, sf-by-grid] for 0..K; SF is only needed by cap buckets.
  NB probabilities use recurrence; one incomplete beta per grid point gives
  the stable tail at K, then descending sums give every smaller tail."
  [mass limit censored? {:keys [n kappa ^doubles logp ^doubles logq]}]
  (let [n (long n) pmfs (object-array n) tails (when censored? (object-array n))
        r (* (double kappa) (double mass))]
    (dotimes [j n]
      (let [p (Math/exp (aget logp j))
            pmf (double-array (inc limit))]
        (aset pmf 0 (Math/exp (* r (aget logq j))))
        (dotimes [k limit]
          (aset pmf (inc k) (* (aget pmf k) p (/ (+ r k) (inc k)))))
        (aset pmfs j pmf)
        (when censored?
          (let [sf (double-array (inc limit))]
            (aset sf limit (if (zero? limit) 1.0 (num/beta-inc (double limit) r p)))
            (loop [k (dec limit)]
              (when (pos? k)
                (aset sf k (+ (aget sf (inc k)) (aget pmf k)))
                (recur (dec k))))
            (aset sf 0 1.0)
            (aset tails j sf)))))
    [pmfs tails]))

(defn- interval-update
  "Finite count-augmented recursion. Censored observations use an absorbing
  count >=K bucket, preserving the entire cap tail instead of count=K."
  [posterior {:keys [pieces count censor]} ctx]
  (let [{:keys [n]} ctx limit (long count) censored? (= :at-least censor)
        states (object-array (inc limit))]
    (dotimes [k (inc limit)]
      (aset states k (if (zero? k) posterior [(double-array n) (double-array n)])))
    (loop [[piece & more] pieces states states ll 0.0]
      (if (nil? piece)
        (let [result (normalize (aget states limit) 0.0)] (update result :loglik + ll))
        (let [[^objects pmfs ^objects tails] (count-pmfs (:mass piece) limit censored? ctx)
              next (object-array (inc limit))
              on-by-count (object-array (map second states))]
          (dotimes [y (inc limit)]
            (let [off (aclone ^doubles (first (aget states y))) on (double-array n)]
              (dotimes [j n]
                (let [^doubles pmf (aget pmfs j)]
                  (aset on j
                        (double (if (and censored? (= y limit))
                          (+ (aget ^doubles (aget on-by-count limit) j)
                             (loop [k 0 acc 0.0]
                               (if (= k limit) acc
                                   (recur (inc k)
                                          (+ acc (* (aget ^doubles (aget on-by-count k) j)
                                                    (aget ^doubles (aget tails j) (- limit k))))))))
                          (loop [k 0 acc 0.0]
                            (if (> k y) acc
                                (recur (inc k)
                                       (+ acc (* (aget ^doubles (aget on-by-count (- y k)) j)
                                                 (aget pmf k)))))))))))
              (aset next y [off on])))
          ;; Scale all count buckets together. The discarded mass at >K is
          ;; restored by this log normalizer for exact (non-censored) counts.
          (let [^objects next (if (:boundary? piece) (transition-states next ctx) next)
                z (loop [k 0 total 0.0]
                    (if (> k limit) total
                        (let [[off on] (aget next k)]
                          (recur (inc k) (+ total (array-sum off) (array-sum on))))))]
            (when-not (pos? z) (throw (ex-info "Count recursion underflow" {:count limit})))
            (dotimes [k (inc limit)]
              (doseq [^doubles a (aget next k)]
                (dotimes [j n] (aset a j (/ (aget a j) z)))))
            (recur more next (+ ll (Math/log z)))))))))

(declare uncertain-update)

(defn- run-events [events posterior ctx]
  (reduce (fn [{:keys [posterior loglik]} event]
            (let [result (case (:type event)
                           :block (block-update posterior event ctx)
                           :interval (interval-update posterior event ctx)
                           :advance {:posterior (nth (iterate #(transition % ctx) posterior) (:steps event)) :loglik 0.0}
                           :uncertain (uncertain-update posterior event ctx))]
              (update result :loglik + loglik)))
          {:posterior posterior :loglik 0.0} events))

(defn run-filter
  "Likelihood and current [off,on] pace-grid posterior of prepared events.
  This is the candidate's production-facing fitting/filter interface."
  [prepared params]
  (let [ctx (context params) prior (base/stationary (:s params))
        off (double-array (map #(* (- 1.0 (:pi params)) %) prior))
        on (double-array (map #(* (:pi params) %) prior))]
    (assoc (run-events (:events prepared) [off on] ctx) :time (:time prepared))))

(defn- uncertain-update [posterior {:keys [branches count censor]} ctx]
  (let [results (mapv (fn [{:keys [weight missing-pieces observed-pieces]}]
                        (let [p (reduce (fn [p piece] (if (:boundary? piece) (transition p ctx) p))
                                        posterior missing-pieces)]
                          (assoc (interval-update p {:pieces observed-pieces :count count :censor censor} ctx)
                                 :weight weight))) branches)
        shift (reduce max (map :loglik results))
        weights (mapv #(* (:weight %) (Math/exp (- (:loglik %) shift))) results)
        z (reduce + weights)
        n (:n ctx) off (double-array n) on (double-array n)]
    (doseq [[result w] (map vector results weights)
            :let [[^doubles poff ^doubles pon] (:posterior result) w (/ w z)]]
      (dotimes [j n]
        (aset off j (+ (aget off j) (* w (aget poff j))))
        (aset on j (+ (aget on j) (* w (aget pon j))))))
    {:posterior [off on] :loglik (+ shift (Math/log z))}))

(defn fit
  "Penalized ML with the same natural parameters and prior scales as R8.
  `initial` only warm-starts the optimizer; it never changes prior centers.
  `max-iter`/`tol` allow bounded feasibility checks. Returned diagnostics
  distinguish hitting the iteration limit from satisfying the objective
  spread criterion. A valid fit still requires held-out replay acceptance."
  [prepared & {:keys [initial max-iter tol] :or {max-iter 3000 tol 1e-6}}]
  (let [events (:events prepared)
        total (reduce + 0.0 (map #(or (:count %) 0) events))
        mass (reduce + 0.0
                     (map (fn [event]
                            (case (:type event)
                              :block (:mass event)
                              :interval (reduce + (map :mass (:pieces event)))
                              :uncertain (reduce + (for [b (:branches event)]
                                                     (* (:weight b) (reduce + (map :mass (:observed-pieces b))))))
                              0.0)) events))
        c0 (max 1e-6 (/ total (max 1e-9 mass)))
        pack (fn [{:keys [c kappa pi s h]}] [(Math/log c) (Math/log kappa) (Math/log (/ pi (- 1.0 pi))) (Math/log s) (Math/log h)])
        unpack (fn [[lc lk lp ls lh]] {:c (Math/exp lc) :kappa (Math/exp lk)
                                       :pi (/ 1.0 (+ 1.0 (Math/exp (- lp)))) :s (Math/exp ls) :h (Math/exp lh)})
        center [(Math/log c0) 0.0 0.0 (Math/log 0.5) (Math/log 7.0)]
        sd [3.0 3.0 3.0 1.0 1.0]
        penalty (fn [x] (* 0.5 (reduce + (map (fn [v mu s] (Math/pow (/ (- v mu) s) 2)) x center sd))))
        evaluations (volatile! 0)
        objective (fn [x]
                    (vswap! evaluations inc)
                    (try (let [p (unpack x)
                               ll (:loglik (run-filter prepared p))
                               v (+ (- ll) (penalty x))]
                           (if (Double/isFinite v) v 1e300))
                         (catch Exception _ 1e300)))
        result (num/nelder-mead objective (if initial (pack initial) center) :tol tol :max-iter max-iter)]
    (assoc (unpack (:x result)) :method :interval-drift-v1 :rung 8
           :diagnostics {:iterations (:iterations result) :evaluations @evaluations
                         :objective (:fx result) :converged? (< (:iterations result) max-iter)})))

(defn forecast-path
  "R8 predictive path from the latest raw reading, preserving exact live pct.
  Usage since that reading is unobserved, so simulation includes the elapsed
  gap through `now`; it is never replaced with zero. Output summaries after
  now match the production path shape. The final point additionally carries
  sorted :draws for capped CRPS; `path? false` keeps only the final point.
  Demand is simulated uncapped; observed current=100 returns meter=100.
  Native integer meters preserve their raw anchor. The AGY coarsened arm
  needs explicit :coarse-phase-policy :fixed-phase-experimental to use the
  provisional raw-anchor-plus-integer-count prediction: this holds residual
  phase fixed and is NOT the full-precision continuous observation model."
  [params prof zone spec prepared now end exact-live-pct
   & {:keys [n seed path? coarse-phase-policy] :or {n 3000 seed 1 path? true}}]
  (let [coarsened? (= :cumulative-floor (get-in prepared [:measurement :kind]))
        already-capped? (capped? (:measurement prepared) exact-live-pct)
        _ (when (and coarsened? (not= :fixed-phase-experimental coarse-phase-policy))
            (throw (ex-info "Coarsened AGY counts need an explicit experimental phase policy; use the continuous arm for full-precision inference"
                            {:measurement (:measurement prepared)})))
        {:keys [c kappa pi s h]} params
        {:keys [posterior time]} (run-filter prepared params)
        start (min end (or time now))
        pieces (vec (model/future-pieces prof zone spec start end (:path-step-secs spec)))
        pieces (if (seq pieces) pieces [[end 0.0 0]])
        k (count pieces)
        keep-indices (if path? (vec (keep-indexed (fn [j [t]] (when (>= t now) j)) pieces)) [(dec k)])
        keep-indices (if (seq keep-indices) keep-indices [(dec k)])
        cols (into {} (map #(vector % (double-array n)) keep-indices))
        [^doubles off ^doubles on] posterior
        g (alength ^doubles base/drift-grid)
        cdf (double-array (* 2 g))
        _ (loop [j 0 total 0.0]
            (when (< j (* 2 g))
              (let [v (+ total (if (< j g) (aget off j) (aget on (- j g))))]
                (aset cdf j v) (recur (inc j) v))))
        rng (num/rng seed)
        phi (Math/pow 2.0 (/ -1.0 h))
        innov (max 1e-3 (* s (Math/sqrt (- 1.0 (* phi phi)))))
        c-on (/ c pi)]
    (dotimes [i n]
      (let [draw (.nextDouble rng)
            q (java.util.Arrays/binarySearch cdf draw)
            q (min (dec (* 2 g)) (if (neg? q) (- (inc q)) q))
            u (+ (aget ^doubles base/drift-grid (mod q g)) (* 0.05 (- (.nextDouble rng) 0.5)))]
        (loop [j 0 previous-block 0 u u on? (>= q g) value (if already-capped? 100.0 (double exact-live-pct))]
          (when (< j k)
            (let [[_ mass block] (nth pieces j)
                  new-block? (not= block previous-block)
                  u (if new-block? (+ (* phi u) (* innov (.nextGaussian rng))) u)
                  on? (if new-block? (< (.nextDouble rng) pi) on?)
                  use (if (and (not already-capped?) on? (pos? mass))
                        (double (num/poisson-sample rng (num/gamma-sample rng (* kappa mass) (/ kappa (* c-on (Math/exp u))))))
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
                       :p-cap (/ (double (count (filter #(>= % 100.0) col))) n)}
                coarsened? (assoc :phase-policy :fixed-phase-experimental)
                (= j (dec k)) (assoc :draws col)))) keep-indices)))
