(ns cch.usage-continuous-product-filter
  "Experimental conservative latent-grid filter for full-precision usage.
  Reuses only the raw observation compiler and proved R8 pace transition;
  the unsafe point-sampled density allocation filter is never invoked.
  Buckets approximate unobserved allocation, while raw amount/endpoints stay
  exact. Numerical resolution validation is separate from mass conservation."
  (:require [cch.usage-baselines :as base]
            [cch.usage-intervals :as native]
            [cch.usage-continuous-filter :as compiler]
            [cch.usage-continuous-buckets :as buckets]
            [cch.usage-model-context :as context]))

(def observations compiler/observations)

(defn prepare [data prof zone spec & options]
  (let [opts (if (and (= 1 (count options)) (map? (first options))) (first options) (apply hash-map options))
        prepared (apply compiler/prepare data prof zone spec options)
        retained (cond->> (:intervals data) (:since opts) (filter #(>= (:known %) (:since opts))))
        known (keep :known (:intervals data))
        bounds {:since (:since opts)
                :known-through (when (seq known) (reduce max known))
                :first-exposure-time (when (seq retained) (reduce min (map :t0 retained)))
                :last-reading-time (:time prepared)}]
    (assoc prepared :integration-method :conservative-product
           :model-context (dissoc (context/model-key {} prof zone spec) :parameters)
           :input-context (context/input-context data bounds))))

(defn- array-sum ^double [^doubles a]
  (areduce a i total 0.0 (+ total (aget a i))))

(defn- state-mass ^double [^objects states density-index]
  (loop [i 0 total 0.0]
    (if (= i (alength states)) total
        (if (= i density-index) (recur (inc i) total)
            (let [[off on] (aget states i)]
              (recur (inc i) (+ total (array-sum off) (array-sum on))))))))

(defn- advance [posterior pieces ctx]
  (reduce (fn [p piece] (if (:boundary? piece) (#'native/transition p ctx) p)) posterior pieces))

(defn- interval-update [posterior {:keys [pieces amount censor]} ctx resolution]
  (cond
    (= 1 (count pieces))
    (let [piece (first pieces)]
      (assoc (#'compiler/block-update posterior
                                      {:zero-mass (if (and (zero? amount) (= :exact censor)) (:mass piece) 0.0)
                                       :terms (if (and (zero? amount) (= :exact censor)) [] [[(:mass piece) amount censor]])
                                       :boundary? (:boundary? piece)} ctx) :max-mass-error 0.0))
    (zero? amount)
    (if (= :at-least censor)
      {:posterior (advance posterior pieces ctx) :loglik 0.0 :max-mass-error 0.0}
      (reduce (fn [{:keys [posterior loglik]} piece]
                (assoc (update (#'compiler/block-update posterior
                                                        {:zero-mass (:mass piece) :terms [] :boundary? (:boundary? piece)} ctx)
                               :loglik + loglik) :max-mass-error 0.0))
              {:posterior posterior :loglik 0.0 :max-mass-error 0.0} pieces))
    :else
    (let [n (long resolution) g (long (:n ctx)) size (+ n 3) density-index (inc n) tail-index (+ n 2)
          dx (/ (double amount) n) states (object-array size)]
      (dotimes [i size] (aset states i (if (zero? i) posterior [(double-array g) (double-array g)])))
      (loop [[piece & more] pieces states states max-error 0.0]
        (if (nil? piece)
          (let [[off on :as endpoint] (aget states (if (= :at-least censor) tail-index density-index))
                cap (when (= :at-least censor) (+ (array-sum off) (array-sum on)))]
            (when (and cap (> cap 1.0))
              (throw (ex-info "Conservative cap probability exceeds one; no clamp applied" {:probability cap})))
            (assoc (#'native/normalize endpoint 0.0) :max-mass-error max-error :resolution resolution))
          (let [lambda (* (double (:kappa ctx)) (double (:mass piece)))
                identity-q (doto (double-array n) (aset 0 1.0))
                inactive-kernel {:atom 1.0 :p (double-array n) :q identity-q :cap (double-array n) :tail 0.0 :density 0.0}
                kernels (mapv (fn [j]
                                (if (some (fn [i] (some #(pos? (aget ^doubles % j)) (aget states i))) (range size))
                                  (let [beta (/ (* (double (:kappa ctx)) (double (:pi ctx)))
                                                (* (double (:c ctx)) (Math/exp (aget ^doubles base/drift-grid j))))]
                                    (buckets/prepare-kernel (buckets/compound-poisson-kernel lambda beta) amount resolution))
                                  inactive-kernel))
                              (range g))
                next (object-array size)
                [^doubles atom-off ^doubles atom-on] (aget states 0)
                atom-on-next (double-array g)]
            (dotimes [j g] (aset atom-on-next j (* (aget atom-on j) (double (:atom (nth kernels j))))))
            (aset next 0 [(aclone atom-off) atom-on-next])
            (dotimes [x n]
              (let [off (aclone ^doubles (first (aget states (inc x)))) on (double-array g)]
                (dotimes [j g]
                  (let [{:keys [^doubles p ^doubles q]} (nth kernels j)]
                    (aset on j (+ (* (aget atom-on j) (aget p x))
                                  (loop [k 0 total 0.0]
                                    (if (> k x) total
                                        (recur (inc k) (+ total (* (aget ^doubles (second (aget states (inc k))) j)
                                                                 (aget q (- x k)))))))))))
                (aset next (inc x) [off on])))
            (doseq [[index density?] [[density-index true] [tail-index false]]]
              (let [[^doubles old-off ^doubles old-on] (aget states index) on (double-array g)]
                (dotimes [j g]
                  (let [{:keys [atom ^doubles p ^doubles cap tail density]} (nth kernels j)
                        convolution (loop [k 0 total 0.0]
                                      (if (= k n) total
                                          (recur (inc k)
                                                 (+ total (* (aget ^doubles (second (aget states (inc k))) j)
                                                             (if density? (/ (aget p (- n k 1)) dx) (aget cap (- n k 1))))))))]
                    (aset on j (+ (if density? (* (double atom) (aget old-on j)) (aget old-on j))
                                  (* (aget atom-on j) (double (if density? density tail))) convolution))))
                (aset next index [(aclone old-off) on])))
            (let [next (if (:boundary? piece) (#'native/transition-states next ctx) next)
                  mass (state-mass next density-index) error (Math/abs (- mass 1.0))]
              (when (> error 1e-8)
                (throw (ex-info "Continuous product transition lost probability mass; no renormalization applied"
                                {:mass mass :resolution resolution :amount amount})))
              (recur more next (max max-error error)))))))))

(declare uncertain-update)

(defn- run-events [events posterior ctx resolution]
  (reduce (fn [{:keys [posterior loglik max-mass-error]} event]
            (let [result (case (:type event)
                           :continuous-block (#'compiler/block-update posterior event ctx)
                           :continuous-interval (interval-update posterior event ctx resolution)
                           :advance {:posterior (nth (iterate #(#'native/transition % ctx) posterior) (:steps event)) :loglik 0.0}
                           :uncertain-continuous (uncertain-update posterior event ctx resolution))]
              (-> result (update :loglik + loglik)
                  (assoc :max-mass-error (max max-mass-error (or (:max-mass-error result) 0.0))))))
          {:posterior posterior :loglik 0.0 :max-mass-error 0.0} events))

(defn run-filter
  "Unvalidated full-precision likelihood/posterior at a declared resolution.
  Marking it validated requires independent density AND posterior resolution
  checks. Checked mass conservation alone does not validate density accuracy."
  [prepared params]
  (let [ctx (#'native/context params) prior (base/stationary (:s params))
        initial [(double-array (map #(* (- 1.0 (:pi params)) %) prior))
                 (double-array (map #(* (:pi params) %) prior))]]
    (assoc (run-events (:events prepared) initial ctx (:resolution prepared))
           :time (:time prepared) :last-reading (:last-reading prepared) :validated? false
           :model-key (assoc (:model-context prepared) :parameters (select-keys params [:c :kappa :pi :s :h]))
           :input-context (:input-context prepared)
           :method :continuous-product-drift-v1 :resolution (:resolution prepared))))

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
    {:posterior [off on] :loglik (+ shift (Math/log z))
     :max-mass-error (reduce max 0.0 (map #(or (:max-mass-error %) 0.0) results))}))

(defn convergence-report
  "Resolution gate for a fixed dataset/parameter point, not a universal
  quadrature certificate. Check log likelihood AND posterior changes apart
  from probability mass. Failed levels remain visible; none is clamped or
  relabeled as a valid model fit. A validated result may feed the posterior-
  only sampler only with its unchanged raw last-reading anchor.
  Refinement must be repeated when observations/parameters/bounds change."
  [prepared params & {:keys [resolutions log-tolerance posterior-tolerance]
                     :or {resolutions [32 64 128] log-tolerance 1e-4 posterior-tolerance 1e-4}}]
  (when-not (and (<= 3 (count resolutions)) (apply < resolutions)
                 (every? #(and (pos-int? %) (>= % 2)) resolutions))
    (throw (ex-info "Need at least three increasing allocation resolutions" {:resolutions resolutions})))
  (let [results (mapv (fn [resolution]
                        (try (run-filter (assoc prepared :resolution resolution) params)
                             (catch clojure.lang.ExceptionInfo e
                               {:resolution resolution :failure (.getMessage e) :details (ex-data e)}))) resolutions)
        pairs (mapv (fn [[a b]]
                      (if (or (:failure a) (:failure b))
                        {:from (:resolution a) :to (:resolution b) :failure :unresolved-level}
                        {:from (:resolution a) :to (:resolution b)
                         :loglik-delta (Math/abs (- (:loglik b) (:loglik a)))
                         :posterior-l1 (reduce + 0.0
                                               (map (fn [a b] (Math/abs (- a b)))
                                                    (mapcat seq (:posterior a)) (mapcat seq (:posterior b))))}))
                    (partition 2 1 results))
        last-pair (peek pairs) before (nth pairs (- (count pairs) 2))
        valid? (and (not-any? :failure results) (not (:failure last-pair))
                    (every? #(Double/isFinite (double (:loglik %))) results)
                    (<= (:loglik-delta last-pair) log-tolerance)
                    (<= (:posterior-l1 last-pair) posterior-tolerance)
                    (<= (:loglik-delta last-pair) (+ 1e-12 (:loglik-delta before)))
                    (<= (:posterior-l1 last-pair) (+ 1e-12 (:posterior-l1 before))))
        final (peek results)]
    (assoc final :validated? valid?
           :validation {:method :positive-product-resolution-refinement
                        :resolutions resolutions :comparisons pairs
                        :log-tolerance log-tolerance :posterior-tolerance posterior-tolerance
                        :levels (mapv #(dissoc % :posterior :last-reading) results)})))
