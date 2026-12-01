(ns cch.usage-stan-continuous
  "Experimental B scalar proof exporter, separate from native count Stan.

  This is intentionally NOT a full AGY fitter: observations spanning blocks
  are unsupported here, pending safe continuous-allocation integration. The
  full-precision law uses zero atoms/positive densities/raw cap survival.
  Independent CP priors are explicit inputs; NB kappa is never imported."
  (:require [cheshire.core :as json]))

(defn scalar-proof-data
  "Groups are independent scalar blocks, each a vector of {:mass :amount
  :censor} raw observations sharing on/off and pace. Prior center is named
  {:log-mean-rate :log-burst-frequency :logit-on}; burst frequency is CP-only.
  No percentages are transformed to counts, binned or rounded."
  [groups prior-center & {:keys [prior-scale pace-sd]
                         :or {prior-scale [3.0 3.0 3.0] pace-sd 0.5}}]
  (let [groups (mapv vec groups)
        observations (vec (mapcat identity groups))
        center (mapv prior-center [:log-mean-rate :log-burst-frequency :logit-on])]
    (when-not (and (seq groups) (every? seq groups)
                   (every? #(and (number? %) (Double/isFinite (double %))) center)
                   (= 3 (count prior-scale))
                   (every? #(and (number? %) (Double/isFinite (double %)) (pos? %)) (conj (vec prior-scale) pace-sd)))
      (throw (ex-info "Invalid CP scalar groups or independent law-specific priors" {})))
    (doseq [{:keys [mass amount censor]} observations]
      (when-not (and (number? mass) (Double/isFinite (double mass)) (pos? mass)
                     (number? amount) (Double/isFinite (double amount)) (<= 0 amount)
                     (#{:exact :at-least} censor))
        (throw (ex-info "Invalid raw scalar CP observation" {}))))
    {:model :cp-exponential-continuous-amount-scalar-proof-v1
     :support :independent-single-block-groups-only
     :measurement {:kind :continuous-compound-poisson :unit-pct 1.0}
     :data {:G (count groups) :N (count observations)
            :group_start (vec (butlast (reductions + 1 (map count groups))))
            :group_len (mapv count groups)
            :mass (mapv :mass observations) :amount (mapv :amount observations)
            :censored (mapv #(if (= :at-least (:censor %)) 1 0) observations)
            :cp_prior_center center :cp_prior_scale (vec prior-scale) :cp_pace_sd pace-sd
            :likelihood_enabled 1}}))

(defn write-scalar-proof-data [path groups prior-center & options]
  (let [export (apply scalar-proof-data groups prior-center options)]
    (spit path (json/generate-string (:data export)))
    (dissoc export :data)))
