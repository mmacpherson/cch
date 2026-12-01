(ns cch.usage-stan-continuous-test
  (:require [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [cch.usage-stan-continuous :as stan]))

(def prior {:log-mean-rate (Math/log 0.7) :log-burst-frequency (Math/log 0.4)
            :logit-on (Math/log 1.5)})

(deftest proof-exporter-preserves-raw-amounts-and-cp-specific-priors
  (let [{:keys [data model support]} (stan/scalar-proof-data
                                     [[{:mass 0.2 :amount 0.0 :censor :exact}
                                       {:mass 0.3 :amount 0.123456789 :censor :exact}]
                                      [{:mass 0.4 :amount 0.87654321 :censor :at-least}]] prior)]
    (is (= :cp-exponential-continuous-amount-scalar-proof-v1 model))
    (is (= :independent-single-block-groups-only support))
    (is (= [0.0 0.123456789 0.87654321] (:amount data)))
    (is (= [1 3] (:group_start data)))
    (is (= [2 1] (:group_len data)))
    (is (= [0 0 1] (:censored data)))
    (is (= (:log-burst-frequency prior) (second (:cp_prior_center data))))))

(deftest invalid-scalar-laws-are-rejected
  (doseq [groups [[] [[]] [[{:mass 1.0 :amount -0.1 :censor :exact}]]
                  [[{:mass 0.0 :amount 1.0 :censor :exact}]]
                  [[{:mass 1.0 :amount Double/NaN :censor :exact}]]]]
    (is (thrown? clojure.lang.ExceptionInfo (stan/scalar-proof-data groups prior))))
  (is (thrown? clojure.lang.ExceptionInfo
               (stan/scalar-proof-data [[{:mass 1.0 :amount 0.1 :censor :exact}]]
                                       {:log-mean-rate 0.0 :nb-log-kappa 0.0 :logit-on 0.0}))))

(defn write-parity-fixtures [path]
  (let [cases [["zero-atom" [[{:mass 0.7 :amount 0.0 :censor :exact}]] 0.4]
               ["subtick-density" [[{:mass 0.7 :amount 0.123456789 :censor :exact}]] 0.4]
               ["flat-then-positive-same-block" [[{:mass 0.2 :amount 0.0 :censor :exact}
                                                  {:mass 0.3 :amount 0.37 :censor :exact}]] 0.4]
               ["raw-cap-tail" [[{:mass 0.6 :amount 1.65 :censor :at-least}]] 0.4]
               ["zero-cap-threshold" [[{:mass 0.6 :amount 0.0 :censor :at-least}]] 0.4]
               ["rare-cap-tail" [[{:mass 0.05 :amount 100.0 :censor :at-least}]] 1.2]
               ["mode-centered-density" [[{:mass 2.0 :amount 10.0 :censor :exact}]] 10.0]
               ["independent-block-groups" [[{:mass 0.3 :amount 0.0 :censor :exact}]
                                             [{:mass 0.8 :amount 0.87654321 :censor :exact}]] 0.4]]
        cases (concat cases
                      (for [z [63.999999 64.000001 71.999999 72.000001]
                            :let [frequency 4.0 mass 1.0
                                  beta (/ (* frequency 0.6) (* 0.7 (Math/exp 0.15)))
                                  y (/ z (* frequency mass beta))]]
                        [(str "series-branch-z-" z) [[{:mass mass :amount y :censor :exact}]] frequency]))
        fixtures (mapv (fn [[name groups frequency]]
                         (let [center (assoc prior :log-burst-frequency (Math/log frequency))
                               data (:data (stan/scalar-proof-data groups center))]
                           {:name name :data data
                            :parameters {:cp_log_mean_rate (:log-mean-rate center)
                                         :cp_log_burst_frequency (:log-burst-frequency center)
                                         :cp_logit_on (:logit-on center)
                                         :cp_log_pace (vec (repeat (:G data) 0.15))}})) cases)
        base (first (filter #(= "subtick-density" (:name %)) fixtures))
        underflow (mapv (fn [censor]
                          (-> base (assoc :name (str "underflow-arrival-" (name censor)))
                              (assoc-in [:data :censored] [(if (= censor :at-least) 1 0)])
                              (assoc-in [:parameters :cp_log_mean_rate] -800.0)
                              (assoc-in [:parameters :cp_log_burst_frequency] -800.0))) [:exact :at-least])
        fixtures (into fixtures underflow)]
    (spit path (json/generate-string fixtures))
    (count fixtures)))
