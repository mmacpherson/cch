(ns cch.usage-stan-interval-test
  (:require [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [cch.usage-stan-interval :as stan]
            [cch.usage-model :as model]
            [cch.usage-intervals :as intervals])
  (:import (java.time ZoneId)))

(def ^:private utc (ZoneId/of "UTC"))
(def ^:private t0 1780272000.0)

(defn- observation-data [ivs]
  {:version 1 :measurement {:kind :native-integer :unit-pct 1.0}
   :readings [] :intervals ivs :diagnostics {}})

(defn- iv [start end count & [extra]]
  (merge {:t0 (+ t0 start) :t1 (+ t0 end) :count count :censor :exact
          :raw-start-pct 0.0 :raw-end-pct (double count)
          :known (+ t0 end) :reset (+ t0 18000) :baseline :reading} extra))

(deftest fractional-clock-exposure-and-csr-are-preserved
  (let [{:keys [data cells model]} (stan/fit-data
                                   {["synthetic" :five-hour]
                                    (observation-data [(iv 0.25 3600.75 5)])}
                                   utc model/specs)]
    (is (= :r8-continuous-interval-v1 model))
    (is (= [["synthetic" :five-hour]] cells))
    (is (= [1 2] (:piece_block data)))
    (is (= [1 2 3] (:hour_ptr data)))
    (is (= [1 1] (:block_gap data)))
    (is (= [5] (:observed_count data)))
    (is (= [1 2] (:branch_ptr data)))
    (is (= [1] (:cell_obs_start data)))
    (is (= [1 3] (:piece_ptr data)))
    (is (< (Math/abs (- (/ 3600.5 3600.0) (reduce + (:live data)))) 1e-12))))

(deftest same-block-state-and-unobserved-block-gaps
  (let [data (:data (stan/fit-data
                     {["synthetic" :five-hour]
                      (observation-data [(iv 0 900 0) (iv 900 1800 1) (iv 10900 11000 2)])}
                     utc model/specs))]
    (is (= 2 (:B data)))
    (is (= [1 3] (:block_gap data)))
    (is (= [1 1 2] (:piece_block data) (:end_block data)))
    (is (= [0 1 2] (:observed_count data)))))

(deftest uniform-reset-branches-share-clock-blocks
  (let [data (:data (stan/fit-data
                     {["synthetic" :five-hour]
                      (observation-data [(iv 3000 4200 4
                                             {:baseline :uncertain-reset
                                              :start-range [(+ t0 3000) (+ t0 4200)]})])}
                     utc model/specs))]
    (is (= 10 (:Q data)))
    (is (= 2 (:B data)))
    (is (= [2] (:end_block data)))
    (is (= [1 11] (:branch_ptr data)))
    (is (= 15 (:P data)))
    (is (< (Math/abs (- 1.0 (reduce + (:branch_weight data)))) 1e-12))
    (is (every? #{1 2} (:piece_block data)))))

(deftest cell-offsets-and-cap-thresholds-are-explicit
  (let [{:keys [data cells]} (stan/fit-data
                             {["a" :five-hour] (observation-data [(iv 0 1800 3 {:censor :at-least})])
                              ["b" :five-hour] (observation-data [(iv 0 5400 2)])}
                             utc model/specs)]
    (is (= [["a" :five-hour] ["b" :five-hour]] cells))
    (is (= [1 2] (:cell_block_start data) (:cell_obs_start data)))
    (is (= [1 2] (:cell_block_len data)))
    (is (= [1 2 3] (:piece_block data)))
    (is (= [1 0] (:censored data)))
    (is (= [3 2] (:observed_count data)))))

(deftest reject-unsupported-measurements-and-overlaps
  (is (thrown? clojure.lang.ExceptionInfo
               (stan/fit-data {["synthetic" :five-hour]
                               (assoc-in (observation-data [(iv 0 1 1)]) [:measurement :unit-pct] 0.1)}
                              utc model/specs)))
  (is (thrown? clojure.lang.ExceptionInfo
               (stan/fit-data {["synthetic" :five-hour]
                               (observation-data [(iv 0 2 1) (iv 1 3 1)])}
                              utc model/specs))))

(defn write-parity-fixtures
  "Write synthetic tiny cases only, for check_usage_stan_interval.py."
  [path]
  (let [cases [["single-block-positive" [(iv 0 1800 3)]]
               ["same-block-shared-on-state" [(iv 0 900 0) (iv 900 1800 2)]]
               ["cross-block-total" [(iv 900 4500 3)]]
               ["cap-tail" [(iv 900 4500 3 {:censor :at-least})]]
               ["zero-threshold-is-uninformative" [(iv 0 4500 0 {:censor :at-least})]]
               ["rare-cap-survival" [(iv 0 1800 100 {:censor :at-least})]]
               ["fractional-clock-and-unobserved-gap" [(iv 0.25 1800.75 1) (iv 10900.25 11000.75 2)]]
               ["uniform-reset-and-next-reading"
                [(iv 3000 4200 2 {:baseline :uncertain-reset
                                  :start-range [(+ t0 3000) (+ t0 4200)]})
                 (iv 4200 4500 1)]]
               ["mean-underflow-exact" [(iv 0 1800 3)]]
               ["mean-underflow-cap" [(iv 0 1800 100 {:censor :at-least})]]]
        fixtures
        (vec
          (for [[name ivs] cases narrow? [false true]
                :let [stress? (.startsWith name "mean-underflow")]
                :when (or (not stress?) (not narrow?))
                :let [natural {:c 0.7 :kappa 1.3 :pi 0.6 :s (if narrow? 1e-6 0.5) :h 3.5}
                      observation (observation-data ivs)
                      data (:data (stan/fit-data
                                    {["synthetic" :five-hour] observation} utc model/specs
                                    :n-daily 1 :prior-centers {:five-hour natural :seven-day natural}))
                      data (if stress? (assoc-in data [:x0 1 0] -800.0) data)]]
            (cond-> {:name (str name (when narrow? "-narrow-grid")) :data data
                     :log-mean-stress stress?
                     :parameters {:z_profile [0.0 0.0]
                                  :mu [(vec (repeat 5 0.0)) (vec (repeat 5 0.0))]
                                  :tau [(vec (repeat 5 0.5)) (vec (repeat 5 0.5))]
                                  :z_cell [(vec (repeat 5 0.0))]
                                  :z_pace (if narrow? (vec (repeat (:B data) 0.0))
                                              (mapv #(* 0.3 (- % 0.5)) (range (:B data))))}}
              narrow?
              (assoc :grid-log-likelihood
                     (:loglik (intervals/run-filter
                                (intervals/prepare observation (vec (repeat 168 1.0)) utc (model/specs :five-hour))
                                natural))))))]
    (spit path (json/generate-string fixtures))
    (count fixtures)))

(deftest reject-nonfinite-clocks-and-inconsistent-reset-ranges
  (doseq [bad [(iv 0 1 1 {:t0 Double/NEGATIVE_INFINITY})
               (iv 0 1 1 {:t1 Double/NaN})
               (iv 0 1 1 {:start-range [(- t0 1) (+ t0 1)]})
               (iv 0 1 1 {:start-range [t0 (+ t0 2)]})]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (stan/fit-data {["synthetic" :five-hour] (observation-data [bad])}
                                utc model/specs)))))
