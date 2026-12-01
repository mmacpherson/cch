(ns cch.usage-coverage-test
  "Fixtures for bench/cch/usage_coverage.clj, an isolated R8 experiment.
  bench must be on the classpath; production never requires this namespace."
  (:require [cch.usage-coverage :as coverage]
            [cch.usage-baselines :as base]
            [cch.usage-model :as model]
            [clojure.test :refer [deftest is]])
  (:import (java.time ZoneId)))

(def utc (ZoneId/of "UTC"))
(def t0 1780272000) ; Monday 00:00 UTC
(def hour 3600)
(def flat (vec (repeat 168 1.0)))
(def params {:c 0.7 :kappa 1.2 :pi 0.6 :s 0.4 :h 3.0})
(defn iv [start end total] {:t0 start :t1 end :total total})
(defn ll [ivs spec] (:loglik (coverage/filter-intervals ivs params flat utc spec)))
(defn legacy-ll [blocks] (:loglik (#'base/drift-filter blocks params)))
(defn close? [a b] (< (Math/abs (- a b)) 1e-10))

(deftest reading-presence-and-constrained-totals-are-distinct
  (let [spec (model/specs :five-hour)
        reset (+ t0 (* 5 hour))
        {:keys [readings intervals]}
        (coverage/observations [[(+ t0 hour) 10 reset]
                                [(+ t0 (* 2 hour)) 8 (+ reset 7)] ; stale
                                [(+ t0 (* 3 hour)) 13 reset]
                                [(+ t0 (* 4 hour)) 13 reset]] spec)]
    (is (= [10.0 13.0 13.0] (mapv :pct readings)))
    (is (= [10.0 3.0 0.0] (mapv :total intervals)))
    (is (= [t0 (+ t0 hour) (+ t0 (* 3 hour))] (mapv :t0 intervals)))
    (is (= [:scheduled-start :reading :reading] (mapv :baseline intervals)))
    (is (= (+ t0 (* 4 hour)) (:t1 (peek intervals))) "no invented tail to reset")
    (is (= (+ t0 (* 3 hour)) (:known (second intervals))) "total known only at reappearance")))

(deftest no-invented-zero-between-windows-and-no-rounding
  (let [spec (model/specs :five-hour)
        r1 (+ t0 (* 5 hour))
        start2 (+ t0 (* 10 hour))
        r2 (+ start2 (* 5 hour))
        {:keys [intervals]}
        (coverage/observations [[(+ t0 hour) 0.125 r1]
                                [(+ start2 hour) 0.25 r2]] spec)]
    (is (= [0.125 0.25] (mapv :total intervals)))
    (is (= [t0 start2] (mapv :t0 intervals)))
    (is (= 2 (count intervals)) "neither unreported tails nor inter-window zeros")))

(deftest cap-and-zero-intervals-are-not-silently-dropped
  (let [spec (model/specs :five-hour)
        reset (+ t0 (* 5 hour))
        {:keys [intervals readings]}
        (coverage/observations [[(+ t0 hour) 0 reset]
                                [(+ t0 (* 2 hour)) 100 reset]
                                [(+ t0 (* 3 hour)) 100 reset]] spec)]
    (is (= [0.0 100.0] (mapv :total intervals)))
    (is (true? (:censored? (second intervals))))
    (is (= 3 (count readings)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"uncensored integer"
                         (ll intervals spec)))))

(deftest matches-production-r8-with-fully-observed-blocks
  (let [spec (model/specs :five-hour)
        counts [0 2 1 0 4]
        ivs (mapv (fn [i n] (iv (+ t0 (* i hour)) (+ t0 (* (inc i) hour)) n))
                  (range) counts)]
    (is (close? (legacy-ll (mapv #(vector [1.0 (double %)]) counts)) (ll ivs spec)))))

(deftest preserves-within-block-on-off-posterior
  (let [start (+ t0 (* 4 hour))
        spec (model/specs :seven-day)
        ivs [(iv start (+ start hour) 0)
             (iv (+ start hour) (+ start (* 2 hour)) 2)]]
    (is (close? (legacy-ll [[[1.0 0.0] [1.0 2.0]]]) (ll ivs spec))
        "a single on/off state must survive both readings")))

(deftest gap-total-marginalizes-all-count-allocations
  (let [spec (model/specs :five-hour)
        total 4
        ivs [(iv t0 (+ t0 (* 2 hour)) total)]
        expected (reduce + (for [k (range (inc total))]
                             (Math/exp (legacy-ll [[[1.0 (double k)]]
                                                  [[1.0 (double (- total k))]]]))))
        exact (Math/exp (ll ivs spec))
        endpoint (Math/exp (legacy-ll [[[1.0 0.0]] [[1.0 4.0]]]))
        pooled (Math/exp (legacy-ll [[[2.0 4.0]]]))]
    (is (close? expected exact))
    (is (> exact endpoint) "putting everything in the reappearance hour conditions on extra information")
    (is (> (Math/abs (- exact pooled)) 1e-4)
        "pooling a total across a changing latent state is a different model")))

(deftest missing-blocks-have-transitions-without-zero-observations
  (let [spec (model/specs :five-hour)
        ivs [(iv t0 (+ t0 hour) 1)
             (iv (+ t0 (* 3 hour)) (+ t0 (* 4 hour)) 2)]
        ;; Empty model blocks have identity emissions, but consume transitions.
        expected (legacy-ll [[[1.0 1.0]] [] [] [[1.0 2.0]]])
        fabricated-zero (legacy-ll [[[1.0 1.0]] [[1.0 0.0]] [[1.0 0.0]] [[1.0 2.0]]])]
    (is (close? expected (ll ivs spec)))
    (is (> (Math/abs (- fabricated-zero expected)) 1e-4))))

(deftest gap-posterior-is-retained-for-later-evidence
  (let [spec (model/specs :five-hour)
        ivs [(iv t0 (+ t0 (* 2 hour)) 3)
             (iv (+ t0 (* 2 hour)) (+ t0 (* 3 hour)) 2)]
        expected (reduce + (for [k (range 4)]
                             (Math/exp (legacy-ll [[[1.0 (double k)]]
                                                  [[1.0 (double (- 3 k))]]
                                                  [[1.0 2.0]]]))))]
    (is (close? (Math/log expected) (ll ivs spec)))))

(deftest same-block-pooling-is-exact-and-missing-hours-have-no-emission
  (let [start (+ t0 (* 4 hour))
        spec (model/specs :seven-day)]
    (is (close? (legacy-ll [[[2.0 3.0]]])
                (ll [(iv start (+ start (* 2 hour)) 3)] spec)))
    (is (close? (legacy-ll [[[1.0 0.0] [1.0 2.0]]])
                (ll [(iv start (+ start hour) 0)
                     (iv (+ start (* 2 hour)) (+ start (* 3 hour)) 2)] spec)))))

(deftest zero-length-known-count-is-preserved-and-rejected-explicitly
  (let [spec (model/specs :five-hour)
        reset (+ t0 (* 5 hour))
        {:keys [intervals]} (coverage/observations [[t0 1 reset] [(+ t0 hour) 3 reset]] spec)]
    (is (= [1.0 2.0] (mapv :total intervals)))
    (is (thrown? clojure.lang.ExceptionInfo (ll intervals spec)))))

(deftest rejects-unsupported-evidence-instead-of-misrepresenting-it
  (let [spec (model/specs :five-hour)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"uncensored integer"
                         (ll [(iv t0 (+ t0 hour) 0.25)] spec)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Overlapping"
                         (ll [(iv t0 (+ t0 (* 2 hour)) 1)
                              (iv (+ t0 hour) (+ t0 (* 3 hour)) 1)] spec)))))
