(ns cch.usage-interval-profile-test
  (:require [cch.usage-interval-profile :as profile]
            [clojure.test :refer [deftest is]])
  (:import (java.time ZoneId)))

(def utc (ZoneId/of "UTC"))
(def t0 1780272000)
(def flat (vec (repeat 168 1.0)))
(def cell ["codex" :seven-day])
(defn iv [start end count] {:t0 start :t1 end :count count :censor :exact})

(deftest missing-hours-never-enter-profile-exposure
  (let [p (profile/prepare {cell {:intervals [(iv t0 (+ t0 3600) 0)
                                             (iv (+ t0 10800) (+ t0 14400) 1)]}} utc)
        {:keys [zero-exposure bin-exposure bin-usage]} (first p)]
    (is (= 1.0 (reduce + zero-exposure)))
    (is (= 1.0 (reduce + bin-exposure)))
    (is (= 1.0 (aget ^doubles bin-usage 3)))
    (is (= 1.0 (aget ^doubles zero-exposure 0)))
    (is (= 0.0 (aget ^doubles zero-exposure 1)))))

(deftest full-day-total-does-not-identify-hourly-shape
  (let [p (profile/prepare {cell {:intervals [(iv t0 (+ t0 86400) 24)]}} utc)
        a (profile/log-likelihood p flat {cell 1.0})
        b (profile/log-likelihood p (profile/profile [1.5 -0.8 0.3 0.2]) {cell 1.0})]
    (is (< (Math/abs (- a b)) 1e-12))
    (is (= 24 (count (filter pos? (get-in p [0 :observations 0 :branches 0 :exposure])))))))

(deftest interval-total-is-not-assigned-to-reappearance-bin
  (let [p (profile/prepare {cell {:intervals [(iv t0 (+ t0 7200) 4)]}} utc)
        hours (get-in p [0 :observations 0 :branches 0 :exposure])]
    (is (= [1.0 1.0] (vec (take 2 hours))))
    (is (= 4 (get-in p [0 :observations 0 :count])))))

(deftest same-bin-positive-compression-preserves-the-entire-likelihood
  (let [events [(iv t0 (+ t0 900) 0) (iv (+ t0 900) (+ t0 1800) 1) (iv (+ t0 1800) (+ t0 3600) 3)]
        p (profile/prepare {cell {:intervals events}} utc)
        shape (profile/profile [0.7 -0.2]) c 2.3
        expected (reduce + (for [{:keys [t0 t1 count]} events]
                             (profile/poisson-logprob count :exact (* c (first shape) (/ (- t1 t0) 3600.0)))))]
    (is (empty? (:observations (first p))))
    (is (= 4.0 (aget ^doubles (:bin-usage (first p)) 0)))
    (is (< (Math/abs (- expected (profile/log-likelihood p shape {cell c}))) 1e-12))))

(deftest poisson-cap-survival-is-stable-and-matches-complement
  (let [mu 2.0 threshold 3
        below (reduce + (map #(Math/exp (profile/poisson-logprob % :exact mu)) (range threshold)))
        cap (profile/poisson-logprob threshold :at-least mu)]
    (is (< (Math/abs (- cap (Math/log (- 1.0 below)))) 1e-12))
    (is (Double/isFinite (profile/poisson-logprob 100 :at-least 0.1)))))

(deftest uncertain-start-is-integrated-instead-of-averaging-exposure
  (let [event (assoc (iv t0 (+ t0 3600) 0) :start-range [t0 (+ t0 3600)])
        p (profile/prepare {cell {:intervals [event]}} utc :quadrature-order 9)
        actual (profile/log-likelihood p flat {cell 2.0})
        expected (Math/log (/ (- 1.0 (Math/exp -2.0)) 2.0))]
    (is (< (Math/abs (- actual expected)) 1e-10))
    (is (> (Math/abs (- actual -1.0)) 0.1) "likelihood at average exposure is a different observation law")))

(deftest fit-improves-the-objective-and-recovers-a-tiny-known-shape
  (let [truth (profile/profile [0.8 0.0])
        counts (mapv #(long (Math/rint (* 20.0 %))) (take 24 truth))
        p (profile/prepare {cell {:intervals (mapv (fn [h count]
                                                   (iv (+ t0 (* h 3600)) (+ t0 (* (inc h) 3600)) count))
                                                 (range 24) counts)}} utc)
        fitted (profile/fit p :harmonics 1 :max-iter 500)
        {:keys [initial-objective objective converged?]} (:diagnostics fitted)]
    (is converged?)
    (is (< objective (- initial-objective 20.0)))
    (is (< (Math/abs (- (first (:profile fitted)) (first truth))) 0.06))
    (is (< (Math/abs (- 1.0 (/ (reduce + (:profile fitted)) 168.0))) 1e-12))))
