(ns cch.usage-continuous-prediction-test
  (:require [cch.usage-baselines :as base]
            [cch.usage-continuous :as continuous]
            [cch.usage-continuous-prediction :as prediction]
            [cch.usage-model :as model]
            [cch.usage-model-context :as context]
            [clojure.test :refer [deftest is]]))

(def utc (java.time.ZoneId/of "UTC"))
(def t0 (+ 1780272000 14400))
(def flat (vec (repeat 168 1.0)))
(def params {:c 0.7 :kappa 2.0 :pi 0.6 :s 1e-6 :h 3.0})
(defn expected-input [raw]
  {:data-key [:synthetic-point-posterior raw] :bounds {:since nil :first-exposure-time t0 :last-reading-time t0}})

(defn predict [params prof zone spec filtered now end raw & options]
  (apply prediction/forecast-path params prof zone spec filtered now end raw
         :expected-input-context (expected-input raw) options))

(defn filtered [raw]
  (let [n (alength ^doubles base/drift-grid) off (double-array n) on (double-array n)
        center (apply min-key #(Math/abs (aget ^doubles base/drift-grid %)) (range n))]
    (aset on center 1.0)
    {:validated? true :posterior [off on] :time t0 :last-reading {:ts t0 :pct raw}
     :model-key (context/model-key params flat utc (model/specs :seven-day))
     :input-context (expected-input raw)}))

(deftest unvalidated-or-mismatched-anchors-cannot-reach-the-sampler
  (let [spec (model/specs :seven-day) f (filtered 0.12345678)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (predict params flat utc spec (dissoc f :validated?) t0 (+ t0 1800) 0.12345678 :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (predict params flat utc spec f t0 (+ t0 1800) 0.12345679 :n 8)))))

(deftest future-nonfinite-or-truthy-validation-inputs-are-rejected
  (let [raw 0.12345678 spec (model/specs :seven-day) f (filtered raw)]
    (doseq [[candidate now end value]
            [[(assoc f :validated? :yes) t0 (+ t0 1800) raw]
             [(assoc f :time (+ t0 10) :last-reading {:ts (+ t0 10) :pct raw}) t0 (+ t0 1800) raw]
             [f (+ t0 1801) (+ t0 1800) raw]
             [f Double/NaN (+ t0 1800) raw]
             [f t0 Double/POSITIVE_INFINITY raw]
             [(assoc f :last-reading {:ts t0 :pct -0.1}) t0 (+ t0 1800) -0.1]
             [(assoc f :last-reading {:ts t0 :pct 100.1}) t0 (+ t0 1800) 100.1]]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (predict params flat utc spec candidate now end value :n 8))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (predict (assoc params :kappa Double/NaN) flat utc spec f t0 (+ t0 1800) raw :n 8)))))

(deftest validation-cannot-be-reused-for-other-parameters-profile-or-input-bounds
  (let [raw 0.12345678 spec (model/specs :seven-day) f (filtered raw) end (+ t0 1800)]
    (is (thrown? clojure.lang.ExceptionInfo (predict (assoc params :c 0.71) flat utc spec f t0 end raw :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo (predict params (assoc flat 0 1.01) utc spec f t0 end raw :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo (predict params flat (java.time.ZoneId/of "America/Los_Angeles") spec f t0 end raw :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo (predict params flat utc (assoc spec :anchor-hour 5) f t0 end raw :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo (predict params flat utc spec (assoc-in f [:model-key :law] :negative-binomial) t0 end raw :n 8)))
    (is (thrown? clojure.lang.ExceptionInfo (predict params flat utc spec f t0 end raw :n 8
                                                    :expected-input-context (assoc (expected-input raw) :data-key :another-prefix))))
    (is (thrown? clojure.lang.ExceptionInfo (predict params flat utc spec f t0 end raw :n 8
                                                    :expected-input-context (assoc-in (expected-input raw) [:bounds :since] 1))))))

(deftest continuous-forecast-has-a-true-zero-atom-and-unrounded-positive-jumps
  (let [raw 0.12345678 spec (model/specs :seven-day)
        result (last (predict params flat utc spec (filtered raw) t0 (+ t0 1800) raw :n 20000 :seed 7 :path? false))
        draws (:draws result) p0 (/ (double (count (filter #(== raw %) draws))) 20000)
        expected-mean (+ raw (/ (* (:c params) 0.5) (:pi params)))]
    (is (< (Math/abs (- p0 (Math/exp -1.0))) 0.012))
    (is (< (Math/abs (- (:mean result) expected-mean)) 0.025))
    (is (every? #(>= % raw) draws))
    (is (some #(and (> % raw) (> (Math/abs (- % (Math/rint %))) 1e-6)) draws))
    (is (= raw (:raw-anchor result)))))

(deftest cap-probability-uses-the-full-precision-remaining-threshold
  (let [raw 99.8 spec (model/specs :seven-day)
        result (last (predict params flat utc spec (filtered raw) t0 (+ t0 1800) raw :n 20000 :seed 19 :path? false))
        expected (Math/exp (continuous/log-tail 1.0 (/ (* (:kappa params) (:pi params)) (:c params)) 0.2))]
    (is (< (Math/abs (- (:p-cap result) expected)) 0.015))))

(deftest stale-reading-demand-is-included-and-path-storage-does-not-change-draws
  (let [raw 2.3456789 spec (model/specs :seven-day) f (filtered raw) end (+ t0 7200)
        full (predict params flat utc spec f t0 end raw :n 128 :seed 23)
        late (predict params flat utc spec f (+ t0 4000) end raw :n 128 :seed 23 :path? false)]
    (is (= (vec (:draws (last full))) (vec (:draws (last late)))))
    (is (>= (:ts (last late)) (+ t0 4000)))))
