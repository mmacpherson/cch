(ns cch.usage-continuous-filter-test
  (:require [cch.usage-continuous :as reference]
            [cch.usage-continuous-filter :as filter]
            [cch.usage-intervals :as interval]
            [cch.usage-model :as model]
            [clojure.test :refer [deftest is]]))

(deftest fast-small-z-density-matches-independent-mode-centered-series
  (doseq [lambda [1e-8 0.01 0.5 4.0 20.0]
          beta [0.02 0.5 3.0 100.0]
          y [0.0 1e-8 0.03 0.7 2.0]
          :let [actual (filter/positive-log-density lambda beta y)
                expected (reference/positive-log-density lambda beta y)]]
    (is (< (Math/abs (- actual expected)) 1e-10)))
  (is (thrown? clojure.lang.ExceptionInfo (filter/positive-log-density Double/NaN 1.0 1.0))))

(deftest zero-is-an-atom-and-a-zero-threshold-is-uninformative
  (let [pieces [[0.3 1.0] [0.5 2.0]]]
    (is (= -0.8 (:loglik (filter/conditional-convolution pieces 0.0 :exact 32))))
    (is (= 0.0 (:loglik (filter/conditional-convolution pieces 0.0 :at-least 32))))))

(deftest convolution-keeps-the-exact-positive-endpoint
  (doseq [[pieces y] [[[[0.4 2.0] [0.7 0.5]] 1.23456789]
                      [[[0.3 1.0] [0.0 2.0] [0.6 1.0]] 0.7654321]]
          censor [:exact :at-least]
          :let [distribution (reference/distribution pieces)
                expected ((if (= censor :exact) (:positive-log-density distribution) (:log-tail distribution)) y)
                a (filter/conditional-convolution pieces y censor 32)
                b (filter/conditional-convolution pieces y censor 64)
                c (filter/conditional-convolution pieces y censor 128)]]
    (is (< (Math/abs (- (:loglik c) expected)) 1e-7))
    (is (< (Math/abs (- (:loglik b) expected)) (+ 1e-12 (Math/abs (- (:loglik a) expected)))))
    (when (= censor :at-least)
      (is (< (Math/abs (- (:mass-check c) 1.0)) 1e-7)))))

(deftest rare-cap-tail-is-not-a-complement-of-one
  (let [lambda 0.02 beta 3.0 y 100.0
        actual (:loglik (filter/conditional-convolution [[lambda beta]] y :at-least 32))
        expected (reference/log-tail lambda beta y)]
    (is (Double/isFinite actual))
    (is (< (Math/abs (- actual expected)) 1e-10))))

(def utc (java.time.ZoneId/of "UTC"))
(def t0 1780272000)
(def flat (vec (repeat 168 1.0)))
(def params {:c 0.7 :kappa 0.4 :pi 0.6 :s 1e-6 :h 3.0})
(defn iv [a b amount] {:t0 a :t1 b :amount amount :censor :exact})
(defn ll [ivs spec resolution]
  (:loglik (filter/run-filter (filter/prepare {:intervals ivs} flat utc spec :resolution resolution) params)))

(deftest full-precision-contract-retains-subtick-positives-and-raw-cap
  (let [spec (model/specs :five-hour) reset (+ t0 18000)
        data (filter/observations [[(+ t0 1) 0.6 reset] [(+ t0 2) 1.2 reset] [(+ t0 3) 100.0 reset]] spec)]
    (is (= [0.6 0.6 98.8] (mapv :amount (:intervals data))))
    (is (= :at-least (:censor (peek (:intervals data)))))
    (is (every? #(not (contains? % :count)) (:intervals data)))
    (is (= :continuous-compound-poisson (get-in data [:measurement :kind])))))

(deftest same-block-flat-then-subtick-positive-has-an-atom-and-a-density
  (let [spec (model/specs :seven-day) start (+ t0 14400)
        ivs [(iv start (+ start 1800) 0.0) (iv (+ start 1800) (+ start 3600) 0.123456)]
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        expected (+ (Math/log pi) (- (* kappa 0.5)) (reference/positive-log-density (* kappa 0.5) beta 0.123456))]
    (is (< (Math/abs (- (ll ivs spec 32) expected)) 1e-10))
    (is (= 1 (count (:events (filter/prepare {:intervals ivs} flat utc spec)))))
    (is (= 1 (count (:terms (first (:events (filter/prepare {:intervals ivs} flat utc spec)))))))))

(deftest spanning-raw-total-marginalizes-block-states-and-allocation
  (let [spec (model/specs :five-hour) end (+ t0 7200) y 0.87654321
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        expected (Math/log (+ (* 2.0 pi (- 1.0 pi) (Math/exp (reference/positive-log-density kappa beta y)))
                               (* pi pi (Math/exp (reference/positive-log-density (* 2.0 kappa) beta y)))))
        values (mapv #(ll [(iv t0 end y)] spec %) [32 64 128])]
    (is (< (Math/abs (- (last values) expected)) 1e-7))
    (is (< (Math/abs (- (second values) expected)) (+ 1e-12 (Math/abs (- (first values) expected)))))))

(deftest spanning-cap-tail-is-not-an-exact-raw-value
  (let [spec (model/specs :five-hour) end (+ t0 7200) y 1.23456
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        expected (Math/log (+ (* 2.0 pi (- 1.0 pi) (Math/exp (reference/log-tail kappa beta y)))
                               (* pi pi (Math/exp (reference/log-tail (* 2.0 kappa) beta y)))))
        event (assoc (iv t0 end y) :censor :at-least)]
    (is (< (Math/abs (- (ll [event] spec 128) expected)) 1e-7))))

(deftest missing-blocks-and-same-block-follow-up-retain-correct-state
  (let [spec (model/specs :five-hour) y 0.45678
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        first-event (iv t0 (+ t0 3600) 0.0)
        next-event (iv (+ t0 10800) (+ t0 12600) y)
        flat-after (iv (+ t0 12600) (+ t0 14400) 0.0)
        pzero (+ (- 1.0 pi) (* pi (Math/exp (- kappa))))
        expected (+ (Math/log pzero) (Math/log pi)
                    (reference/positive-log-density (* 0.5 kappa) beta y) (- (* 0.5 kappa)))]
    (is (< (Math/abs (- (ll [first-event next-event flat-after] spec 32) expected)) 1e-10))))

(deftest uncertain-reset-keeps-positive-raw-count-and-following-block-state
  (let [spec (model/specs :seven-day) start (+ t0 14400) end (+ start 3600)
        event (assoc (iv start end 0.123456) :start-range [start end])
        after (iv end (+ end 3600) 0.0)
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        branches (interval/quadrature-branches flat utc spec [start end] end :order 9)
        expected (+ (Math/log pi) (- kappa)
                    (Math/log (reduce + (for [{:keys [weight observed-pieces]} branches]
                                          (* weight (Math/exp (reference/positive-log-density
                                                               (* kappa (reduce + (map :mass observed-pieces))) beta 0.123456)))))))
        actual (:loglik (filter/run-filter (filter/prepare {:intervals [event after]} flat utc spec :quadrature-order 9) params))]
    (is (< (Math/abs (- actual expected)) 1e-10))))
