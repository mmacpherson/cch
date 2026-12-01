(ns cch.usage-continuous-product-filter-test
  (:require [cch.usage-baselines :as base]
            [cch.usage-continuous :as continuous]
            [cch.usage-continuous-product-filter :as product]
            [cch.usage-intervals :as native]
            [cch.usage-model :as model]
            [clojure.test :refer [deftest is]]))

(def utc (java.time.ZoneId/of "UTC"))
(def t0 1780272000)
(def flat (vec (repeat 168 1.0)))
(def params {:c 0.7 :kappa 0.4 :pi 0.6 :s 1e-6 :h 1.0})
(defn iv [a b amount] {:t0 a :t1 b :amount amount :censor :exact})
(defn prepared [ivs spec n] (product/prepare {:intervals ivs} flat utc spec :resolution n))
(defn ll [ivs spec n] (:loglik (product/run-filter (prepared ivs spec n) params)))

(defn point-posterior [u]
  (let [n (alength ^doubles base/drift-grid) off (double-array n) on (double-array n)
        center (apply min-key #(Math/abs (- u (aget ^doubles base/drift-grid %))) (range n))]
    (aset off center (- 1.0 (:pi params))) (aset on center (:pi params))
    [off on]))

(deftest analytic-same-block-raw-densities-stay-separate
  (let [spec (model/specs :seven-day) start (+ t0 14400)
        data [(iv start (+ start 1800) 0.0) (iv (+ start 1800) (+ start 3600) 0.123456)]
        beta (/ (* (:kappa params) (:pi params)) (:c params))
        expected (+ (Math/log (:pi params)) (- (* 0.5 (:kappa params)))
                    (continuous/positive-log-density (* 0.5 (:kappa params)) beta 0.123456))
        result (product/run-filter (prepared data spec 32) params)]
    (is (< (Math/abs (- (:loglik result) expected)) 1e-10))
    (is (false? (:validated? result)))
    (is (= 0.0 (:max-mass-error result)))))

(deftest raw-spanning-total-converges-with-proper-on-off-state-marginalization
  (let [spec (model/specs :five-hour) y 0.87654321
        {:keys [c kappa pi]} params beta (/ (* kappa pi) c)
        expected (Math/log (+ (* 2.0 pi (- 1.0 pi) (Math/exp (continuous/positive-log-density kappa beta y)))
                               (* pi pi (Math/exp (continuous/positive-log-density (* 2.0 kappa) beta y)))))
        values (mapv #(ll [(iv t0 (+ t0 7200) y)] spec %) [32 64 128])]
    (is (< (Math/abs (- (last values) expected)) 1e-4))
    (is (< (Math/abs (- (last values) expected)) (Math/abs (- (first values) expected))))))

(deftest deterministic-pace-transition-retains-unequal-rate-convolution
  (let [spec (model/specs :five-hour) y 0.7654321
        {:keys [c kappa pi]} params beta0 (/ (* kappa pi) (* c (Math/exp 0.5))) beta1 (/ (* kappa pi) (* c (Math/exp 0.25)))
        both (continuous/distribution [[kappa beta0] [kappa beta1]])
        expected (Math/log (+ (* pi (- 1.0 pi) (Math/exp (continuous/positive-log-density kappa beta0 y)))
                               (* pi (- 1.0 pi) (Math/exp (continuous/positive-log-density kappa beta1 y)))
                               (* pi pi (Math/exp ((:positive-log-density both) y)))))
        context (#'native/context params)
        values (mapv (fn [n]
                       (:loglik (#'product/run-events (:events (prepared [(iv t0 (+ t0 7200) y)] spec n))
                                                     (point-posterior 0.5) context n))) [32 64 128])]
    (is (< (Math/abs (- (last values) expected)) 1e-4))
    (is (< (Math/abs (- (last values) expected)) (Math/abs (- (first values) expected))))))

(deftest spanning-cap-followed-by-data-in-the-same-block-preserves-posterior
  (let [spec (model/specs :five-hour) y 0.3456789 after 0.123456
        {:keys [c kappa pi]} params beta0 (/ (* kappa pi) (* c (Math/exp 0.5))) beta1 (/ (* kappa pi) (* c (Math/exp 0.25)))
        both (continuous/distribution [[kappa beta0] [(* 0.5 kappa) beta1]])
        expected (+ (Math/log pi) (continuous/positive-log-density (* 0.5 kappa) beta1 after)
                    (Math/log (+ (* (- 1.0 pi) (Math/exp (continuous/log-tail (* 0.5 kappa) beta1 y)))
                                 (* pi (Math/exp ((:log-tail both) y))))))
        data [(assoc (iv t0 (+ t0 5400) y) :censor :at-least) (iv (+ t0 5400) (+ t0 7200) after)]
        context (#'native/context params)
        result (#'product/run-events (:events (prepared data spec 128)) (point-posterior 0.5) context 128)]
    (is (< (Math/abs (- (:loglik result) expected)) 1e-4))
    (is (< (:max-mass-error result) 1e-8))))

(deftest uncertain-reset-amount-is-not-rounded-and-missing-time-adds-no-count
  (let [spec (model/specs :seven-day) start (+ t0 14400) end (+ start 3600)
        event (assoc (iv start end 0.12345678) :start-range [start end])
        next (iv end (+ end 3600) 0.0)
        result (product/run-filter (product/prepare {:intervals [event next]} flat utc spec :resolution 32 :quadrature-order 9) params)]
    (is (Double/isFinite (:loglik result)))
    (is (false? (:validated? result)))
    (is (= 0.0 (:max-mass-error result)))))

(deftest resolution-validation-is-explicit-and-preserves-the-raw-anchor
  (let [spec (model/specs :five-hour) reset (+ t0 18000)
        data (product/observations [[(+ t0 3600) 0.12345678 reset] [(+ t0 7200) 0.23456789 reset]] spec)
        p (product/prepare data flat utc spec :resolution 32)
        result (product/convergence-report p params :resolutions [16 32 64])]
    (is (true? (:validated? result)))
    (is (= 0.23456789 (get-in result [:last-reading :pct])))
    (is (= (:c params) (get-in result [:model-key :parameters :c])))
    (is (= "UTC" (get-in result [:model-key :zone-id])))
    (is (some? (get-in result [:input-context :data-key])))
    (is (= :positive-product-resolution-refinement (get-in result [:validation :method])))))

(deftest rare-endpoint-convergence-failure-is-not-hidden-by-perfect-mass
  (let [spec (model/specs :five-hour)
        rare-params (assoc params :kappa 0.02 :pi 1.0 :c (/ 0.02 3.0))
        event (assoc (iv t0 (+ t0 7200) 100.0) :censor :at-least)
        p (prepared [event] spec 16)
        report (product/convergence-report p rare-params :resolutions [16 32 64 128])]
    (is (false? (:validated? report)))
    (is (< (:max-mass-error report) 1e-8))
    (is (> (:loglik-delta (last (get-in report [:validation :comparisons]))) 0.1))))

(deftest rare-analytic-zero-atom-uses-supported-log-weights
  (let [spec (model/specs :five-hour) p (prepared [(iv t0 (+ t0 3600) 0.0)] spec 16)
        result (product/run-filter p (assoc params :kappa 1000.0 :pi 1.0))]
    (is (< (Math/abs (+ 1000.0 (:loglik result))) 1e-10))))

(deftest sub-double-rare-tail-is-an-explicit-unvalidated-domain-failure
  (let [spec (model/specs :five-hour) p (prepared [(assoc (iv t0 (+ t0 7200) 100.0) :censor :at-least)] spec 16)
        rare-params (assoc params :kappa 0.0005 :pi 1.0 :c (/ 0.0005 10.0))
        report (product/convergence-report p rare-params :resolutions [16 32 64])]
    (is (false? (:validated? report)))
    (is (some :failure (get-in report [:validation :levels])))))
