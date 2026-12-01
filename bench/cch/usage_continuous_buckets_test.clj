(ns cch.usage-continuous-buckets-test
  (:require [cch.usage-continuous-buckets :as buckets]
            [cch.usage-continuous :as continuous]
            [clojure.test :refer [deftest is]]))

(defn exponential-mixture [atom rate]
  (let [weight (- 1.0 atom)
        tail-moment (fn [y] (* (+ y (/ 1.0 rate)) (Math/exp (- (* rate y)))))]
    {:atom atom
     :positive-density #(* weight rate (Math/exp (- (* rate %))))
     :survival #(if (zero? %) 1.0 (* weight (Math/exp (- (* rate %)))))
     :interval-probability (fn [lo hi]
                             (* weight (Math/exp (- (* rate lo))) (- (Math/expm1 (- (* rate (- hi lo)))))))
     :interval-first-moment (fn [lo hi] (* weight (- (tail-moment lo) (tail-moment hi))))}))

(deftest uniform-bucket-product-preserves-mass-and-exact-raw-endpoint
  (let [a (exponential-mixture 0.3 2.0) b (exponential-mixture 0.4 0.5) y 1.23456789
        density (+ (* 0.4 ((:positive-density a) y)) (* 0.3 ((:positive-density b) y))
                   (* 0.7 0.6 (/ (* 2.0 0.5) (- 0.5 2.0)) (- (Math/exp (* -2.0 y)) (Math/exp (* -0.5 y)))))
        values (mapv #(buckets/conditional-product [a b] y :exact %) [32 64 128])]
    (is (every? #(< (Math/abs (:mass-error %)) 1e-10) values))
    (is (< (Math/abs (- (:loglik (last values)) (Math/log density))) 1e-4))
    (is (< (Math/abs (- (:loglik (last values)) (Math/log density)))
           (Math/abs (- (:loglik (first values)) (Math/log density)))))))

(deftest direct-cap-tail-is-bounded-and-converges
  (let [a (exponential-mixture 0.3 2.0) b (exponential-mixture 0.4 0.5) y 0.87654321
        sf (+ (* 0.4 0.7 (Math/exp (* -2.0 y))) (* 0.3 0.6 (Math/exp (* -0.5 y)))
              (* 0.7 0.6 (/ (- (* 0.5 (Math/exp (* -2.0 y))) (* 2.0 (Math/exp (* -0.5 y)))) (- 0.5 2.0))))
        result (buckets/conditional-product [a b] y :at-least 128)]
    (is (<= 0.0 (:cap-tail result) 1.0))
    (is (< (Math/abs (- (:loglik result) (Math/log sf))) 1e-5))))

(deftest zero-atom-and-zero-threshold-are-separate
  (let [pieces [(exponential-mixture 0.3 2.0) (exponential-mixture 0.4 0.5)]]
    (is (= (Math/log 0.12) (:loglik (buckets/conditional-product pieces 0.0 :exact 32))))
    (is (= 0.0 (:loglik (buckets/conditional-product pieces 0.0 :at-least 32))))))

(deftest a-narrow-positive-component-cannot-vanish-between-grid-nodes
  (let [a (exponential-mixture 0.0 100000.0) b (exponential-mixture 0.0 1.0) y 1.0
        expected (Math/log (* (/ 100000.0 99999.0) (- (Math/exp -1.0) (Math/exp -100000.0))))
        values (mapv #(buckets/conditional-product [a b] y :exact %) [32 64 128])]
    (is (every? #(< (Math/abs (:mass-error %)) 1e-10) values))
    (is (every? #(Double/isFinite (:loglik %)) values))
    (is (< (Math/abs (- (:loglik (last values)) expected)) 0.005))
    (is (< (Math/abs (- (:loglik (last values)) expected)) (Math/abs (- (:loglik (first values)) expected))))))

(deftest compound-poisson-narrow-component-cap-remains-a-probability
  (doseq [second-piece [[10.0 1.0] [0.7 1.0]]
          :let [pieces [[1000.0 10000.0] second-piece]
                kernels (mapv #(apply buckets/compound-poisson-kernel %) pieces)
                expected ((:log-tail (continuous/distribution pieces)) 1.0)
                values (mapv #(buckets/conditional-product kernels 1.0 :at-least %) [32 64 128 256])]]
    (is (every? #(<= 0.0 (:cap-tail %) 1.0) values))
    (is (every? #(< (Math/abs (:mass-error %)) 1e-8) values))
    (is (< (Math/abs (- (:loglik (last values)) expected)) 1e-4))))

(deftest narrow-compound-poisson-endpoint-density-converges-independently-of-mass
  (let [pieces [[1000.0 100000.0] [0.4 2.0]] y 0.5
        kernels (mapv #(apply buckets/compound-poisson-kernel %) pieces)
        expected ((:positive-log-density (continuous/distribution pieces)) y)
        values (mapv #(buckets/conditional-product kernels y :exact %) [32 128 512])]
    (is (every? #(< (Math/abs (:mass-error %)) 1e-8) values))
    (is (< (Math/abs (- (:loglik (last values)) expected)) 1e-5))
    (is (> (Math/abs (- (:loglik (first values)) expected))
           (* 10.0 (Math/abs (- (:loglik (last values)) expected)))))))

(deftest probability-underflow-is-explicit-and-log-zero-atoms-are-retained
  (let [kernel (buckets/compound-poisson-kernel 0.0005 10.0)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"underflowed"
                         (buckets/conditional-product [kernel kernel] 100.0 :at-least 32)))
    (is (= -1000.0 (:loglik (buckets/conditional-product [(buckets/compound-poisson-kernel 1000.0 1.0)] 0.0 :exact 32))))))

(deftest centered-moment-coefficients-remain-nonnegative-in-subnormal-range
  (let [lo 3.51 hi 4.095 dx (- hi lo) logp -740.0 mean 3.5105
        kernel {:log-interval-probability (fn [_ _] logp)
                :log-interval-first-moment (fn [_ _] (+ logp (Math/log mean)))}
        [p l r] (#'buckets/triangle-weights kernel lo hi dx)]
    (is (<= 0.0 p))
    (is (<= 0.0 l))
    (is (<= 0.0 r))))
