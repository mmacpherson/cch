(ns cch.usage-continuous-test
  (:require [clojure.test :refer [deftest is]]
            [cch.numeric :as num]
            [cch.usage-continuous :as cp]
            [cheshire.core :as json]))

(defn- close? [a b tolerance]
  (< (Math/abs (- (double a) (double b))) tolerance))

(deftest mixed-law-distinguishes-atoms-densities-and-cap-survival
  (is (= -2.0 (cp/log-emission 2.0 3.0 0.0 :exact)))
  (is (= 0.0 (cp/log-emission 2.0 3.0 0.0 :at-least)))
  (is (close? (+ (Math/log 6.0) -2.0) (cp/positive-log-density 2.0 3.0 0.0) 1e-12))
  (is (close? 0.0 (cp/log-cdf 0.0 3.0 1.0) 1e-12))
  (is (= Double/NEGATIVE_INFINITY (cp/log-tail 0.0 3.0 1.0)))
  (is (Double/isFinite (cp/log-tail 0.001 1.0 1000.0)))
  (is (> (Math/exp (cp/log-emission 2.0 3.0 0.5 :exact)) 0.0)
      "flat then positive increments remain possible in the same on block"))

(deftest direct-cdf-and-survival-conserve-probability
  (doseq [lambda [0.001 0.1 1.0 20.0 100.0]
          beta [0.1 1.0 10.0]
          y [0.001 0.1 1.0 10.0 100.0]]
    (is (close? 1.0 (+ (Math/exp (cp/log-cdf lambda beta y))
                       (Math/exp (cp/log-tail lambda beta y))) 1e-10))))

(deftest equal-rate-block-splitting-has-exact-semigroup-law
  (let [combined (cp/distribution [[0.7 2.0] [1.3 2.0] [0.0 5.0]])]
    (is (= -2.0 (:log-atom combined)))
    (doseq [y [0.0 0.1 1.0 5.0 30.0]]
      (is (close? (cp/positive-log-density 2.0 2.0 y) ((:positive-log-density combined) y) 1e-12))
      (is (close? (cp/log-tail 2.0 2.0 y) ((:log-tail combined) y) 1e-12)))))

(deftest unequal-pace-convolution-retains-atoms-and-all-tail-mass
  (let [pieces [[0.4 1.2] [1.3 3.1]]
        ab (cp/distribution pieces) ba (cp/distribution (reverse pieces))]
    (is (close? -1.7 (:log-atom ab) 1e-12))
    (doseq [y [0.1 0.8 3.0 15.0]]
      (is (close? ((:positive-log-density ab) y) ((:positive-log-density ba) y) 1e-7))
      (is (close? ((:log-tail ab) y) ((:log-tail ba) y) 1e-7))
      (is (close? 1.0 (+ (Math/exp ((:log-tail ab) y))
                         (Math/exp ((:log-cdf ab) y))) 1e-8)))))

(deftest compound-poisson-forecast-matches-analytic-moments-and-cap-event
  (let [lambda 1.2 beta 0.8 n 80000 rng (num/rng 431)
        draws (double-array (repeatedly n #(cp/sample-increment rng lambda beta)))
        mean (/ (reduce + draws) n)
        variance (/ (reduce + (map #(Math/pow (- % mean) 2) draws)) n)
        zero (/ (double (count (filter zero? draws))) n)
        capped (/ (double (count (filter #(>= % 1.7) draws))) n)]
    (is (close? (/ lambda beta) mean 0.03))
    (is (close? (/ (* 2.0 lambda) (* beta beta)) variance 0.12))
    (is (close? (Math/exp (- lambda)) zero 0.008))
    (is (close? (Math/exp (cp/log-tail lambda beta 1.7)) capped 0.008))))

(defn write-oracle-fixtures [path]
  (let [singles (for [lambda [0.001 0.1 1.0 20.0 100.0]
                      beta [0.1 1.0 10.0] y [0.001 0.1 1.0 10.0 100.0]]
                  {:lambda lambda :beta beta :y y
                   :log-density (cp/positive-log-density lambda beta y)
                   :log-tail (cp/log-tail lambda beta y)
                   :log-cdf (cp/log-cdf lambda beta y)})
        combinations (for [pieces [[[0.4 1.2] [1.3 3.1]] [[0.01 0.3] [0.7 2.0]]
                                    [[1000.0 100000.0] [0.7 0.3]]]
                           y [0.1 0.8 3.0 15.0]
                           :let [distribution (cp/distribution pieces)]]
                       {:pieces pieces :y y :log-atom (:log-atom distribution)
                        :log-density ((:positive-log-density distribution) y)
                        :log-tail ((:log-tail distribution) y)
                        :log-cdf ((:log-cdf distribution) y)})]
    (spit path (json/generate-string {:single singles :convolution combinations}))))

(deftest continuous-state-emission-allows-flat-then-positive-without-phase-lock
  (let [params {:c 0.7 :kappa 1.2 :pi 0.6}
        [off-flat on-flat] (cp/state-log-emissions params 0.25 0.0 0.0 :exact)
        [off-positive on-positive] (cp/state-log-emissions params 0.25 0.0 0.37 :exact)]
    (is (= 0.0 off-flat))
    (is (= Double/NEGATIVE_INFINITY off-positive))
    (is (Double/isFinite (+ (Math/log (:pi params)) on-flat on-positive)))
    (is (= [0.0 0.0] (cp/state-log-emissions params 0.25 0.0 0.0 :at-least)))
    (is (not= on-positive (second (cp/state-log-emissions params 0.25 0.0 0.38 :exact))))))

(deftest unequal-pace-forecast-agrees-with-full-continuous-convolution
  (let [pieces [[0.4 1.2] [1.3 3.1]]
        distribution (cp/distribution pieces)
        n 80000 rng (num/rng 1129)
        draws (double-array (repeatedly n #(reduce + (map (fn [[lambda beta]]
                                                           (cp/sample-increment rng lambda beta)) pieces))))
        raw-live 98.35 raw-cap-threshold (- 100.0 raw-live)
        capped (/ (double (count (filter #(>= (+ raw-live %) 100.0) draws))) n)
        zeros (/ (double (count (filter zero? draws))) n)]
    (is (close? (Math/exp ((:log-tail distribution) raw-cap-threshold)) capped 0.008))
    (is (close? (Math/exp (:log-atom distribution)) zeros 0.008))
    (is (some #(not (== (+ raw-live %) (+ raw-live (Math/floor %)))) draws)
        "positive forecasts have continuous endpoints, not raw-anchor plus integer ticks")))

(deftest separated-rate-narrow-component-is-not-missed-by-midpoint-quadrature
  (let [ab (cp/distribution [[1000.0 100000.0] [0.7 0.3]])
        ba (cp/distribution [[0.7 0.3] [1000.0 100000.0]])]
    ;; The first piece is centered at .01 with SD .000447. At 0/mid/end
    ;; its density underflows, but it has almost all the probability mass.
    (doseq [y [0.1 0.8 3.0]]
      (is (Double/isFinite ((:positive-log-density ab) y)))
      (is (> ((:positive-log-density ab) y) -20.0))
      (is (close? ((:positive-log-density ab) y) ((:positive-log-density ba) y) 2e-7))
      (is (close? 1.0 (+ (Math/exp ((:log-tail ab) y)) (Math/exp ((:log-cdf ab) y))) 2e-8)))))

(deftest positive-interval-excludes-zero-atom-and-conserves-subdivision
  (doseq [[lambda beta lo mid hi] [[1.2 0.8 0.0 0.7 1.7]
                                   [0.01 3.0 1.0 5.0 100.0]
                                   [1000.0 100000.0 0.009 0.010 0.011]]]
    (let [p (cp/positive-interval-probability lambda beta lo hi)
          parts (+ (cp/positive-interval-probability lambda beta lo mid)
                   (cp/positive-interval-probability lambda beta mid hi))]
      (is (close? p parts (* 2e-9 (max 1e-300 p))))
      (is (<= 0.0 p 1.0))))
  (is (close? (- 1.0 (Math/exp -1.2)) (cp/positive-interval-probability 1.2 0.8 0.0 1000.0) 1e-12)))

(deftest first-moment-identity-and-adversarial-intervals
  (doseq [[lambda beta y] [[0.001 0.1 0.001] [1.2 0.8 1.7] [20.0 10.0 0.1]
                           [1000.0 100000.0 0.010] [1000.0 100000.0 1.0]]]
    (let [mean (/ lambda beta)
          truncated (cp/truncated-first-moment lambda beta y)
          tail (cp/tail-first-moment lambda beta y)]
      (is (<= 0.0 truncated (* mean (+ 1.0 1e-12))))
      (is (<= 0.0 tail (* mean (+ 1.0 1e-12))))
      (is (close? mean (+ truncated tail) (* 1e-10 mean)))))
  (doseq [[lambda beta lo hi] [[1.2 0.8 1.0 1.0000000001]
                               [0.001 10.0 100.0 100.00000001]
                               [1000.0 100000.0 0.009999 0.010001]]]
    (let [lp (cp/log-positive-interval-probability lambda beta lo hi)
          lm (cp/log-positive-interval-first-moment lambda beta lo hi)
          conditional-mean (Math/exp (- lm lp))]
      (is (Double/isFinite lp))
      (is (Double/isFinite lm))
      (is (<= (* lo (- 1.0 1e-10)) conditional-mean (* hi (+ 1.0 1e-10)))))))

(defn write-moment-interval-fixtures [path]
  (let [cases (for [[lambda beta lo hi] [[0.001 0.1 0.0 0.001]
                                        [1.2 0.8 0.0 1.7]
                                        [1.2 0.8 1.0 1.0000000001]
                                        [0.001 10.0 100.0 100.00000001]
                                        [20.0 10.0 0.0 0.1]
                                        [1000.0 100000.0 0.009999 0.010001]
                                        [1000.0 100000.0 0.0 1.0]]]
                {:lambda lambda :beta beta :lo lo :hi hi
                 :log-interval (cp/log-positive-interval-probability lambda beta lo hi)
                 :log-interval-moment (cp/log-positive-interval-first-moment lambda beta lo hi)
                 :log-truncated-moment (cp/log-truncated-first-moment lambda beta hi)
                 :log-tail-moment (cp/log-tail-first-moment lambda beta hi)})]
    (spit path (json/generate-string cases))))
