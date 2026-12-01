(ns cch.usage-intervals-test
  (:require [cch.usage-baselines :as base]
            [cch.usage-coverage :as reference]
            [cch.usage-intervals :as interval]
            [cch.usage-model :as model]
            [clojure.test :refer [deftest is]])
  (:import (java.time ZoneId)))

(def utc (ZoneId/of "UTC"))
(def t0 1780272000)
(def hour 3600)
(def flat (vec (repeat 168 1.0)))
(def params {:c 0.7 :kappa 1.2 :pi 0.6 :s 0.4 :h 3.0})
(defn iv [a b k] {:t0 a :t1 b :count k :censor :exact})
(defn prepared [ivs spec & opts] (apply interval/prepare {:intervals ivs} flat utc spec opts))
(defn likelihood [ivs spec & opts] (:loglik (interval/run-filter (apply prepared ivs spec opts) params)))
(defn reference-ll [ivs spec]
  (:loglik (reference/filter-intervals (mapv #(assoc % :total (:count %)) ivs) params flat utc spec)))
(defn close? [a b] (< (Math/abs (- a b)) 1e-9))

(deftest cumulative-coarsening-retains-fractional-live-readings-and-totals
  (let [spec (model/specs :five-hour) reset (+ t0 (* 5 hour))
        data (interval/observations "agy" [[(+ t0 10) 0.6 reset]
                                           [(+ t0 20) 1.2 reset]
                                           [(+ t0 30) 1.8 reset]
                                           [(+ t0 40) 2.4 reset]] spec)]
    (is (= :cumulative-floor (get-in data [:measurement :kind])))
    (is (= [0.6 1.2 1.8 2.4] (mapv :pct (:readings data))))
    (is (= [0 1 0 1] (mapv :count (:intervals data))))
    (is (= 2 (reduce + (map :count (:intervals data))))
        "rounding four 0.6 deltas separately would lose conservation")
    (is (= 2.4 (:raw-end-pct (peek (:intervals data))))))
  (is (thrown? clojure.lang.ExceptionInfo
               (interval/observations "codex" [[(+ t0 10) 0.6 (+ t0 (* 5 hour))]] (model/specs :five-hour)))))

(deftest simultaneous-readings-use-monotone-maximum
  (let [spec (model/specs :five-hour) reset (+ t0 (* 5 hour))
        data (interval/observations "codex" [[(+ t0 0.001) 1 reset]
                                             [(+ t0 0.001) 2 reset]
                                             [(+ t0 0.002) 3 reset]] spec)]
    (is (= [2 1] (mapv :count (:intervals data))))
    (is (= [(+ t0 0.001) (+ t0 0.002)] (mapv :ts (:readings data))))))

(deftest native-floating-representation-is-not-floored-or-confused-with-fractions
  (let [spec (model/specs :five-hour) reset (+ t0 (* 5 hour))
        raw [[(+ t0 1) 28.999999999999996 reset]
             [(+ t0 2) 28.99999999999999 reset]
             [(+ t0 3) 30.000000000000004 reset]]
        data (interval/observations "claude-code" raw spec)]
    (is (= [29 0 1] (mapv :count (:intervals data))))
    (is (= (mapv second raw) (mapv :pct (:readings data))))
    (is (= 3 (get-in data [:diagnostics :native-representation-adjustments])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (interval/observations "claude-code" [[(+ t0 1) 28.9999 reset]] spec)))))

(deftest native-resolution-policy-is-shared-and-rejects-nonfinite-values
  (is (= 100 (interval/resolved-native-level 99.99999999999999)))
  (is (= 0 (interval/resolved-native-level 1e-15)))
  (is (thrown? clojure.lang.ExceptionInfo (interval/resolved-native-level Double/NaN)))
  (is (thrown? clojure.lang.ExceptionInfo (interval/capped? {:kind :native-integer} Double/POSITIVE_INFINITY))))

(deftest native-near-zero-and-cap-use-resolved-levels-with-raw-values-retained
  (let [spec (model/specs :five-hour) reset (+ t0 18000) below-cap 99.99999999999999
        data (interval/observations "claude-code" [[(+ t0 1) 1e-15 reset]
                                                    [(+ t0 2) below-cap reset]
                                                    [(+ t0 3) 100.0 reset]] spec)
        zero-only (interval/observations "claude-code" [[(+ t0 1) 1e-15 reset]] spec)
        p (interval/prepare data flat utc spec)
        prediction (last (interval/forecast-path params flat utc spec p (+ t0 3) reset below-cap :n 8 :path? false))]
    (is (= [0 100] (mapv :count (:intervals data))))
    (is (= [:exact :at-least] (mapv :censor (:intervals data))))
    (is (= below-cap (:raw-end-pct (peek (:intervals data)))))
    (is (= 3 (count (:readings data))))
    (is (empty? (:intervals zero-only)))
    (is (interval/capped? (:measurement data) below-cap))
    (is (not (interval/capped? {:kind :cumulative-floor} below-cap)))
    (is (= 1.0 (:p-cap prediction)))
    (is (every? #(== 100.0 %) (:draws prediction)))))

(deftest overlapping-native-near-zero-is-an-anchor-but-genuine-agy-fraction-is-not
  (let [spec (model/specs :five-hour) r1 (+ t0 18000) r2 (+ t0 21600)
        raw [[(+ t0 7200) 3 r1] [(+ t0 10800) 1e-15 r2] [(+ t0 14400) 1 r2]]
        native (interval/observations "codex" raw spec)
        agy (interval/observations "agy" raw spec)]
    (is (= 1 (get-in native [:diagnostics :zero-anchors])))
    (is (= :zero-anchor (:baseline (second (:readings native)))))
    (is (= 0 (get-in agy [:diagnostics :zero-anchors])))
    (is (= :uncertain-reset (:baseline (second (:intervals agy)))))))

(deftest every-input-row-has-an-explicit-inclusion-or-exclusion-category
  (let [spec (model/specs :five-hour) reset (+ t0 18000)
        rows [[(dec t0) 10 reset] [(inc reset) 11 reset]
              [(+ t0 1) 1 reset] [(+ t0 1) 2 reset]
              [(+ t0 2) 1 reset] [(+ t0 3) 4 reset]
              [(+ t0 40000) 0 (+ reset 40000)]]
        diagnostics (:diagnostics (interval/observations "codex" rows spec))]
    (is (= {:input 7 :before-nominal-start 1 :at-or-after-reset 1 :duplicate-timestamp-reset 1
            :uninitialized-readings 1 :stale 1 :accepted 2}
           (select-keys diagnostics [:input :before-nominal-start :at-or-after-reset :duplicate-timestamp-reset
                                     :uninitialized-readings :stale :accepted])))
    (is (= (:input diagnostics) (reduce + (map diagnostics [:before-nominal-start :at-or-after-reset
                                                           :duplicate-timestamp-reset :uninitialized-readings :stale :accepted]))))))

(deftest zero-only-groups-are-presence-not-invented-demand-exposure
  (let [spec (model/specs :five-hour)
        data (interval/observations "codex" [[(+ t0 10) 0 (+ t0 (* 5 hour))]] spec)]
    (is (empty? (:intervals data)))
    (is (= 1 (get-in data [:diagnostics :uninitialized-readings])))))

(deftest uncertain-reset-count-is-retained-and-stale-reset-reports-are-counted
  (let [spec (model/specs :five-hour)
        r1 (+ t0 (* 5 hour)) r2 (+ t0 (* 6 hour))
        data (interval/observations "codex" [[(+ t0 (* 2 hour)) 3 r1]
                                             [(+ t0 (* 3 hour)) 2 r2]
                                             [(+ t0 (* 4 hour)) 4 r1]
                                             [(+ t0 (* 4 hour)) 3 r2]] spec)
        uncertain (second (:intervals data))]
    (is (= :uncertain-reset (:baseline uncertain)))
    (is (= [(+ t0 (* 2 hour)) (+ t0 (* 3 hour))] (:start-range uncertain)))
    (is (= 2 (:count uncertain)))
    (is (= :uniform (get-in uncertain [:provenance :start-prior])))
    (is (= 1 (get-in data [:diagnostics :stale])))
    (is (= [3 2 1] (mapv :count (:intervals data)))))
  (let [spec (model/specs :five-hour)
        data (interval/observations "codex" [[(+ t0 (* 2 hour)) 3 (+ t0 (* 5 hour))]
                                             [(+ t0 (* 3 hour)) 0 (+ t0 (* 6 hour))]
                                             [(+ t0 (* 4 hour)) 1 (+ t0 (* 6 hour))]] spec)]
    (is (= 1 (get-in data [:diagnostics :zero-anchors])))
    (is (= [3 1] (mapv :count (:intervals data))))))

(deftest optimized-compiler-matches-exact-reference
  (doseq [spec [(model/specs :five-hour) (model/specs :seven-day)]
          :let [start (+ t0 (* 4 hour))]
          ivs [[(iv start (+ start 10.5) 0)
                (iv (+ start 10.5) (+ start 100.25) 1)
                (iv (+ start 100.25) (+ start hour) 0)
                (iv (+ start (* 3 hour)) (+ start (* 5 hour)) 4)]
               [(iv start (+ start (* 26 hour)) 4)
                (iv (+ start (* 26 hour)) (+ start (* 27 hour)) 2)]]]
    (is (close? (reference-ll ivs spec) (likelihood ivs spec)))))

(deftest within-block-statistics-preserve-kappa-information
  (let [spec (model/specs :seven-day) start (+ t0 (* 4 hour))
        ivs (mapv (fn [i k] (iv (+ start (* i 10)) (+ start (* (inc i) 10)) k))
                  (range) [0 1 0 1 0])
        p (prepared ivs spec)]
    (is (= 1 (count (:events p))))
    (is (= 2 (count (:terms (first (:events p))))))
    (is (close? (reference-ll ivs spec) (:loglik (interval/run-filter p params))))))

(deftest cap-is-an-at-least-event-across-blocks
  (doseq [spec [(model/specs :five-hour) (model/specs :seven-day)]
          :let [start (+ t0 (* 4 hour)) end (+ start (* 26 hour))
                threshold 3
                exact-low (reduce + (for [k (range threshold)]
                                      (Math/exp (reference-ll [(iv start end k)] spec))))
                cap (assoc (iv start end threshold) :censor :at-least)]]
    (is (close? (Math/log (- 1.0 exact-low)) (likelihood [cap] spec)))))

(deftest cap-posterior-informs-later-observations
  (let [spec (model/specs :five-hour) end (+ t0 (* 2 hour))
        after (iv end (+ end hour) 2)
        ;; Marginal likelihood of only the last reading, evolved through the
        ;; preceding unobserved blocks, minus all low-count possibilities.
        unconstrained (:loglik (#'base/drift-filter [[] [] [[1.0 2.0]]] params))
        low (reduce + (for [k (range 3)]
                        (Math/exp (reference-ll [(iv t0 end k) after] spec))))
        expected (Math/log (- (Math/exp unconstrained) low))]
    (is (close? expected (likelihood [(assoc (iv t0 end 3) :censor :at-least) after] spec)))))

(deftest cap-posterior-persists-within-the-same-block
  (let [spec (model/specs :seven-day) start (+ t0 (* 4 hour)) end (+ start hour)
        after (iv end (+ end hour) 1)
        unconstrained (reference-ll [after] spec)
        low (reduce + (for [k (range 3)]
                        (Math/exp (reference-ll [(iv start end k) after] spec))))
        expected (Math/log (- (Math/exp unconstrained) low))]
    (is (close? expected (likelihood [(assoc (iv start end 3) :censor :at-least) after] spec)))))

(deftest uniform-start-weights-and-piece-clock-are-explicit
  (let [spec (model/specs :five-hour)
        branches (interval/quadrature-branches flat utc spec [(+ t0 100.25) (+ t0 (* 2 hour) 20.5)]
                                               (+ t0 (* 2 hour) 20.5))]
    (is (close? 1.0 (reduce + (map :weight branches))))
    (is (= 15 (count branches)))
    (is (every? #(< (+ t0 100.25) (:start %) (+ t0 (* 2 hour) 20.5)) branches))
    (is (every? #(every? (fn [{:keys [t0 t1]}] (< t0 t1)) (:observed-pieces %)) branches))))

(deftest uniform-start-quadrature-converges-on-positive-count
  (let [spec (model/specs :seven-day) start (+ t0 (* 4 hour)) end (+ start hour)
        event (assoc (iv start end 2) :start-range [start end])
        l5 (likelihood [event] spec :quadrature-order 5)
        l9 (likelihood [event] spec :quadrature-order 9)
        ;; Independent midpoint integration against the slow exact oracle.
        probability (/ (reduce + (for [i (range 200)]
                                    (Math/exp (reference-ll [(iv (+ start (* (/ (+ i 0.5) 200.0) hour)) end 2)] spec))))
                       200.0)]
    (is (< (Math/abs (- l5 l9)) 1e-6))
    (is (< (Math/abs (- l9 (Math/log probability))) 1e-4))))

(deftest uniform-zero-count-has-independent-closed-form
  (let [spec (model/specs :seven-day) start (+ t0 (* 4 hour)) end (+ start hour)
        event (assoc (iv start end 0) :start-range [start end])
        prior (base/stationary (:s params))
        {:keys [c kappa pi]} params
        probability (reduce + (map (fn [u w]
                                     (let [ct (* (/ c pi) (Math/exp u))
                                           a (* kappa (Math/log (/ kappa (+ kappa ct))))]
                                       (* w (+ (- 1.0 pi) (* pi (/ (Math/expm1 a) a))))))
                                   base/drift-grid prior))]
    (is (< (Math/abs (- (Math/log probability) (likelihood [event] spec :quadrature-order 9))) 1e-10))))

(deftest uncertain-start-posterior-persists-within-the-same-block
  (let [spec (model/specs :seven-day) start (+ t0 (* 4 hour)) end (+ start hour)
        event (assoc (iv start end 2) :start-range [start end])
        after (iv end (+ end hour) 1)
        branches (interval/quadrature-branches flat utc spec [start end] end :order 9)
        expected (Math/log (reduce + (for [{:keys [weight start]} branches]
                                      (* weight (Math/exp (reference-ll [(iv start end 2) after] spec))))))]
    (is (close? expected (likelihood [event after] spec :quadrature-order 9)))))

(deftest forecast-preserves-raw-live-value-and-missing-demand
  (let [spec (model/specs :five-hour)
        end (+ t0 (* 5 hour))
        p (prepared [(iv t0 (+ t0 hour) 1)] spec)
        final (last (interval/forecast-path params flat utc spec p (+ t0 hour) end 2.4 :n 100 :seed 17 :path? false))
        stale (last (interval/forecast-path params flat utc spec p (+ t0 (* 3 hour)) end 2.4 :n 100 :seed 17 :path? false))
        path (interval/forecast-path params flat utc spec p (+ t0 (* 3 hour)) end 2.4 :n 100 :seed 17)]
    (is (= (vec (:draws final)) (vec (:draws stale))) "elapsed unobserved demand stays in the forecast")
    (is (= (vec (:draws final)) (vec (:draws (last path)))))
    (is (every? #(>= (:ts %) (+ t0 (* 3 hour))) path))
    (is (every? #(>= % 2.4) (:draws final)))
    (is (every? #(== 2.4 %) (:draws (last (interval/forecast-path params flat utc spec (assoc p :time end) end end 2.4 :n 10 :path? false)))))
    (is (every? #(== 100.0 %) (:draws (last (interval/forecast-path params flat utc spec p (+ t0 hour) end 100.0 :n 10 :path? false)))))))

(deftest lookback-retains-the-whole-known-total
  (let [spec (model/specs :seven-day)
        event (assoc (iv (+ t0 (* 4 hour)) (+ t0 (* 28 hour)) 3) :known (+ t0 (* 28 hour)))
        p (prepared [event] spec :since (+ t0 (* 20 hour)))]
    (is (= 24.0 (:mass (first (:events p))))
        "retaining the count while truncating exposure changes its likelihood")
    (is (= 3 (:count (first (:events p)))))))

(deftest lookback-diagnostics-distinguish-source-and-retained-observations
  (let [spec (model/specs :five-hour)
        a (assoc (iv t0 (+ t0 3600) 1) :known (+ t0 3600))
        b (assoc (iv (+ t0 3600) (+ t0 7200) 2) :known (+ t0 7200))
        p (prepared [a b] spec :since (+ t0 5000))]
    (is (= 2 (:n-input-observations p)))
    (is (= 1 (:n-observations p)))
    (is (= 2 (:count (first (:events p)))))))

(deftest bounded-fit-reports-its-iteration-limit
  (let [spec (model/specs :five-hour)
        p (prepared [(iv t0 (+ t0 hour) 1) (iv (+ t0 hour) (+ t0 (* 2 hour)) 0)] spec)
        fitted (interval/fit p :max-iter 2)]
    (is (= :interval-drift-v1 (:method fitted)))
    (is (= 2 (get-in fitted [:diagnostics :iterations])))
    (is (false? (get-in fitted [:diagnostics :converged?])))
    (is (every? #(Double/isFinite (double (% fitted))) [:c :kappa :pi :s :h]))))

(deftest coarsened-agy-forecast-cannot-silently-claim-a-continuous-phase-law
  (let [spec (model/specs :five-hour) end (+ t0 (* 5 hour))
        data (interval/observations "agy" [[(+ t0 hour) 2.4 end]] spec)
        p (interval/prepare data flat utc spec)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"experimental phase policy"
                         (interval/forecast-path params flat utc spec p (+ t0 hour) end 2.4 :n 8 :path? false)))
    (is (= :fixed-phase-experimental
           (:phase-policy (last (interval/forecast-path params flat utc spec p (+ t0 hour) end 2.4 :n 8 :path? false
                                                       :coarse-phase-policy :fixed-phase-experimental)))))))
