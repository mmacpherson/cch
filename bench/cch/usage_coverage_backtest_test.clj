(ns cch.usage-coverage-backtest-test
  (:require [clojure.test :refer [deftest is]]
            [cch.usage-coverage-backtest :as replay]
            [cch.numeric :as num]
            [cch.usage-baselines :as base]
            [cch.usage-model :as model])
  (:import [java.time ZoneId]))

(defn observations [agent rows _spec]
  {:version 1 :measurement {:kind (if (= agent "agy") :cumulative-floor :native-integer) :unit-pct 1.0}
   :readings (mapv (fn [[ts pct reset]] {:ts ts :pct pct :level (long (Math/floor pct)) :reset reset}) rows)
   :intervals (mapv (fn [[[t0 p0 reset] [t1 p1 _]]]
                      {:t0 t0 :t1 t1 :known t1 :count (- (long (Math/floor p1)) (long (Math/floor p0)))
                       :censor :exact :raw-start-pct p0 :raw-end-pct p1 :reset reset :baseline :reading})
                    (partition 2 1 rows))
   :diagnostics {:fixture true}})

(deftest strict-cutoff-rebuilds-before-observation-construction
  (let [seen (atom []) adapter (fn [agent rows spec] (swap! seen conj rows) (observations agent rows spec))
        before [[10.125 1.2 1000] [20.5 2.9 1000]]
        future (conj before [30.75 100.0 2000])
        a (replay/observed-before adapter "agy" before {} 20.5)
        b (replay/observed-before adapter "agy" future {} 20.5)]
    (is (= a b))
    (is (= [[[10.125 1.2 1000]] [[10.125 1.2 1000]]] @seen))
    (is (= before (replay/raw-before future 30.75)))
    (is (= 1.2 (:pct (first (:readings a)))))))

(deftest rejects-future-known-total-even-if-its-interval-start-is-in-the-past
  (let [leaking (fn [& _] {:readings [] :intervals [{:t0 1 :t1 12 :known 20}]})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"future interval"
                         (replay/observed-before leaking "codex" [] {} 15)))))

(deftest endpoints-preserve-raw-percentages-and-declared-cohorts
  (let [rows [[1.0 10.2 604800] [43200.0 20.8 604800] [604700.5 40.9 604800]]
        {:keys [cases excluded]} (replay/native-cases observations {["agy" :seven-day] rows}
                                                       :min-train-windows 0)
        first-case (first cases)]
    (is (seq cases))
    (is (empty? excluded))
    (is (= 10.2 (:current-pct first-case)) "reading exactly at origin remains held out")
    (is (every? #(= 40.9 (:target-pct %)) cases))
    (is (every? :near-reset? cases))
    (is (every? #(= :terminal-native-reading (:endpoint %)) cases))
    (is (= 99.5 (:terminal-gap-secs first-case)))
    (is (= :up-to-15m (:terminal-gap-stratum first-case)))))

(deftest overlapping-counters-are-not-silently-excluded
  (let [rows [[1 1.0 604800] [200000 10.0 604800]
              [201000 1.0 650000] [649800 20.0 650000]]
        result (replay/native-cases observations {["codex" :seven-day] rows} :min-train-windows 0)]
    (is (some #(= 650000 (:reset %)) (:cases result)))
    (is (= 2 (count (distinct (map :reset (:cases result))))))
    (is (= 4 (:input-readings result)))))

(deftest coverage-is-exact-and-cap-brier-is-properly-scored
  (let [point (replay/score {:draws (double-array [10 10 10 10])} 10.4)
        cap (replay/score {:draws (double-array [90 100 110 120])} 100.0)]
    (is (= 0.0 (:cov90 point)) "no one-percent tolerance")
    (is (< (Math/abs (- 0.4 (:crps point))) 1e-10))
    (is (< (Math/abs (- 0.4 (:mae point))) 1e-10))
    (is (= 0.75 (:p-cap cap)))
    (is (= 0.0625 (:brier cap)))
    (is (= 0.0 (:mae cap)))
    (is (= 1.0 (:cov90 cap)))))

(deftest paired-replay-shares-cutoffs-caches-refits-and-controls-independent-seeds
  (let [seen (atom []) fits (atom [])
        rows [[1.0 10.2 604800] [100.0 15.8 604800] [300.0 20.9 604800]]
        cell ["agy" :seven-day]
        cases (mapv (fn [origin] {:id [cell origin 300.0] :cell cell :origin origin :refit 50.0
                                 :target-ts 300.0 :target-pct 20.9 :current-pct 10.2
                                 :origin-reset 604800 :win [cell 604800] :week 0 :hours 1.0
                                 :near-reset? false :horizon-stratum :up-to-1h
                                 :terminal-gap-stratum :over-24h}) [100.0 200.0])
        adapter (fn [arm]
                  {:fit (fn [context] (swap! fits conj [arm (:train-raw context)]) {:example true :diagnostics {:converged? true :objective 1.0}})
                   :predict (fn [_ context seed n]
                              (swap! seen conj [arm (:id context) (:origin-raw context) (:profile context) seed])
                              {:draws (double-array (repeat n 20.9))})})
        adapters {:r8 (adapter :r8) :interval (adapter :interval)}
        options [:zone (ZoneId/of "UTC") :seed 8 :n 8 :profile-at (constantly (vec (repeat 168 1.0)))]
        scored (apply replay/replay observations {cell rows} cases adapters options)
        seeded (mapv #(into {} (for [[arm value] (:arms %)] [arm (:seed value)])) scored)]
    (is (= 2 (count @fits)) "one fit per arm/cell/refit")
    (is (every? #(= [[1.0 10.2 604800]] (second %)) @fits))
    (is (= (get-in scored [0 :arms :r8 :target-pct]) 20.9))
    (is (every? #(not= (:r8 %) (:interval %)) seeded))
    (is (= (replay/forecast-seed 8 :r8 (:id (first cases))) (get-in scored [0 :arms :r8 :seed])))
    (doseq [[_ views] (group-by second @seen)]
      (is (= (nth (first views) 2) (nth (second views) 2)))
      (is (= (nth (first views) 3) (nth (second views) 3))))
    (let [broken (assoc-in scored [1 :arms :interval] {:status :unsupported :reason :synthetic-failure})
          summary (replay/summarize broken [:r8 :interval])]
      (is (= 2 (:attempted summary)))
      (is (= 1 (:paired summary)))
      (is (= 1 (get-in summary [:arm-status-counts [:interval :unsupported :synthetic-failure]])))
      (is (= 0.0 (get-in summary [:groups :seven-day :paired-deltas :crps :delta]))))))


(deftest coverage-tolerates-only-floating-boundary-representation
  (let [draws {:draws (double-array [29 29 29 29])}
        represented (replay/score draws 28.999999999999996)
        fractional (replay/score draws 29.00001)]
    (is (= 1.0 (:cov50 represented) (:cov90 represented)))
    (is (= 28.999999999999996 (:target-pct represented)))
    (is (= 0.0 (:cov50 fractional) (:cov90 fractional)))
    (is (= 29.00001 (:target-pct fractional)))))

(deftest pilot-budgets-count-omitted-origins-without-building-their-views
  (let [calls (atom 0)
        adapter (fn [& args] (swap! calls inc) (apply observations args))
        rows [[1 10.2 604800] [43200 20.8 604800] [604700.5 40.9 604800]]
        result (replay/native-cases adapter {["agy" :seven-day] rows}
                                    :min-train-windows 0 :max-windows 1 :max-origins-per-window 1)]
    (is (= 1 (count (:cases result))))
    (is (= 2 @calls) "one full label pass and one selected origin view")
    (is (= 12 (:origin-count (first (:excluded result)))))
    (is (= :pilot-origin-budget (:reason (first (:excluded result)))))))


(deftest aggregates-separate-execution-convergence-and-unknown-fits
  (let [case {:cell ["codex" :seven-day] :win :synthetic :week 0 :hours 1.0}
        arm {:status :ok :crps 1.0 :mae 1.0 :cov50 1.0 :cov90 1.0 :brier 0.0}
        rows [(assoc case :id 1 :arms {:r8 (assoc arm :fit-diagnostics {:converged? true :objective 2.0})
                                      :interval (assoc arm :fit-diagnostics {:converged? false :objective 2.0})})
              (assoc case :id 2 :arms {:r8 arm :interval (assoc arm :fit-diagnostics {:converged? true :objective 2.0})})]
        summary (replay/summarize rows [:r8 :interval])]
    (is (= 2 (:paired summary)))
    (is (= 0 (:converged-paired summary)))
    (is (= 2 (:convergence-excluded summary)))
    (is (empty? (:groups summary)))
    (is (= 2 (get-in summary [:execution-only-groups :seven-day :n-cases])))
    (is (= 1 (get-in summary [:fit-convergence-counts [:r8 :unknown]])))
    (is (= 1 (get-in summary [:fit-convergence-counts [:interval :nonconverged]])))
    (is (= 2 (count rows))))
  (let [arm {:status :ok :crps 1.0 :mae 1.0 :cov50 1.0 :cov90 1.0 :brier 0.0
             :fit-diagnostics {:converged? true :objective 1e300}}
        summary (replay/summarize [{:cell ["codex" :seven-day] :win :synthetic :week 0 :hours 1.0
                                   :arms {:r8 arm :interval arm}}] [:r8 :interval])]
    (is (= 0 (:converged-paired summary)))
    (is (= 1 (get-in summary [:fit-convergence-counts [:interval :invalid-objective]])))))

(deftest legacy-optimizer-instrumentation-preserves-result-and-restores-binding
  (let [optimizer num/nelder-mead]
    (with-redefs [base/training-blocks (fn [& _] [])
                  base/fit-drift (fn [_]
                                   (let [result (num/nelder-mead (fn [[x]] (* x x)) [2.0]
                                                               :max-iter 30 :tol 1e-6)]
                                     {:c (first (:x result)) :objective (:fx result)}))]
      (let [expected (base/fit-drift [])
            actual ((:fit (replay/legacy-adapter)) {:train-raw [] :spec (model/specs :seven-day)
                                                    :train-profile (vec (repeat 168 1.0))
                                                    :zone (ZoneId/of "UTC") :refit 1})]
        (is (= expected (dissoc actual :diagnostics)))
        (is (true? (get-in actual [:diagnostics :converged?])))
        (is (pos? (get-in actual [:diagnostics :evaluations])))
        (is (= optimizer num/nelder-mead))))))


(deftest cap-scoring-resolves-only-declared-native-representation-noise
  (let [raw 99.99999999999999
        native {:kind :native-integer :unit-pct 1.0 :representation-tolerance 1e-9}
        fractional {:kind :cumulative-floor :unit-pct 1.0}
        cap-forecast {:draws (double-array [100 100 100 100])}
        near-forecast {:draws (double-array [raw raw raw raw])}
        native-score (replay/score cap-forecast raw native)
        agy-score (replay/score cap-forecast raw fractional)
        unknown-score (replay/score cap-forecast raw)]
    (is (true? (:target-capped? native-score)))
    (is (replay/capped-meter? raw {:kind :native-integer :unit-pct 1.0}))
    (is (false? (:target-capped? agy-score)))
    (is (= 0.0 (:brier native-score)))
    (is (= 1.0 (:brier agy-score) (:brier unknown-score)))
    (is (= raw (:target-pct native-score) (:target-pct agy-score)))
    (is (= (:crps native-score) (:crps agy-score)))
    (is (= 1.0 (:p-cap (replay/score near-forecast 100.0 native))))
    (is (= 0.0 (:p-cap (replay/score near-forecast 100.0 fractional)))))
  (is (= 1.0 (:brier (replay/score {:draws (double-array [100 100])} 99.999999999
                                  {:kind :cumulative-floor :unit-pct 1.0}))))
  (is (false? (replay/capped-meter? 99.999999999 {:kind :fractional-exact}))))

(deftest native-case-cap-selection-keeps-raw-target-and-genuine-fractional-tail
  (let [raw-native 99.99999999999999
        native-observations (fn [& args]
                              (assoc (apply observations args) :measurement
                                     {:kind :native-integer :unit-pct 1.0 :representation-tolerance 1e-9}))
        native (replay/native-cases native-observations
                                    {["codex" :seven-day] [[1 10.0 604800] [100000 raw-native 604800]
                                                           [200000 raw-native 604800]]}
                                    :min-train-windows 0)
        agy (replay/native-cases observations
                                 {["agy" :seven-day] [[1 10.0 604800] [100000 99.999999999 604800]
                                                      [200000 99.999999999 604800]]}
                                 :min-train-windows 0)]
    (is (every? #(= 100000 (:target-ts %)) (:cases native)))
    (is (every? :capped-terminal? (:cases native)))
    (is (every? #(= raw-native (:target-pct %)) (:cases native)))
    (is (every? #(= 200000 (:target-ts %)) (:cases agy)))
    (is (not-any? :capped-terminal? (:cases agy)))
    (is (some #(> (:origin %) 100000) (:cases agy)))))
