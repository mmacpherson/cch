(ns cch.control.usage-forecast-test
  (:require [cch.control.usage-forecast :as usage-forecast]
            [cch.forecast :as forecast]
            [cch.projections :as projections]
            [cch.usage-summary :as summary]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest projects-bounded-read-model-with-shared-priors
  (let [now 2000000000000
        reset (+ (quot now 1000) 3600)
        captured (atom nil)
        model {:generated-at now
               :agents
               {"claude-code"
                {"five_hour"
                 {:resets-at reset
                  :sample-count 2
                  :samples [{:observed-at (- now 60000)
                             :used-percentage 12.0}
                            {:observed-at now :used-percentage 14.0}]
                  :historical-finals []}}}}]
    (with-redefs [projections/rate-bayes-projection
                  (fn [observed window-info]
                    (reset! captured {:observed observed :window-info window-info})
                    {:proj 22.5 :band {:lo 18.2 :hi 27.8}})]
      (let [result (usage-forecast/from-read-model model)
            projected (get-in result [:agents "claude-code" "five_hour"])]
        (is (= 14 (:current-pct projected)))
        (is (= 22.5 (:projected-pct projected)))
        (is (= {:lo 18 :hi 28} (:band projected)))
        (is (= {:mu 3.75 :sigma 1.3} (:prior projected)))
        (is (= [{:ts (- (quot now 1000) 60) :pct 12.0}
                {:ts (quot now 1000) :pct 14.0}]
               (:observed @captured)))
        (is (= 3.75 (get-in @captured [:window-info :prior-mu])))
        (testing "the hosted result contains aggregates, not source identity"
          (is (= #{:current-pct :projected-pct :resets-at :seconds-left
                   :sample-count :prior :band :page-data}
                 (set (keys projected)))))))))

(deftest stale-window-without-a-new-observation-does-not-project
  (let [now 2000000000000
        result (usage-forecast/from-read-model
                 {:generated-at now
                  :agents
                  {"codex"
                   {"five_hour"
                    {:resets-at (dec (quot now 1000))
                     :sample-count 1
                     :samples [{:observed-at (- now 60000)
                                :used-percentage 90.0}]
                     :historical-finals [90.0 80.0]}}}})]
    (is (= {} (get-in result [:agents "codex"])))
    (is (not (str/includes? (pr-str result) "90.0")))))

(deftest uses-the-usage-model-once-hourly-history-covers-enough-windows
  (let [now 2000000000000
        now-s (quot now 1000)
        hour 3600
        ;; Six completed 5h windows, one every 12h, each used 20% over its
        ;; first three hours, then a current window started an hour ago.
        past (for [k (range 1 7)
                   :let [end (- now-s (* k 12 hour))
                         start (- end (* 5 hour))]
                   j (range 3)]
               {:resets-at end :hour (+ start (* j hour)) :pct (* 7.0 (inc j))})
        current-reset (+ now-s (* 4 hour))
        hourly (vec (sort-by :hour (conj past {:resets-at current-reset
                                              :hour (- now-s hour) :pct 10.0})))
        model {:generated-at now
               :agents
               {"claude-code"
                {"five_hour"
                 {:resets-at current-reset
                  :sample-count 1
                  :samples [{:observed-at (- now 60000) :used-percentage 10.0}]
                  :historical-finals [21.0 21.0 21.0 21.0 21.0 21.0]
                  :hourly hourly}}}}
        _ (usage-forecast/from-read-model model)          ; starts the fit in the background
        _ (forecast/await-drift-fits!)
        projected (get-in (usage-forecast/from-read-model model)
                          [:agents "claude-code" "five_hour"])
        projection (get-in projected [:page-data :projection])]
    (is (= :drift (:method projection)))
    (is (seq (:path projection)) "the fan chart gets a path")
    (is (<= 10.0 (:projected-pct projected)))
    (is (number? (:p-cap projected)))))

(deftest hosted-and-local-summary-definitions-agree
  (let [now 2000000000
        reset (+ now 3600)
        observed [{:ts (- now 1200) :pct 65.0} {:ts now :pct 67.0}]
        project (fn [_ _] {:proj 92.0 :p-cap 0.3})]
    (with-redefs [projections/rate-bayes-projection project]
      (let [hosted (usage-forecast/project-window
                     (* now 1000) "claude-code" "seven_day"
                     {:resets-at reset :sample-count 2 :historical-finals []
                      :samples (mapv (fn [{:keys [ts pct]}]
                                       {:observed-at (* ts 1000) :used-percentage pct}) observed)})
            local (summary/build
                    {:now now :resets-at reset :span-secs 604800
                     :window-key :seven-day :scope :local :observed observed
                     :project project})
            fleet (:page-data hosted)]
        (doseq [field [:last-pct :rate-phr :rate-interval-secs :projection
                      :observed-at :age-secs :now :resets-at :burn-lookback-secs]]
          (is (= (get local field) (get fleet field)) (str field)))
        (is (= :fleet (:scope fleet)))
        (is (= 6.0 (:rate-phr fleet)))))))
