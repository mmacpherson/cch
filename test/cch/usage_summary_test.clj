(ns cch.usage-summary-test
  (:require [cch.usage-summary :as summary]
            [clojure.test :refer [deftest is testing]]))

(deftest burn-has-one-fixed-observation-interval
  (let [now 10000
        observations [{:ts 1000 :pct 1.0} ; old activity must not dominate
                      {:ts 8800 :pct 20.0}
                      {:ts 9400 :pct 21.0}
                      {:ts 10000 :pct 22.0}
                      {:ts 10060 :pct 80.0}]] ; future reports cannot leak in
    (is (= {:rate-phr 6.0 :rate-interval-secs 1200}
           (summary/recent-burn observations now)))
    (is (= {:rate-phr 0.0 :rate-interval-secs 600}
           (summary/recent-burn [{:ts 9400 :pct 22} {:ts 10000 :pct 22}] now)))
    (testing "integer weekly ticks remain direct measurements, without borrowing 5h quota"
      (is (= 3.0 (:rate-phr (summary/recent-burn
                              [{:ts 8800 :pct 66} {:ts 10000 :pct 67}] now))))))
  (testing "no coverage is unavailable, not zero or an extrapolated old rate"
    (doseq [observed [[] [{:ts 10000 :pct 5}]
                      [{:ts 1000 :pct 4} {:ts 2000 :pct 5}]
                      [{:ts 9999 :pct 4} {:ts 10000 :pct 5}]
                      [{:ts 8800 :pct 90} {:ts 10000 :pct 2}]]]
      (is (nil? (summary/recent-burn observed 10000))))))

(deftest summaries-carry-the-observation-scope-and-freshness
  (let [input {:agent "agy" :window-key :seven-day :span-secs 604800
               :now 10000 :resets-at 20000 :scope :local :samples 2
               :observed [{:ts 8800 :pct 25.0} {:ts 9940 :pct 26.0}]
               :project (fn [_ _] {:proj 44.0 :p-cap 0.125 :band {:lo 30.0 :hi 60.0}})}
        data (summary/build input)
        compact (summary/statusline data)]
    (is (= 26.0 (:last-pct data)))
    (is (= 26 (:current_pct compact)))
    (is (= 44.0 (:projected_pct compact)))
    (is (= 0.125 (:p_cap compact)))
    (is (= :local (:scope data) (:scope compact)))
    (is (= 60 (:age-secs data) (:age_secs compact)))
    (is (= 9940 (:observed-at data) (:observed_at compact)))
    (is (= 1140 (:rate-interval-secs data) (:rate_interval_secs compact)))
    (is (= 3.2 (:local_rate_phr compact)))
    (is (nil? (summary/build (assoc input :resets-at 9999)))))
  (testing "a reset without fresh observations must not invent a zero-percent window"
    (is (nil? (summary/build {:now 10000 :resets-at 20000 :span-secs 18000
                             :observed []}))))
  (testing "a zero-percent observation is valid"
    (is (= 0 (:last-pct (summary/build
                         {:now 10000 :resets-at 20000 :span-secs 18000
                          :observed [{:ts 10000 :pct 0}]
                          :project (fn [_ _] nil)}))))))
