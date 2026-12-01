(ns cch.usage-interval-inputs-test
  (:require [cch.usage-interval-inputs :as inputs]
            [clojure.test :refer [deftest is]]))

(deftest local-and-hosted-contracts-are-identical-and-retain-milliseconds
  (let [origin 1780272000000 reset (+ (quot origin 1000) 18000)
        local [{:observed_at (+ origin 125) :used_percentage 28.999999999999996 :resets_at reset}
               {:observed_at (+ origin 250) :used_percentage 30.0 :resets_at reset}
               {:observed_at (+ origin 500) :used_percentage 99.0 :resets_at reset}]
        hosted (mapv (fn [r] {:agent "claude-code" :window "five_hour" :observed-at (:observed_at r)
                              :used-percentage (:used_percentage r) :resets-at (:resets_at r)
                              :runner-id "private-source" :machine-id "private-machine"}) local)
        cutoff (+ origin 500)
        h (inputs/hosted-input hosted "claude-code" :five-hour cutoff)
        l (inputs/local-input local "claude-code" :five-hour cutoff)]
    (is (= l h))
    (is (= [1780272000.125 1780272000.25] (mapv :ts (:readings h))))
    (is (= [29 1] (mapv :count (:intervals h))))
    (is (= 30.0 (:raw-end-pct (peek (:intervals h)))))
    (is (not (re-find #"private-source|private-machine" (pr-str h))))))

(deftest raw-agy-percentages-and-counter-prefix-are-preserved
  (let [origin 1780272000000 reset (+ (quot origin 1000) 18000)
        observations [{:agent "agy" :window "five_hour" :observed-at (+ origin 125)
                       :used-percentage 0.6 :resets-at reset}
                      {:agent "agy" :window "five_hour" :observed-at (+ origin 250)
                       :used-percentage 1.2 :resets-at reset}
                      {:agent "codex" :window "five_hour" :observed-at (+ origin 200)
                       :used-percentage 20.0 :resets-at reset}]
        early (inputs/hosted-input observations "agy" :five-hour (+ origin 200))
        later (inputs/hosted-input observations "agy" :five-hour (+ origin 300))]
    (is (= [0.6] (mapv :pct (:readings early))))
    (is (= [0.6 1.2] (mapv :pct (:readings later))))
    (is (= [0 1] (mapv :count (:intervals later))))))
