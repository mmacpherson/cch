(ns cch.usage-interval-inputs
  "Experimental source adapters for local/hosted interval-input parity.
  Pure transformations only: no database writes, forecast switches, runner
  identity, or changes to the shared live usage summaries. Both sources
  retain fractional milliseconds and rebuild the observation contract from
  the raw prefix at the requested origin."
  (:require [cch.usage-intervals :as interval]
            [cch.usage-model :as model]))

(def window-kinds {"seven_day" :seven-day "five_hour" :five-hour})

(defn normalized-readings
  "Raw triples for one agent/window, strictly before the origin. This is
  the canonical source boundary; hourly maxima cannot recover these data."
  [observations agent window-key now-ms]
  (let [wire-window (some (fn [[wire kind]] (when (= kind window-key) wire)) window-kinds)]
    (->> observations
         (filter #(and (= agent (:agent %)) (= wire-window (:window %)) (< (:observed-at %) now-ms)))
         (mapv (fn [{:keys [observed-at used-percentage resets-at]}]
                 [(/ (double observed-at) 1000.0) (double used-percentage) (long resets-at)])))))

(defn hosted-input
  "Contract-v1 observations from the same canonical normalized rows the
  broker holds. Source runner/machine fields never enter model inputs."
  [observations agent window-key now-ms]
  (interval/observations agent (normalized-readings observations agent window-key now-ms) (model/specs window-key)))

(defn local-input
  "Contract-v1 observations from SQL rows with underscore column names.
  Callers must query raw observed_at/used_percentage/resets_at, not hourly
  maxima; observed_at stays in milliseconds through this source boundary."
  [rows agent window-key now-ms]
  (let [wire-window (some (fn [[wire kind]] (when (= kind window-key) wire)) window-kinds)]
    (hosted-input (mapv (fn [{:keys [observed_at used_percentage resets_at]}]
                          {:observed-at observed_at :used-percentage used_percentage :resets-at resets_at
                           :agent agent :window wire-window}) rows)
                  agent window-key now-ms)))
