(ns cch.control.usage-forecast
  "Hosted projections over the broker's bounded normalized usage read model.

  Uses the production forecast (count-process rung 8, drift-v1; see
  cch.forecast/drift-projection) once an agent/window has enough completed
  windows in the read model's hourly history, and the rate-Bayes projection
  before that and while a fit runs: fits run in the background (seconds
  each), refit daily while the old fit keeps serving.
  Hour-of-week profiles use the JVM's default zone, the same zone the Usage
  page labels its axes in; set TZ on the broker service to the operator's
  local zone."
  (:require [cch.control.usage-read-model :as read-model]
            [cch.forecast :as forecast]
            [cch.projections :as projections]
            [cch.usage-summary :as summary]
            [cch.usage-model :as model])
  (:import (java.time ZoneId)))

(def ^:private window-keywords
  {"five_hour" :five-hour
   "seven_day" :seven-day})

(def ^:private min-model-windows
  "Completed windows needed before the model replaces the rate projection."
  5)

(defn- model-projection
  "The production forecast (count-process rung 8; cch.forecast/drift-
  projection) from the read model's hourly history, or nil with too little
  history or while its first fit runs in the background."
  [agent window-key hourly fleet-series now resets-at span last-pct]
  (let [spec (model/specs window-key)
        completed (count (filter #(< (:eff-end %) now) (model/windows hourly spec)))]
    (when (>= completed min-model-windows)
      (forecast/drift-projection [::broker agent window-key] window-key hourly now resets-at span last-pct
                                 (model/fleet-harmonic-profile @fleet-series (ZoneId/systemDefault))))))

(defn- fleet-series
  "Hour series of every agent/window in the read model, keyed like the
  model cache, for pooling activity profiles across the fleet."
  [agents now]
  (into {}
        (for [[agent windows] agents
              [window input] windows
              :let [window-key (window-keywords window)]
              :when (and window-key (seq (:hourly input)))]
          [[agent window-key]
           (model/hour-series (model/windows (:hourly input) (model/specs window-key)) now)])))

(defn project-window
  [generated-at agent window input & {:keys [fleet]}]
  (let [window-key (window-keywords window)
        {:keys [span-seconds]}
        (get read-model/window-settings window)
        now (quot generated-at 1000)
        resets-at (:resets-at input)
        samples (:samples input)
        observed (mapv (fn [{:keys [observed-at used-percentage]}]
                         {:ts (quot observed-at 1000)
                          :pct (double used-percentage)})
                       samples)
        finals (:historical-finals input)
        {:keys [prior-mu prior-sigma]}
        (forecast/prior-params window-key finals)]
    (when-let [page-data (summary/build
                        {:agent nil :window-key window-key :span-secs span-seconds
                         :now now :resets-at resets-at :observed observed
                         :scope :fleet :samples (:sample-count input)
                         :prior-mu prior-mu :prior-sigma prior-sigma
                         :historical-finals finals
                         :project (fn [obs info]
                                    (or (when (seq (:hourly input))
                                          (model-projection agent window-key (:hourly input)
                                                            (or fleet (delay {})) now resets-at
                                                            span-seconds (:last-pct info)))
                                        (projections/rate-bayes-projection obs info)))})]
      (let [compact (summary/statusline page-data)
            projection (:projection page-data)
            projected (:projected_pct compact)
            band (:band compact)]
        (cond->
          {:current-pct (:current_pct compact)
           :projected-pct projected
           :resets-at resets-at
           :seconds-left (:secs_left compact)
           :sample-count (:sample-count input)
           :prior {:mu prior-mu :sigma prior-sigma}
           :page-data page-data}
          band
          (assoc :band band)
          (:p-cap projection)
          (assoc :p-cap (:p-cap projection)))))))

(defn from-read-model
  "Project every agent/window in the internal broker read model."
  [{:keys [generated-at agents]}]
  ;; The fleet profile is needed only once some agent/window has a model.
  (let [fleet (delay (fleet-series agents (quot generated-at 1000)))]
    {:generated-at generated-at
     :agents
     (->> agents
          (map (fn [[agent windows]]
                 [agent
                  (->> windows
                       (keep (fn [[window input]]
                               (when-let [projected
                                          (project-window generated-at agent window input
                                                          :fleet fleet)]
                                 [window projected])))
                       (into (sorted-map)))]))
          (into (sorted-map)))}))
