(ns cch.usage-summary
  "One definition of a quota window for status lines, meters and web views.

  Burn is the selected quota's observed percentage-point change per hour,
  using reports in the preceding 20 minutes. It is not a forecast or a
  conversion from another quota. No interpolation across unobserved time."
  (:require [cch.projections :as projections]))

(def burn-lookback-secs 1200)

(defn recent-burn
  "Input is chronological, monotone, current-window observations. Require
  at least a minute between endpoints. Missing reports are not idle usage;
  repeated unchanged reports can establish a genuine zero."
  [observed now]
  (let [recent (filter #(<= (- now burn-lookback-secs) (:ts %) now) observed)
        oldest (first recent)
        newest (last recent)
        elapsed (when oldest (- (:ts newest) (:ts oldest)))
        change (when oldest (- (:pct newest) (:pct oldest)))]
    (when (and elapsed (>= elapsed 60) (>= change 0))
      {:rate-phr (/ (* 3600.0 change) elapsed)
       :rate-interval-secs elapsed})))

(defn build
  "Assemble the shared rich window bundle. Times are epoch seconds; adapters
  supply filtered observations for this reset, priors and a projection
  function. Identical inputs (including as-of time) give identical summaries.
  Expired windows and windows without observations are unavailable."
  [{:keys [agent window-key span-secs resets-at now observed samples scope
           prior-mu prior-sigma historical-finals project]}]
  (when (> resets-at now)
    (let [window-start (- resets-at span-secs)
          observed (filterv #(<= window-start (:ts %) now) observed)]
      (when-let [latest (peek observed)]
        (let [last-pct (:pct latest)
              window-info {:now now :resets-at resets-at
                           :window-start window-start :last-pct last-pct
                           :prior-mu prior-mu :prior-sigma prior-sigma
                           :historical-finals historical-finals}
              projection ((or project projections/rate-bayes-projection)
                          observed window-info)]
          (merge {:agent agent :window-key window-key :span-secs span-secs
                  :resets-at resets-at :window-start window-start :now now
                  :last-pct last-pct :observed observed :samples samples
                  :projection projection :scope scope
                  :observed-at (:ts latest) :age-secs (- now (:ts latest))
                  :burn-lookback-secs burn-lookback-secs
                  :rate-phr nil :rate-interval-secs nil}
                 (recent-burn observed now)))))))

(defn- round-one [x]
  (Double/parseDouble (format "%.1f" (double x))))

(defn statusline
  "Compatibility shape for compact clients; formatting only, no estimation."
  [{:keys [last-pct projection resets-at now rate-phr] :as data}]
  (when data
    (cond-> {:current_pct (Math/round (double last-pct))
             :projected_pct (round-one (or (:proj projection) last-pct))
             :secs_left (max 0 (- resets-at now))
             :computed_at now
             :scope (:scope data)
             :observed_at (:observed-at data)
             :age_secs (:age-secs data)
             :burn_lookback_secs burn-lookback-secs
             :rate_interval_secs (:rate-interval-secs data)}
      (some? rate-phr) (assoc :local_rate_phr (round-one rate-phr))
      (some? (:p-cap projection)) (assoc :p_cap (:p-cap projection))
      (:band projection) (assoc :band (into {} (map (fn [[k v]] [k (Math/round (double v))])
                                                   (:band projection)))))))
