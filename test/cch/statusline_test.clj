(ns cch.statusline-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(defn- render [agent payload forecast]
  (let [dir (fs/create-temp-dir {:prefix "cch-statusline-"})
        curl (fs/path dir "curl")
        captured (str (fs/path dir "captured.json"))
        forecast-path (str (fs/path dir "forecast.json"))]
    (try
      (spit (str curl)
            (str "#!/usr/bin/env bash\n"
                 "case \"$*\" in\n"
                 "  */context-snapshot*) cat > \"$CCH_TEST_CAPTURE\" ;;\n"
                 "  *) if [ -n \"$CCH_TEST_FORECAST\" ]; then cat \"$CCH_TEST_FORECAST\"; else exit 22; fi ;;\n"
                 "esac\n"))
      (.setExecutable (fs/file curl) true)
      (spit forecast-path (json/generate-string forecast))
      (let [result (process/shell
                     {:in (json/generate-string payload) :out :string :err :string
                      :extra-env {"PATH" (str dir ":" (System/getenv "PATH"))
                                  "CCH_TEST_CAPTURE" captured
                                  "CCH_TEST_FORECAST" (if forecast forecast-path "")}}
                     "bash" (if (= agent "agy")
                              "resources/agy-statusline-command.sh"
                              "bin/statusline-command.sh"))]
        {:line (-> (:out result) (str/replace #"\u001b\[[0-9;]*m" "") str/trim)
         :captured (json/parse-string (slurp captured) true)})
      (finally (fs/delete-tree dir)))))

(def ^:private reset-5h 2000000000)
(def ^:private reset-7d 2000100000)
(def ^:private limits
  {:five_hour {:used_percentage 10.0 :resets_at reset-5h}
   :seven_day {:used_percentage 31.0 :resets_at reset-7d}})
(def ^:private forecast
  {:five_hour {:projected_pct 20.0 :computed_at (- reset-5h 3600) :secs_left 3600}
   :seven_day {:projected_pct 45.0 :computed_at (- reset-7d 180000) :secs_left 180000
               :local_rate_phr 1.5}})
(def ^:private agy-payload
  {:model {:display_name "Example Model"} :context_window {:used_percentage 33}
   :quota {:gemini-5h {:remaining_fraction 0.9 :reset_time "2033-05-18T03:33:20Z"}
           :gemini-weekly {:remaining_fraction 0.69 :reset_time "2033-05-19T07:20:00Z"}}})

(deftest both-agents-render-the-same-used-quota-summary
  (let [claude (assoc (dissoc agy-payload :quota) :rate_limits limits)
        a (render "agy" agy-payload forecast)
        c (render "claude-code" claude forecast)]
    (is (= (:line c) (:line a)))
    (is (= "Example Model │ Ctx: 33% │ 1.5%/h │ 5h: 10% · ~20% · 1h0m │ 7d: 31% · ~45% · 2d2h"
           (:line a)))
    (is (= agy-payload (:captured a)) "capture retains remaining fractions and raw buckets")
    (is (= claude (:captured c)))))

(deftest agy-remains-usable-without-the-forecast-server
  (let [payload (-> agy-payload
                    (assoc :vcs {:branch "example" :dirty true})
                    (assoc-in [:quota :gemini-5h :remaining_fraction] 1.0))
        line (:line (render "agy" payload nil))]
    (is (str/includes? line "5h: 0%"))
    (is (str/includes? line "7d: 31%"))
    (is (str/ends-with? line "example*"))
    (is (not (str/includes? line "~")))
    (is (not (str/includes? line "Quota:")))))

(deftest stale-window-forecast-is-not-shown-after-a-reset
  (let [line (:line (render "agy" agy-payload
                            (assoc-in forecast [:five_hour :computed_at] 1)))]
    (is (str/includes? line "5h: 10%"))
    (is (not (str/includes? line "~20%")))
    (is (str/includes? line "~45%"))))

(deftest agy-uses-the-most-consumed-bucket-within-each-window
  (let [payload (assoc-in agy-payload [:quota :third-party-weekly]
                          {:remaining_fraction 0.4 :reset_time "2033-05-19T07:20:00Z"})]
    (is (str/includes? (:line (render "agy" payload forecast)) "7d: 60%"))))

(deftest agy-does-not-invent-a-quota-when-none-is-reported
  (let [payload (dissoc agy-payload :quota)
        line (:line (render "agy" payload nil))]
    (is (= "Example Model │ Ctx: 33%" line))))

(deftest cached-forecast-below-live-consumption-is-suppressed
  (let [line (:line (render "agy" agy-payload
                            (assoc-in forecast [:seven_day :projected_pct] 20.0)))]
    (is (str/includes? line "7d: 31% · 2d2h"))
    (is (not (str/includes? line "~20% · 2d2h")))))
