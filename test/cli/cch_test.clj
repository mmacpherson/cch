(ns cli.cch-test
  "The data-driven CLI dispatcher: parse options per the command's spec, route
  to its handler, and derive help/usage from the table."
  (:require [clojure.test :refer [deftest is testing]]
            [cli.cch :as cch]
            [cli.log-cmd :as log-cmd]
            [babashka.fs :as fs]
            [clojure.java.io :as io]
            [cch.doctor :as doctor])
  (:import [java.util.concurrent TimeUnit]))

(deftest dispatch-parses-options-and-routes-to-handler
  (testing "options are parsed via the spec (with coercion) and passed through"
    (let [captured (atom nil)]
      ;; :fn entries are vars, so with-redefs on the handler is seen by dispatch.
      (with-redefs [log-cmd/run (fn [options _args] (reset! captured options))]
        (cch/dispatch "log" "--limit" "5" "--hook" "command-guard")
        (is (= 5 (:limit @captured)) "--limit coerced to a long via :parse-fn")
        (is (= "command-guard" (:hook @captured)))))))

(deftest positional-args-reach-the-handler
  (let [captured (atom nil)]
    (with-redefs [doctor/run (fn [_opts arguments] (reset! captured arguments))]
      (cch/dispatch "doctor" "extra1" "extra2")
      (is (= ["extra1" "extra2"] @captured)))))

(deftest unknown-command-prints-usage
  (let [out (with-out-str (cch/dispatch "bogus"))]
    (is (re-find #"Usage: cch" out))
    (is (re-find #"install" out) "usage lists commands straight from the table")
    (is (re-find #"doctor" out))
    (is (re-find #"control" out))))

(deftest no-command-prints-usage
  (let [out (with-out-str (cch/dispatch))]
    (is (re-find #"cch — Common Craft Hall" out))
    (is (re-find #"Usage: cch" out))))

(deftest help-flag-prints-per-command-summary
  (let [out (with-out-str (cch/dispatch "doctor" "--help"))]
    (is (re-find #"doctor" out))
    (is (re-find #"--cwd" out) "the summary is generated from the command's opt spec")))


(deftest process-entrypoint-cleans-up-after-handler-failure
  (let [events (atom [])]
    (with-redefs [log-cmd/run (fn [& _]
                              (swap! events conj :handler)
                              (throw (ex-info "example handler failure" {})))
                  shutdown-agents #(swap! events conj :cleanup)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"example handler failure"
                           (cch/-main "log")))
      (is (= [:handler :cleanup] @events)))))

(deftest completed-process-handler-exits-without-executor-idle-delay
  ;; Use an actual child JVM: an in-process assertion cannot observe the
  ;; non-daemon executor threads which keep an otherwise finished CLI alive.
  ;; Time startup separately; only post-handler exit has the short deadline.
  (let [dir (fs/create-temp-dir {:prefix "cch-cli-exit-"})
        output (str (fs/path dir "child-output.txt"))
        marker "CCH-TEST-HANDLER-FINISHED"
        expression (pr-str
                     '(do
                        (require '[cli.cch :as cch]
                                 '[cli.log-cmd :as log]
                                 '[babashka.process :as process])
                        (with-redefs [log/run
                                      (fn [& _]
                                        (process/shell {:out :string} "true")
                                        (println "CCH-TEST-HANDLER-FINISHED")
                                        (flush))]
                          (cch/-main "log"))))
        ;; Namespace loading and the test handler must never use production DBs.
        properties (for [[key filename] [["cch.db.path" "events.db"]
                                         ["cch.control.db.path" "control.db"]
                                         ["cch.config.path" "config.yaml"]
                                         ["cch.control.pairing.path" "pairing.json"]
                                         ["cch.control.runner.status.path" "status.json"]]]
                     (str "-D" key "=" (fs/path dir filename)))
        command (vec (concat [(str (io/file (System/getProperty "java.home") "bin" "java"))]
                             properties
                             ["-cp" (System/getProperty "java.class.path")
                              "clojure.main" "-e" expression]))
        child (-> (ProcessBuilder. ^java.util.List command)
                  (.redirectErrorStream true)
                  (.redirectOutput (io/file output))
                  (.start))]
    (try
      (let [deadline (+ (System/nanoTime) (.toNanos TimeUnit/SECONDS 45))
            finished? (loop []
                        (cond
                          (.contains (slurp output) marker) true
                          (or (not (.isAlive child))
                              (> (System/nanoTime) deadline)) false
                          :else (do (Thread/sleep 25) (recur))))]
        (is finished? (str "child handler completed: " (slurp output)))
        (when finished?
          (is (.waitFor child 3 TimeUnit/SECONDS)
              "JVM exits within three seconds after its subprocess handler returns"))
        (when-not (.isAlive child)
          (is (zero? (.exitValue child)) (slurp output))))
      (finally
        (when (.isAlive child)
          (.destroyForcibly child)
          (.waitFor child 5 TimeUnit/SECONDS))
        (fs/delete-tree dir)))))
