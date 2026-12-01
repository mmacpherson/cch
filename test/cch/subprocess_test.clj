(ns cch.subprocess-test
  (:require [cch.subprocess :as subprocess]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(deftest captures-stdout-stderr-and-exit-without-a-shell
  (let [result (subprocess/run
                 ["bash" "-c" "printf out; printf err >&2; exit 7"])]
    (is (= 7 (:exit result)))
    (is (= "out" (:out result)))
    (is (= "err" (:err result)))))

(deftest stdin-is-closed-so-a-prompting-command-sees-eof
  ;; `cat` with an open stdin pipe would block forever.
  (let [result (subprocess/run ["cat"] {:timeout-ms 5000})]
    (is (= 0 (:exit result)))
    (is (= "" (:out result)))))

(deftest a-command-that-overruns-its-timeout-is-killed
  (let [started (System/nanoTime)
        error (try
                (subprocess/run ["bash" "-c" "sleep 30"] {:timeout-ms 200})
                nil
                (catch clojure.lang.ExceptionInfo error error))
        elapsed-ms (/ (- (System/nanoTime) started) 1e6)]
    (is (= :subprocess-timeout (:type (ex-data error))))
    (is (< elapsed-ms 5000) "the wait is bounded by the timeout, not the child")))

(deftest inherited-pipe-grandchild-is-bounded-and-killed-after-parent-exits
  ;; Parent writes grandchild PID, pauses briefly so the grandchild and reader
  ;; threads are live, then exits while the grandchild keeps stdout open.
  ;; The total timeout must hold on all platforms; process-group cleanup of
  ;; reparented grandchildren is asserted where setsid is available.
  (let [pid-file (java.io.File/createTempFile "cch-subprocess-pid-" ".txt")
        started (System/nanoTime)]
    (try
      (let [script (str "sleep 30 & echo $! > " (.getPath pid-file) "; sleep 0.1")
            error (try
                    (subprocess/run ["bash" "-c" script] {:timeout-ms 300})
                    nil
                    (catch clojure.lang.ExceptionInfo error error))
            elapsed-ms (/ (- (System/nanoTime) started) 1e6)
            child-pid (some-> (slurp pid-file) str/trim parse-long)]
        (is (= :subprocess-timeout (:type (ex-data error))))
        (is (< elapsed-ms 1500)
            "reader joins must honor the total timeout even after parent exits")
        (is (some? child-pid))
        (when child-pid
          (Thread/sleep 50)
          (let [handle (.orElse (java.lang.ProcessHandle/of (long child-pid)) nil)]
            (try
              (when @#'subprocess/setsid-bin
                (is (not (and handle (.isAlive handle)))
                    "reparented grandchild must be killed on timeout when setsid is available"))
              (finally
                (when (and handle (.isAlive handle))
                  (.destroyForcibly handle)))))))
      (finally
        (.delete pid-file)))))

(deftest output-capture-is-bounded-by-max-output-bytes
  (let [result (subprocess/run
                 ["bash" "-c" "head -c 4096 /dev/zero | tr '\\0' 'a'"]
                 {:timeout-ms 5000 :max-output-bytes 128})]
    (is (= 0 (:exit result)))
    (is (= 128 (count (:out result))))))
