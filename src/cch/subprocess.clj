(ns cch.subprocess
  "Small synchronous subprocess boundary for short-lived CLI integrations.

  Output streams are drained concurrently on virtual threads. Unlike future-
  backed helpers, these joined threads do not keep one-shot cch JVMs alive for
  an executor keepalive period after the command has completed."
  (:import [java.io ByteArrayOutputStream File InputStream]
           [java.lang ProcessHandle]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent TimeUnit]))

(def ^:const default-max-output-bytes (* 4 1024 1024))

(def ^:private setsid-bin
  (let [f (File. "/usr/bin/setsid")]
    (when (.canExecute f) (.getPath f))))

(defn- capture-stream! [^InputStream stream destination error ^long max-bytes]
  (try
    (let [buf (byte-array 8192)
          baos (ByteArrayOutputStream.)]
      (loop [kept 0]
        (let [n (.read stream buf)]
          (when (pos? n)
            (let [room (- max-bytes kept)
                  take-n (min n (max 0 room))]
              (when (pos? take-n)
                (.write baos buf 0 take-n))
              (recur (+ kept take-n))))))
      (reset! destination (.toString baos StandardCharsets/UTF_8)))
    (catch Exception cause
      (reset! error cause))))

(defn- kill-process-group! [pgid]
  (when (and pgid (pos? pgid))
    (try
      (let [p (.start (ProcessBuilder. ^java.util.List ["kill" "-9" (str "-" pgid)]))]
        (.waitFor p 200 TimeUnit/MILLISECONDS))
      (catch Exception _ nil))))

(defn- kill-tree! [^Process process pgid]
  (doseq [^ProcessHandle child (iterator-seq (.iterator (.descendants process)))]
    (.destroyForcibly child))
  (kill-process-group! pgid)
  (.destroyForcibly process)
  (.waitFor process 500 TimeUnit/MILLISECONDS))

(defn- remaining-ms ^long [^long deadline-ns]
  (max 0 (quot (- deadline-ns (System/nanoTime)) 1000000)))

(defn- join-within! [^Thread t deadline-ns]
  (if deadline-ns
    (let [rem (remaining-ms deadline-ns)]
      (when (pos? rem)
        (.join t rem))
      (not (.isAlive t)))
    (do (.join t) true)))

(defn run
  "Run argv without a shell and return {:exit :out :err}.

  Stdin is closed immediately, so a command that unexpectedly prompts reads
  EOF instead of waiting forever. With :timeout-ms, the total deadline covers
  both process exit and stdout/stderr stream completion (including grandchildren
  that inherit pipes): on Linux, timed commands run in their own process group
  via setsid so reparented grandchildren are also killed on expiry; streams are
  closed, readers interrupted, and an ex-info of type :subprocess-timeout is
  thrown. Captured stdout/stderr are bounded by :max-output-bytes (default 4 MiB)."
  ([argv] (run argv nil))
  ([argv {:keys [timeout-ms env max-output-bytes]
          :or {max-output-bytes default-max-output-bytes}}]
   (let [use-pgid? (boolean (and timeout-ms setsid-bin))
         cmd (if use-pgid? (into [setsid-bin "--"] argv) (vec argv))
         builder (ProcessBuilder. ^java.util.List cmd)
         _ (when env (.putAll (.environment builder) env))
         deadline-ns (when timeout-ms
                       (+ (System/nanoTime) (* (long timeout-ms) 1000000)))
         process (.start builder)
         pgid (when use-pgid? (.pid process))
         out (atom "")
         err (atom "")
         stream-error (atom nil)
         _ (.close (.getOutputStream process))
         out-thread (Thread/startVirtualThread
                      ^Runnable
                      #(capture-stream! (.getInputStream process) out stream-error max-output-bytes))
         err-thread (Thread/startVirtualThread
                      ^Runnable
                      #(capture-stream! (.getErrorStream process) err stream-error max-output-bytes))
         exited? (if deadline-ns
                   (.waitFor process (remaining-ms deadline-ns) TimeUnit/MILLISECONDS)
                   (do (.waitFor process) true))
         streams-done? (and exited?
                            (join-within! out-thread deadline-ns)
                            (join-within! err-thread deadline-ns))]
     (when-not streams-done?
       (kill-tree! process pgid)
       (try (.close (.getInputStream process)) (catch Exception _ nil))
       (try (.close (.getErrorStream process)) (catch Exception _ nil))
       (.interrupt out-thread)
       (.interrupt err-thread)
       (.join out-thread 200)
       (.join err-thread 200)
       (throw (ex-info (str "Command timed out after " timeout-ms " ms: "
                            (first argv))
                       {:type :subprocess-timeout
                        :command (first argv)
                        :timeout-ms timeout-ms})))
     (when-let [cause @stream-error]
       (throw cause))
     {:exit (.exitValue process) :out @out :err @err})))
