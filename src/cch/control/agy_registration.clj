(ns cch.control.agy-registration
  "Host-side consumption of AGY's sandbox-written credential handoff."
  (:require [babashka.fs :as fs]
            [cch.control.contracts :as contracts]
            [cch.subprocess :as subprocess]
            [cheshire.core :as json]
            [clojure.string :as str])
  (:import [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption Path StandardOpenOption CopyOption StandardCopyOption
            SimpleFileVisitor FileVisitResult]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util UUID]))

(def ^:private nofollow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:const max-file-bytes 8192)
(def ^:const max-file-age-ms 60000)

(defn directory []
  (str (fs/absolutize
         (or (System/getProperty "cch.agy.registration.dir")
             (System/getenv "CCH_AGY_REGISTER_DIR")
             (str (System/getProperty "user.home") "/.local/state/cch/agy-register")))))

(defn claims-directory []
  (or (System/getProperty "cch.agy.registration.claims.dir")
      (str (System/getProperty "user.home") "/.local/share/cch/agy-register-claims")))

(defn- owned? [path]
  (= (System/getProperty "user.name") (.getName (Files/getOwner path nofollow))))

(defn- private-directory-status [directory]
  (let [path (fs/path directory)]
    (if-not (Files/exists path nofollow)
      {:status :absent}
      (try
        (let [mode (fs/posix->str (Files/getPosixFilePermissions path nofollow))]
          {:status (if (and (Files/isDirectory path nofollow) (owned? path)
                            (= "rwx------" mode)) :ok :unsafe)
           :mode mode})
        (catch Exception _ {:status :unsafe})))))

(defn directory-status [] (private-directory-status (directory)))

(defn- ensure-private-directory! [directory]
  (let [path (fs/path directory)]
    (when-not (Files/exists path nofollow)
      (fs/create-dirs path {:posix-file-permissions "rwx------"}))
    (when (or (not (Files/isDirectory path nofollow)) (not (owned? path)))
      (throw (ex-info "Unsafe AGY registration directory" {:type :unsafe-agy-directory})))
    (fs/set-posix-file-permissions path "rwx------")
    path))

(defn ensure-directory! [] (ensure-private-directory! (directory)))

(defn- cleanup-directory! [directory]
  (let [status (private-directory-status directory)
        removed (atom 0)]
    (when (= :ok (:status status))
      (with-open [entries (Files/newDirectoryStream (fs/path directory))]
        (doseq [entry entries]
          (Files/walkFileTree
            entry
            (proxy [SimpleFileVisitor] []
              (visitFile [file _attrs]
                (when (Files/deleteIfExists file) (swap! removed inc))
                FileVisitResult/CONTINUE)
              (postVisitDirectory [dir error]
                (when error (throw error))
                (when (Files/deleteIfExists dir) (swap! removed inc))
                FileVisitResult/CONTINUE))))))
    (assoc status :removed @removed)))

(defn cleanup!
  "Delete pending/claimed files without following links. Refuse unsafe roots."
  []
  (let [inbox (cleanup-directory! (directory))
        claims (cleanup-directory! (claims-directory))]
    (cond-> (assoc inbox :removed (+ (:removed inbox) (:removed claims)))
      (= :unsafe (:status claims)) (assoc :status :unsafe :claims-status :unsafe))))

(defn endpoint-port [address]
  (when (string? address)
    (when-let [[_ port] (re-matches #"(?:127\.0\.0\.1|localhost|\[::1\]):([0-9]{1,5})" address)]
      (let [port (parse-long port)] (when (<= 1 port 65535) port)))))

(defn listener-owned-by?
  "Require the loopback port to belong to the PID observed by the host hook."
  [pid port]
  (try
    (if (= "Linux" (System/getProperty "os.name"))
      (let [inodes (with-open [fds (Files/newDirectoryStream (fs/path (str "/proc/" pid "/fd")))]
                     (into #{} (keep #(try
                                        (second (re-matches #"socket:\[([0-9]+)\]"
                                                           (str (Files/readSymbolicLink %))))
                                        (catch Exception _ nil))) fds))]
        (boolean
          (some (fn [family]
                  (let [file (str "/proc/" pid "/net/" family)]
                    (when (fs/exists? file)
                      (some (fn [line]
                              (let [fields (str/split (str/trim line) #"\s+")]
                                (and (>= (count fields) 10)
                                     (= "0A" (nth fields 3))
                                     (contains? inodes (nth fields 9))
                                     (= port (Long/parseLong
                                               (second (str/split (nth fields 1) #":")) 16)))))
                            (rest (Files/readAllLines (fs/path file) StandardCharsets/UTF_8))))))
                ["tcp" "tcp6"])))
      (let [{:keys [exit out]} (subprocess/run
                                ["lsof" "-nP" "-a" "-p" (str pid)
                                 (str "-iTCP:" port) "-sTCP:LISTEN" "-Fp"]
                                {:timeout-ms 2000})]
        (and (zero? exit) (some #{(str "p" pid)} (str/split-lines out)))))
    (catch Exception _ false)))

(defn metadata-valid? [sid address token]
  (let [{:keys [exit out]} (subprocess/run
                           [(str (System/getProperty "user.home")
                                 "/.gemini/antigravity-cli/bin/agentapi")
                            "get-conversation-metadata" sid]
                           {:timeout-ms 3000
                            :env {"ANTIGRAVITY_LS_ADDRESS" address
                                  "ANTIGRAVITY_CSRF_TOKEN" token}})]
    ;; agentapi must successfully resolve the requested conversation, not just
    ;; open a TCP connection. The endpoint is already bound to the hook's PID.
    (and (zero? exit)
         (map? (get-in (json/parse-string out true)
                       [:response :conversationMetadata :metadata])))))

(defn- read-handoff [path]
  (let [attrs (Files/readAttributes path BasicFileAttributes nofollow)
        mode (fs/posix->str (Files/getPosixFilePermissions path nofollow))
        age (- (System/currentTimeMillis) (.toMillis (.lastModifiedTime attrs)))]
    (when (and (.isRegularFile attrs) (owned? path) (= mode "rw-------")
               (<= (.size attrs) max-file-bytes) (<= 0 age max-file-age-ms)
               (= 1 (Files/getAttribute path "unix:nlink" nofollow)))
      (with-open [channel (Files/newByteChannel
                           path (into-array OpenOption [StandardOpenOption/READ LinkOption/NOFOLLOW_LINKS]))]
        (let [buffer (ByteBuffer/allocate (inc max-file-bytes))]
          (loop []
            (when (and (.hasRemaining buffer) (pos? (.read channel buffer))) (recur)))
          (when (<= (.position buffer) max-file-bytes)
            (.flip buffer)
            (json/parse-string (str (.decode StandardCharsets/UTF_8 buffer)) true)))))))

(defn consume!
  "Atomically claim the hook's session filename outside the sandbox grant,
  then validate it. Never expose credentials/errors; delete after either result."
  [sid pid]
  (when (and (string? sid) (re-matches #"[A-Za-z0-9-]{1,128}" sid)
             (= :ok (:status (directory-status))))
    (let [source (.resolve ^Path (fs/path (directory)) ^String sid)
          claimed (atom nil)]
      (try
        (let [parent (ensure-private-directory! (claims-directory))
              path (.resolve parent (str (UUID/randomUUID)))]
          ;; A sandbox writer can replace an inbox entry with a FIFO or link.
          ;; Move first into an ungranted directory, then inspect/open it there.
          ;; Without an atomic move we reject rather than copy a racing source.
          (Files/move source path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
          (reset! claimed path)
          (let [{:keys [conversationId lsAddress csrfToken] :as handoff} (read-handoff path)
                port (endpoint-port lsAddress)]
            (when (and (contracts/valid-agy-handoff? handoff)
                       (= sid conversationId)
                       port
                       (listener-owned-by? pid port)
                       (metadata-valid? sid lsAddress csrfToken))
              {:ls-address lsAddress :csrf-token csrfToken})))
        (catch Exception _ nil)
        (finally
          (try (Files/deleteIfExists (or @claimed source)) (catch Exception _ nil)))))))
