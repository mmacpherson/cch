(ns cch.control.agy-registration-test
  (:require [babashka.fs :as fs]
            [cch.control.agy-registration :as registration]
            [cch.agents.agy :as adapter]
            [cch.doctor :as doctor]
            [cch.subprocess :as subprocess]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]])
  (:import [java.lang ProcessHandle]
           [java.net ServerSocket]
           [java.nio.file Files]
           [java.nio.file.attribute FileTime]))

(use-fixtures :each
  (fn [f]
    (let [dir (fs/create-temp-dir {:prefix "agy-registration-"})]
      (try
        (with-redefs [registration/directory (constantly (str dir "/handoff"))
                      registration/claims-directory (constantly (str dir "/claims"))]
          (registration/ensure-directory!)
          (f))
        (finally (fs/delete-tree dir))))))

(def credentials {:conversationId "test-session" :lsAddress "127.0.0.1:9999"
                  :csrfToken "private-test-token"})

(defn handoff! [payload]
  (let [path (fs/path (registration/directory) "test-session")]
    (spit (str path) (json/generate-string payload))
    (fs/set-posix-file-permissions path "rw-------")
    path))

(deftest standalone-helper-writes-a-private-atomic-handoff-without-network
  (let [result (subprocess/run
                 ["sh" (str (io/file (io/resource "cch-agy-register")))]
                 {:timeout-ms 2000
                  :env {"ANTIGRAVITY_CONVERSATION_ID" "test-session"
                        "ANTIGRAVITY_LS_ADDRESS" "127.0.0.1:9999"
                        "ANTIGRAVITY_CSRF_TOKEN" "private-test-token"
                        "CCH_AGY_REGISTER_DIR" (registration/directory)
                        "CCH_MCP_URL" "https://example.invalid/mcp"}})
        path (fs/path (registration/directory) "test-session")]
    (is (zero? (:exit result)) (:err result))
    (is (= "cch AGY credential handoff written\n" (:out result)))
    (is (= credentials (json/parse-string (slurp (str path)) true)))
    (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions path))))
    (is (= :ok (:status (registration/directory-status))))
    (is (= 1 (count (fs/list-dir (registration/directory)))))
    (is (not (.contains (str (:out result) (:err result)) "private-test-token")))))

(deftest accepted-handoff-is-bound-to-hook-session-pid-and-valid-metadata
  (let [path (handoff! credentials)
        calls (atom [])]
    (with-redefs [registration/listener-owned-by? (fn [pid port] (swap! calls conj [pid port]) true)
                  registration/metadata-valid? (fn [sid address token]
                                                 (swap! calls conj [sid address token]) true)]
      (is (= {:ls-address "127.0.0.1:9999" :csrf-token "private-test-token"}
             (registration/consume! "test-session" 123))))
    (is (= [[123 9999] ["test-session" "127.0.0.1:9999" "private-test-token"]] @calls))
    (is (not (fs/exists? path)))))

(deftest another-ls-with-readable-conversation-metadata-is-rejected
  (let [path (handoff! credentials)
        queried? (atom false)]
    (with-redefs [registration/listener-owned-by? (constantly false)
                  registration/metadata-valid? (fn [& _] (reset! queried? true) true)]
      (is (nil? (registration/consume! "test-session" 456))))
    (is (false? @queried?))
    (is (not (fs/exists? path)))))

(deftest bad-session-endpoint-or-token-is-deleted-without-being-queried
  (doseq [data [(assoc credentials :conversationId "another-session")
                (assoc credentials :lsAddress "example.invalid:9999")
                (assoc credentials :lsAddress "127.0.0.1:9999@evil.invalid")
                (assoc credentials :csrfToken "injected\nheader")]]
    (let [path (handoff! data)]
      (with-redefs [registration/listener-owned-by? (fn [& _] (throw (AssertionError. "must not query")))]
        (is (nil? (registration/consume! "test-session" 123))))
      (is (not (fs/exists? path)))))
  (is (nil? (registration/consume! "../escape" 123))))

(deftest metadata-failure-does-not-keep-the-credential-file
  (let [path (handoff! credentials)]
    (with-redefs [registration/listener-owned-by? (constantly true)
                  registration/metadata-valid? (constantly false)]
      (is (nil? (registration/consume! "test-session" 123))))
    (is (not (fs/exists? path)))))

(deftest unsafe-file-types-permissions-age-and-size-are-rejected
  (doseq [mutate! [#(spit (str %) "{invalid-json")
                   #(fs/set-posix-file-permissions % "rw-r--r--")
                   #(Files/setLastModifiedTime % (FileTime/fromMillis 0))
                   #(spit (str %) (apply str (repeat 9000 "x")))]]
    (let [path (handoff! credentials)]
      (mutate! path)
      (is (nil? (registration/consume! "test-session" 123)))
      (is (not (fs/exists? path)))))
  (let [target (fs/path (str (fs/parent (registration/directory))) "outside")
        path (fs/path (registration/directory) "test-session")]
    (spit (str target) "must survive")
    (fs/create-sym-link path target)
    (is (nil? (registration/consume! "test-session" 123)))
    (is (= "must survive" (slurp (str target))))
    (is (not (fs/sym-link? path)))))

(deftest cleanup-clears-leftovers-and-reports-directory-mode-without-following-links
  (let [outside (fs/path (str (fs/parent (registration/directory))) "outside")]
    (spit (str outside) "must survive")
    (handoff! credentials)
    (fs/create-sym-link (fs/path (registration/directory) "link") outside)
    (fs/create-dirs (fs/path (registration/directory) "nested"))
    (spit (str (fs/path (registration/directory) "nested" "pending")) "pending")
    (is (= {:status :ok :mode "rwx------" :removed 4} (registration/cleanup!)))
    (is (= "must survive" (slurp (str outside))))
    (is (empty? (fs/list-dir (registration/directory)))))
  (fs/set-posix-file-permissions (registration/directory) "rwxr-xr-x")
  (is (= :unsafe (:status (registration/cleanup!)))))

(deftest listener-validation-checks-the-actual-process-not-just-an-open-port
  (with-open [socket (ServerSocket. 0)]
    (is (registration/listener-owned-by? (.pid (ProcessHandle/current)) (.getLocalPort socket)))
    (is (not (registration/listener-owned-by? -1 (.getLocalPort socket))))))

(deftest agentapi-must-return-conversation-metadata-not-just-successful-exit
  (doseq [[response valid?] [[{:response {:conversationMetadata {:metadata {:rootConversationId "test-session"}}}} true]
                            [{:error "not-found"} false]
                            [{} false]]]
    (with-redefs [subprocess/run (fn [argv options]
                                  (is (= "test-session" (last argv)))
                                  (is (= "private-test-token" (get-in options [:env "ANTIGRAVITY_CSRF_TOKEN"])))
                                  {:exit 0 :out (json/generate-string response)})]
      (is (= valid? (boolean (registration/metadata-valid? "test-session" "127.0.0.1:9999" "private-test-token")))))))

(deftest hardlinks-and-a-symlinked-directory-cannot-expose-host-files
  (let [outside (fs/path (str (fs/parent (registration/directory))) "outside")
        path (fs/path (registration/directory) "test-session")]
    (spit (str outside) (json/generate-string credentials))
    (fs/set-posix-file-permissions outside "rw-------")
    (Files/createLink path outside)
    (is (nil? (registration/consume! "test-session" 123)))
    (is (fs/exists? outside))
    (fs/delete-tree (registration/directory))
    (let [elsewhere (fs/path (str (fs/parent (registration/directory))) "elsewhere")]
      (fs/create-dirs elsewhere)
      (spit (str (fs/path elsewhere "keep")) "must survive")
      (fs/create-sym-link (fs/path (registration/directory)) elsewhere)
      (is (= :unsafe (:status (registration/cleanup!))))
      (is (thrown? clojure.lang.ExceptionInfo (registration/ensure-directory!)))
      (is (= "must survive" (slurp (str (fs/path elsewhere "keep"))))))))

(deftest doctor-cleans-leftovers-and-reports-the-real-directory-mode
  (let [parent (str (fs/parent (registration/directory)))
        hooks (str parent "/hooks.json")
        settings (str parent "/settings.json")
        mcp (str parent "/mcp.json")
        command (str parent "/cch-agy-register")]
    (spit hooks (json/generate-string (adapter/dispatcher-hooks)))
    (spit settings (json/generate-string {:permissions {:allow (adapter/registration-permissions)}}))
    (spit mcp "{\"mcpServers\":{\"cch\":{\"serverUrl\":\"http://127.0.0.1:8888/mcp\"}}}")
    (spit command "#!/bin/sh\n")
    (fs/set-posix-file-permissions command "rwx------")
    (handoff! credentials)
    (with-redefs [adapter/hooks-config-path (constantly hooks)
                  adapter/settings-path (constantly settings)
                  adapter/mcp-config-path (constantly mcp)
                  adapter/registration-command-path (constantly command)]
      (let [report (doctor/detect-agy)]
        (is (:installed? report))
        (is (= {:status :ok :mode "rwx------" :removed 1}
               (get-in report [:extra :registration-directory])))
        (is (empty? (fs/list-dir (registration/directory)))))
      (fs/set-posix-file-permissions (registration/directory) "rwxr-xr-x")
      (let [report (doctor/detect-agy)]
        (is (false? (:installed? report)))
        (is (= {:status :unsafe :mode "rwxr-xr-x" :removed 0}
               (get-in report [:extra :registration-directory])))))))

(deftest claimed-file-is-outside-the-sandbox-writable-inbox-before-inspection
  (let [source (handoff! credentials)
        outside (fs/path (str (fs/parent (registration/directory))) "keep")]
    (spit (str outside) "must survive")
    (with-redefs [registration/listener-owned-by?
                  (fn [& _]
                    (is (not (fs/exists? source)))
                    (is (= 1 (count (fs/list-dir (registration/claims-directory)))))
                    ;; Replacing the original name cannot redirect the host's read.
                    (fs/create-sym-link source outside)
                    true)
                  registration/metadata-valid? (constantly true)]
      (is (= "private-test-token" (:csrf-token (registration/consume! "test-session" 123)))))
    (is (= "must survive" (slurp (str outside))))
    (is (empty? (fs/list-dir (registration/claims-directory))))
    (is (= 1 (:removed (registration/cleanup!))))))

(deftest private-claims-leftovers-are-cleaned-but-an-unsafe-claims-root-is-not-followed
  (let [claims (fs/path (registration/claims-directory))
        outside (fs/path (str (fs/parent claims)) "outside-dir")]
    (fs/create-dirs claims {:posix-file-permissions "rwx------"})
    (spit (str (fs/path claims "leftover")) "private")
    (is (= 1 (:removed (registration/cleanup!))))
    (fs/delete-tree claims)
    (fs/create-dirs outside)
    (spit (str (fs/path outside "keep")) "must survive")
    (fs/create-sym-link claims outside)
    (is (= :unsafe (:claims-status (registration/cleanup!))))
    (is (= "must survive" (slurp (str (fs/path outside "keep")))))))
