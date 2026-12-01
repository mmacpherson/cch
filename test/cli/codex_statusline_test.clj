(ns cli.codex-statusline-test
  (:require [babashka.fs :as fs]
            [cch.control.codex :as codex]
            [cli.codex-statusline :as statusline]
            [clojure.test :refer [deftest is]]))

(deftest install-is-narrow-idempotent-and-restores-previous-settings
  (let [dir (str (fs/create-temp-dir {:prefix "codex-statusline-"}))
        calls (atom [])
        previous {:tui {:status_line_provider "default"} :features {}
                  :unrelated {:enabled true}}
        config (atom previous)]
    (try
      (with-redefs [cli.codex-statusline/share (constantly dir)
                    codex/rpc! (fn [_ method params]
                                 (swap! calls conj [method params])
                                 (case method
                                   "config/read" {:layers [{:name {:type "user"}
                                                            :config @config :version "test-version"}]}
                                   "config/batchWrite" {:status "ok"}))]
        (statusline/install! nil)
        (is (fs/exists? (str dir "/codex-statusline.py")))
        (is (fs/exists? (str dir "/statusline-render.sh")))
        (is (= "rw-------" (java.nio.file.attribute.PosixFilePermissions/toString
                            (java.nio.file.Files/getPosixFilePermissions
                              (fs/path dir "codex-statusline-backup.json")
                              (make-array java.nio.file.LinkOption 0)))))
        (let [[_ request] (last @calls)]
          (is (= statusline/setting-paths (mapv :keyPath (:edits request))))
          (is (= "test-version" (:expectedVersion request)))
          (is (= statusline/selection (get-in request [:edits 1 :value]))))
        (reset! config {:features {:tui_extensions_statusline true}
                        :tui {:status_line_provider statusline/selection}})
        (statusline/install! nil)
        (statusline/uninstall! nil)
        (is (= [nil "default" nil] (mapv :value (get-in (last @calls) [1 :edits]))))
        (is (not (fs/exists? (str dir "/codex-statusline-backup.json")))))
      (finally (fs/delete-tree dir)))))

(deftest uninstall-preserves-a-provider-selected-after-installation
  (let [dir (str (fs/create-temp-dir {:prefix "codex-footer-preserve-"}))
        writes (atom 0)]
    (try
      (spit (str dir "/codex-statusline-backup.json") "[null,null,null]")
      (with-redefs [cli.codex-statusline/share (constantly dir)
                    codex/rpc! (fn [_ method _]
                                 (if (= method "config/read")
                                   {:layers [{:name {:type "user"}
                                              :config {:tui {:status_line_provider
                                                              {:server "another" :tool "footer"}}}}]}
                                   (swap! writes inc)))]
        (is (nil? (statusline/uninstall! nil)))
        (is (zero? @writes))
        (is (fs/exists? (str dir "/codex-statusline-backup.json"))))
      (finally (fs/delete-tree dir)))))
