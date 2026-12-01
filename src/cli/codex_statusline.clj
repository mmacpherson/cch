(ns cli.codex-statusline
  "Opt-in Codex footer installation using Codex's own atomic config editor."
  (:require [babashka.fs :as fs]
            [cch.control.codex :as codex]
            [cheshire.core :as json]
            [cli.codex-settings :as settings]
            [clojure.java.io :as io]))

(def selection {:server "cch-statusline" :tool "statusline"})
(def setting-paths ["features.tui_extensions_statusline"
                    "tui.status_line_provider" "mcp_servers.cch-statusline"])
(defn- share [] (str (System/getProperty "user.home") "/.local/share/cch"))
(defn- backup-path [] (str (share) "/codex-statusline-backup.json"))

(defn edits [script]
  [{:keyPath (first setting-paths) :value true :mergeStrategy "replace"}
   {:keyPath (second setting-paths) :value selection :mergeStrategy "replace"}
   {:keyPath (last setting-paths)
    :value {:command "python3" :args [script] :required false
            :enabled_tools ["statusline"] :startup_timeout_sec 10}
    :mergeStrategy "replace"}])

(defn- user-layer [response]
  (some #(when (= "user" (get-in % [:name :type])) %) (:layers response)))

(defn- previous-values [config]
  [(get-in config [:features :tui_extensions_statusline])
   (get-in config [:tui :status_line_provider])
   (get-in config [:mcp_servers :cch-statusline])])

(defn install! [client]
  (let [response (codex/rpc! client "config/read" {:includeLayers true})
        layer (user-layer response)
        dir (share)
        script (str dir "/codex-statusline.py")]
    (when-not (map? layer)
      (throw (ex-info "Codex omitted its user config layer; cannot safely save previous settings." {})))
    (fs/create-dirs dir)
    (when-not (fs/exists? (backup-path))
      (settings/write-config! (backup-path)
                              (json/generate-string (previous-values (:config layer)))))
    (doseq [name ["codex-statusline.py" "statusline-render.sh"]]
      (spit (str dir "/" name) (slurp (io/resource name))))
    (codex/rpc! client "config/batchWrite"
                (cond-> {:edits (edits script) :reloadUserConfig true}
                  (:version layer) (assoc :expectedVersion (:version layer))))
    {:provider selection :script script}))

(defn uninstall! [client]
  (when (fs/exists? (backup-path))
    (let [response (codex/rpc! client "config/read" {:includeLayers true})
          config (:config (user-layer response))
          saved (json/parse-string (slurp (backup-path)) true)]
      ;; Preserve a provider explicitly selected after this installation.
      (when (= selection (get-in config [:tui :status_line_provider]))
        (codex/rpc! client "config/batchWrite"
                    {:edits (mapv (fn [path value]
                                    {:keyPath path :value value :mergeStrategy "replace"})
                                  setting-paths saved)
                     :reloadUserConfig true})
        (fs/delete (backup-path))
        (fs/delete-if-exists (str (share) "/codex-statusline.py"))
        {:restored true}))))

(defn run [{:keys [uninstall]} _arguments]
  (let [client (codex/start-client!)]
    (try
      (if uninstall
        (println (if (:restored (uninstall! client))
                   "Restored the previous Codex status-line configuration."
                   "Preserved the current Codex footer configuration."))
        (do (install! client)
            (println "Installed and selected CCH's Codex status line.")
            (println "Reopen existing Codex TUIs to load the experimental footer.")))
      (finally (codex/close-client! client)))))
