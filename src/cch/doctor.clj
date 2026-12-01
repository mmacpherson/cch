(ns cch.doctor
  "cch doctor — a one-glance report of whether each agent on this box is
  actually wired to federate.

  Motivated by the class of silent gap where an agent's hooks look installed
  but never fire: a codex whose hooks were never trusted, a server that isn't
  running, a code hook disabled in the DB. Any one of those makes an agent go
  quiet with no error — this command surfaces them in one line instead of an
  afternoon of spelunking.

  Detection is split into PURE predicates over already-read content (easily
  tested with fixtures) and thin I/O wrappers that read the real files. The
  `detect-agents` aggregate is the shared 'which agents are on this box'
  primitive that `cch install --all` reuses (claude-code-hooks-7t1)."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [cch.agents.agy :as agy]
            [cch.control.agy-registration :as agy-registration]
            [cch.config-db :as cdb]
            [cli.codex-settings :as cs]
            [cli.registry :as registry]
            [cli.settings :as settings]
            [clojure.string :as str]))

(defn- home [] (System/getProperty "user.home"))

(defn claude-mcp-config-path [] (str (home) "/.claude.json"))

(defn mcp-transport
  "Transport of a parsed named MCP entry. Never returns configuration values."
  [entry]
  (cond
    (not (map? entry)) :absent
    (or (string? (:url entry)) (string? (:serverUrl entry))) :http
    (string? (:command entry)) :stdio
    :else :unknown))

(defn stdio-mcp-process?
  "Recognize cch MCP subprocesses from executable/argv without shell parsing."
  [{:keys [command args]}]
  (let [args (vec args)
        cch? (or (re-find #"(?i)(?:^|[/\\])cch(?:\.exe)?$" (or command ""))
                 (some #(or (re-find #"(?:^|[/\\])cch\.jar$" %) (= "cli.cch" %)) args))]
    (boolean (or (some #{"cch.control.mcp"} args)
                 (and cch? (some #(= ["control" "mcp"] %) (partition 2 1 args)))))))

(defn stdio-mcp-children
  "Read process metadata, returning only matching PIDs, never command lines.
  Best effort: OS permissions may hide argv, especially for other users on
  macOS. An empty result does not prove that no stdio processes exist."
  []
  (try
    (with-open [processes (java.lang.ProcessHandle/allProcesses)]
      (vec (keep (fn [^java.lang.ProcessHandle p]
                   (try
                     (let [info (.info p)]
                       (when (stdio-mcp-process? {:command (.orElse (.command info) "")
                                                 :args (vec (.orElse (.arguments info) (make-array String 0)))})
                         {:pid (.pid p)}))
                     (catch Exception _ nil)))
                 (iterator-seq (.iterator processes)))))
    (catch Exception _ [])))

;; ---------------------------------------------------------------------------
;; Pure detectors — operate on already-parsed content, no I/O.
;; ---------------------------------------------------------------------------

(defn claude-dispatch-installed?
  "True if a parsed Claude settings map contains any cch dispatch entry
  (a hook whose URL points at the dispatcher's /dispatch/ path)."
  [settings]
  (boolean
    (some (fn [entries]
            (some (fn [entry]
                    (some #(some-> (:url %) (str/includes? "/dispatch/"))
                          (:hooks entry)))
                  entries))
          (vals (:hooks settings)))))

(defn codex-block-installed?
  "True if a codex config.toml string is wired to the cch dispatcher.

  Keys on the functional marker — a hook command that curls the dispatcher's
  /dispatch/ path tagged `X-CCH-Agent: codex` — rather than the sentinel
  comment, so it also recognizes installs written before the sentinel block
  format existed (same spirit as the claude detector, which matches the URL,
  not a tag)."
  [toml]
  (let [s (or toml "")]
    (boolean
      (or (seq (:events (cs/dispatcher-diagnostics s)))
          (and (str/includes? s "/dispatch/")
               (str/includes? s "X-CCH-Agent: codex"))))))

(defn agy-hooks-installed?
  "True when every required AGY event has a usable cch dispatcher handler."
  [hooks-json]
  (let [installed (get hooks-json agy/hook-key)]
    (and (map? installed)
         (not= false (get installed "enabled"))
         (every? (fn [event]
                   (let [entry (first (get installed event))
                         handler (if (#{"PreToolUse" "PostToolUse"} event)
                                   (when (= "*" (get entry "matcher"))
                                     (first (get entry "hooks")))
                                   entry)
                         command (get handler "command")]
                     (and (= "command" (get handler "type"))
                          (string? command)
                          (str/includes? command "X-CCH-Agent: agy")
                          (str/includes? command "X-CCH-Pid:")
                          (str/ends-with? command (str "/dispatch/" event)))))
                 ["SessionStart" "PreInvocation" "PreToolUse" "PostToolUse" "Stop"]))))

(defn codex-trusted-projects
  "Set of project paths marked `trust_level = \"trusted\"` in a codex
  config.toml string.

  This is a best-effort read of codex's project-trust model: codex gates hook
  execution on directory trust, so a project that isn't trusted runs without
  firing our dispatch hooks. Note codex versions have also used a per-hook
  content-hash TOFU stored in an internal state DB; we deliberately do NOT read
  that (its location is version-specific), so a :yes here means 'this dir is a
  trusted codex project', not a hard guarantee the hooks are trusted."
  [toml]
  (loop [lines (str/split-lines (or toml "")) cur nil acc #{}]
    (if-let [ln (first lines)]
      (let [t (str/trim ln)]
        (if-let [[_ path] (re-matches #"\[projects\.\"(.*)\"\]" t)]
          (recur (rest lines) path acc)
          (cond
            (re-matches #"\[.*\]" t)                       ; a different section
            (recur (rest lines) nil acc)
            (and cur (re-matches #"trust_level\s*=\s*\"trusted\"" t))
            (recur (rest lines) cur (conj acc cur))
            :else
            (recur (rest lines) cur acc))))
      acc)))

(defn path-covered-by?
  "True if `path` equals or descends from any path in `roots`. Used to ask
  whether a cwd falls under a trusted codex project."
  [roots path]
  (let [p (str path)]
    (boolean
      (some (fn [root]
              (let [r (str root)]
                (or (= p r) (str/starts-with? p (str r "/")))))
            roots))))

(defn enabled-code-hooks
  "Names of :code hooks enabled at global scope, given the global-scope DB
  rows. Pure over `rows` and the registry."
  [rows]
  (let [code? (into #{} (for [[n entry] (registry/list-hooks)
                              :when (= :code (registry/hook-type entry))]
                          n))]
    (into #{} (for [{:keys [hook-name enabled]} rows
                    :when (and enabled (code? hook-name))]
                hook-name))))

;; ---------------------------------------------------------------------------
;; I/O wrappers.
;; ---------------------------------------------------------------------------

(defn server-reachable?
  "Fast TCP connect probe against the dispatcher."
  [host port]
  (try
    (with-open [s (java.net.Socket.)]
      (.connect s (java.net.InetSocketAddress. ^String host (int port)) 400)
      true)
    (catch Exception _ false)))

(defn server-bind
  "Addresses the running dispatcher reports listening on, or nil when it is
  unreachable or predates the report."
  [host port]
  (try
    (let [conn (doto ^java.net.HttpURLConnection
                 (.openConnection (.toURL (java.net.URI/create
                                            (format "http://%s:%d/health" host port))))
                 (.setConnectTimeout 400)
                 (.setReadTimeout 1000))]
      (with-open [in (.getInputStream conn)]
        (not-empty (:bind (json/parse-string (slurp in) true)))))
    (catch Exception _ nil)))

(defn bind-note
  "One line about who can reach the dispatcher. Pure."
  [bind]
  (cond
    (empty? bind) nil
    (every? #{"127.0.0.1" "::1" "localhost"} bind) "loopback only"
    :else (str "⚠ reachable from the network (" (str/join ", " bind)
               "); unset --host/CCH_HOST to restrict to loopback")))

(defn- read-agy-hooks [path]
  (when (fs/exists? path)
    (try (json/parse-string (slurp path)) (catch Exception _ nil))))

(defn detect-claude []
  (let [path (settings/global-settings-path)]
    {:agent      "claude-code"
     :present?   (fs/exists? (str (home) "/.claude"))
     :installed? (claude-dispatch-installed? (settings/read-settings path))
     :config     path
     :mcp-transport (try (mcp-transport (get-in (settings/read-settings (claude-mcp-config-path))
                                               [:mcpServers :cch]))
                         (catch Exception _ :unknown))}))

(defn detect-codex [cwd]
  (let [path (cs/codex-config-path)
        toml (cs/read-config path)
        trusted (codex-trusted-projects toml)]
    {:agent      "codex"
     :present?   (fs/exists? (cs/codex-home))
     :installed? (codex-block-installed? toml)
     :config     path
     :mcp-transport (:transport (cs/control-mcp-info toml))
     :extra      {:status-line-provider? (fs/exists? (str (home) "/.local/share/cch/codex-statusline.py"))
                  :dispatcher (cs/dispatcher-diagnostics toml)
                  :trusted-projects (count trusted)
                  :cwd-trusted?     (path-covered-by? trusted cwd)}}))

(defn detect-agy []
  (let [path (agy/hooks-config-path)
        hooks? (agy-hooks-installed? (read-agy-hooks path))
        registration? (try (every? (set (get-in (settings/read-settings (agy/settings-path))
                                                          [:permissions :allow]))
                                   (agy/registration-permissions))
                           (catch Exception _ false))
        handoff (try (agy-registration/cleanup!)
                     (catch Exception _ {:status :unsafe}))
        transport (mcp-transport
                    (try (get-in (settings/read-settings (agy/mcp-config-path))
                                 [:mcpServers :cch])
                         (catch Exception _ nil)))]
    {:agent "agy"
     :present? (fs/exists? (str (home) "/.gemini"))
     :installed? (and hooks? registration? (= :ok (:status handoff)) (fs/executable? (agy/registration-command-path)) (contains? #{:http :stdio} transport))
     :config path
     :extra {:status-line? (and (fs/exists? (agy/script-path))
                                       (fs/exists? (str (fs/path (fs/parent (agy/script-path))
                                                               "statusline-render.sh"))))
             :hooks-complete? hooks? :registration-permission? registration?
             :registration-directory handoff
             :registration-command? (fs/executable? (agy/registration-command-path))
             :mcp-transport transport
             :agentapi? (fs/executable? (str (home) "/.gemini/antigravity-cli/bin/agentapi"))}}))

(defn detect-agents
  "Per-agent detection for this box. `cwd` scopes codex's directory-trust
  check. Shared by `cch doctor` and `cch install --all`."
  [cwd]
  [(detect-claude) (detect-codex cwd) (detect-agy)])

(defn box-status
  "Box-level facts shared by every agent: is the dispatcher up, and how many
  code hooks are enabled globally."
  []
  {:server {:host "127.0.0.1" :port 8888
            :reachable? (server-reachable? "127.0.0.1" 8888)
            :bind (server-bind "127.0.0.1" 8888)}
   :hooks  {:enabled (enabled-code-hooks (cdb/list-for-scope cdb/global-scope))}
   :mcp-stdio-children (stdio-mcp-children)})

;; ---------------------------------------------------------------------------
;; Report model + rendering.
;; ---------------------------------------------------------------------------

(defn hostname []
  (try (.getHostName (java.net.InetAddress/getLocalHost))
       (catch Exception _ "this box")))

(defn agent-note
  "Human-readable note for an agent row: the agent-specific caveat, most
  importantly codex's trust status."
  [{:keys [agent installed? present? extra]}]
  (cond
    (not present?)  "not on this box"
    (not installed?) "cch not wired — run `cch install`"
    (= agent "codex")
    (let [{:keys [trusted-projects cwd-trusted?]} extra]
      (cond
        cwd-trusted?
        (format "trust: this dir is a trusted codex project (%d total)" trusted-projects)
        (pos? (or trusted-projects 0))
        (format "trust: ⚠ this dir is NOT a trusted codex project (%d others are) — hooks may be skipped" trusted-projects)
        :else
        "trust: ⚠ no trusted codex projects — run codex interactively once here to trust"))
    (= agent "agy")
    (str "MCP: " (name (:mcp-transport extra :absent))
         "; idle wakeup: startup registration enabled")
    :else "—"))

(defn- dot [ok?] (if ok? "●" "○"))

(defn dispatcher-problems [agents]
  (mapcat (fn [{:keys [agent extra]}]
            (let [{:keys [duplicates orphan-markers events dispatcher-markers?]} (:dispatcher extra)]
              (cond-> []
                (and dispatcher-markers? (empty? events))
                (conj (str agent " dispatcher markers contain no dispatcher commands; repair stale markers before installing"))
                (seq duplicates) (conj (str agent " has duplicate dispatcher entries: "
                                            (str/join ", " (sort (keys duplicates)))))
                (seq orphan-markers) (conj (str agent " has orphaned or mismatched cch markers")))))
          agents))

(defn problems
  "Actionable problems worth a nonzero exit: wiring/dispatcher failures and
  leftover stdio children after the HTTP cutover. Codex trust is advisory (best-effort,
  version-dependent) so it warns but never fails the exit code."
  [box agents]
  (cond-> (vec (dispatcher-problems agents))
    (and (seq (:mcp-stdio-children box))
         (not-any? #(= :stdio (:mcp-transport %)) agents))
    (conj "lingering per-session cch control mcp children — reconnect agent MCP sessions to use HTTP")
    (not (get-in box [:server :reachable?]))
    (conj "dispatcher not reachable — code-hook dispatch will fail")
    :always
    (into (for [{:keys [agent present? installed?]} agents
                :when (and present? (not installed?))]
            (format "%s present but cch not wired" agent)))))

(defn render
  "Render the full doctor report as a string."
  [box agents]
  (let [{:keys [server hooks]} box
        probs (problems box agents)]
    (str/join
      "\n"
      (concat
        [(format "cch doctor — %s" (hostname))
         ""
         (format "  server   http://%s:%d   %s"
                 (:host server) (:port server)
                 (if (:reachable? server) "● reachable" "○ NOT reachable"))]
        (when-let [note (bind-note (:bind server))]
          [(format "  bind     %s" note)])
        [(format "  hooks    %d code hook(s) enabled globally"
                 (count (:enabled hooks)))
         ""
         (format "  %-13s %-10s %-8s %s" "agent" "cch wired" "MCP" "notes")
         (str "  " (apply str (repeat 60 "─")))]
        (for [{:keys [installed?] :as a} agents]
          (format "  %-13s %-10s %-8s %s"
                  (:agent a)
                  (str (dot installed?) " " (if installed? "yes" "no"))
                  (name (or (:mcp-transport a) :absent))
                  (agent-note a)))
        (when (seq (:mcp-stdio-children box))
          [(str "  ⚠ per-session cch control mcp children: "
                (str/join ", " (map :pid (:mcp-stdio-children box))))])
        [""
         "  legend: ● ok   ○ absent/not-wired   ⚠ needs attention"]
        (when (seq probs)
          (cons "" (cons "  problems:"
                         (for [p probs] (str "    ⚠ " p)))))))))

(defn run
  "cch doctor [--cwd DIR] — report per-agent federation wiring on this box.
  Exits nonzero if the dispatcher is down or an agent is installed-but-unwired.
  Options are parsed by the cli.cch dispatcher; this handler receives the map."
  [{:keys [cwd]} _arguments]
  (let [cwd    (or cwd (System/getProperty "user.dir"))
        box    (box-status)
        agents (detect-agents cwd)]
    (println (render box agents))
    (System/exit (if (seq (problems box agents)) 1 0))))
