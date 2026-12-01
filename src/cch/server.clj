(ns cch.server
  "Long-lived HTTP dispatcher for cch hooks.

  Runs on localhost and exposes:

    POST /dispatch/<event> → fan out to every :code hook in the registry
                             that subscribes to <event>, matches the
                             tool_name (for tool events), and is enabled
                             in effective config. Reconcile their results
                             into a single protocol-shaped response.
    GET  /                 → server-rendered dashboard HTML (events + filters)
    GET  /health           → liveness + registered hooks (JSON)

  Dispatch goes to the same `composed` handler command mode uses
  (defined by defhook in cch.core). Logging/timing/error semantics are
  identical whether a hook is invoked via HTTP or directly.

  Dashboard is server-rendered via hiccup, styled with Pico.css +
  Google Fonts (Roboto / Roboto Condensed). No client JS — filter
  changes are plain GET form submits."
  (:require [babashka.fs :as fs]
            [nrepl.server :as nrepl]
            [cch.config :as config]
            [cch.agents.agy :as agy]
            [cch.control.agy :as agy-control]
            [cch.control.agy-registration :as agy-registration]
            [cch.config-db :as cdb]
            [cch.activity-trace :as activity-trace]
            [cch.control.core :as control]
            [cch.control.mcp-http :as mcp-http]
            [cch.control.store :as control-store]
            [cch.control.mcp-tokens :as mcp-tokens]
            [cch.db :as db]
            [cch.events :as events]
            [cch.forecast :as forecast]
            [cch.log :as log]
            [cch.overview :as overview]
            [cch.protocol :as proto]
            [cch.stats :as stats]
            [cch.spawn-health :as spawn-health]
            [cch.retention :as retention]
            [cch.summarizer-worker :as summarizer-worker]
            [cch.trace-page :as trace-page]
            [cch.usage :as usage]
            [cch.web :as web]
            [cheshire.core :as json]
            [cli.registry :as registry]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hiccup2.core :as hic]
            [org.httpkit.server :as httpkit]))

;; --- Hook registration ---

(defn- load-hook
  "Require a hook's namespace and return {:name :composed-var :description
  :events [{:event :matcher} ...]}. Returns nil if the namespace can't
  load. Only :type :code entries are loaded — prompt/agent run natively.

  We hold the *var* (not its current value) so nREPL redefs of the
  hook's `composed` show up on the next dispatch — call sites must
  deref via @composed-var to get the live fn."
  [hook-name {:keys [ns description] :as reg-entry}]
  (when (= :code (registry/hook-type reg-entry))
    (try
      (require (symbol ns))
      (let [composed-var (ns-resolve (symbol ns) 'composed)]
        (when composed-var
          {:name         hook-name
           :ns           ns
           :description  description
           :composed-var composed-var
           :events       (registry/hook-events reg-entry)}))
      (catch Exception e
        (binding [*out* *err*]
          (println (format "cch.server: failed to load hook '%s' (%s): %s"
                           hook-name ns (.getMessage e))))
        nil))))

(defn- build-registry
  "Load every :code hook in cli.registry that resolves. Returns name→entry map."
  []
  (into {} (keep (fn [[n h]] (some-> (load-hook n h) (as-> e [n e])))
                 (registry/list-hooks))))

(defn- build-event-index
  "From the loaded-hooks map, build {event-name → [{:name :composed-var :matcher} ...]}
  so a request for event E can find its candidate hooks in one lookup.
  Holds the var, not the value — the dispatcher deref's it per call so
  nREPL redefs are picked up live."
  [hooks]
  (reduce-kv
    (fn [idx name {:keys [composed-var events]}]
      (reduce (fn [i {:keys [event matcher]}]
                (update i event (fnil conj [])
                        {:name         name
                         :composed-var composed-var
                         :matcher      matcher}))
              idx events))
    {}
    hooks))

;; --- Dashboard (server-rendered HTML via hiccup) ---

(defn- git-out
  "Run a git subcommand in cwd; return trimmed stdout on exit 0, nil otherwise."
  [cwd & args]
  (try
    (let [result (apply shell/sh "git" "-C" (or cwd ".") args)]
      (when (zero? (:exit result))
        (str/trim (:out result))))
    (catch Exception _ nil)))

(defn- parse-origin-name
  "Pull a repo name out of a remote URL.
    git@github.com:user/repo.git → 'repo'
    https://github.com/user/repo  → 'repo'
  Strips a trailing .git. Returns nil if we can't find anything."
  [url]
  (when-not (str/blank? url)
    (let [stripped (-> url str/trim (str/replace #"\.git/?$" "") (str/replace #"/$" ""))
          last-seg (last (str/split stripped #"[/:]"))]
      (when-not (str/blank? last-seg) last-seg))))

(defonce ^:private git-meta-cache (atom {}))
(def ^:private git-meta-ttl-ms 30000)

(defn git-meta
  "Resolve {:root, :repo-name, :branch, :in-repo?} for a cwd. Caches
  for 30s so renders + streams don't re-shell-out per event, but
  branch switches become visible without restarting the server.

  :root       — worktree root path; falls back to cwd when git fails
                (cwd moved, deleted, or never was a repo)
  :repo-name  — origin-derived repo identity (last segment of the URL,
                sans .git). nil when the cwd has no remote.origin.url
                (bare checkouts, fresh inits, deleted dirs) — callers
                fall back to a path-based label.
  :branch     — HEAD's abbrev-ref (e.g. 'main', 'feat/x'); nil if
                detached or not in a repo
  :in-repo?   — true only if git rev-parse --show-toplevel succeeded;
                lets callers distinguish 'git repo with no origin' from
                'not in any repo at all'"
  [cwd]
  (let [now (System/currentTimeMillis)
        entry (get @git-meta-cache cwd)]
    (if (and entry (< (- now (:at entry)) git-meta-ttl-ms))
      (:meta entry)
      (let [toplevel (git-out cwd "rev-parse" "--show-toplevel")
            root     (or toplevel cwd)
            origin   (git-out cwd "config" "--get" "remote.origin.url")
            branch   (let [b (git-out cwd "rev-parse" "--abbrev-ref" "HEAD")]
                       (when (and b (not= "HEAD" b)) b))
            meta     {:root      root
                      :repo-name (parse-origin-name origin)
                      :branch    branch
                      :in-repo?  (some? toplevel)}]
        (swap! git-meta-cache assoc cwd {:at now :meta meta})
        meta))))

(defn- repo-label
  "Short human-readable label for a worktree root path. Usually the
  basename; for paths whose parent directory name contains \"worktrees\",
  includes the parent too so linked worktrees stay distinguishable from
  the main repo (for example, worktrees/feature-branch)."
  [path]
  (let [segs (remove str/blank? (str/split path #"/"))
        last-two (take-last 2 segs)
        [parent _] last-two]
    (cond
      (empty? segs) path
      (and parent (str/includes? parent "worktrees"))
      (str/join "/" last-two)
      :else
      (last segs))))

(defn- ephemeral-path?
  "Paths under /tmp or /var/folders are test-scratch / temp repos; keep them
  out of the dropdown. Users don't care about repos that no longer exist."
  [path]
  (or (= path "/tmp")
      (str/starts-with? path "/tmp/")
      (str/starts-with? path "/var/folders/")))

(defn- distinct-cwds
  "All distinct cwds from the events table. SQL DISTINCT via
  log/distinct-cwds — avoids pulling the full events table just to
  populate the Repo dropdown."
  []
  (log/distinct-cwds))

(defn- git-root-on-disk
  "Find cwd's nearest ancestor containing a .git file or directory.

  Repository discovery only needs the worktree root. Walking the filesystem
  is substantially cheaper than running three git subprocesses for every
  distinct historical cwd, especially when many cwds are nested within the
  same repository. Missing/deleted paths return nil."
  [cwd]
  (when-not (str/blank? cwd)
    (try
      (when (fs/exists? cwd)
        (loop [dir (fs/canonicalize cwd {:nofollow-links false})]
          (cond
            (fs/exists? (fs/path dir ".git"))
            (str dir)

            :else
            (when-let [parent (fs/parent dir)]
              (when (not= dir parent)
                (recur parent))))))
      (catch Exception _ nil))))

(defn- repo-dropdown-label
  "Dropdown label for a cwd: prefer origin-derived repo name. When this
  is a linked worktree (worktree basename differs from repo-name), suffix
  with ' · <worktree>' so linked copies stay distinguishable. Non-origin
  repos fall back to the path-based repo-label."
  [cwd]
  (let [{:keys [root repo-name]} (git-meta cwd)
        wt-name (last (remove str/blank? (str/split (or root "") #"/")))]
    (cond
      (not repo-name)             (repo-label root)
      (= repo-name wt-name)       repo-name
      :else                       (str repo-name " · " wt-name))))

(defn- distinct-repos
  "Distinct cwds from events → worktree roots → [value label] pairs.
  Value is the worktree root (used by the cwd-prefix filter). Drops
  ephemeral, deleted, and non-repository paths.

  Root discovery is filesystem-only and deduplicates nested cwds before
  git-meta resolves labels. A large event history may contain thousands of
  cwd values but only tens of worktrees, so this avoids thousands of cold
  git subprocesses."
  []
  (let [roots   (->> (distinct-cwds)
                     (remove ephemeral-path?)
                     (keep git-root-on-disk)
                     (into (sorted-set)))]
    (->> roots
         (pmap (fn [r] [r (repo-dropdown-label r)]))
         (doall))))

(def hook-metadata
  "Per-hook display metadata. :color is the badge background; :tooltip is
  the Pico [data-tooltip] text shown on hover so users can decode the
  color code without reading the code."
  {"event-log"     {:color   "#6c757d"
                    :tooltip "Universal observer — logs every event but never blocks"}
   "scope-lock"    {:color   "#d97706"
                    :tooltip "Worktree scope enforcement — prompts for edits outside allowed paths"}
   "protect-files" {:color   "#dc2626"
                    :tooltip "Hard-denies edits to secrets, keys, .env, .git and .ssh"}})

(declare encode-query)
(declare parse-query)

(defn- nav-bar
  "Primary nav at the top of every page. `active` is :overview, :events,
  :hooks, or :usage."
  [active & _]
  (web/nav-bar
    {:active active
     :tabs [[:overview "overview" "/"]
            [:events "events" "/events"]
            [:trace "trace" "/trace"]
            [:hooks "hooks" "/hooks"]
            [:usage "usage" "/usage"]]
     :status "dispatcher · :8888"}))

(defn- page-head
  "Shared <head> block."
  [options]
  (web/page-head options))

(defn- badge
  [hook-name & _]
  (let [{:keys [color tooltip]} (get hook-metadata hook-name)]
    [:span.hook-badge
     (cond-> {:style (str "border-color:" (or color "#495057")
                          ";color:" (or color "#495057") ";")}
       tooltip (assoc :title tooltip))
     hook-name]))

(defn- pretty-extra
  "Pretty-print extra column JSON; if parse fails, return as-is."
  [extra]
  (try
    (-> (json/parse-string extra true)
        (json/generate-string {:pretty true}))
    (catch Exception _ (or extra ""))))

(defn- dash [v]
  (if (or (nil? v) (and (string? v) (str/blank? v))) "—" v))


(defn- decision-dot [decision]
  (let [cls (case decision
              "allow" "dot-allow"
              "ask"   "dot-ask"
              "deny"  "dot-deny"
              "dot-observe")]
    [:span {:class (str "dot " cls)}]))

(defn- event-row
  "One event as a dense table row for the new events page."
  [{:keys [id timestamp session_id hook_name event_type tool_name
           file_path cwd decision reason elapsed_ms extra]}]
  (let [observation? (and (= hook_name "event-log") (nil? decision))
        short-ts     (when timestamp
                       (subs timestamp (min 11 (count timestamp))
                             (min 19 (count timestamp))))
        {:keys [root repo-name branch in-repo?]} (when cwd (git-meta cwd))
        repo-display (cond
                       (and repo-name branch) (str repo-name " · " branch)
                       repo-name              repo-name
                       (and in-repo? root)    (repo-label root)
                       cwd                    "(no repo)"
                       :else                  "—")
        file-basename (when-not (str/blank? file_path)
                        (last (remove str/blank? (str/split file_path #"/"))))
        extra-parsed  (try (json/parse-string extra true) (catch Exception _ nil))
        tool-input    (:tool_input extra-parsed)
        context       (cond
                        (not (str/blank? reason))    (apply str (take 80 reason))
                        file-basename                file-basename
                        (:command tool-input)        (apply str (take 80 (:command tool-input)))
                        (:file_path tool-input)      (let [fp (:file_path tool-input)]
                                                       (last (remove str/blank? (str/split fp #"/"))))
                        :else                        "")]
    (list
      [:tr {:class    (when observation? "observed")
            :data-on-click (str "$detail_" id " = !$detail_" id)
            :style   "cursor:pointer"}
       [:td.col-dot (decision-dot decision)]
       [:td.col-time short-ts]
       [:td.col-repo {:title cwd} repo-display]
       [:td.col-hook (badge hook_name :custom)]
       [:td.col-event event_type]
       [:td.col-tool (dash tool_name)]
       [:td.col-ctx {:title file_path} context]
       [:td.col-ms (when elapsed_ms
                    (let [ms (double elapsed_ms)]
                      (if (< ms 1.0) "<1" (str (Math/round ms)))))]]
      [:tr.detail-row {:data-show (str "$detail_" id)}
       [:td {:colspan 8}
        [:dl.row-detail
         [:dt "id"]         [:dd id]
         [:dt "timestamp"]  [:dd timestamp]
         [:dt "session"]    [:dd (if session_id
                                   [:a {:href (str "/trace?session=" session_id)}
                                    (str (subs session_id 0 (min 8 (count session_id))) "… trace")]
                                   "—")]
         [:dt "cwd"]        [:dd (dash cwd)]
         [:dt "file"]       [:dd (dash file-basename)]
         [:dt "decision"]   [:dd (dash decision)]
         [:dt "reason"]     [:dd (dash reason)]
         [:dt "elapsed"]    [:dd (if elapsed_ms
                                   (format "%.2f ms" (double elapsed_ms))
                                   "—")]
         [:div.payload-block
          [:div.payload-label "payload"]
          [:pre (pretty-extra extra)]]]]])))

(defn- events-for-hook
  "The events a specific hook registers for, per the registry.
  Handles both single-event (:event) and multi-event (:events) hooks.
  Returns nil for unknown hook names."
  [hook-name]
  (when-let [h (registry/get-hook hook-name)]
    (sort
      (if-let [evs (:events h)]
        (map :event evs)
        (when-let [e (:event h)] [e])))))

(defn- known-events
  "All Claude Code events cch is aware of (via the event-log observer's
  subscription set). Used when no specific hook is selected."
  []
  (events-for-hook "event-log"))

(defn- hook-scoped-events
  "The Event dropdown is narrowed by the currently-selected Hook. When
  no hook is selected, we show the full known-events set."
  [current-hook]
  (if (or (nil? current-hook) (str/blank? current-hook))
    (known-events)
    (or (events-for-hook current-hook) [])))

(defn- distinct-sessions
  "Return up to 30 most-recently-active session IDs as [[id label]...]
  pairs, optionally scoped to a cwd prefix. SQL does the GROUP BY +
  ORDER BY so we receive only ~30 rows rather than 2000. Label is
  'YYYY-MM-DDTHH:MM · <uuid-prefix>…'."
  [cwd-prefix]
  (->> (log/recent-sessions :limit 30
                            :cwd-prefix (when-not (str/blank? cwd-prefix)
                                          cwd-prefix))
       (map (fn [{:keys [session_id timestamp]}]
              [session_id
               (format "%s · %s…"
                       (apply str (take 16 (or timestamp "")))
                       (apply str (take 8 session_id)))]))))

(defn- filter-bar
  "New-style filter bar for the custom CSS events page."
  [q repos]
  (let [sel (fn [label nm current opts]
              (list
                [:label label]
                [:select {:name nm :onchange "this.form.submit()"}
                 (for [[v lbl] opts]
                   [:option (cond-> {:value v}
                              (= v current) (assoc :selected "selected"))
                    lbl])]))]
    [:form.filter-bar {:method "get" :action "/events"}
     (sel "repo"    "cwd-prefix" (:cwd-prefix q "")
          (cons ["" "all"] repos))
     (sel "hook"    "hook"       (:hook q "")
          (cons ["" "all"]
                (for [[n _] (sort-by first (registry/list-hooks))] [n n])))
     (sel "event"   "event"      (:event q "")
          (cons ["" "all"]
                (for [e (hook-scoped-events (:hook q))] [e e])))
     (sel "tool"    "tool"       (:tool q "")
          [["" "all"]])
     (sel "session" "session"    (:session q "")
          (cons ["" "all"] (distinct-sessions (:cwd-prefix q))))
     [:label "since"]
     [:input {:type "text" :name "since" :value (:since q "")
              :placeholder "2026-04-13" :class "search-box"
              :style "width:10em"}]
     [:input.search-box {:type "text" :name "q" :value (:q q "")
                         :placeholder "search reason / file / command…"}]]))

(defn- decision-chip-row
  "Filter chips for decision types with counts."
  [q decision-counts-map]
  (let [total  (reduce + 0 (vals decision-counts-map))
        active (:decision q)
        chip   (fn [label value cnt]
                 (let [params (if value
                                (assoc q :decision value)
                                (dissoc q :decision))
                       href   (str "/events" (encode-query params))]
                   [:a.chip {:href href
                             :class (when (= active value) "active")}
                    (when value (decision-dot value))
                    label
                    [:span.mono.muted (str " " cnt)]]))]
    [:div.chip-row
     (chip "all" nil total)
     (chip "allow"   "allow"   (get decision-counts-map "allow" 0))
     (chip "ask"     "ask"     (get decision-counts-map "ask" 0))
     (chip "deny"    "deny"    (get decision-counts-map "deny" 0))
     (chip "observe" "observe" (get decision-counts-map :observe 0))]))

(defonce ^:private repos-cache (atom {:at 0 :val []}))
(def ^:private repos-cache-ttl-ms 60000)

(defn- cached-repos []
  (let [now (System/currentTimeMillis)
        {:keys [at val]} @repos-cache]
    (if (< (- now at) repos-cache-ttl-ms)
      val
      (let [v (distinct-repos)]
        (reset! repos-cache {:at now :val v})
        v))))

(defn- events-page-html
  "Render the new /events page with dense table layout."
  [q]
  (let [filter-opts {:hook       (when-not (str/blank? (:hook q)) (:hook q))
                     :event      (when-not (str/blank? (:event q)) (:event q))
                     :session    (when-not (str/blank? (:session q)) (:session q))
                     :since      (when-not (str/blank? (:since q)) (:since q))
                     :cwd-prefix (when-not (str/blank? (:cwd-prefix q)) (:cwd-prefix q))}
        f-repos    (future (cached-repos))
        f-dc       (future (apply stats/decision-counts
                                  (mapcat identity (select-keys filter-opts
                                                                [:hook :event :session :since :cwd-prefix]))))
        events     (log/query-events
                     :limit      (or (some-> (:limit q) Long/parseLong) 50)
                     :hook       (:hook filter-opts)
                     :event      (:event filter-opts)
                     :session    (:session filter-opts)
                     :decision   (when-not (str/blank? (:decision q)) (:decision q))
                     :since      (:since filter-opts)
                     :cwd-prefix (:cwd-prefix filter-opts)
                     :q          (when-not (str/blank? (:q q)) (:q q)))
        dc         @f-dc
        repos      @f-repos]
    (str "<!doctype html>\n"
         (hic/html
           [:html {:lang "en"}
            (page-head {:title "events" :css-regime :custom})
            [:body
             [:div.page-wrap
              (nav-bar :events :custom)
              [:div.page-header
               [:h1 "Events"]
               [:div.page-actions
                [:a.btn {:href "/events" :data-on-load "@get('/events/stream')"} "⏸ live"]
                [:a.btn {:href (str "/events" (encode-query q))} "↻ refresh"]
                [:a.btn {:href "#"} "↓ export"]]]
              [:p.page-subtitle
               "centralized log of every Claude Code event cch is subscribed to."]
              (filter-bar q repos)
              (decision-chip-row q dc)
              [:table.dense-table
               [:thead
                [:tr
                 [:th.col-dot ""]
                 [:th.col-time "time"]
                 [:th.col-repo "repo · branch"]
                 [:th.col-hook "hook"]
                 [:th.col-event "event"]
                 [:th.col-tool "tool"]
                 [:th.col-ctx "context"]
                 [:th.col-ms "ms"]]]
               [:tbody.event-rows
                {:data-signals-ifmissing (str "{" (str/join "," (map #(str "detail_" (:id %) ":false") events)) "}")
                 :data-on-load "@get('/events/stream')"}
                (for [e events] (event-row e))]]]]]))))

(defn- encode-query
  "Build a `?k=v&...` query string from a keyword-keyed map, dropping
  blank values. URL-encodes values."
  [m]
  (let [pairs (for [[k v] m
                    :when (and v (not (str/blank? (str v))))]
                (str (name k) "="
                     (java.net.URLEncoder/encode (str v) "UTF-8")))]
    (if (seq pairs)
      (str "?" (str/join "&" pairs))
      "")))

;; --- Handlers ---

(defn- reconcile
  "Combine multiple hook results into one.

  Precedence (first match wins):
    1. :decision :deny
    2. :decision :ask
    3. :decision :allow with :updated-input (PreToolUse-only semantic)
    4. :hook-specific-output escape hatch (first wins)
    5. concatenated :context across all results (events that support
       additionalContext; the protocol renderer decides whether this
       shape emits anything for the event)
    6. nil"
  [results]
  (let [non-nil (remove nil? results)]
    (or (first (filter #(= :deny  (:decision %)) non-nil))
        (first (filter #(= :ask   (:decision %)) non-nil))
        (first (filter #(and (= :allow (:decision %)) (:updated-input %)) non-nil))
        (first (filter :hook-specific-output non-nil))
        (let [contexts (keep :context non-nil)]
          (when (seq contexts)
            {:context (str/join "\n\n" contexts)})))))

(defn- run-hook
  "Invoke a single hook's composed handler with the input, catching and
  logging exceptions. Returns the decision map (or nil).

  Deref's :composed-var per call so nREPL redefs of a hook's `composed`
  show up immediately on the next dispatch."
  [{:keys [name composed-var]} input event]
  (try
    (@composed-var (assoc input :cch/hook-name name))
    (catch Exception e
      (binding [*out* *err*]
        (println (format "cch.server: hook '%s' on event '%s' threw: %s"
                         name event (.getMessage e))))
      {:decision :deny :reason "cch hook failed; refusing operation"})))

(defn- applicable-hooks
  "Filter an event's candidate hooks down to those enabled in effective
  config and whose matcher matches the tool_name (if any)."
  [candidates tool-name effective-config]
  (filter (fn [{:keys [name matcher]}]
            (and (get-in effective-config [:hooks name :enabled?] false)
                 (registry/matcher-matches? matcher tool-name)))
          candidates))

(defn- handle-dispatch
  "POST /dispatch/<event> — fan out to matching enabled :code hooks,
  reconcile, serialize.

  The X-CCH-Agent header tags incoming events with their source CLI
  (defaults to 'claude-code'). The dispatcher threads :cch/agent into
  the hook input so the log middleware can attribute rows to the
  originating agent."
  [event-idx event req]
  (try
    (let [body-str  (slurp (:body req))
          parsed    (json/parse-string body-str true)
          agent     (or (get-in req [:headers "x-cch-agent"]) "claude-code")
          ;; AGY sends camelCase/protojson payloads; reshape to cch's canonical
          ;; keys so matcher + log middleware read tool/session/cwd correctly.
          parsed    (if (= agent "agy") (agy/normalize-event-payload event parsed) parsed)
          input     (assoc parsed :cch/agent agent)
          cwd       (:cwd input)
          effective (config/load-effective-config cwd)
          candidates (get event-idx event [])
          apps      (applicable-hooks candidates (:tool_name input) effective)
          results   (cond-> (mapv #(run-hook % input event) apps)
                      (= agent "agy") (conj (agy-control/hook! event input (:headers req))))
          reconciled (reconcile results)
          ;; AGY's hook stdout contract differs from Claude/Codex: an empty
          ;; PreToolUse response reads as a deny, so build its response shape
          ;; explicitly (allow by default) rather than via proto/->response.
          json-out  (if (= agent "agy")
                      (agy/->hook-response event reconciled)
                      (proto/->response event reconciled))]
      {:status  200
       :headers {"Content-Type" "application/json"}
       :body    (or json-out "{}")})
    (catch Exception e
      (binding [*out* *err*]
        (println (format "cch.server: /dispatch/%s error: %s" event (.getMessage e))))
      ;; Fail open: never hand the agent a body it can't parse or an error
      ;; that reads as a deny. An empty object is the neutral "no decision"
      ;; response every supported CLI (Claude/Codex/AGY) treats as allow, so a
      ;; dispatcher bug degrades to no-op logging rather than blocking tools.
      {:status  200
       :headers {"Content-Type" "application/json"}
       :body    (if (and (= event "PreToolUse")
                               (= "agy" (get-in req [:headers "x-cch-agent"])))
                      "{\"decision\":\"allow\"}"
                      "{}")})))

(defn- parse-query
  "Parse httpkit's :query-string into a keyword-keyed map. {} when blank."
  [qs]
  (if (str/blank? qs)
    {}
    (->> (str/split qs #"&")
         (keep (fn [pair]
                 (let [[k v] (str/split pair #"=" 2)]
                   (when (and k v)
                     [(keyword k)
                      (java.net.URLDecoder/decode v "UTF-8")]))))
         (into {}))))

(defn- handle-events-page
  "GET /events — new dense-table events page."
  [req]
  (let [q (parse-query (:query-string req))]
    {:status 200
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body (events-page-html q)}))

(defn- trace-html [body]
  (str "<!doctype html>\n"
       (hic/html
         [:html {:lang "en"}
          (page-head {:title "trace" :css-regime :custom})
          [:body [:div.page-wrap (nav-bar :trace :custom) body]]])))

(defn- session-messages
  "cch messages to or from one session; empty when the control store is
  unavailable, which must not break the trace."
  [route]
  (try (control-store/deliveries-for-route route 200)
       (catch Exception _ [])))

(defonce ^:private session-names
  ;; {:at ms :names {route {:name n}} :refreshing? bool}. Listing native
  ;; sessions asks each provider and can take seconds, so the trace page
  ;; reads this cache and refreshes it in the background.
  (atom {:at 0 :names {}}))

(def ^:private session-names-ttl-ms 60000)

(defn- refresh-session-names! []
  (future
    (try
      (let [names (into {} (map (fn [{:keys [id alias name]}]
                                  [id {:name (or alias name)}]))
                        (:sessions (control/list-local-sessions)))]
        (reset! session-names {:at (System/currentTimeMillis) :names names}))
      (catch Exception _
        (swap! session-names assoc :refreshing? false)))))

(defn- cached-session-names
  "Display names from the last refresh, starting a new refresh when stale.
  Never blocks; an empty map means mnemonics only."
  []
  (let [{:keys [at refreshing? names] :as snapshot} @session-names
        stale? (> (- (System/currentTimeMillis) at) session-names-ttl-ms)]
    ;; One snapshot for the check and the swap, so only one request wins.
    (when (and stale? (not refreshing?)
               (compare-and-set! session-names snapshot
                                 (assoc snapshot :refreshing? true)))
      (refresh-session-names!))
    names))

(defn- trace-names
  "Provider names and aliases from the cache, merged with stored model-written
  auto names and statuses: {route {:name :auto-name :status}}."
  []
  (merge-with merge
              (cached-session-names)
              (try (into {} (map (fn [[route {:keys [auto-name status]}]]
                                   [route {:auto-name auto-name :status status}]))
                         (control-store/session-summaries))
                   (catch Exception _ {}))))

(defn- handle-trace-page
  "GET /trace lists recent sessions; GET /trace?session=ID shows one
  session's turns, tool calls, replies, and cch messages."
  [req]
  (let [session-id (:session (parse-query (:query-string req)))
        zone (java.time.ZoneId/systemDefault)
        body (if (str/blank? session-id)
               (trace-page/index-body {:sessions (log/recent-session-summaries)
                                       :names (trace-names)
                                       :zone zone})
               (let [rows (log/session-trace-rows session-id)
                     {:keys [agent cwd]} (last rows)
                     agent (or agent "claude-code")]
                 (trace-page/page-body
                   {:agent agent
                    :session-id session-id
                    :cwd cwd
                    :turns (activity-trace/turns rows)
                    :messages (session-messages (trace-page/route-id agent session-id))
                    :names (trace-names)
                    :zone zone
                    :now-ms (System/currentTimeMillis)})))]
    {:status 200
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body (trace-html body)}))

(defn- handle-overview
  "GET / — overview landing page."
  [_req]
  (let [data (overview/build-data)]
    {:status 200
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body (str (hic/html
                  [:html
                   (page-head {:title "overview" :css-regime :custom})
                   [:body
                    (let [body (overview/page-body data)]
                      (into [(first body)] (cons (nav-bar :overview :custom) (rest body))))]]))}))

(defonce ^:private bind-hosts
  ;; Addresses the running dispatcher listens on, reported by /health.
  (atom []))

(defn- handle-health
  [hooks]
  {:status 200
   :headers {"Content-Type" "application/json"}
   :body (json/generate-string
           {:status "ok"
            :bind @bind-hosts
            :event-writer (log/writer-health)
            :spawn (spawn-health/health)
            :hooks (mapv (fn [[n h]] {:name n :ns (:ns h) :description (:description h)})
                         (sort-by first hooks))})})

;; --- Favicon ---

(def ^:private favicon-svg
  "Lucide 'fishing-hook' glyph, stroke fixed to the same emerald we use
  for enabled toggles so it reads on both light and dark tab bars."
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"24\" height=\"24\" "
       "viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"#059669\" stroke-width=\"2\" "
       "stroke-linecap=\"round\" stroke-linejoin=\"round\">"
       "<path d=\"m17.586 11.414-5.93 5.93a1 1 0 0 1-8-8l3.137-3.137a.707.707 0 0 1 1.207.5V10\"/>"
       "<path d=\"M20.414 8.586 22 7\"/>"
       "<circle cx=\"19\" cy=\"10\" r=\"2\"/>"
       "</svg>"))

(defn- handle-favicon [_req]
  {:status  200
   :headers {"Content-Type"  "image/svg+xml"
             "Cache-Control" "public, max-age=86400"}
   :body    favicon-svg})

;; --- Live event stream (Datastar + SSE) ---

(defn- event-fragment-frame
  "Format one event as a Datastar patch-elements SSE frame (v1 protocol).
  Selector is '.event-rows'; mode 'prepend' inserts the new row at the
  top of the tbody.

  SSE field values cannot contain raw newlines (\\n terminates a field
  per spec), so we substitute HTML numeric-entity &#10; for every
  newline in the rendered fragment."
  [event]
  (let [html (str/replace (str (hic/html (event-row event)))
                          "\n" "&#10;")]
    (str "event: datastar-patch-elements\n"
         "data: selector .event-rows\n"
         "data: mode prepend\n"
         "data: elements " html "\n"
         "\n")))

(def ^:private sse-heartbeat-ms
  "Interval between keep-alive comment frames so proxies / browsers
  don't close idle SSE connections."
  15000)

(defn- handle-event-stream
  "GET /events/stream — opens a long-lived SSE connection. Each new
  hook invocation (via events/publish! from wrap-logging) is sent as
  a Datastar merge-fragments frame that prepends a card to .event-list."
  [req]
  (let [unsub-ref (atom nil)
        heartbeat (atom nil)]
    (httpkit/as-channel
      req
      {:on-open
       (fn [ch]
         ;; First send establishes the response + SSE headers. No body
         ;; yet — some SSE clients (notably Datastar) don't like a
         ;; comment-only preamble before the first real event.
         (httpkit/send! ch
                        {:status  200
                         :headers {"Content-Type"      "text/event-stream"
                                   "Cache-Control"     "no-cache"
                                   "X-Accel-Buffering" "no"}}
                        false)
         ;; Subscribe: each published event becomes an SSE frame.
         (reset! unsub-ref
                 (events/subscribe!
                   (fn [event]
                     (try
                       (httpkit/send! ch (event-fragment-frame event) false)
                       (catch Exception _ nil)))))
         ;; Heartbeat: an SSE comment every 15s so middle boxes don't
         ;; reap us as idle. httpkit sends are no-op on closed channels.
         (reset! heartbeat
                 (future
                   (try
                     (loop []
                       (Thread/sleep sse-heartbeat-ms)
                       (when (httpkit/send! ch ": heartbeat\n\n" false)
                         (recur)))
                     (catch InterruptedException _ nil)))))
       :on-close
       (fn [_ _]
         (when-let [u @unsub-ref] (u))
         (when-let [hb @heartbeat] (future-cancel hb)))})))

;; --- Config CRUD (JSON API) ---

(defn- handle-config-list
  "GET /api/config — return all hook_config rows."
  [_req]
  {:status  200
   :headers {"Content-Type" "application/json"}
   :body    (json/generate-string (or (cdb/list-all) []))})

(defn- parse-body
  "Parse request body as JSON. Returns {} on blank/malformed."
  [req]
  (try
    (let [s (slurp (:body req))]
      (if (str/blank? s) {} (json/parse-string s true)))
    (catch Exception _ {})))

(defn- parse-form
  "Parse application/x-www-form-urlencoded body into a keyword-keyed map."
  [req]
  (let [s (slurp (:body req))]
    (if (str/blank? s)
      {}
      (->> (str/split s #"&")
           (keep (fn [pair]
                   (let [[k v] (str/split pair #"=" 2)]
                     (when (and k v)
                       [(keyword (java.net.URLDecoder/decode k "UTF-8"))
                        (java.net.URLDecoder/decode v "UTF-8")]))))
           (into {})))))

(defn- content-type [req]
  (or (get-in req [:headers "content-type"])
      (get-in req [:headers "Content-Type"])
      ""))

(defn- form? [req]
  (str/includes? (content-type req) "application/x-www-form-urlencoded"))

(defn- truthy-str? [s]
  (contains? #{"true" "on" "1" "yes"} (str/lower-case (str s))))

(defn- handle-config-upsert
  "POST /api/config — upsert a row. Accepts JSON or form body.
  Required: hook (or hook-name), scope, enabled.
  Optional: options (JSON object)."
  [req]
  (try
    (let [body      (if (form? req) (parse-form req) (parse-body req))
          hook-name (or (:hook-name body) (:hook body))
          scope     (:scope body)
          enabled   (if (form? req)
                      (truthy-str? (:enabled body))
                      (boolean (:enabled body)))
          options   (:options body)]
      (if (or (str/blank? (str hook-name)) (str/blank? (str scope)))
        {:status 400
         :headers {"Content-Type" "application/json"}
         :body (json/generate-string {:error "hook and scope are required"})}
        (do
          (cdb/upsert! {:hook-name hook-name
                        :scope     scope
                        :enabled   enabled
                        :options   options})
          {:status  200
           :headers {"Content-Type" "application/json"}
           :body    (json/generate-string {:ok true
                                           :hook hook-name
                                           :scope scope
                                           :enabled enabled})})))
    (catch Exception e
      {:status  500
       :headers {"Content-Type" "application/json"}
       :body    (json/generate-string {:error (.getMessage e)})})))

(defn- coerce-current-tokens
  "Claude Code's statusLine schema for context_window.current_usage has
  shifted from a single number (older builds) to an object with a
  per-source breakdown ({input_tokens, output_tokens, cache_*}). Be
  lenient: number passes through, map sums its numeric values, anything
  else collapses to nil (the JSON blob preserves the full original)."
  [v]
  (cond
    (number? v) v
    (map? v)    (reduce + 0 (filter number? (vals v)))
    :else       nil))

(defn- handle-context-snapshot
  "POST /context-snapshot — store a context window snapshot from the status line.
  Accepts the full statusLine JSON payload; extracts indexed columns and
  stores the entire payload as a JSON blob. X-CCH-Agent header (defaults
  to 'claude-code') tags the row so per-agent /usage views can filter."
  [req]
  (try
    (let [raw-body (slurp (:body req))
          parsed   (json/parse-string raw-body true)
          agent    (or (get-in req [:headers "x-cch-agent"]) "claude-code")
          body     (if (= agent "agy")
                     (agy/normalize-status-payload parsed)
                     parsed)
          body-str (if (= body parsed)
                     raw-body
                     (json/generate-string body))
          ctx      (:context_window body)
          capture? (or (not= agent "agy")
                       (agy/should-capture? body))]
      (when capture?
        (log/log-context-snapshot!
          {:session-id     (:session_id body)
           :used-pct       (:used_percentage ctx)
           :current-tokens (coerce-current-tokens (:current_usage ctx))
           :window-size    (:context_window_size ctx)
           :model-id       (get-in body [:model :id])
           :payload        body-str
           :agent          agent})
        (forecast/signal-new-data!))
      {:status 204
       :headers {"X-CCH-Captured" (str capture?)}
       :body ""})
    (catch Exception e
      {:status 500
       :headers {"Content-Type" "application/json"}
       :body (json/generate-string {:error (.getMessage e)})})))

(defn- parse-window
  "?window=5h|5hour|five-hour → :five-hour. ?window=7d|7day|seven-day → :seven-day.
   Anything else (or missing) → :seven-day."
  [q]
  (case (some-> (:window q) str/lower-case)
    ("5h" "5hour" "5-hour" "five-hour" "fivehour") :five-hour
    :seven-day))

(defn- parse-agent
  "?agent=codex|agy|antigravity|claude|claude-code → canonical agent string. Default 'claude-code'.
   Unrecognized values fall back to 'claude-code' rather than 404ing the page."
  [q]
  (case (some-> (:agent q) str/lower-case)
    ("codex")                       "codex"
    ("agy" "antigravity")           "agy"
    ("claude" "claude-code" "cc")   "claude-code"
    "claude-code"))

(defn- usage-html
  "Render the /usage page (server-side, hiccup → string).
   `agent` selects the runner-local data source. The visual tree is shared
   with the hosted fleet page through cch.usage/page-view."
  [window-key agent]
  (let [data     (usage/build-data agent window-key)
        subtitle (case window-key
                   :five-hour "5-hour rate-limit window — forecast to reset, with 50% and 90% ranges"
                   "7-day rate-limit window — forecast to reset, with 50% and 90% ranges")
        href     (usage/usage-href "/usage" {:window window-key :agent agent})]
    (str (hic/html
           [:html {:lang "en"}
            (page-head {:title "usage" :css-regime :custom})
            [:body
             [:div.page-wrap
              (nav-bar :usage :custom)
              [:div.page-header
               [:div
                [:h1 "usage"]
                [:p.subtitle subtitle]]
               [:div.header-actions
                [:a.btn {:href href} "↻ refresh"]]]
              (usage/page-view data {:base "/usage"
                                     :window window-key
                                     :agent agent})]]]))))

(defn- handle-usage
  "GET /usage[?window=5h|7d][&agent=claude-code|codex|agy] — server-rendered
  rate-limit window plot."
  [req]
  (let [q          (parse-query (:query-string req))
        window-key (parse-window q)
        agent      (parse-agent q)]
    {:status  200
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body    (usage-html window-key agent)}))

(defn- handle-usage-json
  "GET /usage.json[?window=5h|7d][&agent=claude-code|codex|agy] — the data
  behind the /usage page, for clients that draw it themselves."
  [req]
  (try
    (let [q          (parse-query (:query-string req))
          window-key (parse-window q)
          agent      (parse-agent q)]
      {:status  200
       :headers {"Content-Type" "application/json"}
       :body    (json/generate-string
                  (usage/json-view (usage/build-data agent window-key) agent window-key))})
    (catch Exception e
      (binding [*out* *err*]
        (println (format "cch.server: /usage.json error: %s" (.getMessage e))))
      {:status  500
       :headers {"Content-Type" "application/json"}
       :body    (json/generate-string {:error "Usage data unavailable"})})))

(defn- handle-forecast
  "GET /forecast[?agent=claude-code|codex|agy] — current pct, projected demand at
  reset (median, 90% band, P(cap)), and time-to-reset for the 5h and 7d
  windows. The Claude statusLine and the tmux Codex glyph consume this."
  [req]
  (try
    (let [agent (:agent (parse-query (:query-string req)))]
      (if (and agent (not (#{"claude-code" "codex" "agy"} agent)))
        {:status 400
         :headers {"Content-Type" "application/json"}
         :body (json/generate-string {:error "agent must be claude-code, codex or agy"})}
        {:status  200
         :headers {"Content-Type" "application/json"}
         :body    (json/generate-string (if (and agent (not= agent "claude-code"))
                                          (forecast/agent-stats agent)
                                          (forecast/statusline-stats)))}))
    (catch Exception e
      {:status  500
       :headers {"Content-Type" "application/json"}
       :body    (json/generate-string {:error (.getMessage e)})})))

(defn- handle-config-delete
  "DELETE /api/config?hook=X&scope=Y — remove a row."
  [req]
  (let [q (parse-query (:query-string req))
        hook-name (or (:hook q) (:hook-name q))
        scope     (:scope q)]
    (if (or (str/blank? (str hook-name)) (str/blank? (str scope)))
      {:status  400
       :headers {"Content-Type" "application/json"}
       :body    (json/generate-string {:error "hook and scope query params required"})}
      (do
        (cdb/delete! hook-name scope)
        {:status  200
         :headers {"Content-Type" "application/json"}
         :body    (json/generate-string {:ok true})}))))

;; --- Hook matrix page ---

(defn- effective-entry
  "Resolve the effective hook-config entry for one (hook, scope) pair.
  For global scope, reads directly from DB + defaults (no YAML). For repo
  scopes, runs the full load-effective-config to include YAML-authoritative
  precedence."
  [hook-name scope]
  (if (= scope cdb/global-scope)
    ;; Global: DB global row if present, else default
    (let [row (cdb/get-row hook-name cdb/global-scope)]
      (if row
        {:enabled? (:enabled row)
         :options  (:options row)
         :source   :db-global}
        {:enabled? true :options nil :source :default}))
    (let [repo-root (subs scope 5) ; strip "repo:"
          cfg (config/load-effective-config repo-root)]
      (get-in cfg [:hooks hook-name]
              {:enabled? true :options nil :source :default}))))

(defn- repo-yaml-present?
  "True if the repo at scope 'repo:/path' has a .cch-config.yaml."
  [scope]
  (when (str/starts-with? scope "repo:")
    (let [repo-root (subs scope 5)
          cfg (config/load-effective-config repo-root)]
      (some? (:yaml-path cfg)))))

(defn- all-scopes
  "Scopes to show as matrix columns: 'global' plus every repo cch has
  seen in events. Returns a seq of {:scope :label :yaml?}."
  []
  (let [repos (distinct-repos)]
    (cons {:scope cdb/global-scope :label "global" :yaml? false}
          (for [[path label] repos
                :let [scope (cdb/repo-scope path)]]
            {:scope scope :label label :yaml? (repo-yaml-present? scope)}))))

(def ^:private type-badge-colors
  {:code   "#6c757d"
   :prompt "#7c3aed"
   :agent  "#059669"})

(defn- type-badge [t]
  [:span.hook-badge
   {:style (str "border-color:" (get type-badge-colors t "#495057"))}
   (name t)])

(defn- toggle-form
  "Render the enable/disable toggle form cell for (hook, scope)."
  [hook-name scope current-enabled? source yaml-managed?]
  (if yaml-managed?
    [:button.toggle.yaml {:disabled true
                          :title "managed by .cch-config.yaml"}
     (if current-enabled? "yaml" "yaml")]
    [:form {:method "post" :action "/hooks/toggle" :class "toggle-form"}
     [:input {:type "hidden" :name "hook"    :value hook-name}]
     [:input {:type "hidden" :name "scope"   :value scope}]
     [:input {:type "hidden" :name "enabled" :value (if current-enabled? "false" "true")}]
     [:button.toggle {:type "submit"
                      :class (if current-enabled? "on" "off")
                      :data-source (name source)
                      :title (str "source: " (name source)
                                  " — click to "
                                  (if current-enabled? "disable" "enable"))}
      (if current-enabled? "on" "off")]]))

(defn- matrix-cell
  "Render one (scope, hook) cell."
  [scope yaml? {:keys [name entry]}]
  (let [t (registry/hook-type entry)]
    [:td
     (if (= :code t)
       (let [{:keys [enabled? source]} (effective-entry name scope)]
         (toggle-form name scope enabled? source yaml?))
       [:span {:style "color: var(--fg-muted); font-size: var(--font-xs); font-style: italic;"} "native"])]))

(defn- matrix-row
  "One row per scope. First cell is the scope label; remaining cells are
  one per hook."
  [{:keys [scope label yaml?]} entries]
  [:tr {:class (when (= scope cdb/global-scope) "scope-global")}
   [:td.scope-name
    label
    (when yaml? [:span.yaml-badge " · yaml"])]
   (for [entry entries]
     (matrix-cell scope yaml? entry))])

(defn- hooks-matrix-html
  [_q]
  (let [scopes      (all-scopes)
        entries     (for [[n e] (registry/list-hooks)] {:name n :entry e})
        fire-counts (stats/hook-fire-counts)]
    (str (hic/html
           [:html {:lang "en"}
            (page-head {:title "hooks" :css-regime :custom})
            [:body
             [:div.page-wrap
              (nav-bar :hooks :custom)
              [:div.page-header
               [:div
                [:h1 "hooks"]
                [:p.subtitle
                 "enable or disable each hook per scope — "
                 "yaml-managed cells are read-only"]]
               [:div.header-actions
                [:a.btn {:href "/hooks"} "↻ refresh"]]]
              [:div.surface {:style "overflow-x: auto;"}
               [:table.matrix
                [:thead
                 [:tr
                  [:th "scope"]
                  (for [{:keys [name entry]} entries]
                    [:th {:title (:description entry)}
                     [:div.hook-head
                      [:div.hook-name name]
                      [:div.hook-type (type-badge (registry/hook-type entry))]
                      [:div.fire-count (get fire-counts name 0)]]])]]
                [:tbody
                 (for [scope scopes]
                   (matrix-row scope entries))]]]
              [:p {:style "margin-top: 0.8em; font-size: var(--font-xs); color: var(--fg-muted);"}
               (format "%d hook(s) · %d scope(s)" (count entries) (count scopes))]]]]))))

(defn- handle-hooks-page [req]
  (let [q (parse-query (:query-string req))]
    {:status  200
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body    (hooks-matrix-html q)}))

(defn- handle-hooks-toggle
  "POST /hooks/toggle — form endpoint. Upserts the row then redirects to /hooks."
  [req]
  (let [form (parse-form req)
        hook-name (:hook form)
        scope     (:scope form)
        enabled   (truthy-str? (:enabled form))]
    (when (and (not (str/blank? (str hook-name)))
               (not (str/blank? (str scope))))
      (cdb/upsert! {:hook-name hook-name :scope scope :enabled enabled}))
    {:status  303
     :headers {"Location" "/hooks"}
     :body    ""}))

(def ^:private debug-html
  "Bare-minimum HTML: no external CSS, no Pico, no Google Fonts, no JS,
  no meta-refresh, no form handlers. If this is interactive in the
  user's browser but / is not, the dashboard's CSS/HTML is the culprit.
  If neither is interactive, something in the browser environment is."
  "<!doctype html>
<html><head><meta charset=\"utf-8\"><title>cch debug</title></head>
<body style=\"font-family:sans-serif;padding:2em;max-width:40em\">
<h1>cch interactivity test</h1>
<p>This page has zero external assets, zero JS, zero custom CSS. If clicks/hovers don't work <em>here</em>, the issue is in your browser environment, not the dashboard CSS.</p>

<h2>1. Native &lt;details&gt;</h2>
<details><summary>Click to expand</summary><p>If you're reading this, clicking worked.</p></details>

<h2>2. Link hover</h2>
<p><a href=\"#\" title=\"If you can see this tooltip on hover, hovers work\">Hover me</a> (native tooltip via title attr)</p>

<h2>3. Form (no JS)</h2>
<form method=\"get\" action=\"/debug\">
<label>Type something: <input type=\"text\" name=\"q\" value=\"\"></label>
<button type=\"submit\">Submit</button>
</form>

<h2>4. Select</h2>
<form method=\"get\" action=\"/debug\">
<label>Pick: <select name=\"x\" onchange=\"this.form.submit()\">
<option value=\"\">–</option>
<option value=\"a\">A</option>
<option value=\"b\">B</option>
</select></label>
</form>

<hr>
<p><a href=\"/\">&larr; back to dashboard</a></p>
</body></html>")

(def ^:private mime-types
  {".css"   "text/css; charset=utf-8"
   ".js"    "application/javascript; charset=utf-8"
   ".svg"   "image/svg+xml"
   ".woff2" "font/woff2"
   ".png"   "image/png"
   ".json"  "application/json"})

(defn- serve-static
  "Serve a file from resources/public/ if it exists on the classpath."
  [uri]
  (when (and (not (str/includes? uri ".."))
             (str/starts-with? uri "/"))
    (let [path (str "public" uri)
          ext  (re-find #"\.[^.]+$" uri)]
      (when-let [res (io/resource path)]
        {:status  200
         :headers {"Content-Type"  (get mime-types ext "application/octet-stream")
                   "Cache-Control" "public, max-age=3600"}
         :body    (io/input-stream res)}))))

(defn- admin-request-allowed?
  "Reject browser mutations from other origins. Headerless CLI requests remain
  supported; a supplied Host must name this local listener, never an arbitrary
  DNS name (including one rebound to loopback)."
  [req]
  (let [headers (:headers req)
        authority (get headers "host")
        origin (get headers "origin")
        site (get headers "sec-fetch-site")
        local-authority? (fn [value]
                           (and (string? value)
                                (boolean (re-matches
                                           #"(?i)(?:localhost|127\.0\.0\.1|\[::1\])(?::[0-9]{1,5})?"
                                           value))))]
    (and (or (nil? authority) (local-authority? authority))
         (or (nil? site) (contains? #{"same-origin" "none"} site))
         (or (nil? origin)
             (and (local-authority? authority)
                  (= origin (str (name (or (:scheme req) :http)) "://" authority)))))))

(defn- route
  "Top-level request router. Reads path + method; dispatches."
  [hooks event-idx req]
  (let [{:keys [request-method uri]} req
        [_ dispatch-event] (re-matches #"/dispatch/(.+)" uri)]
    (cond
      (and (or (and (= request-method :post) (= uri "/hooks/toggle"))
               (and (contains? #{:post :delete} request-method) (= uri "/api/config")))
           (not (admin-request-allowed? req)))
      {:status 403 :headers {"Content-Type" "text/plain"}
       :body "Administrative request origin is invalid"}

      (and (= request-method :post) (= uri "/control/agy/inbox"))
      (if (= "agy" (mcp-http/resolve-caller (mcp-http/load-tokens) req))
        (try
          {:status 200 :headers {"Content-Type" "application/json"}
           :body (json/generate-string
                   (agy-control/deliver! (json/parse-string (slurp (:body req)) true)))}
          (catch Exception e
            ;; deliver! raises typed, credential-free reasons (inactive
            ;; session, agentapi failure, full inbox); pass those through.
            (let [{:keys [type]} (ex-data e)]
              {:status 409 :headers {"Content-Type" "application/json"}
               :body (json/generate-string
                       (if type
                         {:error (ex-message e) :type (name type)}
                         {:error "AGY delivery failed" :type "agy-delivery-failed"}))})))
        {:status 401 :body "Unauthorized"})

      (and (= request-method :post) dispatch-event)
      (handle-dispatch event-idx dispatch-event req)

      ;; Shared MCP endpoint: the four cch tools over streamable HTTP, so
      ;; agent sessions share this JVM instead of each spawning one. Auth is
      ;; enforced inside handle. See cch.control.mcp-http / claude-code-hooks-wf5.
      (contains? #{"/mcp" "/mcp/"} uri)
      (mcp-http/handle req)

      (and (= request-method :get) (= uri "/health"))
      (handle-health hooks)

      (and (= request-method :get)
           (contains? #{"/favicon.svg" "/favicon.ico"} uri))
      (handle-favicon req)

      (and (= request-method :get) (= uri "/events/stream"))
      (handle-event-stream req)

      (and (= request-method :get) (= uri "/api/config"))
      (handle-config-list req)

      (and (= request-method :post) (= uri "/api/config"))
      (handle-config-upsert req)

      (and (= request-method :delete) (= uri "/api/config"))
      (handle-config-delete req)

      (and (= request-method :get) (= uri "/hooks"))
      (handle-hooks-page req)

      (and (= request-method :post) (= uri "/hooks/toggle"))
      (handle-hooks-toggle req)

      (and (= request-method :post) (= uri "/context-snapshot"))
      (handle-context-snapshot req)

      (and (= request-method :get) (= uri "/forecast"))
      (handle-forecast req)

      (and (= request-method :get) (= uri "/usage"))
      (handle-usage req)

      (and (= request-method :get) (= uri "/usage.json"))
      (handle-usage-json req)

      (and (= request-method :get) (= uri "/debug"))
      {:status 200
       :headers {"Content-Type" "text/html; charset=utf-8"}
       :body debug-html}

      (and (= request-method :get) (= uri "/events"))
      (handle-events-page req)

      (and (= request-method :get) (= uri "/trace"))
      (handle-trace-page req)

      (and (= request-method :get) (= uri "/"))
      (handle-overview req)

      (= request-method :get)
      (or (serve-static uri)
          {:status 404 :body "not found"})

      :else
      {:status 404 :body "not found"})))

;; --- Lifecycle ---

(defn- start-nrepl!
  "Start an in-process nREPL bound to 127.0.0.1:<port> and write a
  .nrepl-port file in cwd so editor tooling auto-discovers it. Returns
  the server map that nrepl.server/stop-server consumes, or nil when
  port is nil/blank."
  [port]
  (when port
    (let [server (nrepl/start-server :bind "127.0.0.1" :port port)]
      (try (spit ".nrepl-port" (str port))
           (catch Exception _ nil))
      (println (format "nREPL server: 127.0.0.1:%d  (.nrepl-port written)" port))
      server)))

(defn- stop-nrepl!
  "Best-effort shutdown — silences exceptions, deletes .nrepl-port."
  [server]
  (when server
    (try (nrepl/stop-server server) (catch Exception _ nil))
    (try (fs/delete-if-exists ".nrepl-port") (catch Exception _ nil))))

(def loopback-hosts
  "Default bind addresses: IPv4 and IPv6 loopback."
  ["127.0.0.1" "::1"])

(defn loopback?
  "True when host names a loopback address. Pure for literal addresses."
  [host]
  (contains? #{"127.0.0.1" "::1" "localhost"} host))

(defn- url-host [host]
  (if (str/includes? host ":") (str "[" host "]") host))

(defn- start-listeners!
  "Start one http-kit listener per host. The first host must bind; later ones
  are best-effort, since a machine may have IPv6 loopback disabled."
  [handler port hosts]
  (let [[primary & others] hosts
        first-listener {:host primary
                        :stop (httpkit/run-server handler {:port port :ip primary})}]
    (into [first-listener]
          (keep (fn [host]
                  (try
                    {:host host
                     :stop (httpkit/run-server handler {:port port :ip host})}
                    (catch Exception e
                      (println (format "cch serve: not listening on %s (%s)"
                                       host (.getMessage e)))
                      nil))))
          others)))

(defn start!
  "Start the httpkit server. Returns a stop-fn that gracefully shuts it down.

  Also boots the cch.log background writer so dispatcher inserts ride
  the queued path (sub-millisecond) instead of forking sqlite3 per call.
  The returned :stop drains and closes the writer.

  When :nrepl-port is set (or arrives via -main's --nrepl flag), also
  starts an in-process nREPL on 127.0.0.1 for live re-eval of any ns.

  By default the dispatcher listens on loopback only, IPv4 and IPv6, so
  `localhost` works whichever address it resolves to and nothing off this
  machine can reach hook dispatch, the dashboard, or /mcp. Pass :host (or
  --host / CCH_HOST) to listen on one explicit address instead, e.g. \"::\" to
  open it to the network deliberately.

  :on-spawn-failure is called when this JVM repeatedly fails to start child
  processes (see cch.spawn-health); -main exits so the service restarts."
  [{:keys [port host nrepl-port on-spawn-failure] :or {port 8888}}]
  (registry/validate-registry!)
  (try (agy-registration/cleanup!)
       (catch Exception _ (binding [*out* *err*] (println "cch: AGY handoff cleanup failed"))))
  (log/start-writer!)
  (db/open-db!)
  ;; Provision bearer tokens so the shared /mcp endpoint is live once serve is
  ;; up. Best-effort: a token failure must not prevent the dispatcher booting.
  (try (mcp-tokens/ensure-tokens!)
       (catch Exception e
         (println (format "cch.server: MCP token provisioning skipped (%s)"
                          (.getMessage e)))))
  (let [hooks     (build-registry)
        event-idx (build-event-index hooks)
        nrepl     (start-nrepl! nrepl-port)
        handler   (fn [req] (route hooks event-idx req))
        listeners (start-listeners! handler port (if host [host] loopback-hosts))
        bound     (mapv :host listeners)
        stop-fn   (fn [& args]
                    (doseq [{:keys [stop]} listeners]
                      (try (apply stop args) (catch Exception _ nil))))
        host      (url-host (first bound))]
    (reset! bind-hosts bound)
    (forecast/start-bg-refresh!)
    ;; Idles unless the global config enables it; see cch.summarizer-worker.
    (summarizer-worker/start!)
    ;; Daily pruning of old payloads and rows; see cch.retention.
    (retention/start!)
    (spawn-health/start! {:on-unhealthy on-spawn-failure})
    (println (format "cch serve listening on %s port %d (%d code hook(s) loaded)"
                     (str/join ", " bound) port (count hooks)))
    (when-not (every? loopback? bound)
      (println "WARNING: cch serve is reachable from the network; hook dispatch,"
               "the dashboard, and /mcp are exposed beyond this machine."))
    (doseq [[n h] (sort-by first hooks)]
      (println (format "  → %-16s %s" n (:description h))))
    (println)
    (println (format "Dispatcher: http://%s:%d/dispatch/<event>" host port))
    (println (format "Dashboard:  http://%s:%d/" host port))
    {:stop  (fn shutdown [& args]
              ;; httpkit's stop-fn takes &{:as opts}, e.g. (stop :timeout 100)
              (apply stop-fn args)
              (stop-nrepl! nrepl)
              (forecast/stop-bg-refresh!)
              (summarizer-worker/stop!)
              (retention/stop!)
              (spawn-health/stop!)
              (db/close-db!)
              (log/stop-writer!))
     :hooks hooks
     :nrepl nrepl}))

(defn- parse-int-opt
  "Pull an integer-valued flag out of args; falls back to env-var if
  unset; nil if neither present."
  [args flag env-var]
  (let [v (or (some->> args (drop-while #(not= flag %)) second)
              (System/getenv env-var))]
    (when (and v (re-matches #"\d+" (str v)))
      (Long/parseLong (str v)))))

(defn -main
  "Foreground server with graceful shutdown.

  Flags:
    --port <n>     HTTP dispatcher port (default 8888)
    --host <h>     one bind address; default is IPv4 + IPv6 loopback.
                   Falls back to env CCH_HOST. \"::\" opens it to the network.
    --nrepl <n>    optional nREPL port; off when omitted.
                   Falls back to env CCH_NREPL_PORT."
  [& args]
  (let [port       (or (parse-int-opt args "--port"  "CCH_PORT")  8888)
        host       (not-empty (or (some->> args (drop-while #(not= "--host" %)) second)
                                  (System/getenv "CCH_HOST")))
        nrepl-port (parse-int-opt args "--nrepl" "CCH_NREPL_PORT")
        {:keys [stop]} (start! {:port port :host host :nrepl-port nrepl-port
                                ;; EX_TEMPFAIL: systemd (Restart=on-failure)
                                ;; and launchd (KeepAlive) start a fresh JVM.
                                :on-spawn-failure (fn [_] (spawn-health/exit-for-restart! 75))})
        latch (promise)]
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. (fn []
                                 (println "\ncch serve: shutting down")
                                 (stop :timeout 100)
                                 (deliver latch :stop))))
    @latch))
