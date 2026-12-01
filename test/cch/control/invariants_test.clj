(ns cch.control.invariants-test
  "Property-based invariant tests for the control plane and federation
  boundaries (claude-code-hooks-avf).

  Exercises stateful generated operation sequences with deterministic clocks,
  reproducible seeds, and fast shrinking across:
    1. Broker retry, deduplication, conflict rejection, and ack monotonicity
    2. Usage and activity observation cursor monotonicity and pagination
    3. Runner disconnect/reconnect, route-conflict, and lease-expiry lifecycles
    4. Canonical observation and local-store persistence round-trips
    5. Privacy non-leakage across sanitization and federation read models"
  (:require [babashka.fs :as fs]
            [cch.activity-observation :as activity]
            [cch.control.broker :as broker]
            [cch.control.broker-api :as api]
            [cch.control.contracts :as contracts]
            [cch.control.store :as store]
            [cch.usage-observation :as usage]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]))

(def ^:private runner-tokens
  {"runner-a" "tok-a-secret"
   "runner-b" "tok-b-secret"})

(def ^:private gen-route-id
  (gen/elements ["claude:route-1" "claude:route-2" "codex:route-3" "agy:route-4"]))

(def ^:private gen-msg-id
  (gen/elements ["msg-1" "msg-2" "msg-3" "msg-4" "msg-5"]))

(def ^:private gen-safe-body
  (gen/elements ["ping alpha" "ping beta" "status check" "reply ok" "handoff note"]))

(defn- make-session [id]
  {:id id
   :agent (broker/route-agent id)
   :status "idle"
   :available true})

;; ---------------------------------------------------------------------------
;; 1. Broker retry / deduplication, sequential per-target delivery & ack monotonicity
;; ---------------------------------------------------------------------------

(def ^:private gen-delivery-op
  (gen/one-of
    [(gen/tuple (gen/return :enqueue)
                gen-msg-id
                (gen/elements ["claude:target-1" "codex:target-2"])
                gen-safe-body)
     (gen/tuple (gen/return :poll))
     (gen/tuple (gen/return :ack)
                gen-msg-id
                (gen/elements ["delivered" "failed"]))
     (gen/tuple (gen/return :advance)
                (gen/elements [500 2000 5000 15000]))]))

(defspec broker-delivery-retry-dedup-and-ack-monotonicity 80
  (prop/for-all [ops (gen/vector gen-delivery-op 1 35)]
    (let [clock (atom 1000000)
          b (broker/new-broker runner-tokens
                               {:now-fn #(deref clock)
                                :lease-ms 600000
                                :message-ttl-ms 20000
                                :ack-timeout-ms 2000
                                :max-attempts 3})]
      (broker/register! b {:runner-id "runner-a" :token "tok-a-secret"
                           :sessions [(make-session "claude:src-1")]})
      (broker/register! b {:runner-id "runner-b" :token "tok-b-secret"
                           :sessions [(make-session "claude:target-1")
                                      (make-session "codex:target-2")]})
      (loop [[op & more] ops
             known {}          ;; msg-id -> {:target :body :order}
             next-order 0
             terminal {}       ;; msg-id -> terminal-status
             max-seen-att {}]  ;; msg-id -> max attempts observed
        (if-not op
          true
          (let [[kind a1 a2 a3] op
                step-ok
                (case kind
                  :enqueue
                  (let [msg-id a1 target a2 body a3
                        prior (get known msg-id)]
                    (if prior
                      (if (and (= target (:target prior))
                               (= body (:body prior)))
                        (let [res (broker/enqueue! b {:runner-id "runner-a" :token "tok-a-secret"
                                                      :source "claude:src-1" :target target
                                                      :message body :message-id msg-id})]
                          (and (= "duplicate" (:status res))
                               (= msg-id (:message-id res))))
                        (= :message-id-conflict
                           (try
                             (broker/enqueue! b {:runner-id "runner-a" :token "tok-a-secret"
                                                 :source "claude:src-1" :target target
                                                 :message body :message-id msg-id})
                             nil
                             (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                      (let [res (broker/enqueue! b {:runner-id "runner-a" :token "tok-a-secret"
                                                    :source "claude:src-1" :target target
                                                    :message body :message-id msg-id})]
                        (= "queued" (:status res)))))

                  :poll
                  (let [leased (:messages (broker/poll! b {:runner-id "runner-b"
                                                           :token "tok-b-secret"
                                                           :limit 10}))
                        targets (map :target leased)
                        ;; Earliest non-terminal message per target by independent enqueue order
                        non-term-by-target
                        (->> known
                             (map (fn [[mid info]]
                                    (assoc (broker/message-status b "runner-a" "tok-a-secret" mid)
                                           :message-id mid
                                           :order (:order info))))
                             (remove #(broker/terminal-status? (:status %)))
                             (group-by :target))]
                    (and
                      ;; Strictly at most one leased message per target route
                      (= (count targets) (count (set targets)))
                      ;; Attempts bounded by max-attempts
                      (every? #(<= 1 (:attempts %) 3) leased)
                      ;; Each leased message is the earliest undelivered by independent enqueue order
                      (every? (fn [{:keys [target message-id]}]
                                (let [earliest (->> (get non-term-by-target target)
                                                    (sort-by :order)
                                                    first)]
                                  (= message-id (:message-id earliest))))
                              leased)))

                  :ack
                  (let [msg-id a1 status a2]
                    (if (contains? known msg-id)
                      (let [res (broker/ack! b {:runner-id "runner-b" :token "tok-b-secret"
                                                :message-id msg-id :status status})
                            prev-term (get terminal msg-id)]
                        (if prev-term
                          (and (:duplicate res) (= prev-term (:status res)))
                          (contains? #{"delivered" "failed" "expired"} (:status res))))
                      (= :unknown-message
                         (try
                           (broker/ack! b {:runner-id "runner-b" :token "tok-b-secret"
                                           :message-id msg-id :status status})
                           nil
                           (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))

                  :advance
                  (do (swap! clock + a1) true))]
            (if-not step-ok
              false
              (let [new-enqueue? (and (= kind :enqueue) (not (contains? known a1)))
                    next-known (if new-enqueue?
                                 (assoc known a1 {:target a2 :body a3 :order next-order})
                                 known)
                    next-ord (if new-enqueue? (inc next-order) next-order)
                    ;; Check invariants across all known message statuses
                    statuses (into {}
                                   (for [mid (keys next-known)]
                                     [mid (broker/message-status b "runner-a" "tok-a-secret" mid)]))
                    inv-ok
                    (every?
                      (fn [[mid meta]]
                        (let [prev-term (get terminal mid)
                              prev-att  (get max-seen-att mid 0)
                              body      (get-in next-known [mid :body])
                              rendered  (pr-str meta)]
                          (and (some? meta)
                               ;; Attempts never decrease and never exceed max-attempts
                               (>= (:attempts meta) prev-att)
                               (<= (:attempts meta) 3)
                               ;; Terminal status is absorbing (never reverts or flips)
                               (or (nil? prev-term) (= prev-term (:status meta)))
                               ;; Status metadata never exposes message body or digest
                               (not (contains? meta :body))
                               (not (contains? meta :content-sha256))
                               (not (str/includes? rendered body)))))
                      statuses)]
                (if-not inv-ok
                  false
                  (recur more
                         next-known
                         next-ord
                         (reduce-kv (fn [acc mid meta]
                                      (if (broker/terminal-status? (:status meta))
                                        (assoc acc mid (:status meta))
                                        acc))
                                    terminal statuses)
                         (reduce-kv (fn [acc mid meta]
                                      (assoc acc mid (max (get acc mid 0) (:attempts meta))))
                                    max-seen-att statuses)))))))))))

;; ---------------------------------------------------------------------------
;; 2. Usage & activity cursor monotonicity and exact paginated replay
;; ---------------------------------------------------------------------------

(defn- make-usage-obs [clock-ms idx pct]
  (first
    (usage/from-snapshot
      {:agent (if (even? idx) "claude-code" "codex")
       :observed-at (- clock-ms (* idx 1000))
       :payload {:rate_limits
                 {:seven_day {:used_percentage pct
                              :resets_at (+ (quot clock-ms 1000) 86400)}}}})))

(defspec broker-usage-cursor-monotonicity-and-pagination 80
  (prop/for-all [batches (gen/vector
                           (gen/vector
                             (gen/tuple (gen/choose 1 12)
                                        (gen/elements [0.0 12.5 25.0 50.0 75.0 100.0]))
                             1 5)
                           1 12)
                 page-size (gen/choose 1 5)]
    (let [clock (atom 2000000000000)
          b (broker/new-broker runner-tokens {:now-fn #(deref clock)})]
      (loop [[batch & more] batches
             seen-ids #{}
             prev-cursor 0]
        (if-not batch
          ;; Paginate from cursor 0 and verify strict monotonicity & exact union
          (loop [cursor 0
                 collected []]
            (let [{:keys [observations next-cursor]}
                  (broker/read-usage! b {:runner-id "runner-b" :token "tok-b-secret"
                                         :after-cursor cursor :limit page-size})
                  cursors (map :cursor observations)]
              (cond
                (not (apply < (cons cursor cursors))) false
                (and (seq cursors) (not= next-cursor (last cursors))) false
                (seq observations) (recur next-cursor (into collected observations))
                :else (and (= seen-ids (set (map :event-id collected)))
                           (= (count seen-ids) (count collected))
                           (= prev-cursor next-cursor)))))
          (let [obs (mapv (fn [[idx pct]] (make-usage-obs @clock idx pct)) batch)
                new-ids (remove seen-ids (distinct (map :event-id obs)))
                res (broker/publish-usage! b {:runner-id "runner-a" :token "tok-a-secret"
                                              :observations obs})
                expected-cursor (+ prev-cursor (count new-ids))]
                (if (and (= (:accepted res) (count new-ids))
                     (= (+ (:accepted res) (:duplicates res)) (count obs))
                     (>= (:latest-cursor res) prev-cursor)
                     (= (:latest-cursor res) expected-cursor))
              (recur more (into seen-ids new-ids) (:latest-cursor res))
              false)))))))

(defn- make-activity-obs [clock-ms idx action]
  {:event-id (format "%064x" (long (+ (* idx 100) (case action "turn.started" 1 "session.started" 2 3))))
   :schema-version 1
   :observed-at (- clock-ms (* idx 1000))
   :agent (if (even? idx) "claude-code" "codex")
   :action action
   :outcome "observed"})

(defspec broker-activity-cursor-monotonicity-and-dedup 80
  (prop/for-all [batches (gen/vector
                           (gen/tuple
                             (gen/elements ["runner-a" "runner-b"])
                             (gen/vector
                               (gen/tuple (gen/choose 1 10)
                                          (gen/elements ["turn.started" "session.started"]))
                               1 5))
                           1 12)]
    (let [clock (atom 2000000000000)
          b (broker/new-broker runner-tokens {:now-fn #(deref clock)})]
      (loop [[entry & more] batches
             seen-ids {} ;; event-id -> first runner-id
             prev-cursor 0]
        (if-not entry
          (let [recent (api/recent-activity-observations b {:limit 100})]
            (and (= (set (keys seen-ids)) (set (map :event-id recent)))
                 (= (count seen-ids) (count recent))
                 (every? #(= (get seen-ids (:event-id %)) (:runner-id %)) recent)))
          (let [[runner items] entry
                obs (mapv (fn [[idx action]] (make-activity-obs @clock idx action)) items)
                new-ids (remove #(contains? seen-ids %) (distinct (map :event-id obs)))
                res (broker/publish-activity! b {:runner-id runner
                                                 :token (get runner-tokens runner)
                                                 :observations obs})
                expected-cursor (+ prev-cursor (count new-ids))]
            (if (and (= (:accepted res) (count new-ids))
                     (= (+ (:accepted res) (:duplicates res)) (count obs))
                     (>= (:latest-cursor res) prev-cursor)
                     (= (:latest-cursor res) expected-cursor))
              (recur more
                     (reduce (fn [m eid] (assoc m eid runner)) seen-ids new-ids)
                     (:latest-cursor res))
              false)))))))

;; ---------------------------------------------------------------------------
;; 3. Runner disconnect / reconnect, route conflict & lease expiry
;; ---------------------------------------------------------------------------

(def ^:private gen-runner-op
  (gen/one-of
    [(gen/tuple (gen/return :register)
                (gen/elements ["runner-a" "runner-b"])
                (gen/vector-distinct gen-route-id {:min-elements 0 :max-elements 3})
                (gen/elements [2000 5000]))
     (gen/tuple (gen/return :advance)
                (gen/elements [1000 3000 6000]))
     (gen/tuple (gen/return :poll)
                (gen/elements ["runner-a" "runner-b"]))]))

(defspec broker-runner-disconnect-reconnect-and-lease-expiry 80
  (prop/for-all [ops (gen/vector gen-runner-op 1 30)]
    (let [clock (atom 1000000)
          b (broker/new-broker runner-tokens {:now-fn #(deref clock)})]
      (loop [[op & more] ops
             ;; Model of live runner leases: runner-id -> {:routes #{...} :expires-at t}
             leases {}]
        (if-not op
          true
          (let [now @clock
                live-leases (into {} (filter (fn [[_ v]] (> (:expires-at v) now)) leases))
                [kind a1 a2 a3] op]
            (case kind
              :advance
              (do (swap! clock + a1)
                  (recur more leases))

              :poll
              (let [runner a1
                    tok (get runner-tokens runner)
                    live? (contains? live-leases runner)
                    ok (if live?
                         (vector? (:messages (broker/poll! b {:runner-id runner :token tok})))
                         (= :runner-not-registered
                            (try
                              (broker/poll! b {:runner-id runner :token tok})
                              nil
                              (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))]
                (if ok (recur more live-leases) false))

              :register
              (let [runner a1
                    routes (set a2)
                    lease-ms a3
                    tok (get runner-tokens runner)
                    other-routes (reduce-kv (fn [acc r v]
                                              (if (= r runner) acc (into acc (:routes v))))
                                            #{} live-leases)
                    conflict? (boolean (some other-routes routes))]
                (if conflict?
                  (let [err-type (try
                                   (broker/register! b {:runner-id runner :token tok
                                                        :lease-ms lease-ms
                                                        :sessions (mapv make-session routes)})
                                   nil
                                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
                    (if (= :route-conflict err-type)
                      (recur more live-leases)
                      false))
                  (let [res (broker/register! b {:runner-id runner :token tok
                                                 :lease-ms lease-ms
                                                 :sessions (mapv make-session routes)})
                        next-leases (assoc live-leases runner {:routes routes
                                                               :expires-at (+ now lease-ms)})
                        expected-routes (reduce into #{} (map :routes (vals next-leases)))
                        actual-sessions (broker/sessions b)]
                    (if (and (= "registered" (:status res))
                             (= (count routes) (:route-count res))
                             (= expected-routes (set (map :id actual-sessions)))
                             (= (count expected-routes) (count actual-sessions)))
                      (recur more next-leases)
                      false)))))))))))

;; ---------------------------------------------------------------------------
;; 4. Canonical persistence round-trips (usage wire + local SQLite store)
;; ---------------------------------------------------------------------------

(defspec canonical-usage-observation-roundtrip 100
  (prop/for-all [agent (gen/elements ["claude-code" "codex" "agy"])
                 window (gen/elements [:five_hour :seven_day])
                 pct (gen/elements [0 0.0 12.5 33.25 99.75 100 100.0])
                 observed-at (gen/choose 1700000000000 1800000000000)
                 resets-at (gen/choose 1700000000 1800000000)]
    (let [obs (first (usage/from-snapshot
                       {:agent agent
                        :observed-at observed-at
                        :payload {:rate_limits {window {:used_percentage pct
                                                        :resets_at resets-at}}}}))
          revalidated (usage/validate-observation! obs)
          json-roundtrip (usage/validate-observation!
                           (json/parse-string (json/generate-string obs) true))]
      (and (= obs revalidated json-roundtrip)
           (m/validate usage/observation-schema obs)))))

(defspec local-store-channel-seq-and-delivery-roundtrip 25
  (prop/for-all [ops (gen/vector
                       (gen/tuple gen-msg-id
                                  (gen/elements ["claude:s1" "codex:s2"])
                                  (gen/elements ["codex:t1" "agy:t2"])
                                  gen-safe-body)
                       1 12)]
    (let [dir (str (fs/create-temp-dir {:prefix "cch-inv-store-"}))
          path (str dir "/control.db")]
      (try
        (with-redefs [store/db-path (constantly path)]
          (loop [[op & more] ops
                 assigned {}     ;; msg-id -> {:seq :digest}
                 channel-max {}] ;; [src tgt] -> max seq
            (if-not op
              true
              (let [[msg-id src tgt body] op
                    s (store/assign-seq! {:message-id msg-id :source src :target tgt})
                    prev (get assigned msg-id)
                    ch [src tgt]
                    prev-max (get channel-max ch 0)
                    digest (store/content-digest body)
                    _ (when-not prev
                        (store/record-delivery!
                          {:message-id msg-id :source src :target tgt
                           :content-sha256 digest :status "submitted" :seq s}))
                    row (store/delivery msg-id)
                    expected-digest (if prev (:digest prev) digest)
                    ok (and (if prev
                              (= s (:seq prev))
                              (= s (inc prev-max)))
                            (some? row)
                            (= expected-digest (:content_sha256 row))
                            ;; Plaintext body never stored in operational DB
                            (not (str/includes? (pr-str row) body)))]
                (if ok
                  (recur more
                         (if prev assigned (assoc assigned msg-id {:seq s :digest digest}))
                         (if prev channel-max (assoc channel-max ch s)))
                  false)))))
        (finally
          (fs/delete-tree dir))))))

;; ---------------------------------------------------------------------------
;; 5. Privacy non-leakage across sanitization and federation read models
;; ---------------------------------------------------------------------------

(def ^:private gen-private-marker
  (gen/fmap #(str "PRIVATE_MARKER_" %)
            (gen/not-empty gen/string-alphanumeric)))

(defspec privacy-non-leakage-across-broker-and-activity-boundaries 80
  (prop/for-all [route gen-route-id
                 secret-cwd gen-private-marker
                 secret-tok gen-private-marker
                 secret-txt gen-private-marker
                 event-type (gen/elements ["PreToolUse" "PostToolUse" "SessionStart" "Stop"])
                 tool-name (gen/elements ["Bash" "Read" "Edit" "mcp__priv__tool"])]
    (let [b (broker/new-broker {"runner-a" secret-tok})
          raw-session {:id route
                       :agent (broker/route-agent route)
                       :status "working"
                       :available true
                       :cwd (str "/home/user/" secret-cwd)
                       :native-id secret-tok
                       :auth-token secret-tok
                       :transcript secret-txt
                       :prompt secret-txt}
          _ (broker/register! b {:runner-id "runner-a"
                                 :token secret-tok
                                 :sessions [raw-session]})
          sessions (broker/sessions b)
          runners (broker/runners b)
          sanitized (broker/sanitize-session raw-session)
          obs (activity/from-local-event
                {:id 1
                 :timestamp "2026-11-01T12:00:00.000Z"
                 :agent "claude-code"
                 :hook_name "event-log"
                 :event_type event-type
                 :tool_name tool-name
                 :decision "allow"
                 :elapsed_ms 1.5
                 :session_id secret-tok
                 :file_path (str "/home/user/" secret-cwd "/file.clj")
                 :cwd (str "/home/user/" secret-cwd)
                 :reason secret-txt
                 :extra (json/generate-string {:command secret-txt})})
          rendered (str (pr-str sessions) (pr-str runners) (pr-str sanitized) (pr-str obs))]
      (and (m/validate contracts/sanitized-session-schema sanitized)
           (or (nil? obs) (m/validate activity/observation-schema obs))
           (not (str/includes? rendered secret-cwd))
           (not (str/includes? rendered secret-tok))
           (not (str/includes? rendered secret-txt))))))
