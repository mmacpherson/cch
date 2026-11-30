(ns cch.control.broker
  "Disposable in-memory rendezvous for the cross-runner control-plane POC.

  The broker stores short-lived route presence and transient text envelopes.
  Native provider credentials and private machine-local metadata never enter
  this component; presence may include a provider-validated session deep link.
  All mutation is serialized on the Broker value so enqueue, poll,
  acknowledgement, and duplicate detection are atomic."
  (:require [cch.activity-observation :as activity]
            [cch.control.broker-api :as api]
            [cch.control.naming :as naming]
            [cch.control.store :as store]
            [cch.control.usage-read-model :as usage-read-model]
            [cch.usage-observation :as usage]
            [clojure.string :as str])
  (:import [java.net URI]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]))

(def ^:const default-lease-ms 60000)
(def ^:const default-message-ttl-ms 30000)
(def ^:const default-ack-timeout-ms 2000)
(def ^:const default-max-attempts 3)
(def ^:const max-message-bytes (* 32 1024))
;; Twelve completed seven-day windows feed the learned forecast prior; retain
;; one additional week so a newly paired runner can reconstruct that prior and
;; the current window from the broker alone.
(def ^:const default-usage-retention-ms (* 91 24 60 60 1000))
(def ^:const default-usage-future-skew-ms (* 5 60 1000))
(def ^:const default-max-usage-observations 2000000)
(def ^:const max-usage-batch-size 256)
(def ^:const max-usage-read-limit 1000)
(def ^:const default-activity-retention-ms (* 7 24 60 60 1000))
(def ^:const default-activity-future-skew-ms (* 5 60 1000))
(def ^:const default-max-activity-observations 200000)
(def ^:const max-activity-batch-size 256)
(def ^:const max-activity-read-limit 500)

(defrecord Broker [state now-fn options])

(defn new-broker
  "Create an empty broker. runner-tokens is a map of opaque runner id to its
  persistent pairing token. The token map and message bodies remain in memory."
  ([runner-tokens] (new-broker runner-tokens {}))
  ([runner-tokens {:keys [now-fn lease-ms message-ttl-ms ack-timeout-ms
                          max-attempts usage-retention-ms usage-future-skew-ms
                          max-usage-observations activity-retention-ms
                          activity-future-skew-ms max-activity-observations]
                   :or {now-fn #(System/currentTimeMillis)
                        lease-ms default-lease-ms
                        message-ttl-ms default-message-ttl-ms
                        ack-timeout-ms default-ack-timeout-ms
                        max-attempts default-max-attempts
                        usage-retention-ms default-usage-retention-ms
                        usage-future-skew-ms default-usage-future-skew-ms
                        max-usage-observations default-max-usage-observations
                        activity-retention-ms default-activity-retention-ms
                        activity-future-skew-ms default-activity-future-skew-ms
                        max-activity-observations default-max-activity-observations}}]
   (->Broker (atom {:runner-tokens runner-tokens
                    :runners {}
                    :routes {}
                    :aliases {}
                    :messages {}
                    :usage-observations (sorted-map)
                    :usage-event-cursors {}
                    :next-usage-cursor 0
                    :activity-observations (sorted-map)
                    :activity-event-cursors {}
                    :next-activity-cursor 0})
             now-fn
             {:lease-ms lease-ms
              :message-ttl-ms message-ttl-ms
              :ack-timeout-ms ack-timeout-ms
              :max-attempts max-attempts
              :usage-retention-ms usage-retention-ms
              :usage-future-skew-ms usage-future-skew-ms
              :max-usage-observations max-usage-observations
              :activity-retention-ms activity-retention-ms
              :activity-future-skew-ms activity-future-skew-ms
              :max-activity-observations max-activity-observations})))

(defn- now [^Broker broker]
  ((:now-fn broker)))

(defn secure-equal? [a b]
  (and (string? a)
       (string? b)
       (MessageDigest/isEqual (.getBytes ^String a StandardCharsets/UTF_8)
                              (.getBytes ^String b StandardCharsets/UTF_8))))

(defn authorize!
  "Validate one runner's persistent pairing credential without returning it."
  [^Broker broker runner-id token]
  (let [expected (get-in @(:state broker) [:runner-tokens runner-id])]
    (when-not (secure-equal? expected token)
      (throw (ex-info "Runner authentication failed" {:type :unauthorized})))
    true))

(defn valid-label? [value]
  (and (string? value)
       (<= 1 (count value) 512)
       (not (re-find #"[\p{Cntrl}]" value))))

(defn route-agent [route-id]
  (cond
    (str/starts-with? route-id "claude:") "claude"
    (str/starts-with? route-id "codex:") "codex"
    (str/starts-with? route-id "agy:") "agy"
    :else nil))

(defn- sanitized-native-url [agent value]
  (when (and (string? value) (<= (count value) 512))
    (try
      (let [uri (URI. value)
            path (.getPath uri)]
        (when (and (= "https" (.getScheme uri))
                   (nil? (.getUserInfo uri))
                   (= -1 (.getPort uri))
                   (nil? (.getQuery uri))
                   (nil? (.getFragment uri))
                   (= agent "claude")
                   (= "claude.ai" (some-> (.getHost uri) str/lower-case))
                   (re-matches #"/code/session_[A-Za-z0-9_-]{8,128}" path))
          value))
      (catch Exception _ nil))))

(defn sanitize-local-ui-url!
  "Validate an optional runner-local web base. The broker presents this URL to
  an authenticated operator but never fetches or proxies it."
  [value]
  (when value
    (when-not (and (string? value) (<= 1 (count value) 512))
      (throw (ex-info "local_ui_url is invalid" {:type :invalid-runner})))
    (let [uri (try (URI. value) (catch Exception _ nil))
          scheme (some-> uri .getScheme str/lower-case)
          host (some-> uri .getHost str/lower-case)
          loopback? (contains? #{"localhost" "127.0.0.1" "::1"} host)]
      (when-not (and uri host
                     (or (= "https" scheme)
                         (and (= "http" scheme) loopback?))
                     (nil? (.getUserInfo uri))
                     (nil? (.getQuery uri))
                     (nil? (.getFragment uri)))
        (throw (ex-info "local_ui_url is invalid" {:type :invalid-runner})))
      (str/replace value #"/+$" ""))))

(defn sanitize-session [{:keys [id status available native-url name auto-name summary]}]
  (when-let [agent (and (valid-label? id) (route-agent id))]
    (let [native-url (sanitized-native-url agent native-url)
          native-name (try
                        (naming/normalize-native-name name)
                        (catch clojure.lang.ExceptionInfo _ nil))]
      (cond->
        {:id id
         :agent agent
         :status (if (valid-label? status) status "unknown")
         :available (boolean available)}
        native-name (assoc :name native-name)
        native-url (assoc :native-url native-url)
        (naming/normalize-auto-name auto-name) (assoc :auto-name auto-name)
        (naming/normalize-summary summary) (assoc :summary (naming/normalize-summary summary))))))

(defn clamp [value lower upper]
  (-> (or value lower) (max lower) (min upper)))

(defn terminal-status? [status]
  (contains? #{"delivered" "failed" "expired"} status))

(defn- expire-state [state timestamp max-attempts]
  (let [expired-runners (->> (:runners state)
                             (keep (fn [[runner-id runner]]
                                     (when (<= (:expires-at runner) timestamp)
                                       runner-id)))
                             set)
        routes (into {}
                     (remove (fn [[_ route]]
                               (contains? expired-runners (:runner-id route))))
                     (:routes state))
        messages
        (reduce-kv
          (fn [result message-id message]
            (let [expired? (<= (:expires-at message) timestamp)
                  exhausted? (and (= "in-flight" (:status message))
                                  (<= (:next-at message) timestamp)
                                  (>= (:attempts message) max-attempts))]
              (assoc result message-id
                     (cond
                       (and expired? (not (terminal-status? (:status message))))
                       (assoc message :status "expired" :body nil)

                       exhausted?
                       (assoc message :status "failed" :body nil
                              :failure "attempts-exhausted")

                       :else message))))
          {}
          (:messages state))]
    (-> state
        (update :runners #(apply dissoc % expired-runners))
        (assoc :routes routes :messages messages))))

(defn- expire! [^Broker broker]
  (swap! (:state broker) expire-state (now broker)
         (get-in broker [:options :max-attempts])))

(defn register!
  "Replace a runner's leased route set with a sanitized presence snapshot.
  Only available Claude/Codex routes are advertised."
  [^Broker broker {:keys [runner-id token sessions lease-ms local-ui-url]}]
  (authorize! broker runner-id token)
  (when-not (valid-label? runner-id)
    (throw (ex-info "runner_id is invalid" {:type :invalid-runner})))
  (let [timestamp (now broker)
        lease-ms (clamp (or lease-ms (get-in broker [:options :lease-ms]))
                        1000 (* 5 60 1000))
        local-ui-url (sanitize-local-ui-url! local-ui-url)
        sessions (->> sessions
                      (keep sanitize-session)
                      (filter :available)
                      (map (juxt :id identity))
                      (into {}))]
    (locking broker
      (let [state (expire-state @(:state broker) timestamp
                                (get-in broker [:options :max-attempts]))
            old-route-ids (get-in state [:runners runner-id :route-ids] #{})
            route-ids (set (keys sessions))
            conflicting (some (fn [route-id]
                                (let [owner (get-in state [:routes route-id :runner-id])]
                                  (when (and owner (not= owner runner-id))
                                    route-id)))
                              route-ids)]
        (when conflicting
          (throw (ex-info "Route is already leased by another runner"
                          {:type :route-conflict :route conflicting})))
        (let [without-old (update state :routes #(apply dissoc % old-route-ids))
              runner {:runner-id runner-id
                      :route-ids route-ids
                      :local-ui-url local-ui-url
                      :updated-at timestamp
                      :expires-at (+ timestamp lease-ms)}
              routes (reduce-kv
                       (fn [acc route-id session]
                         (assoc acc route-id
                                (assoc session
                                       :runner-id runner-id
                                       :expires-at (+ timestamp lease-ms))))
                       (:routes without-old)
                       sessions)
              next-state (-> without-old
                             (assoc-in [:runners runner-id] runner)
                             (assoc :routes routes))]
          (reset! (:state broker) next-state)
          {:status "registered"
           :runner-id runner-id
           :route-count (count route-ids)
           :expires-at (+ timestamp lease-ms)})))))

(defn runners
  "Return active runner presentation metadata without credentials."
  [^Broker broker]
  (expire! broker)
  (->> (:runners @(:state broker))
       vals
       (map (fn [{:keys [runner-id local-ui-url]}]
              (cond-> {:runner-id runner-id}
                local-ui-url (assoc :local-ui-url local-ui-url))))
       (sort-by :runner-id)
       vec))

(defn sessions
  "Return active sanitized presence. runner-id is an opaque routing label, not
  a hostname."
  [^Broker broker]
  (expire! broker)
  (let [state @(:state broker)
        aliases (:aliases state)]
    (->> (:routes state)
         vals
         (map (fn [session]
                (let [route-id (:id session)
                      alias-record (get aliases route-id)]
                  (-> (cond-> (dissoc session :expires-at)
                        (= (:runner-id session) (:runner-id alias-record))
                        (assoc :alias (:alias alias-record)))
                      naming/present-session))))
         (sort-by :id)
         vec)))

(defn get-session [^Broker broker route-id]
  (some #(when (= route-id (:id %)) %) (sessions broker)))

(defn- set-alias-as!
  [^Broker broker {:keys [route-id alias runner-id require-owned-route?]}]
  (let [alias (naming/normalize-alias alias)]
    (locking broker
      (let [state (expire-state @(:state broker) (now broker)
                                (get-in broker [:options :max-attempts]))
            route (get-in state [:routes route-id])]
        (when-not route
          (throw (ex-info "Session is not currently available"
                          {:type :unknown-session :target route-id})))
        (when (and require-owned-route?
                   (not= runner-id (:runner-id route)))
          (throw (ex-info "Session is not leased by this runner"
                          {:type :forbidden})))
        (let [next-state (if alias
                           (assoc-in state [:aliases route-id]
                                     {:runner-id (:runner-id route)
                                      :alias alias})
                           (update state :aliases dissoc route-id))]
          (reset! (:state broker) next-state)
          (naming/present-session
            (cond-> (dissoc route :expires-at)
              alias (assoc :alias alias))))))))

(defn set-session-alias!
  "Set presentation metadata for a route leased by the authenticated runner."
  [^Broker broker {:keys [runner-id token] :as request}]
  (authorize! broker runner-id token)
  (set-alias-as! broker (assoc request
                               :runner-id runner-id
                               :require-owned-route? true)))

(defn set-operator-session-alias!
  "Set presentation metadata through the separately authenticated web app."
  [^Broker broker request]
  (set-alias-as! broker (assoc request :require-owned-route? false)))

(defn validate-sequencing!
  "Check the optional channel sequence and in-reply-to id a sending runner
  attaches. Shared by the in-memory and Postgres brokers."
  [{:keys [seq in-reply-to]}]
  (when (and (some? seq) (not (and (integer? seq) (pos? seq))))
    (throw (ex-info "seq is invalid" {:type :invalid-message :field :seq})))
  (when (and (some? in-reply-to) (not (valid-label? in-reply-to)))
    (throw (ex-info "in_reply_to is invalid"
                    {:type :invalid-message :field :in-reply-to}))))

(defn earliest-per-target
  "Keep only the earliest message for each target route, in delivery order.
  Delivery to one target is strictly sequential: a later message is never
  leased while an earlier one to the same target is still undelivered, so a
  transient failure cannot let it overtake."
  [messages]
  (->> messages
       (sort-by (juxt :created-at :message-id))
       (reduce (fn [[seen kept] message]
                 (if (contains? seen (:target message))
                   [seen kept]
                   [(conj seen (:target message)) (conj kept message)]))
               [#{} []])
       second))

(defn- enqueue-as!
  [^Broker broker
   {:keys [source target message message-id ttl-ms source-runner
           require-owned-source? seq in-reply-to] :as request}]
  (doseq [[field value] [[:source source] [:target target] [:message-id message-id]]]
    (when-not (valid-label? value)
      (throw (ex-info (str (name field) " is invalid") {:type :invalid-message :field field}))))
  (validate-sequencing! request)
  (when (str/blank? message)
    (throw (ex-info "message is required" {:type :invalid-message})))
  (when (str/starts-with? (str/triml message) "/")
    (throw (ex-info "command-mode input is not allowed"
                    {:type :command-mode-not-allowed})))
  (when (> (alength (.getBytes ^String message StandardCharsets/UTF_8)) max-message-bytes)
    (throw (ex-info "message is too large"
                    {:type :message-too-large :max-bytes max-message-bytes})))
  (let [timestamp (now broker)
        digest (store/content-digest message)
        ttl-ms (clamp (or ttl-ms (get-in broker [:options :message-ttl-ms]))
                      1000 (get-in broker [:options :message-ttl-ms]))]
    (locking broker
      (let [state (expire-state @(:state broker) timestamp
                                (get-in broker [:options :max-attempts]))
            source-owner (get-in state [:routes source :runner-id])
            target-owner (get-in state [:routes target :runner-id])
            prior (get-in state [:messages message-id])]
        (when (and require-owned-source?
                   (not (or (= "operator" source)
                            (= source-runner source-owner))))
          (throw (ex-info "Source route is not leased by this runner"
                          {:type :invalid-source :source source})))
        (when-not target-owner
          (throw (ex-info "Target route is not currently available"
                          {:type :unknown-session :target target})))
        (if prior
          (if (and (= source (:source prior))
                   (= target (:target prior))
                   (= digest (:content-sha256 prior)))
            {:message-id message-id :source source :target target
             :status "duplicate" :original-status (:status prior)}
            (throw (ex-info "message_id was already used with different content or routing"
                            {:type :message-id-conflict :message-id message-id})))
          (let [envelope (cond-> {:message-id message-id
                                  :source source
                                  :source-runner source-runner
                                  :target target
                                  :target-runner target-owner
                                  :body message
                                  :content-sha256 digest
                                  :status "queued"
                                  :attempts 0
                                  :created-at timestamp
                                  :next-at timestamp
                                  :expires-at (+ timestamp ttl-ms)}
                           seq (assoc :seq seq)
                           in-reply-to (assoc :in-reply-to in-reply-to))]
            (reset! (:state broker) (assoc-in state [:messages message-id] envelope))
            {:message-id message-id :source source :target target
             :transport "broker-memory" :status "queued"}))))))

(defn enqueue!
  "Accept one transient envelope from an authenticated runner. A repeated id
  with the same digest/routing is idempotent; conflicting reuse is rejected."
  [^Broker broker {:keys [runner-id token] :as request}]
  (authorize! broker runner-id token)
  (enqueue-as! broker (assoc request
                             :source-runner runner-id
                             :require-owned-source? true)))

(defn enqueue-operator!
  "Accept one transient envelope from the separately authenticated human web
  boundary. This capability has no runner token and cannot claim an agent
  route as its source."
  [^Broker broker request]
  (enqueue-as! broker (assoc request
                             :source "operator"
                             :source-runner "operator"
                             :require-owned-source? false)))

(defn poll!
  "Lease up to limit due envelopes for one runner, at most one per target
  route: the earliest undelivered one. Unacked leases become due after
  ack-timeout-ms, stopping at max-attempts or message expiry."
  [^Broker broker {:keys [runner-id token limit]}]
  (authorize! broker runner-id token)
  (let [timestamp (now broker)
        limit (clamp (or limit 20) 1 100)]
    (locking broker
      (let [state (expire-state @(:state broker) timestamp
                                (get-in broker [:options :max-attempts]))
            runner (get-in state [:runners runner-id])]
        (when-not runner
          (throw (ex-info "Runner lease is absent or expired"
                          {:type :runner-not-registered})))
        (let [due (->> (:messages state)
                       vals
                       (filter #(and (= runner-id (:target-runner %))
                                     (not (terminal-status? (:status %)))))
                       earliest-per-target
                       (filter #(and (<= (:next-at %) timestamp)
                                     (< (:attempts %) (get-in broker [:options :max-attempts]))))
                       (take limit)
                       vec)
              leased (mapv #(-> %
                                (update :attempts inc)
                                (assoc :status "in-flight"
                                       :next-at (+ timestamp
                                                   (get-in broker [:options :ack-timeout-ms]))))
                           due)
              next-state (reduce (fn [s message]
                                   (assoc-in s [:messages (:message-id message)] message))
                                 state leased)]
          (reset! (:state broker) next-state)
          {:messages (mapv #(select-keys % [:message-id :source :target :body
                                            :seq :in-reply-to
                                            :attempts :expires-at])
                           leased)})))))

(defn ack!
  "Acknowledge successful or permanently failed native delivery. Duplicate
  acknowledgements are harmless."
  [^Broker broker {:keys [runner-id token message-id status failure]}]
  (authorize! broker runner-id token)
  (when-not (contains? #{"delivered" "failed"} status)
    (throw (ex-info "ack status must be delivered or failed"
                    {:type :invalid-ack})))
  (locking broker
    (let [state (expire-state @(:state broker) (now broker)
                              (get-in broker [:options :max-attempts]))
          message (get-in state [:messages message-id])]
      (when-not message
        (throw (ex-info "Unknown message" {:type :unknown-message})))
      (when-not (= runner-id (:target-runner message))
        (throw (ex-info "Message belongs to another runner" {:type :forbidden})))
      (if (terminal-status? (:status message))
        {:message-id message-id :status (:status message) :duplicate true}
        (let [updated (cond-> (assoc message :status status :body nil)
                        (and (= "failed" status) failure)
                        (assoc :failure (name failure)))]
          (reset! (:state broker) (assoc-in state [:messages message-id] updated))
          {:message-id message-id :status status})))))

(defn message-status
  "Return routing/status metadata only; never return the transient body or
  content digest. Intended for POC diagnostics and tests."
  [^Broker broker runner-id token message-id]
  (authorize! broker runner-id token)
  (expire! broker)
  (when-let [message (get-in @(:state broker) [:messages message-id])]
    (when-not (or (= runner-id (:target-runner message))
                  (= runner-id (:source-runner message)))
      (throw (ex-info "Message belongs to another runner" {:type :forbidden})))
    (select-keys message [:message-id :source :target :status :attempts
                          :created-at :expires-at :failure])))

(defn operator-message-status
  "Return metadata only for a message created by the authenticated web
  operator capability."
  [^Broker broker message-id]
  (expire! broker)
  (when-let [message (get-in @(:state broker) [:messages message-id])]
    (when (and (= "operator" (:source message))
               (= "operator" (:source-runner message)))
      (select-keys message [:message-id :source :target :status :attempts
                            :created-at :expires-at :failure]))))

(defn validate-usage-batch!
  "Validate a broker batch against its size, age, and clock-skew bounds. Shared
  by the in-memory and Postgres implementations so their trust boundary is
  identical."
  [observations timestamp retention-ms future-skew-ms]
  (when-not (vector? observations)
    (throw (ex-info "observations must be a JSON array"
                    {:type :invalid-usage-batch})))
  (when (> (count observations) max-usage-batch-size)
    (throw (ex-info "Usage observation batch is too large"
                    {:type :usage-batch-too-large
                     :max-count max-usage-batch-size})))
  (let [oldest (- timestamp retention-ms)
        newest (+ timestamp future-skew-ms)]
    (mapv
      (fn [observation]
        (let [validated (usage/validate-observation! observation)
              observed-at (:observed-at validated)]
          (cond
            (< observed-at oldest)
            (throw (ex-info "Usage observation is outside retention"
                            {:type :usage-observation-expired}))

            (> observed-at newest)
            (throw (ex-info "Usage observation is too far in the future"
                            {:type :usage-observation-future}))

            :else validated)))
      observations)))

(defn- prune-usage-state
  [state oldest max-count]
  (let [fresh (->> (:usage-observations state)
                   (filter (fn [[_ observation]]
                             (>= (:observed-at observation) oldest)))
                   (take-last max-count)
                   (into (sorted-map)))
        event-cursors (into {}
                            (map (fn [[cursor observation]]
                                   [(:event-id observation) cursor]))
                            fresh)]
    (assoc state
           :usage-observations fresh
           :usage-event-cursors event-cursors)))

(defn publish-usage!
  "Idempotently append a bounded batch of narrow observations. Authentication
  establishes permission only; runner identity is intentionally not stored on
  the observation."
  [^Broker broker {:keys [runner-id token observations]}]
  (authorize! broker runner-id token)
  (let [timestamp (now broker)
        observations (validate-usage-batch!
                       observations timestamp
                       (get-in broker [:options :usage-retention-ms])
                       (get-in broker [:options :usage-future-skew-ms]))
        oldest (- timestamp (get-in broker [:options :usage-retention-ms]))
        max-count (get-in broker [:options :max-usage-observations])]
    (locking broker
      (let [initial (prune-usage-state @(:state broker) oldest max-count)
            [next-state accepted duplicates]
            (reduce
              (fn [[state accepted duplicates] observation]
                (if (contains? (:usage-event-cursors state)
                               (:event-id observation))
                  [state accepted (inc duplicates)]
                  (let [cursor (inc (:next-usage-cursor state))]
                    [(-> state
                         (assoc :next-usage-cursor cursor)
                         (assoc-in [:usage-observations cursor]
                                   (assoc observation :cursor cursor))
                         (assoc-in [:usage-event-cursors (:event-id observation)]
                                   cursor))
                     (inc accepted)
                     duplicates])))
              [initial 0 0]
              observations)
            retained (prune-usage-state next-state oldest max-count)]
        (reset! (:state broker) retained)
        {:accepted accepted
         :duplicates duplicates
         :latest-cursor (:next-usage-cursor retained)}))))

(defn read-usage!
  "Read retained observations after a broker cursor. Cursor gaps caused by
  bounded retention are normal: callers simply advance to `next-cursor`."
  [^Broker broker {:keys [runner-id token after-cursor limit]}]
  (authorize! broker runner-id token)
  (let [after-cursor (or after-cursor 0)
        limit (or limit 500)]
    (when-not (and (integer? after-cursor) (<= 0 after-cursor))
      (throw (ex-info "after_cursor must be a non-negative integer"
                      {:type :invalid-usage-cursor})))
    (when-not (and (integer? limit) (<= 1 limit max-usage-read-limit))
      (throw (ex-info "limit is invalid" {:type :invalid-usage-cursor})))
    (locking broker
      (let [timestamp (now broker)
            state (prune-usage-state
                    @(:state broker)
                    (- timestamp (get-in broker [:options :usage-retention-ms]))
                    (get-in broker [:options :max-usage-observations]))
            observations (->> (:usage-observations state)
                              (drop-while (fn [[cursor _]]
                                            (<= cursor after-cursor)))
                              (take limit)
                              (mapv val))
            next-cursor (or (:cursor (peek observations)) after-cursor)]
        (reset! (:state broker) state)
        {:observations observations :next-cursor next-cursor}))))

(defn usage-inputs
  "Internal operator read model; not exposed on the runner HTTP listener."
  [^Broker broker]
  (locking broker
    (let [timestamp (now broker)
          state (prune-usage-state
                  @(:state broker)
                  (- timestamp (get-in broker [:options :usage-retention-ms]))
                  (get-in broker [:options :max-usage-observations]))]
      (reset! (:state broker) state)
      (usage-read-model/from-observations
        (vals (:usage-observations state)) timestamp))))

(defn validate-activity-batch!
  "Validate a bounded batch at the broker trust boundary."
  [observations timestamp retention-ms future-skew-ms]
  (when-not (vector? observations)
    (throw (ex-info "observations must be a JSON array"
                    {:type :invalid-activity-batch})))
  (when (> (count observations) max-activity-batch-size)
    (throw (ex-info "Activity observation batch is too large"
                    {:type :activity-batch-too-large
                     :max-count max-activity-batch-size})))
  (let [oldest (- timestamp retention-ms)
        newest (+ timestamp future-skew-ms)]
    (mapv
      (fn [observation]
        (let [validated (activity/validate-observation! observation)
              observed-at (:observed-at validated)]
          (cond
            (< observed-at oldest)
            (throw (ex-info "Activity observation is outside retention"
                            {:type :activity-observation-expired}))
            (> observed-at newest)
            (throw (ex-info "Activity observation is too far in the future"
                            {:type :activity-observation-future}))
            :else validated)))
      observations)))

(defn- prune-activity-state [state oldest max-count]
  (let [fresh (->> (:activity-observations state)
                   (filter (fn [[_ observation]]
                             (>= (:observed-at observation) oldest)))
                   (take-last max-count)
                   (into (sorted-map)))
        event-cursors (into {}
                            (map (fn [[cursor observation]]
                                   [(:event-id observation) cursor]))
                            fresh)]
    (assoc state :activity-observations fresh
                 :activity-event-cursors event-cursors)))

(defn publish-activity!
  "Idempotently append privacy-safe activity. Authentication authorizes the
  batch; the broker attaches its authenticated runner identity rather than
  trusting an identity field in the observation payload."
  [^Broker broker {:keys [runner-id token observations]}]
  (authorize! broker runner-id token)
  (let [timestamp (now broker)
        observations (validate-activity-batch!
                       observations timestamp
                       (get-in broker [:options :activity-retention-ms])
                       (get-in broker [:options :activity-future-skew-ms]))
        oldest (- timestamp (get-in broker [:options :activity-retention-ms]))
        max-count (get-in broker [:options :max-activity-observations])]
    (locking broker
      (let [initial (prune-activity-state @(:state broker) oldest max-count)
            [next-state accepted duplicates]
            (reduce
              (fn [[state accepted duplicates] observation]
                (if (contains? (:activity-event-cursors state)
                               (:event-id observation))
                  [state accepted (inc duplicates)]
                  (let [cursor (inc (:next-activity-cursor state))]
                    [(-> state
                         (assoc :next-activity-cursor cursor)
                         (assoc-in [:activity-observations cursor]
                                   (assoc observation
                                          :cursor cursor
                                          :runner-id runner-id))
                         (assoc-in [:activity-event-cursors (:event-id observation)]
                                   cursor))
                     (inc accepted) duplicates])))
              [initial 0 0] observations)
            retained (prune-activity-state next-state oldest max-count)]
        (reset! (:state broker) retained)
        {:accepted accepted :duplicates duplicates
         :latest-cursor (:next-activity-cursor retained)}))))

(defn recent-activity
  "Internal operator read model. This method has no runner HTTP route."
  [^Broker broker {:keys [limit agent action runner-id] :or {limit 200}}]
  (when-not (and (integer? limit) (<= 1 limit max-activity-read-limit))
    (throw (ex-info "limit is invalid" {:type :invalid-activity-query})))
  (when (and agent (not (contains? activity/agents agent)))
    (throw (ex-info "agent is invalid" {:type :invalid-activity-query})))
  (when (and action (not (contains? activity/actions action)))
    (throw (ex-info "action is invalid" {:type :invalid-activity-query})))
  (when (and runner-id (not (valid-label? runner-id)))
    (throw (ex-info "runner is invalid" {:type :invalid-activity-query})))
  (locking broker
    (let [timestamp (now broker)
          state (prune-activity-state
                  @(:state broker)
                  (- timestamp (get-in broker [:options :activity-retention-ms]))
                  (get-in broker [:options :max-activity-observations]))
          observations (->> (:activity-observations state)
                            vals
                            (filter #(and (or (nil? agent) (= agent (:agent %)))
                                          (or (nil? action) (= action (:action %)))
                                          (or (nil? runner-id)
                                              (= runner-id (:runner-id %)))))
                            (sort-by (juxt :observed-at :cursor) #(compare %2 %1))
                            (take limit)
                            (mapv #(dissoc % :cursor)))]
      (reset! (:state broker) state)
      observations)))

(defn summary
  "Non-sensitive broker diagnostics."
  [^Broker broker]
  (expire! broker)
  (let [state @(:state broker)]
    {:status "ok"
     :runner-count (count (:runners state))
     :route-count (count (:routes state))
     :message-count (count (:messages state))
     :activity-count (count (:activity-observations state))}))

(extend-type Broker
  api/ControlBroker
  (authorize-runner! [b runner-id token]
    (authorize! b runner-id token))
  (register-runner! [b request]
    (register! b request))
  (active-runners [b]
    (runners b))
  (active-sessions [b]
    (sessions b))
  (set-session-alias! [b request]
    (set-session-alias! b request))
  (set-operator-session-alias! [b request]
    (set-operator-session-alias! b request))
  (enqueue-message! [b request]
    (enqueue! b request))
  (enqueue-operator-message! [b request]
    (enqueue-operator! b request))
  (poll-messages! [b request]
    (poll! b request))
  (ack-message! [b request]
    (ack! b request))
  (publish-usage-observations! [b request]
    (publish-usage! b request))
  (read-usage-observations! [b request]
    (read-usage! b request))
  (usage-forecast-inputs [b]
    (usage-inputs b))
  (publish-activity-observations! [b request]
    (publish-activity! b request))
  (recent-activity-observations [b request]
    (recent-activity b request))
  (message-metadata [b runner-id token message-id]
    (message-status b runner-id token message-id))
  (operator-message-metadata [b message-id]
    (operator-message-status b message-id))
  (broker-summary [b]
    (summary b))
  (close-broker! [_] nil))
