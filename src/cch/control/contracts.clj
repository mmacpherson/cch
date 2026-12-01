(ns cch.control.contracts
  "Compiled Malli contracts for external control-plane trust boundaries.

  Schemas are compiled once at namespace load and validated through cch.schema
  so error responses carry only stable cch error types, never rejected values
  or Malli explanations. Internal domain functions stay on plain Clojure maps."
  (:require [cch.schema :as schema]
            [clojure.string :as str])
  (:import [java.nio.charset StandardCharsets]))

(def ^:const max-message-bytes (* 32 1024))

(defn valid-label?
  "True for a non-empty, <=512-char string with no control characters."
  [value]
  (and (string? value)
       (<= 1 (count value) 512)
       (not (re-find #"[\p{Cntrl}]" value))))

(def non-blank-string-schema
  [:and string? [:fn (comp not str/blank?)]])

(def label-schema
  [:and string? [:fn valid-label?]])

(def email-schema
  [:and string? [:re #"\A[^@\s]+@[^@\s]+\z"]])

(def agent-schema
  [:enum "claude" "codex" "agy"])

(def ack-status-schema
  [:enum "delivered" "failed"])

;; --- 1. MCP tool argument boundaries ---

(def mcp-list-sessions-schema
  [:map {:closed true}])

(def mcp-get-session-schema
  [:map {:closed true}
   [:session_id string?]])

(def mcp-send-message-schema
  [:map {:closed true}
   [:target string?]
   [:message string?]
   [:message_id {:optional true} [:maybe string?]]
   [:in_reply_to {:optional true} [:maybe string?]]
   [:source_proof {:optional true} [:maybe string?]]])

(def mcp-set-alias-schema
  [:map {:closed true}
   [:alias string?]
   [:source_proof {:optional true} [:maybe string?]]])

(def ^:private mcp-list-sessions-validator (schema/validator mcp-list-sessions-schema))
(def ^:private mcp-get-session-validator   (schema/validator mcp-get-session-schema))
(def ^:private mcp-send-message-validator  (schema/validator mcp-send-message-schema))
(def ^:private mcp-set-alias-validator     (schema/validator mcp-set-alias-schema))

(defn validate-mcp-list-sessions! [arguments]
  (schema/validate! mcp-list-sessions-validator arguments
                    :unsupported-control-input
                    "list_sessions accepts no arguments"))

(defn validate-mcp-get-session! [arguments]
  (schema/validate! mcp-get-session-validator arguments
                    :unsupported-control-input
                    "get_session requires a string session_id"))

(defn validate-mcp-send-message! [arguments]
  (schema/validate! mcp-send-message-validator arguments
                    :unsupported-control-input
                    "send_message accepts only its documented string text envelope"))

(defn validate-mcp-set-alias! [arguments]
  (schema/validate! mcp-set-alias-validator arguments
                    :unsupported-control-input
                    "set_session_alias accepts only string alias arguments"))

;; --- 2. Authentication claims & broker token config boundaries ---

(def access-claims-schema
  "Closed contract for verified Cloudflare Access identity claims."
  [:map {:closed true}
   [:subject non-blank-string-schema]
   [:email email-schema]
   [:issued-at [:int {:min 1}]]
   [:expires-at [:int {:min 1}]]])

(def runner-tokens-schema
  "Non-empty map of opaque runner ids to non-blank pairing tokens."
  [:and
   [:map-of non-blank-string-schema non-blank-string-schema]
   [:fn seq]])

(def ^:private access-claims-validator (schema/validator access-claims-schema))
(def ^:private runner-tokens-validator (schema/validator runner-tokens-schema))

(defn validate-access-claims! [claims]
  (schema/validate! access-claims-validator claims
                    :invalid-access-token
                    "Access token claims are invalid"))

(defn validate-runner-tokens! [tokens]
  (schema/validate! runner-tokens-validator tokens
                    :invalid-broker-config
                    "CCH_CONTROL_RUNNER_TOKENS must map runner ids to tokens"))

;; --- 3. Broker HTTP /v1/* request envelopes ---

(def http-register-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:sessions {:optional true} [:maybe [:sequential map?]]]
   [:lease-ms {:optional true} [:maybe int?]]
   [:local-ui-url {:optional true} [:maybe string?]]])

(def http-alias-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:route-id {:optional true} any?]
   [:alias {:optional true} any?]])

(def http-enqueue-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:source {:optional true} any?]
   [:target {:optional true} any?]
   [:message {:optional true} any?]
   [:message-id {:optional true} any?]
   [:ttl-ms {:optional true} [:maybe int?]]
   [:seq {:optional true} any?]
   [:in-reply-to {:optional true} any?]])

(def http-poll-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:limit {:optional true} [:maybe int?]]])

(def http-ack-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:message-id {:optional true} any?]
   [:status {:optional true} any?]
   [:failure {:optional true} any?]])

(def http-message-status-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:message-id {:optional true} any?]])

(def http-usage-publish-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:observations {:optional true} any?]])

(def http-usage-read-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:after-cursor {:optional true} any?]
   [:limit {:optional true} any?]])

(def http-activity-publish-schema
  [:map {:closed true}
   [:runner-id {:optional true} [:maybe string?]]
   [:observations {:optional true} any?]])

(def ^:private http-validators
  {:register         (schema/validator http-register-schema)
   :alias            (schema/validator http-alias-schema)
   :enqueue          (schema/validator http-enqueue-schema)
   :poll             (schema/validator http-poll-schema)
   :ack              (schema/validator http-ack-schema)
   :message-status   (schema/validator http-message-status-schema)
   :usage-publish    (schema/validator http-usage-publish-schema)
   :usage-read       (schema/validator http-usage-read-schema)
   :activity-publish (schema/validator http-activity-publish-schema)})

(defn validate-http-payload!
  "Validate a decoded broker HTTP JSON body against its closed endpoint schema.
  Rejects unexpected fields with a sanitized :invalid-request error."
  [endpoint payload]
  (let [v (get http-validators endpoint)]
    (when-not v
      (throw (ex-info "Unknown broker HTTP endpoint contract" {:type :invalid-request})))
    (schema/validate! v payload :invalid-request "Broker request payload is invalid")))

;; --- 4. Runner registration & sanitized session output ---

(def sanitized-session-schema
  "Closed federation contract for one sanitized session presence record.
  Ensures private machine-local fields (cwd, tokens, transcripts) cannot enter
  broker storage or responses."
  [:map {:closed true}
   [:id label-schema]
   [:agent agent-schema]
   [:status label-schema]
   [:available boolean?]
   [:name {:optional true} string?]
   [:native-url {:optional true} string?]
   [:auto-name {:optional true} string?]
   [:summary {:optional true} string?]])

(def ^:private sanitized-session-validator (schema/validator sanitized-session-schema))
(def ^:private runner-id-validator         (schema/validator label-schema))

(defn validate-runner-id! [runner-id]
  (schema/validate! runner-id-validator runner-id
                    :invalid-runner "runner_id is invalid"))

(defn validate-sanitized-session! [session]
  (schema/validate! sanitized-session-validator session
                    :invalid-session "Sanitized session record is invalid"))

;; --- 5. Message enqueue, sequencing, ack, and delivery ---

(def sequencing-schema
  [:map
   [:seq {:optional true} [:maybe [:int {:min 1}]]]
   [:in-reply-to {:optional true} [:maybe label-schema]]])

(def enqueue-fields-schema
  [:map
   [:source label-schema]
   [:target label-schema]
   [:message-id label-schema]
   [:message non-blank-string-schema]
   [:seq {:optional true} [:maybe [:int {:min 1}]]]
   [:in-reply-to {:optional true} [:maybe label-schema]]])

(def delivery-envelope-schema
  [:map
   [:source label-schema]
   [:message-id label-schema]
   [:message string?]
   [:seq {:optional true} [:maybe [:int {:min 1}]]]
   [:in-reply-to {:optional true} [:maybe label-schema]]])

(def ^:private sequencing-validator       (schema/validator sequencing-schema))
(def ^:private enqueue-fields-validator   (schema/validator enqueue-fields-schema))
(def ^:private ack-status-validator       (schema/validator ack-status-schema))
(def ^:private delivery-envelope-validator (schema/validator delivery-envelope-schema))

(defn validate-sequencing!
  "Validate optional channel sequence and in-reply-to id on a message envelope."
  [request]
  (schema/validate! sequencing-validator request
                    :invalid-message "Message sequencing metadata is invalid"))

(defn validate-enqueue-envelope!
  "Shared enqueue contract for both in-memory and Postgres brokers.
  Preserves distinct error types for command-mode input and oversized bodies."
  [{:keys [message] :as request}]
  (schema/validate! enqueue-fields-validator request
                    :invalid-message "Message envelope is invalid")
  (when (str/starts-with? (str/triml message) "/")
    (throw (ex-info "command-mode input is not allowed"
                    {:type :command-mode-not-allowed})))
  (when (> (alength (.getBytes ^String message StandardCharsets/UTF_8)) max-message-bytes)
    (throw (ex-info "message is too large"
                    {:type :message-too-large :max-bytes max-message-bytes})))
  request)

(defn validate-ack-status!
  "Validate terminal delivery acknowledgement status."
  [status]
  (schema/validate! ack-status-validator status
                    :invalid-ack "ack status must be delivered or failed"))

(defn validate-delivery-envelope!
  "Validate required provenance fields before rendering a delivered message."
  [envelope]
  (schema/validate! delivery-envelope-validator envelope
                    :invalid-message "Delivery envelope is invalid"))

;; --- 6. Provider ingress (AGY sandbox handoff) ---

(def agy-handoff-schema
  "Closed contract for the sandbox-written AGY credential handoff JSON."
  [:map {:closed true}
   [:conversationId [:and string? [:re #"\A[A-Za-z0-9-]{1,128}\z"]]]
   [:lsAddress [:and string? [:re #"\A(?:127\.0\.0\.1|localhost|\[::1\]):[0-9]{1,5}\z"]]]
   [:csrfToken [:and string? [:re #"\A[A-Za-z0-9_-]{1,1024}\z"]]]])

(def ^:private agy-handoff-validator (schema/validator agy-handoff-schema))

(defn valid-agy-handoff?
  "True when a decoded sandbox handoff map satisfies the closed AGY contract."
  [handoff]
  (boolean (agy-handoff-validator handoff)))
