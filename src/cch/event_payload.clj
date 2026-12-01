(ns cch.event-payload
  "Bound persisted event diagnostics, never the hook input or execution payload."
  (:require [cheshire.core :as json]
            [cheshire.factory :as factory]))

(def ^:const max-payload-bytes
  "Maximum UTF-8 bytes in events.extra, including JSON syntax and markers.
  64 KiB leaves room for command output and useful previews while bounding
  every row, including collections of short strings and Bash responses.
  Like middleware's response string limit, this is a storage policy, not a
  provider limit. Context snapshots and usage observations have separate storage."
  65536)

(defn settings
  "Global log.max-payload-bytes, an integer of at least 1024; invalid
  settings fall back to the default. The limit always includes markers."
  [cfg]
  (let [v (get-in cfg [:log :max-payload-bytes])]
    (if (and (integer? v) (<= 1024 v Integer/MAX_VALUE)) v max-payload-bytes)))

(defonce ^:private configured-limit
  ;; Resolve lazily: config-db uses log, so requiring config here would
  ;; introduce a cycle. Read once per process, as this is storage policy.
  (delay
    (settings
      (try
        ((requiring-resolve 'cch.config/load-yaml)
         ((requiring-resolve 'cch.config/global-config-path)))
        (catch Exception _ nil)))))

(defn encoded-bytes [s]
  (alength (.getBytes ^String s java.nio.charset.StandardCharsets/UTF_8)))

(def ^:private diagnostic-json-factory
  ;; We already hold the diagnostic string in memory. Large field names or
  ;; strings should be previewed, rather than erase sibling identity fields
  ;; by hitting Jackson's default name/string limits. Nesting stays limited.
  (factory/make-json-factory {:max-input-name-length Integer/MAX_VALUE
                              :max-input-string-length Integer/MAX_VALUE}))

(def ^:private marker "[cch truncated]")
(def ^:private marker-json (json/generate-string marker))

(def ^:private metadata-keys
  ;; Outcomes must precede potentially large text such as reason/output at
  ;; every map depth: activity traces read these from nested tool responses.
  ["is_error" "isError" "exit_code" "session_id" "hook_event_name" "hook_name"
   "agent" "tool_name" "tool_use_id" "turn_id" "prompt_id" "tool_response" "cwd"
   "transcript_path" "cch/agent" "agent_id" "agent_type" "source" "trigger"
   "duration_ms" "notification_type" "reason"])

(def ^:private metadata-key-set (set metadata-keys))

(defn- prioritized-entries [m]
  (concat (keep #(find m %) metadata-keys)
          (remove #(contains? metadata-key-set (key %)) m)))

(defn safe-prefix
  "A UTF-16 prefix which never splits a supplementary Unicode character."
  [^String s n]
  (subs s 0 (if (and (pos? n) (< n (.length s))
                     (Character/isHighSurrogate (.charAt s (dec n)))
                     (Character/isLowSurrogate (.charAt s n)))
              (dec n) n)))

(defn- string-preview [s budget]
  (loop [lo 0 hi (count s)]
    (if (< lo hi)
      (let [mid (quot (+ lo hi 1) 2)
            candidate (json/generate-string (str (safe-prefix s mid) marker))]
        (if (<= (encoded-bytes candidate) budget)
          (recur mid hi)
          (recur lo (dec mid))))
      (json/generate-string (str (safe-prefix s lo) marker)))))

(declare bounded-json)

(defn- collection-preview [x budget depth]
  (let [map? (map? x)
        open (if map? "{" "[")
        close (if map? "}" "]")
        tail (if map? (str "\"cch_truncated\":" marker-json) marker-json)
        ;; Reserve the closing delimiter and a collection marker even if
        ;; a child's preview uses all of its allocation.
        reserve (+ 2 (encoded-bytes tail))]
    (loop [entries (seq (if map? (prioritized-entries x) x)) parts [] used 1]
      (if (seq entries)
        (let [entry (first entries)
              [k v] (if map? entry [nil entry])
              key-json (when map? (str (json/generate-string (str k)) ":"))
              overhead (+ (if (seq parts) 1 0) (if key-json (encoded-bytes key-json) 0))
              available (- budget used reserve overhead)]
          (if (< available 64)
            (str open (apply str (interpose "," (conj parts tail))) close)
            (let [value-json (bounded-json v available (inc depth))
                  part (str key-json value-json)]
              (recur (next entries) (conj parts part)
                     (+ used overhead (encoded-bytes value-json))))))
        (str open (apply str (interpose "," parts)) close)))))

(defn- bounded-json [x budget depth]
  (if (>= depth 32)
    marker-json
    (let [encoded (json/generate-string x)]
      (cond
        (<= (encoded-bytes encoded) budget) encoded
        (string? x) (string-preview x budget)
        (or (map? x) (sequential? x)) (collection-preview x budget depth)
        :else marker-json))))

(defn cap-extra
  "Return extra unchanged below the cap; otherwise valid, bounded JSON.
  Oversized objects retain identity fields first and previews of the other
  fields. Every reduction is visible, including malformed/non-object JSON.
  This belongs at log-event!'s boundary so direct callers share the policy."
  ([extra] (cap-extra extra @configured-limit))
  ([extra limit-bytes]
  (if (or (nil? extra) (<= (encoded-bytes extra) limit-bytes))
    extra
    (let [original-bytes (encoded-bytes extra)
          parsed (try
                   (binding [factory/*json-factory* diagnostic-json-factory]
                     (json/parse-string extra))
                   (catch Exception _ nil))
          info {"original_bytes" original-bytes "limit_bytes" limit-bytes}
          initial {"cch_payload_truncation" info}
          initial-json (json/generate-string initial)
          fields (if (map? parsed)
                   ;; Prioritize the response container as well as its
                   ;; nested flags before unrelated diagnostic fields.
                   (remove #(= "cch_payload_truncation" (key %))
                           (prioritized-entries parsed))
                   [["preview" (or parsed extra)]])]
      (loop [entries (seq fields)
             parts [(subs initial-json 1 (dec (count initial-json)))]
             used (encoded-bytes initial-json)]
        (if-let [[k v] (first entries)]
          (let [key-json (str (json/generate-string k) ":")
                available (- limit-bytes used 1 (encoded-bytes key-json))]
            (if (< available 64)
              (str "{" (apply str (interpose "," parts)) "}")
              ;; A single large field must leave room for later diagnostics.
              (let [value-json (bounded-json v (min available 8192) 0)
                    part (str key-json value-json)]
                (recur (next entries) (conj parts part)
                       (+ used 1 (encoded-bytes part))))))
          (str "{" (apply str (interpose "," parts)) "}")))))))
