(ns taskdock.worker.failure
  "Reduce provider diagnostics from worker error events to checkpoint-safe facts.
  Never pass through provider text, even when a CLI puts it in a code or status field."
  (:require [clojure.string :as str])
  (:import [java.time Instant OffsetDateTime]))

(defn- http-status [v]
  (let [n (if (and (string? v) (re-matches #"[1-5]\d\d" v)) (parse-long v) v)]
    (when (and (integer? n) (<= 100 n 599)) n)))

(defn- utc-reset [v]
  ;; Require an explicit zone for dates. Short numbers may be retry delays, not epochs.
  (when (or (string? v) (integer? v))
    (let [s (str/replace (str v) #"^(\d{4}-\d\d-\d\d) (\d\d:\d\d:\d\d) UTC$" "$1T$2Z")]
      (cond
        (re-matches #"[1-9]\d{9}" s) (str (Instant/ofEpochSecond (parse-long s)))
        (re-matches #"[1-9]\d{12}" s) (str (Instant/ofEpochMilli (parse-long s)))
        (re-matches #"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{1,9})?(?:Z|[+-]\d\d:\d\d)" s)
        (try (str (.toInstant (OffsetDateTime/parse s))) (catch Exception _ nil))))))

(defn- code-category [code]
  (when (string? code)
    (case (str/lower-case code)
      ("provider.quota" "provider.budget-limit" "quota" "quota_exhausted" "individual_quota_exhausted"
                        "quota_exceeded" "insufficient_quota" "usage_limit_reached") :quota-exhausted
      ("provider.rate-limit" "rate_limit" "rate_limit_error" "rate_limit_exceeded" "rate_limit_reached"
                             "rate_limited" "resource_exhausted" "throttled") :throttled
      ("provider.auth" "authentication" "authentication_error" "invalid_api_key" "unauthenticated"
                       "unauthorized") :authentication
      ("permission" "permission_denied" "permission_error" "authorization" "forbidden") :permission
      nil)))

(defn- exhausted? [message]
  (or (re-find #"(?i)\b(?:individual[ _-])?quota(?: limit)?(?: has been| is)?[ _-](?:exhausted|exceeded|reached)\b" message)
      (re-find #"(?i)\b(?:individual_quota|insufficient_quota|usage_limit_reached)\b" message)
      (re-find #"(?i)\byou(?:'ve| have) (?:hit your usage limit|exhausted your (?:capacity|quota)|reached (?:the|your) quota)\b" message)))

(defn- category [codes status message]
  ;; A quota error can also be a RESOURCE_EXHAUSTED/429. A bare 429 doesn't
  ;; establish that the account's quota has run out.
  (or (some #{:authentication :permission} codes)
      ({401 :authentication 403 :permission} status)
      (when (or (some #{:quota-exhausted} codes) (exhausted? message)) :quota-exhausted)
      (when (or (= status 429) (some #{:throttled} codes)
                (re-find #"(?i)\b(?:rate[ _-]limit(?:ed|[ _-]exceeded)?|too many requests|resource_exhausted)\b" message))
        :throttled)
      (when (re-find #"(?i)\b(?:unauthenticated|authentication_error|invalid_api_key)\b" message) :authentication)
      (when (re-find #"(?i)\bpermission_denied\b" message) :permission)
      :unknown))

(defn- message-status [message]
  (some-> (or (re-find #"(?i)\b(?:HTTP(?:/\d(?:\.\d)?)?|status(?: code)?|error(?: code)?)[: ]+([45]\d\d)\b(?!\.\d)" message)
              (re-find #"\"code\"\s*:\s*([45]\d\d)\s*[,}]" message)
              (re-find #"(?i)\b(429) Too Many Requests\b" message))
          second http-status))

(defn- message-reset [message]
  ;; Some CLIs flatten ErrorInfo into the diagnostic string. Require a reset label
  ;; and the whole value so a malformed date cannot yield a valid prefix.
  (some-> (re-find #"(?ix)\b (?:quota_?reset_?time|resets?_at|reset(?:s|\s?time)?(?:\s(?:at|on|after))?)
                     \b [\"'\s:=]+ ([0-9T.Z:+-]+?(?:\s\d\d:\d\d:\d\d\sUTC)?)
                     (?=$|[\s,\"')}]|\.(?:\s|$))" message)
          second utc-reset))

(defn facts
  "Project a CLI error object or error string onto a category, HTTP status and UTC reset.
  Inspect only error fields, including Google's ErrorInfo details and OpenCode's data."
  [event]
  (let [nested (when (map? (:error event)) (:error event))
        error (or nested event)
        details (when (sequential? (:details error)) (filter map? (:details error)))
        fields (filter map? (concat [event nested (:data error) (:metadata error)] details (map :metadata details)))
        values (fn [ks] (for [m fields k ks :let [v (get m k)] :when (some? v)] v))
        msg (or (when (string? error) error) (first (filter string? (values [:message :error]))) "")
        status (or (some http-status (values [:api_error_status :http_status :httpStatus :httpStatusCode
                                              :statusCode :status_code :status :code]))
                   (message-status msg))
        codes (keep code-category (values [:reason :code :errorCode :errorType :type :status :error]))
        kind (category codes status msg)
        reset (when (#{:quota-exhausted :throttled} kind)
                (or (some utc-reset (values [:quotaResetTime :quota_reset_time :resetTime :reset_time
                                             :resetAt :reset_at :resetsAt :resets_at]))
                    (message-reset msg)))]
    (cond-> {:category kind}
      status (assoc :http-status status)
      reset (assoc :reset-at reset))))
