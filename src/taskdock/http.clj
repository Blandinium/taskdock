(ns taskdock.http
  "HTTP for the ticket and git-host adapters: JSON requests, auth from files or env, 429
  handling, a small parallel pool, and errors that never show a secret.

  Every adapter builds a `client` once per command (base URL, auth headers, the secrets to
  scrub) and calls `json!` with it. Errors are thrown with `u/fail!` (exit 1) and carry
  `:http/status`, so a caller can tell `not found` from `server down`. The secrets of a client
  are replaced by `***` in every message it throws, whatever the server or the JVM put there."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.client :as kit]
            [org.httpkit.sni-client :as sni]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u])
  (:import [java.net InetAddress InetSocketAddress URI URLEncoder]
           [java.util.concurrent Executors TimeUnit]))

;; ------------------------------------------------------------- secrets

(defn- cmd-line
  "The first line of what cmd prints, trimmed, or nil. what names the config key in errors. The
  output is never put in an error message: for :token-cmd it is the secret."
  [what cmd]
  (let [r (try (apply p/sh cmd)
               (catch Exception e
                 (u/fail! u/exit-error (str what " failed: " (ex-message e)))))]
    (when-not (zero? (:exit r))
      (u/fail! u/exit-error (str what " exited " (:exit r))))
    (some-> (:out r) str/split-lines first str/trim not-empty)))

(defn read-secret
  "A token from config: `:token-file` (first line, trimmed; `~` allowed), else the env var named
  by `:token-env`, else the first line of what `:token-cmd` prints (such as
  `[\"gh\" \"auth\" \"token\"]`). nil when none is set. A configured source that gives no token
  fails, so a typo in a path or a name is not taken for `no token`."
  [{:keys [token-file token-env token-cmd]}]
  (cond
    token-file
    (let [f (fsx/expand-home token-file)]
      (when-not (fs/readable? f)
        (u/fail! u/exit-error (str "cannot read token file " token-file)))
      (some-> (slurp (str f)) str/split-lines first str/trim not-empty))
    token-env
    (or (not-empty (System/getenv token-env))
        (u/fail! u/exit-error (str "env " token-env " (from :token-env) is not set")))
    (seq token-cmd)
    (or (cmd-line ":token-cmd" token-cmd)
        (u/fail! u/exit-error ":token-cmd printed no token"))))

(defn read-email
  "The Jira Cloud account email: `:email`, else the first line of what `:email-cmd` prints."
  [{:keys [email email-cmd]}]
  (or email
      (when (seq email-cmd)
        (cmd-line ":email-cmd" email-cmd))))

(defn basic-auth
  "The value of a Basic Authorization header."
  [user pass]
  (str "Basic " (.encodeToString (java.util.Base64/getEncoder)
                                 (.getBytes (str user ":" pass) "UTF-8"))))

;; ------------------------------------------------------------- client

(defn client
  "A client map for `json!`. base: the API root without a trailing slash. headers: auth and
  other fixed headers. secrets: strings to scrub from errors (token, email, auth header).
  name: a short label for error messages, such as `jira`."
  [{:keys [name base headers secrets]}]
  {:name name
   :base (str/replace (str base) #"/+$" "")
   :headers (merge {"Accept" "application/json"} headers)
   :secrets (vec (remove str/blank? (map str secrets)))})

(defn enc
  "URL-encode one path segment or query value (`group/project` -> `group%2Fproject`)."
  [s]
  (-> (URLEncoder/encode (str s) "UTF-8") (str/replace "+" "%20")))

(defn scrub
  "s with every secret of the client replaced by `***`."
  [{:keys [secrets]} s]
  (reduce (fn [acc sec] (str/replace acc sec "***")) (str s) secrets))

;; Tests shorten this to keep a Retry-After test fast; it caps what a server may ask for.
;; The live tests bind this to record each successful response as a fixture (`--record`, see
;; it/README.md). It is called with {:client-name :method :url :status :body}, the body as the
;; server sent it.
(def ^:dynamic *recorder* nil)

;; Bound while applying a ticket or MR plan. A plan may send multiple writes,
;; read data between them or wait for Retry-After before sending again.
(def ^:dynamic *before-write* nil)

(defn- check-before-write!
  "Run *before-write*. Mark its refusal with :http/refused?, so that an adapter can tell a
  request that was never accepted from one with an unknown outcome. When an earlier attempt got
  a 503 (maybe-applied?), that attempt may have changed the server: the refusal then carries
  :http/outcome-unknown? instead, and the 503 as its status."
  [client-name maybe-applied?]
  (when *before-write*
    (try (*before-write*)
         (catch Exception e
           (cond
             maybe-applied?
             (u/fail! u/exit-manual
                      (str client-name ": the write may have taken effect: the server answered HTTP 503, "
                           "and taskdock did not retry because " (or (ex-message e) (.getName (class e)))
                           ". Check the server before you write again")
                      {:http/status 503 :http/outcome-unknown? true})

             (ex-data e)
             (throw (ex-info (ex-message e) (assoc (ex-data e) :http/refused? true) e))

             :else (throw e))))))

(def ^:dynamic *max-retry-wait-ms* 60000)
(def ^:dynamic *max-retries* 3)

(def ^:private no-redirects
  (delay (http/client (assoc http/default-client-opts :follow-redirects :never))))

(def ^:private redirect-statuses #{301 302 303 307 308})

(defn- kit-timeout? [e]
  (= "org.httpkit.client.TimeoutException" (.getName (class e))))

(defn- connect-failure?
  "Only failures before the request could have been sent. A read timeout or reset
  after sending a write must never cause us to send it again."
  [e]
  ;; Babashka doesn't expose all these exception classes as symbols.
  (or (contains? #{"java.net.ConnectException" "java.net.NoRouteToHostException"
                   "java.net.http.HttpConnectTimeoutException"}
                 (.getName (class e)))
      ;; http-kit uses the same class for connect and idle timeouts.
      (and (kit-timeout? e) (str/starts-with? (ex-message e) "connect timeout:"))))

(defn- other-addresses
  "The JDK tries the first address. Never bypass a configured proxy on failure."
  [url]
  (let [uri (URI/create url)]
    (when-not (or (Boolean/getBoolean "java.net.useSystemProxies")
                  (System/getProperty (str (.getScheme uri) ".proxyHost"))
                  (System/getProperty "socksProxyHost"))
      (try (next (distinct (seq (InetAddress/getAllByName (.getHost uri)))))
           (catch java.net.UnknownHostException _ nil)))))

;; http-kit calls the address finder on the calling thread. Share one client (and
;; its selector thread) across the pool, with a separate address per request.
(def ^:dynamic ^:private *address* nil)
(def ^:private alternate-client
  (delay (kit/make-client {:address-finder (fn [_] *address*)
                           :ssl-configurer sni/ssl-configurer})))

(defn- send-to-address
  "Transport for babashka.http-client. Change only the socket destination, keeping
  the original URI for Host, TLS server name and certificate verification."
  [address {:keys [uri method headers body timeout]}]
  (let [port (if (neg? (.getPort uri)) (if (= "https" (.getScheme uri)) 443 80) (.getPort uri))
        ;; No connection reuse (http-kit can replay on a stale connection), and
        ;; never use the selected address for a redirect to another host.
        resp (binding [*address* (InetSocketAddress. address port)]
               @(kit/request {:client @alternate-client :url (str uri) :method method
                              :headers headers :body body :timeout timeout :as :raw-byte-array
                              :keepalive -1 :follow-redirects false}))]
    (when-let [e (:error resp)] (throw e))
    ;; Leave decompression and text decoding to babashka.http-client as usual.
    {:uri uri :status (:status resp)
     :headers (update-keys (:headers resp) name)
     :body (some-> (:body resp) java.io.ByteArrayInputStream.)}))

(defn- send-request
  "Use the standard client first. Resolve alternatives only after a failed connect."
  [opts]
  (loop [addresses (lazy-seq (other-addresses (:uri opts)))
         request opts]
    (let [result (try (http/request request)
                      (catch Exception e
                        (if (connect-failure? e) e (throw e))))]
      (if (instance? Exception result)
        (if-let [address (first addresses)]
          (recur (rest addresses) (assoc opts :client (partial send-to-address address)))
          (throw result))
        result))))

(defn- retry-after-ms
  "How long a 429 (or 503) asks us to wait: Retry-After in seconds, else 2 s, capped."
  [resp]
  (let [v (get-in resp [:headers "retry-after"])
        secs (some-> v str/trim parse-long)]
    (min *max-retry-wait-ms* (* 1000 (or secs 2)))))

(defn- rate-limited?
  "Whether an error response is a rate limit. GitHub also reports one as HTTP 403, and a
  secondary limit does not always come with a header."
  [{:keys [status headers body]}]
  (or (= 429 status)
      (and (= 403 status)
           (or (contains? headers "retry-after")
               (= "0" (get headers "x-ratelimit-remaining"))
               (str/includes? (str/lower-case (str body)) "rate limit")))))

(defn- short-url
  "The URL for an error message: the path only, no query (a query may hold a long JQL)."
  [url]
  (first (str/split (str url) #"\?")))

(defn- redirect-hint
  "Say where a refused redirect points. Writes are never repeated at another address."
  [{:keys [status headers]}]
  (when (redirect-statuses status)
    (str "the address has moved"
         (when-let [location (get headers "location")] (str " to " (u/truncate (short-url location) 200)))
         "; update the ref or :base-url")))

(defn- error-detail
  "One line from an error body: the server's own message when it sends one (Jira
  `errorMessages`, Redmine and GitLab `errors`/`message`, GitHub `message`), else a snippet."
  [body j]
  (let [msg (cond
              (map? j) (or (some->> (:errorMessages j) seq (str/join "; "))
                           (some->> (:errors j) (#(if (map? %) (vals %) %)) seq flatten (str/join "; "))
                           (:message j) (:error j))
              :else nil)]
    (u/truncate (str/replace (str (or msg body)) #"\s+" " ") 200)))

(defn request!
  "Send one request through client c. opts: :method (:get), :path (appended to base) or :url,
  :query (map), :body (encoded as JSON), :upload-body (raw bytes), :headers, :timeout-ms (30000 per attempt),
  :omit-error-detail? (for endpoints that might echo submitted text), :error-hint (fn of
  status and parsed error body, returning extra guidance or nil), :retry-503? (default true
  for non-POST requests; set false for non-idempotent PUT/PATCH writes such as Redmine notes).
  Returns {:status :headers :body} with the body
  parsed as JSON (keyword keys) when it is JSON. With :raw-log?, keep the text body, skip
  recording, and return redirects without following them. A 429, or a 503 when :retry-503? is
  true, with Retry-After is retried up to *max-retries* times. Other non-2xx statuses throw
  with :http/status."
  [c {:keys [method path url query body upload-body headers timeout-ms omit-error-detail? error-hint raw-log? retry-503?]
      :or {method :get timeout-ms 30000}}]
  (let [url (or url (str (:base c) path))
        retry-503? (if (some? retry-503?) (boolean retry-503?) (not= :post method))]
    (loop [attempt 0, maybe-applied? false]
      ;; Keep a local refusal out of the transport exception handler.
      (when (not= method :get) (check-before-write! (:name c) maybe-applied?))
      (let [resp (try
                   (send-request (cond-> {:method method :uri url
                                          :headers (cond-> (merge (:headers c) headers)
                                                     body (assoc "Content-Type" "application/json"))
                                          :query-params (some->> query (remove (comp nil? val))
                                                                 (map (fn [[k v]] [(name k) (str v)])) (into {}))
                                          :body (or upload-body (some-> body json/generate-string))
                                          :throw false
                                          :timeout timeout-ms}
                                   ;; A failed connect after a redirect would look like
                                   ;; the original write never reached the server.
                                   (or raw-log? (not= method :get)) (merge @no-redirects)))
                   (catch Exception e
                     ;; A log download URL can be signed. Omit it and the JVM message.
                     ;; For other requests the JVM message helps diagnose the connection;
                     ;; scrub it in case the JVM includes a secret.
                     (u/fail! u/exit-error
                              (if raw-log?
                                (str (:name c) ": cannot reach job log")
                                (scrub c (str (:name c) ": cannot reach " (short-url url) ": "
                                              (or (ex-message e) (.getName (class e))))))
                              {:http/status :unreachable
                               :http/timeout? (or (instance? java.net.http.HttpTimeoutException e)
                                                  (kit-timeout? e))})))
            status (:status resp)]
        (cond
          ;; A POST (or a non-idempotent PUT such as Redmine note append) may already have taken
          ;; effect when a server returns 503; retrying could create a duplicate. A 429 explicitly
          ;; rejects the request before processing it.
          (and (or (= 429 status) (and (= 503 status) retry-503?))
               (get-in resp [:headers "retry-after"]) (< attempt *max-retries*))
          (do (Thread/sleep (long (retry-after-ms resp)))
              ;; A proxy can answer 503 after the server made the change. A later 429
              ;; rejects only its own attempt, so keep what an earlier one left open.
              (recur (inc attempt) (or maybe-applied? (= 503 status))))

          raw-log?
          (if (or (<= 200 status 299) (redirect-statuses status))
            (select-keys resp [:status :headers :body])
            (u/fail! u/exit-error (str (:name c) ": cannot read job log (HTTP " status ")")
                     {:http/status status}))

          (<= 200 status 299)
          (let [ct (str (get-in resp [:headers "content-type"]))
                b (:body resp)]
            (when (and *recorder* (nil? upload-body))
              (*recorder* {:client-name (:name c) :method method :url (str (:uri resp)) :status status :body b}))
            ;; :request holds the auth headers: drop it, so no caller can print it.
            (assoc (dissoc resp :request) :body (if (and (str/includes? ct "json") (not (str/blank? (str b))))
                                                  (json/parse-string b true)
                                                  b)))

          :else
          (let [body (:body resp)
                parsed (when (or error-hint (not omit-error-detail?))
                         (try (json/parse-string (str body) true) (catch Exception _ nil)))
                limited? (rate-limited? resp)
                detail (when-not omit-error-detail? (error-detail body parsed))
                hint (or (when error-hint (error-hint status parsed)) (redirect-hint resp))]
            (u/fail! u/exit-error
                     (scrub c (str (:name c) ": " (str/upper-case (name method)) " " (short-url url)
                                   ": HTTP " status
                                   (case (int status)
                                     401 (if (= "jira" (:name c)) " (check the token and, for Jira Cloud, the email)" " (check the token)")
                                     403 (if limited? " (rate limit reached, try again later)" " (the token lacks rights)")
                                     404 " (not found)"
                                     "")
                                   (when-not (str/blank? detail) (str ": " detail))
                                   (when hint (str ". " hint))))
                     (cond-> {:http/status status} limited? (assoc :rate-limited true)))))))))

(defn json!
  "request! and return only the parsed body."
  [c opts]
  (:body (request! c opts)))

(defn upload!
  "POST binary data through the same gate and retry checks as JSON. Upload responses
  may contain temporary tokens, and error bodies may echo file contents."
  [c opts data content-type]
  (json! c (-> opts
               (assoc :method :post :upload-body data :omit-error-detail? true)
               (assoc-in [:headers "Content-Type"] content-type))))

(defn multipart!
  "Upload one or more snapshots as multipart file fields. Use the approved bytes
  even if a local file changes during the write."
  [c opts files]
  (let [boundary (str (random-uuid))
        out (java.io.ByteArrayOutputStream.)
        emit #(.write out (.getBytes (str %) "UTF-8"))]
    (doseq [{:keys [name data]} files]
      (emit (str "--" boundary "\r\nContent-Disposition: form-data; name=\"file\"; filename=\""
                 (str/replace name "\"" "%22") "\"\r\nContent-Type: application/octet-stream\r\n\r\n"))
      (.write out data)
      (emit "\r\n"))
    (emit (str "--" boundary "--\r\n"))
    (upload! c opts (.toByteArray out) (str "multipart/form-data; boundary=" boundary))))

(defn status-of
  "The HTTP status an exception from request! carries (or :unreachable), else nil."
  [e]
  (:http/status (ex-data e)))

(defn not-found? [e] (= 404 (status-of e)))

(defn escape-char
  "The escape that stands for the first character of s: \\x1b, \\u202e or \\u{e0001}."
  [s]
  (let [n (.codePointAt ^String s 0)]
    (format (cond (<= n 0xff) "\\x%02x" (<= n 0xffff) "\\u%04x" :else "\\u{%x}") n)))

(defn visible-text
  "Scrub the client's known secrets and show control characters, and invisible ones such as
  text direction overrides and zero-width spaces, as escapes such as \\x1b and \\u202e.
  For code under review: removing a control sequence, as clean-log does, could hide code."
  [c text]
  (when text
    ;; CRLF is a line ending; a lone CR could overwrite the line on a terminal.
    (-> (scrub c text)
        (str/replace "\r\n" "\n")
        ;; Double literal backslashes so source text like \u202e stays distinct
        ;; from an actual direction override. Keep Git's EOF marker intact.
        (str/replace #"(?m)(?!^\\ No newline at end of file$)\\"
                     (constantly "\\\\"))
        ;; Java's \p{Cntrl} is ASCII only; \p{Cf} has the Unicode format characters.
        (str/replace #"[\p{Cntrl}\p{Cf}\x80-\x9f\u2028\u2029&&[^\t\n]]" escape-char))))

(defn clean-log
  "Scrub the client's known secrets and remove terminal control sequences from log text."
  [c text]
  (when text
    (let [plain (-> (scrub c text)
                    ;; Strip control strings (such as hyperlinks) and color/cursor codes.
                    (str/replace #"(?:\x1b\]|\x9d)[^\x07\x1b\x9c]*(?:\x07|\x1b\\|\x9c)" "")
                    (str/replace #"(?:\x1b\[|\x9b)[0-?]*[ -/]*[@-~]" "")
                    (str/replace #"\r\n?" "\n")
                    (str/replace #"[\p{Cntrl}\x80-\x9f&&[^\t\n]]" ""))]
      (scrub c plain))))

(defn- log-download!
  "Follow one signed download redirect without credentials."
  [c path location]
  (let [source (URI/create (str (:base c) path))
        target (try (some->> location (.resolve source))
                    (catch IllegalArgumentException _ nil))]
    (when-not (and target (.getHost target) (nil? (.getUserInfo target))
                   (or (= "https" (.getScheme target))
                       (and (= "http" (.getScheme source) (.getScheme target))
                            (= (.getAuthority source) (.getAuthority target)))))
      (u/fail! u/exit-error (str (:name c) ": invalid job log download URL")))
    ;; The signed URL grants access; the storage host must not receive the API token.
    (let [{:keys [status body]} (request! (assoc c :headers {}) {:url (str target) :raw-log? true})]
      (when (redirect-statuses status)
        (u/fail! u/exit-error (str (:name c) ": job log download redirected again")))
      body)))

(defn log-text!
  "Read and scrub a job log. Return nil when it is unavailable to this account."
  [c path]
  (try
    (let [{:keys [status headers body]} (request! c {:path path :raw-log? true})]
      (clean-log c (if (redirect-statuses status)
                     (log-download! c path (get headers "location"))
                     body)))
    (catch Exception e
      (when-not (#{403 404 410} (status-of e)) (throw e)))))

;; ------------------------------------------------------------- parallel

;; At most this many requests run at once (a small pool, 4-8).
(def pool-size 6)

(defn pmap-pool
  "(mapv f xs) with up to `pool-size` calls at a time. The order of results follows xs. An
  exception in f is returned in place of its result as {:error message :ex e}, so one bad ref
  does not hide the others."
  [f xs]
  ;; bound-fn*: pool threads see this thread's dynamic bindings (*recorder*, test settings).
  (let [xs (vec xs)
        f (bound-fn* f)]
    (if (<= (count xs) 1)
      (mapv #(try (f %) (catch Exception e {:error (ex-message e) :ex e})) xs)
      (let [ex (Executors/newFixedThreadPool (min pool-size (count xs)))]
        (try
          (let [futs (mapv (fn [x] (.submit ex ^Callable (fn [] (try (f x) (catch Exception e {:error (ex-message e) :ex e})))))
                           xs)]
            (mapv #(.get ^java.util.concurrent.Future %) futs))
          (finally
            (.shutdown ex)
            (.awaitTermination ex 1 TimeUnit/SECONDS)))))))

(defn failed? [r] (and (map? r) (contains? r :error) (contains? r :ex)))
