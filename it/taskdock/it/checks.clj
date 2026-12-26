(ns taskdock.it.checks
  "Shared parts of the live adapter tests (`bb it`, `bb smoke`): one printed line per check
  (`ok`, `FAIL <reason>`, `skip <why>`), and recording responses as fixtures with names,
  emails, hosts and tokens replaced."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [taskdock.http :as http]))

;; ------------------------------------------------------------- checks

(def results (atom []))

(defn skip
  "Return this from a check body to report it as skipped."
  [why] {::skip why})

(defn expect!
  "Fail the current check with msg unless ok."
  [ok msg]
  (when-not ok (throw (ex-info msg {}))))

(defn check!
  "Run f as the check called title and print its line. f returns a detail string (or nil), or
  (skip why). An exception is a FAIL with its message. Returns what f returned, nil on FAIL."
  [title f]
  (let [[status detail v] (try
                            (let [v (f)]
                              (if-let [why (and (map? v) (::skip v))]
                                [:skip why nil]
                                ;; Trimmed: CLI output ends in a newline, which would leave
                                ;; a blank line after the check's line.
                                [:ok (when (string? v) (str/trim v)) v]))
                            (catch Exception e [:fail (or (ex-message e) (str (class e))) nil]))]
    (swap! results conj status)
    (println (str (case status :ok "ok  " :fail "FAIL" :skip "skip") "  " title
                  (when detail (str ": " detail))))
    (flush)
    v))

(defn approved-args
  "Args for a write with --approved and the hash of its draft, as after a yes. args start with
  `ticket` or `mr` and the verb; run-cli makes the draft. A no-op draft has no hash."
  [run-cli [group verb & more :as args] approval]
  (let [;; The draft only reads: keep its responses out of the recorded fixtures.
        {:keys [exit out err]} (binding [http/*recorder* nil]
                                 (apply run-cli group "draft" verb more))
        _ (when-not (zero? exit) (throw (ex-info (str "draft failed: " err) {})))
        hash (second (re-find #"\nDraft hash: ([0-9a-f]+)" out))]
    (concat args ["--approved" approval] (when hash ["--draft-hash" hash]))))

(defn summary!
  "Print the totals; returns the exit code (0 only if nothing failed)."
  []
  (let [f (frequencies @results)]
    (println (str "\n" (get f :ok 0) " ok, " (get f :fail 0) " failed, " (get f :skip 0) " skipped"))
    (if (pos? (get f :fail 0)) 1 0)))

;; ------------------------------------------------------------- recording

;; Keys that name a person, in a map that describes one (see person-parents). Their values are
;; replaced by stable placeholders, so a fixture still shows that two comments came from the
;; same person.
(def person-keys #{:displayName :emailAddress :login :username :email :mail :firstname :lastname
                   :name :avatarUrls :avatar_url :avatarUrl :accountId :key :self :html_url :web_url :url})

;; Parent keys whose maps describe a person (Redmine `{:id :name}`, Jira `author` or project `lead`,
;; GitLab ...).
(def person-parents #{:author :assignee :assigned_to :user :reporter :creator :updateAuthor
                      :assignees :closed_by :merged_by :owner :lead :realAssignee})

(defn scrub-json
  "Replace people, hosts and secrets in a parsed response. host: the server's host:port (or
  host), replaced by example.com. secrets: strings replaced by ***."
  [v host secrets]
  (let [names (atom {})
        person (fn [s] (or (@names s) (let [n (str "person-" (inc (count @names)))] (swap! names assoc s n) n)))
        fix-str (fn [s] (reduce (fn [acc sec] (str/replace acc sec "***"))
                                (cond-> s host (str/replace host "example.com"))
                                secrets))
        ;; Any URL in a person's map can hold their id: Jira nests its avatar URLs by size, and
        ;; GitHub has the login in followers_url and others.
        scrub-urls (fn [x] (walk/postwalk #(if (and (string? %) (re-find #"(?i)^https?://" %)) (person %) %) x))
        scrub-person (fn [m] (into {} (map (fn [[k x]]
                                             [k (cond
                                                  (not (string? x)) (scrub-urls x)
                                                  (#{:mail :email :emailAddress} k) "alice@example.com"
                                                  (= :api_key k) "***"
                                                  (person-keys k) (person x)
                                                  :else (scrub-urls x))])
                                           m)))]
    (walk/postwalk
     (fn [x]
       (cond
         (string? x) (fix-str x)
         (map? x) (into {} (map (fn [[k y]]
                                  [k (cond
                                       (and (person-parents k) (map? y)) (scrub-person y)
                                       (and (person-parents k) (sequential? y)) (mapv #(if (map? %) (scrub-person %) %) y)
                                       (#{:mail :email :emailAddress} k) "alice@example.com"
                                       (= :api_key k) "***"
                                       :else y)])
                                x))
         :else x))
     v)))

(defn scrub-response
  "scrub-json for the response of a GET or POST to path. A who-am-I response (Jira `/myself`,
  GitHub and GitLab `/user`) is a person at the top level, with no `author` or `assignee` key
  above it, so it is scrubbed as one."
  [path j host secrets]
  (if (and (map? j) (re-find #"/(myself|user)$" path))
    (:user (scrub-json {:user j} host secrets))
    (scrub-json j host secrets)))

(defn recorder
  "A taskdock.http/*recorder* that writes each JSON response to dir as `<method>-<path>.json`,
  scrubbed (see scrub-json). Only the first response per method and path is kept."
  [dir host secrets]
  (fs/create-dirs dir)
  (fn [{:keys [method url body]}]
    (when-let [j (try (json/parse-string (str body) true) (catch Exception _ nil))]
      (let [path (-> (str (java.net.URI. url)) (str/replace #"^https?://[^/]+" "") (str/replace #"\?.*" ""))
            slug (-> path (str/replace #"[^A-Za-z0-9]+" "-") (str/replace #"^-|-$" ""))
            f (fs/path dir (str (name method) "-" slug ".json"))]
        (when-not (fs/exists? f)
          (spit (str f) (json/generate-string (scrub-response path j host secrets) {:pretty true})))))))

(defmacro with-recording
  "Run body with every successful response recorded to dir (nil dir: no recording)."
  [[dir host secrets] & body]
  `(if-let [d# ~dir]
     (binding [http/*recorder* (recorder d# ~host ~secrets)] ~@body)
     (do ~@body)))
