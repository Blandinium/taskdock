(ns taskdock.lookups
  "Live state of the tickets and merge requests that items mention, through the workspace's
  adapters and a small cache.

  The views (`refs`, `tickets`, `mrs`, the BLOCKED part of `status`) and `link` call this, never
  the adapters directly. It does three things for them:
  - finds refs in item text and gives each ref one canonical key (`server!12` and the MR's URL
    are one MR), so mentions match;
  - caches every answer in `<root>/cache/lookups-<kind>.edn` with the time it was read. A
    view uses an answer younger than `:cache :max-age` (default 2m), else asks the server and
    stores the new answer. With `-q` (offline) it uses the cache whatever its age and never
    touches the network; a ref with no cached answer comes back as `{:uncached true}`;
  - turns a failure for one ref into `{:error msg}` in that ref's place, so one bad ref, or a
    server that is down, does not hide the rest.

  The cache is only a cache: it is rewritten whole with an atomic rename (fsx/atomic-write!), and
  two commands that write it at once may lose one of their updates, which costs one extra read
  later. It never holds a token."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.githost.core :as githost]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- env

(defn env
  "What a lookup needs: the workspace, its adapters (nil for :none) and whether it may use the
  network. offline? is the global `-q`."
  [ws offline?]
  (let [cfg (:config ws)]
    {:ws ws
     :tcfg (:tickets cfg)
     :hcfg (:git-host cfg)
     :tickets (tickets/adapter (:tickets cfg))
     :host (githost/adapter (:git-host cfg))
     :offline? (boolean offline?)
     :max-age-ms (or (u/parse-duration-ms (get-in cfg [:cache :max-age])) 120000)}))

(defn- github-pr-host
  "The adapter that reads a GitHub pull request found through the issues API: the git host when
  it is GitHub, else one built from the ticket config (same host, same token)."
  [{:keys [host tcfg]}]
  (if (= :github (:kind host)) host (githost/adapter (assoc tcfg :adapter :github))))

(defn github-pr-key
  "Convert a confirmed GitHub pull request from its issue key to its MR key."
  [env ticket-key]
  ((:ref-key (github-pr-host env)) ticket-key))

;; ------------------------------------------------------------- refs in items

(defn item-text
  "Look for refs in the title and fields. The prompt often mentions tickets
  only as context. Imported reviews already link their MR in Related."
  [it]
  ;; A browser link can include a server base path. Reading it as another
  ;; project could extend an item grant to an unrelated MR with the same number.
  (let [fields (item/fields (:doc it))
        imported? (some #(= "review host" (item/field-key (first %))) fields)]
    (str/join "\n" (cons (:title it)
                         (for [[k v] fields
                               :when (not (and imported? (= "review url" (item/field-key k))))]
                           v)))))

(defn ticket-refs
  "Ticket refs in text, by the workspace's pattern (or every adapter's, with :none)."
  [{:keys [tcfg]} text]
  (tickets/refs tcfg text))

(defn mr-refs
  "Merge-request refs in text."
  [{:keys [hcfg]} text]
  (githost/refs hcfg text))

(defn ticket-key
  "The canonical key of a ticket ref (the ref itself, trimmed, when there is no adapter or the
  adapter cannot place it)."
  [{:keys [tickets]} ref]
  (or (when tickets ((:ref-key tickets) ref)) (str/trim (str ref))))

(defn mr-key
  "The canonical key of a merge-request ref."
  [{:keys [host]} ref]
  (or (when host ((:ref-key host) ref)) (str/trim (str ref))))

;; ------------------------------------------------------------- cache

(defn- cache-file [{:keys [ws]} kind]
  (fs/path (:root ws) "cache" (str "lookups-" (name kind) ".edn")))

(defn- read-cache [env kind]
  (or (some-> (fsx/read-text (cache-file env kind))
              (#(try (edn/read-string %) (catch Exception _ nil))))
      {}))

(defn- update-cache!
  "Rewrite the cache of kind as (f current-cache), whole, with an atomic rename. Errors are
  ignored: a read-only workspace still gets its answers, only uncached."
  [env kind f]
  (try
    (fsx/atomic-write! (cache-file env kind) (pr-str (f (read-cache env kind))))
    (catch Exception _ nil)))

(defn- write-cache!
  "Merge entries {key value} into the cache of kind, each stamped with now."
  [env kind entries]
  (when (seq entries)
    (let [now (u/epoch-ms)]
      (update-cache! env kind
                     #(into % (map (fn [[k v]] [k {:at now :value v}]) entries))))))

(defn- fresh? [{:keys [offline? max-age-ms]} entry]
  (and entry (or offline? (< (- (u/epoch-ms) (:at entry)) max-age-ms))))

(defn age-text
  "How old a cached answer is, as `3m`, from its :cached-at."
  [ms]
  (when ms (u/fmt-age (quot (- (u/epoch-ms) ms) 60000))))

(defn- cached
  "Answers for keys: from the cache when fresh (see `fresh?`), else from (fetch missing-keys),
  which returns a map key -> value. Values carry :cached-at when they came from the cache.
  Offline, a key with no cached answer gets {:uncached true}. When fetch throws, every key it
  was asked for gets {:error msg}."
  [env kind ks fetch]
  (let [ks (vec (distinct ks))
        cache (read-cache env kind)
        hit (into {} (keep (fn [k] (let [e (get cache k)]
                                     (when (fresh? env e) [k (assoc (:value e) :cached-at (:at e))])))
                           ks))
        need (vec (remove hit ks))
        got (cond
              (empty? need) {}
              (:offline? env) (into {} (map (fn [k] [k {:uncached true}]) need))
              :else (try (fetch need)
                         (catch Exception e
                           (into {} (map (fn [k] [k {:error (ex-message e)}]) need)))))
        ;; pmap-pool puts the exception next to its message; keep only the message.
        got (update-vals got #(if (map? %) (dissoc % :ex) %))]
    ;; Store real answers only: an error or a missing adapter is not worth keeping, nor is an
    ;; MR list with an unreadable row.
    (write-cache! env kind (into {} (remove (fn [[_ v]] (or (:error v) (:uncached v) (some :error (:mrs v))))
                                            got)))
    (merge hit got)))

;; ------------------------------------------------------------- lookups

(def ^:private mr-query-keys
  ;; Older lists lack author activity or the distinction between approvals and change requests.
  {false "my-open-mrs-v2" true "my-review-mrs-v2"})

(defn forget-ticket!
  "Drop what the cache knows about ticket ref, after a write to it: its own entry, and every
  cached ticket query (a query answer may list the ticket with its old state). The next view
  then reads the server, so an agent that checks its write with `refs` sees it at once.
  Cached merge requests are kept. env needs only :ws, :tcfg and :tickets."
  [env ref]
  (update-cache! env :tickets #(dissoc % (ticket-key env ref)))
  (update-cache! env :queries #(select-keys % (vals mr-query-keys))))

(defn forget-mr!
  "Drop the MR's cached state and any cached lists that might include it. An unaliased short
  ref is cached under the short name, so compare the full ref in each answer too."
  [env ref]
  (let [k (mr-key env ref)]
    (update-cache! env :mrs #(into {} (remove (fn [[cached-key {:keys [value]}]]
                                                (or (= k cached-key) (= k (mr-key env (:ref value))))))
                                   %)))
  (update-cache! env :queries #(apply dissoc % (vals mr-query-keys)))
  (update-cache! env :ticket-mrs (constantly {})))

(defn ticket-mrs!
  "Cache the matching MR rows for one search. A failed search is never cached."
  [ws offline? key search]
  (let [env {:ws ws :offline? offline?
             :max-age-ms (or (u/parse-duration-ms (get-in ws [:config :cache :max-age])) 120000)}]
    (get (cached env :ticket-mrs [key] (fn [_] {key {:rows (search)}})) key)))

(defn tickets!
  "Live state of ticket refs: {canonical-key ticket}. A ticket is the adapter's map, or
  {:missing true}, {:error msg}, {:uncached true}. Without a ticket adapter every ref gets
  {:error \"no ticket system configured\"}."
  [{:keys [tickets] :as env} refs]
  (let [ks (distinct (map #(ticket-key env %) refs))]
    (if-not tickets
      (into {} (map (fn [k] [k {:error "no ticket system configured (:tickets :adapter)"}]) ks))
      (cached env :tickets ks
              (fn [need]
                (let [ts ((:get-tickets tickets) need)]
                  (zipmap need ts)))))))

(defn mrs!
  "Live state of merge-request refs: {canonical-key mr}. An mr is the adapter's map, or
  {:missing true}, {:error msg}, {:uncached true}."
  [{:keys [host open-mrs] :as env} refs & [{:keys [github-prs]}]]
  (let [;; Reuse the open list when matching items, even across workspaces on the same host.
        ks (distinct (map #(mr-key env %) refs))
        ;; github-prs: refs that the GitHub issues API said are pull requests.
        prs (distinct github-prs)
        known (select-keys open-mrs (concat ks prs))
        ks (remove known ks)
        prs (remove known prs)]
    (merge
     known
     (if-not host
       (into {} (map (fn [k] [k {:error "no git host configured (:git-host :adapter)"}]) ks))
       (cached env :mrs ks
               (fn [need] (zipmap need (http/pmap-pool (:mr-info host) need)))))
     (when (seq prs)
       (let [h (github-pr-host env)]
         (cached env :mrs prs (fn [need] (zipmap need (http/pmap-pool (:mr-info h) need)))))))))

(defn- unpack
  "A cached list answer back as its tickets, failing the way the live call would."
  [v]
  (cond
    (:uncached v) (u/fail! u/exit-unavailable "no cached answer for this query (run without -q)")
    (:error v) (u/fail! u/exit-error (:error v))
    :else v))

(defn query!
  "The tickets of a native query (or `mine` when q is nil), with :cached-at when from the cache.
  Returns {:tickets [...] :cached-at ms-or-nil}. Exit 2 offline without a cached answer."
  [{:keys [tickets] :as env} q]
  (when-not tickets
    (u/fail! u/exit-error "no ticket system configured: set :tickets :adapter in config.edn"))
  (let [k (if (some? q) (pr-str q) "mine")
        v (get (cached env :queries [k]
                       (fn [_] {k {:tickets (if (some? q)
                                              ((:search tickets) q {:notes? true})
                                              ((:mine tickets) {:notes? true}))}}))
               k)
        v (unpack v)]
    {:tickets (:tickets v) :cached-at (:cached-at v)}))

(defn my-mrs!
  "The user's open merge requests, as {:mrs [...] :cached-at}. When reviewing? is true,
  list requests the user reviews instead of requests the user authored."
  [{:keys [host] :as env} reviewing?]
  (when-not host
    (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
  (let [k (mr-query-keys reviewing?)
        fetch (if reviewing? (:my-review-mrs host) (:my-open-mrs host))
        v (unpack (get (cached env :queries [k] (fn [_] {k {:mrs (fetch)}})) k))]
    {:mrs (:mrs v) :cached-at (:cached-at v)}))

;; ------------------------------------------------------------- display

(defn ticket-done? [t] (= :done (:status-category t)))

(defn mr-closed? [m] (#{:merged :closed} (:state m)))

(defn mr-state-text
  "`MERGED 2026-12-05`, `opened`, `opened (draft)`, `closed`, `not found`, `unreadable`, or
  `not cached`."
  [m]
  (cond
    (:uncached m) "not cached"
    (:missing m) "not found"
    (:error m) "unreadable"
    (= :merged (:state m)) (str "MERGED" (when-let [d (:merged-at m)] (str " " (subs (str d) 0 (min 10 (count (str d)))))))
    (= :closed (:state m)) "closed"
    :else (str "opened" (when (:draft m) " (draft)"))))

(defn ticket-state-text
  "The ticket's status name, or `not found`, `unreadable`, `not cached`."
  [t]
  (cond
    (:uncached t) "not cached"
    (:missing t) "not found"
    (:error t) "unreadable"
    :else (str (:status t))))
