(ns taskdock.githost.import-reviews
  "Discover live review candidates and turn them into local queue items.
  Discovery reads the same adapter rows as mrs --reviewing, bypassing its cache.
  The batch runner still checks eligibility and pins the heads at execution time."
  (:require [clojure.string :as str]
            [taskdock.batch.plan :as plan]
            [taskdock.batch.review-history :as history]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.githost.core :as host]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u])
  (:import [java.net URI]))

(defn- checkouts [ws info]
  ;; Inspect each registered origin once. A missing or unrelated origin is
  ;; common in a shared resource list. Never put its raw URL in a result.
  (reduce-kv (fn [index checkout dir]
               (if-let [project (when (and (not= "none" checkout) (= checkout (str/trim checkout))
                                           (not (re-find #"[\r\n]" checkout)))
                                  (try (plan/origin-project! info dir)
                                       (catch clojure.lang.ExceptionInfo _ nil)))]
                 (update index project (fnil conj []) checkout)
                 index))
             {} (config/repo-dirs ws)))

(defn- browser-ref
  "Read the project relative to the configured web root. The root can itself
  have several path components. Never persist credentials from a malformed link."
  [{:keys [kind host port path-prefix]} url]
  (when-let [uri (when (string? url)
                   (try (URI. url) (catch java.net.URISyntaxException _ nil)))]
    (let [scheme (.getScheme uri)
          path (.getPath uri)
          prefix (str path-prefix "/")
          p (.getPort uri)]
      (when (and (#{"http" "https"} scheme) (= host (some-> uri .getHost str/lower-case))
                 (= port (when-not (or (= -1 p) (= p (if (= "https" scheme) 443 80))) (str p)))
                 (nil? (.getUserInfo uri)) (nil? (.getRawQuery uri)) (nil? (.getFragment uri))
                 (str/starts-with? path prefix))
        (let [pattern (case kind
                        :gitlab #"([\w.-]+(?:/[\w.-]+)+)/-/merge_requests/([1-9]\d*)/?"
                        :github #"([\w.-]+/[\w.-]+)/pull/([1-9]\d*)/?")]
          (when-let [[_ repo number] (re-matches pattern (subs path (count prefix)))]
            (str repo (if (= :gitlab kind) "!" "#") number)))))))

(defn- result-row [adapter info mr]
  (let [url-ref (browser-ref info (:url mr))
        ;; GitLab can omit references.full and return only !N in the list.
        iid (some->> (:ref mr) (re-matches #"!(\d+)") second parse-long)
        ref (or ((:ref-key adapter) (:ref mr))
                (when (and iid (str/ends-with? (str url-ref) (str "!" iid))) url-ref))
        {:keys [repo project num]} ((:parse-ref adapter) ref)]
    (cond-> (assoc (select-keys mr [:review-state :review-reasons])
                   :host (history/authority info)
                   :reviewer-id (:reviewer-id (meta mr))
                   :activity (:activity (meta mr))
                   :request (:request (meta mr))
                   :listed-sha (:sha (meta mr))
                   :ref ref :repo (or repo project) :number (or num iid))
      (and url-ref ref (= (str/lower-case ref) (str/lower-case url-ref)))
      (assoc :url (:url mr)))))

(defn- skip [row reason]
  (assoc row :action :skip :reason reason))

(defn- api-error [row exception]
  ;; Status is safe to retain for offline reports. Exception text can
  ;; contain a server response or a local path.
  (let [status (http/status-of exception)]
    (cond-> (skip row :api-error)
      status (assoc :http-status status))))

(defn- review-skip [{:keys [review-state error]}]
  (if error
    :api-error
    (case review-state
      (:requested :re-check :changes-requested :waiting-on-author) nil
      :approved review-state
      :unknown-review-state)))

(defn- candidate [adapter info origins baselines mr]
  (let [{:keys [repo number reviewer-id] :as row} (result-row adapter info mr)
        key (when repo (history/review-key info reviewer-id repo number))]
    ;; Only a prior assessment justifies probing a waiting MR for a target
    ;; change. An unrelated waiting MR may have no local checkout at all.
    (if-let [reason (or (review-skip mr)
                        (when-let [reason (history/skip-reason nil row)]
                          (when-not (contains? @baselines key) reason)))]
      (skip row reason)
      (cond
        (not (and repo (pos-int? number))) (skip row :unsupported-repository)
        (and (:url mr) (not (:url row))) (skip row :invalid-url)
        :else
        (let [matches (get @origins (str/lower-case repo))]
          (case (count matches)
            0 (skip row :no-checkout)
            1 (assoc row :checkout (first matches) :review-key key)
            (skip row :ambiguous-checkout)))))))

(defn- revision [adapter info {:keys [ref reviewer-id listed-sha] :as row}]
  ;; The list doesn't reliably include both revisions or the fork identity.
  ;; Fetch only candidates, and keep descriptions and other private fields out.
  (let [{:keys [state same-project? sha target-sha url missing error] :as mr}
        ((:mr-fields adapter) ref)
        key (str/lower-case ref)
        link (or url (:url row))]
    (cond
      (or missing error) (skip row :api-error)
      (not= :opened state) (skip row :not-open)
      (not= key (some-> ((:ref-key adapter) (:ref mr)) str/lower-case)) (skip row :repository-changed)
      (not= key (some-> (browser-ref info link) str/lower-case)) (skip row :invalid-url)
      (not same-project?) (skip (assoc row :url link) :unsupported-repository)
      (not-every? #(re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str %)) [sha target-sha])
      (skip (assoc row :url link) :missing-revision)
      (or (not (pos-int? reviewer-id)) (not (:activity row))) (skip row :api-error)
      (and listed-sha (not= listed-sha sha)) (skip row :revision-changed)
      ((:pending-review? adapter) ref reviewer-id) (skip row :pending-review)
      :else (assoc row :url link :sha sha :target-sha target-sha :target (:target mr)))))

(defn- unique-candidates [rows]
  ;; Changes during pagination can put the same request on two pages. Both
  ;; would otherwise see an empty queue when planning the first import.
  (loop [[row & more] rows seen #{} results []]
    (if row
      (let [key (:review-key row)]
        (cond
          (:reason row) (recur more seen (conj results row))
          (seen key) (recur more seen (conj results (skip row :duplicate)))
          :else (recur more (conj seen key) (conj results row))))
      results)))

(defn- discover [ws adapter info mrs]
  (let [origins (delay (checkouts ws info))
        baselines (delay (history/baselines ws))
        rows (unique-candidates (mapv #(candidate adapter info origins baselines %) mrs))
        details (http/pmap-pool #(if (:reason %) % (revision adapter info %)) rows)]
    (mapv (fn [row result]
            (if (http/failed? result) (api-error row (:ex result)) result))
          rows details)))

(defn- review-link [{:keys [ref repo number]}]
  ;; GitHub's #N search key also names an issue. Related must contain an
  ;; unambiguous PR ref that the existing-MR runner can parse offline.
  (if (str/includes? ref "#") (str repo "/pull/" number) ref))

(defn- review-fields [{:keys [host repo number url sha target-sha review-state review-reasons
                              reviewer-id activity request target review-key]}]
  [["Review host" host] ["Review repo" repo] ["Review number" (str number)]
   ["Review instance" (second review-key)] ["Review reviewer" (str reviewer-id)]
   ["Review activity" activity] ["Review request" (or request "-")]
   ["Review target branch" (or target "-")]
   ["Review URL" url] ["Review head" sha] ["Review target" target-sha]
   ["Review state" (name review-state)]
   ["Review reasons" (if (seq review-reasons)
                       (str/join ", " (for [[k v] (sort review-reasons)] (str (name k) "=" v)))
                       "-")]])

(defn- review-item [ws row]
  (let [link (review-link row)
        instructions (get-in ws [:config :git-host :review-instructions])]
    {:title (str "Review " link)
     :fields (into [["Added" (u/date-str)] ["Related" link] ["Waits on" "-"]
                    ["Resources" "none"] ["Checkout" (:checkout row)]
                    ["Needs from the user" "None known"]
                    ["Done when" "Report the reviewed revision and findings, including any remaining uncertainty."]]
                   (cmd/new-extra-fields! ws (review-fields row)))
     :prompt (str "Review " link " and its discussion. Check the diff for defects, regressions and missing tests. "
                  "Revisit prior feedback and replies even when the head has not changed. "
                  "Leave the checkout unchanged and report findings locally."
                  (when-not (str/blank? instructions) (str "\n\n" instructions)))}))

(defn- changed-snapshot? [observed it row]
  ;; The host reads run outside the write lock. Two imports of the same
  ;; snapshot can share an ID, but a slow response must not roll back a
  ;; different snapshot written while we were reading the host.
  (let [doc (:doc it)]
    (and (not= doc (get observed (:id it)))
         (some (fn [[k v]] (not= v (item/field doc k))) (review-fields row)))))

(defn- plan-row [ws adapter existing baselines observed {:keys [checkout review-key] :as row}]
  (if (:reason row)
    row
    (let [[it & more] (existing review-key)
          reason (history/skip-reason (baselines review-key) row)]
      (cond
        reason (skip row reason)
        more (skip row :multiple-review-items)
        (nil? it) (assoc row :action :create :item (review-item ws row))
        (not= :open (:state it)) (skip row :review-in-progress-or-blocked)
        (or (not= checkout (:checkout it))
            (not= (str/lower-case (:ref row)) (some-> ((:ref-key adapter) (:related it)) str/lower-case))
            (not= (str/lower-case (:url row)) (some-> (item/field (:doc it) "Review URL") str/lower-case)))
        (skip row :review-item-changed)
        (:needs it) (skip row :unanswered-questions)
        (changed-snapshot? observed it row) (skip row :concurrent-import)
        :else (do
                (doseq [[k v] (review-fields row)] (cmd/check-field-value! ws k v))
                (assoc row :action :reuse :id (:id it) :path (:path it) :doc (:doc it)))))))

(defn- apply-row! [ws {:keys [action id item doc] :as row}]
  (case action
    :create (let [id (files/new-id! ws)
                  it (files/create-item! ws id (item/new-item-text (assoc item :id id)))]
              (assoc row :action :created :id id :path (:path it)))
    :reuse (do
             ;; Recheck under the item lock. Keep edits, answers and the
             ;; original prompt intact when refreshing the discovery snapshot.
             (files/rewrite! ws id
                             {:states #{:open} :verb "import-reviews"
                              :update (fn [current]
                                        (when-not (= doc current)
                                          (u/fail! u/exit-conflict (str id " changed during import")))
                                        (reduce (fn [d [k v]] (item/set-field d k v))
                                                current (review-fields row)))})
             (assoc row :action :reused))
    row))

(defn- live-reviews [ws]
  ;; A claim can move an item after the directory scan. Look it up again by
  ;; ID if the old path disappeared, so a moving item cannot look absent.
  (->> (files/item-entries ws)
       (filter #(deps/live-states (:state %)))
       (keep #(or (files/load-entry ws %) (files/find-item ws (:file-id %))))
       (filter history/item-key)
       (group-by history/item-key)))

(defn- select-reviews [ws adapter rows observed draft?]
  (let [existing (live-reviews ws)
        baselines (history/baselines ws)
        ;; Validate every proposed item before reserving any IDs.
        plans (mapv #(plan-row ws adapter existing baselines observed %) rows)]
    (mapv #(dissoc (if draft? % (apply-row! ws %)) :item :doc) plans)))

(defn- report [results draft?]
  (let [ids (into [] (keep :id) results)
        failed? (some #(= :api-error (:reason %)) results)]
    (doseq [{:keys [ref reason http-status]} results :when (#{:api-error :unknown-review-state} reason)]
      (u/warn! (str (or ref "review discovery") ": " (name reason)
                    (when http-status (str " (" http-status ")")))))
    {:data {:draft draft? :selected-ids ids :results results}
     :text (str/join "\n"
                     (concat (for [{:keys [ref action checkout id reason path]} results]
                               (str/join "  " (remove nil? [(name action) (or ref "-") checkout id
                                                            (some-> reason name) path])))
                             [(str "selected IDs: " (if (seq ids) (str/join "," ids) "-"))]))
     :exit (if failed? u/exit-error u/exit-ok)}))

(defn import-reviews
  "Preview or import live reviews for the configured account. Only imports
  serialize the local scan and writes. Never hold a lock across network reads."
  [ctx draft?]
  (when (get-in ctx [:opts :q])
    (u/fail! u/exit-error "mr import-reviews needs live data. Run without -q"))
  (let [ws (cmd/ws! ctx)
        cfg (get-in ws [:config :git-host])
        adapter (or (host/adapter cfg)
                    (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
        info (plan/parse-git-host-config! cfg)
        observed (into {} (map (juxt :id :doc)) (mapcat val (live-reviews ws)))
        mrs (try ((:review-candidates adapter)) (catch Exception e e))]
    (if (instance? Exception mrs)
      (report [(api-error {:host (history/authority info)} mrs)] draft?)
      (let [rows (discover ws adapter info mrs)
            results (cond
                      (every? :reason rows) rows
                      draft? (select-reviews ws adapter rows observed true)
                      :else (files/with-item-write ws "import-reviews" 30000
                              #(select-reviews ws adapter rows observed false)))]
        (report (mapv #(dissoc % :review-key :listed-sha :target) results) draft?)))))
