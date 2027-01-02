(ns taskdock.githost.import-reviews
  "Discover live review candidates and turn them into local queue items.
  Discovery reads the same adapter rows as mrs --reviewing, bypassing its cache.
  The batch runner still checks eligibility and pins the heads at execution time."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.batch.plan :as plan]
            [taskdock.batch.review-history :as history]
            [taskdock.batch.review-notify :as notify]
            [taskdock.batch.review-tests :as tests]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.fsx :as fsx]
            [taskdock.ids :as ids]
            [taskdock.githost.core :as host]
            [taskdock.githost.review-groups :as groups]
            [taskdock.githost.review-ref :as review-ref]
            [taskdock.http :as http]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn- checkouts [ws info]
  ;; Inspect each registered origin once. A missing or unrelated origin is
  ;; common in a shared resource list. Never put its raw URL in a result.
  (reduce-kv (fn [index checkout dir]
               (if-let [project (when (and (not= "none" checkout) (= checkout (str/trim checkout))
                                           (not (re-find #"[\r\n]" checkout)))
                                  (try (plan/origin-project! info dir)
                                       (catch clojure.lang.ExceptionInfo _ nil)))]
                 (let [folder (str/lower-case (str (fs/file-name dir)))
                       preferred? (= folder (last (str/split project #"/")))]
                   (update index project (fnil conj (sorted-set)) [(if preferred? 0 1) checkout dir]))
                 index))
             {} (config/repo-dirs ws)))

(defn- result-row [adapter info mr]
  (let [url-ref (review-ref/browser-ref info (:url mr))
        ;; GitLab can omit references.full and return only !N in the list.
        iid (some->> (:ref mr) (re-matches #"!(\d+)") second parse-long)
        ref (or ((:ref-key adapter) (:ref mr))
                (when (and iid (str/ends-with? (str url-ref) (str "!" iid))) url-ref))
        {:keys [repo project num]} ((:parse-ref adapter) ref)]
    (cond-> (assoc (select-keys mr [:review-state :review-reasons])
                   :host (review-ref/authority info) :instance (review-ref/instance info)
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
        key (when repo (review-ref/review-key info reviewer-id repo number))]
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
        (if-let [matches (seq (get @origins (str/lower-case repo)))]
          (cond-> (assoc row :checkout (second (first matches)) :review-key key
                         :matching-checkouts (into {} (map #(subvec % 1)) matches))
            (and (:previous-revision (meta mr)) (not (contains? @baselines key)))
            (assoc :previous-revision (:previous-revision (meta mr))))
          (skip row :no-checkout))))))

(defn- revision [adapter info {:keys [ref reviewer-id listed-sha] :as row}]
  ;; The list doesn't reliably include both revisions or the fork identity.
  ;; Fetch only candidates, and keep descriptions and other private fields out.
  (let [{:keys [state same-project? sha target-sha url missing error] :as mr}
        ((:mr-fields adapter) ref)
        key (str/lower-case ref)
        link (or url (:url row))
        tip (delay (if-let [lookup (:review-target-sha adapter)]
                     (when-not (str/blank? (:target mr)) (lookup (:repo row) (:target mr)))
                     target-sha))]
    (cond
      (or missing error) (skip row :api-error)
      (not= :opened state) (skip row :not-open)
      (not= key (some-> ((:ref-key adapter) (:ref mr)) str/lower-case)) (skip row :repository-changed)
      (not= key (some-> (review-ref/browser-ref info link) str/lower-case)) (skip row :invalid-url)
      (not same-project?) (skip (assoc row :url link) :unsupported-repository)
      (not-every? #(re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" (str %)) [sha @tip])
      (skip (assoc row :url link) :missing-revision)
      (or (not (pos-int? reviewer-id)) (not (:activity row))) (skip row :api-error)
      (and listed-sha (not= listed-sha sha)) (skip row :revision-changed)
      (and (not (:context-only row)) ((:pending-review? adapter) ref reviewer-id)) (skip row :pending-review)
      ;; Resolve optional host history before taking the item write lock.
      ;; If that evidence is unavailable, keep the request eligible.
      :else (cond-> (assoc row :url link :sha sha :target-sha @tip :target (:target mr)
                           :source (:source mr) :title (:title mr) :text (:text mr) :diff-refs (:diff-refs mr))
              (:previous-revision row)
              (update :previous-revision #(try (force %) (catch Exception _ nil)))))))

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

(defn- previous-peers [adapter info origins baselines rows]
  ;; A completed peer can disappear from the review list or have pending
  ;; drafts. Bring back only unchanged, live code. Never promote it to work.
  (let [listed (set (map :ref (remove :reason rows)))
        peers (distinct (mapcat #(get-in @baselines [(:review-key %) :peers]) (remove :reason rows)))]
    (for [{:keys [review-key ref repo] :as peer} peers
          :when (not (listed ref))
          :let [old (get-in @baselines [review-key :snapshot])
                matches (get @origins (str/lower-case repo))]
          :when (and old (seq matches))
          :let [row (merge peer (select-keys old [:activity :request])
                           {:number (parse-long (last review-key)) :context-only true
                            :checkout (second (first matches)) :matching-checkouts (into {} (map #(subvec % 1)) matches)})
                live (try (revision adapter info row) (catch Exception _ nil))]
          :when (and live (= old (history/snapshot live)))]
      live)))

(defn- discover [ws adapter info mrs]
  (let [origins (delay (checkouts ws info))
        baselines (delay (history/baselines ws))
        rows (unique-candidates (mapv #(candidate adapter info origins baselines %) mrs))
        details (http/pmap-pool #(if (:reason %) % (revision adapter info %)) rows)
        current (mapv (fn [row result]
                        (if (http/failed? result) (api-error row (:ex result)) result))
                      rows details)]
    (into current (previous-peers adapter info origins baselines current))))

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

(defn- resource-field [{:keys [resources]}]
  (if (seq resources) (str/join ", " resources) "none"))

(defn- review-item [ws row]
  (let [link (or (:links-text row) (review-link row))
        instructions (get-in ws [:config :git-host :review-instructions])]
    {:title (str "Review " link)
     :fields (into [["Added" (u/date-str)] ["Related" link] ["Waits on" (or (item/field (:schedule row) "Waits on") "-")]
                    ["Resources" (resource-field row)] ["Checkout" (:checkout row)]
                    ["Needs from the user" "None known"]
                    ["Done when" "Report the reviewed revision and findings, including any remaining uncertainty."]]
                   (cond-> (cmd/new-extra-fields! ws (or (:fields row) (review-fields row)))
                     (:group? row) (conj ["Taskdock review group" "v1"])
                     (item/field (:schedule row) "Not before")
                     (conj ["Not before" (item/field (:schedule row) "Not before")])))
     :prompt (str "Review " link " and its discussion. Check the diff for defects, regressions and missing tests. "
                  "Revisit prior feedback and replies even when the head has not changed. "
                  "Leave the checkout unchanged and report findings locally."
                  (when-not (str/blank? instructions) (str "\n\n" instructions)))}))

(defn- member [row]
  (cond-> (assoc (select-keys row [:review-key :ref :checkout :url :sha :target-sha :source :target
                                   :activity :request :review-state :review-reasons :review-base])
                 :link (review-link row))
    (:reason row) (assoc :context true)))

(defn- changed-snapshot? [observed it row]
  ;; The host reads run outside the write lock. Two imports of the same
  ;; snapshot can share an ID, but a slow response must not roll back a
  ;; different snapshot written while we were reading the host.
  (let [doc (:doc it)]
    (and (not= doc (get observed (:id it)))
         (if-let [old (:member it)]
           (not= (history/snapshot old) (history/snapshot row))
           (some (fn [[k v]] (not= v (item/field doc k))) (review-fields row))))))

(defn- plan-row [ws adapter existing baselines observed {:keys [matching-checkouts review-key] :as row}]
  (if (:reason row)
    row
    (let [[it & more] (existing review-key)
          ;; Reimport may add a new mapping. Never drop an operator's explicit locks.
          row (assoc row :resources (vec (distinct (concat (:resources it) (tests/resources ws row)))))
          repo (matching-checkouts (if it (:checkout it) (:checkout row)))
          reason (history/discovery-skip-reason repo (baselines review-key) row)]
      (cond
        (:context-only row) (skip row (if (= reason :already-reviewed) reason :not-selected))
        reason (skip row reason)
        more (skip row :multiple-review-items)
        (nil? it) (assoc row :action :create)
        (not= :open (:state it)) (skip row :review-in-progress-or-blocked)
        ;; Keep the live item's checkout even if a preferred clone appeared later.
        (or (not (contains? matching-checkouts (:checkout it)))
            (not= (str/lower-case (:ref row)) (some-> ((:ref-key adapter) (first (item/related-entries (:related it)))) str/lower-case))
            (not= (str/lower-case (:url row)) (some-> (or (get-in it [:member :url]) (item/field (:doc it) "Review URL")) str/lower-case)))
        (skip row :review-item-changed)
        (:needs it) (skip row :unanswered-questions)
        (changed-snapshot? observed it row) (skip row :concurrent-import)
        :else (do
                (doseq [[k v] (review-fields row)] (cmd/check-field-value! ws k v))
                (assoc row :action :reuse :index (:index it) :checkout (:checkout it)
                       :context-refs (set (map :ref (filter :context (history/members it))))
                       :id (:id it) :path (:path it) :doc (:doc it) :original it))))))

(defn- refresh-links [doc {:keys [original links-text peers checkout]}]
  (let [old (history/members original)
        previous (item/render-related (map :link old))
        extras (remove (set (map :link old)) (item/related-entries (item/field doc "Related")))
        related (distinct (concat (when old (item/related-entries links-text)) extras peers))]
    (cond-> doc
      (or old (seq peers)) (item/set-field "Related" (item/render-related related))
      (and old (not= previous links-text))
      (-> (item/remove-field "Review members")
          (item/remove-field "Taskdock review group")
          (item/set-field "Checkout" checkout))
      (and old (= (:title original) (str "Review " previous))) (item/replace-title (str "Review " links-text))
      (and old (not= previous links-text)
           (str/starts-with? (item/prompt doc) (str "Review " previous " and its discussion.")))
      (item/replace-prompt (str "Review " links-text (subs (item/prompt doc) (+ 7 (count previous))))))))

(defn- apply-row! [ws {:keys [action id item doc] :as row}]
  (case action
    :create (let [it (files/create-item! ws id (item/new-item-text (assoc item :id id)))]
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
                                                (cond-> (refresh-links current row)
                                                  (:group? row) (item/set-field "Taskdock review group" "v1")
                                                  (not (:review-base row)) (item/remove-field "Review base")
                                                  (not= (:resources row) (files/split-names (item/field current "Resources")))
                                                  (item/set-field "Resources" (resource-field row)))
                                                (:fields row)))})
             (assoc row :action :reused))
    row))

(defn- live-reviews [ws]
  ;; A claim can move an item after the directory scan. Look it up again by
  ;; ID if the old path disappeared, so a moving item cannot look absent.
  (->> (files/item-entries ws)
       (filter #(deps/live-states (:state %)))
       (keep #(or (files/load-entry ws %) (files/find-item ws (:file-id %))))
       (mapcat (fn [it]
                 (if-let [members (history/members it)]
                   (for [[i m] (map-indexed vector members)
                         :when (not (:context m))]
                     (assoc it :member m :index i :checkout (:checkout m)
                            :related (when (some #{(:link m)} (item/related-entries (:related it))) (:link m))))
                   [it])))
       (filter history/item-key)
       (group-by history/item-key)))

(defn- prepare-group [ws {:keys [rows links] :as group}]
  (let [first-row (first rows)
        members (mapv member rows)
        fields (if (next members)
                 [["Review members" (json/generate-string members)]]
                 (cond-> (review-fields first-row)
                   (:review-base first-row) (conj ["Review base" (:review-base first-row)])))
        resources (vec (distinct (mapcat :resources rows)))
        row (assoc first-row :resources resources :fields fields :group? (boolean (next members))
                   :links-text (item/render-related (map :link members)))]
    (doseq [[k v] fields] (cmd/check-field-value! ws k v))
    (assoc group :row (cond-> row (= :create (:action row)) (assoc :item (review-item ws row)))
           :preview (when (or (next members) (seq links))
                      {:members (mapv #(select-keys % [:ref :url :context :review-base]) members)
                       :links links :lines (:lines group)}))))

(defn- link-group [ids {:keys [row related] :as group}]
  (let [row (update row :id force)
        peers (vec (sort (distinct (keep #(force (ids %)) related))))
        row (cond-> (assoc row :peers peers)
              (and (:item row) (seq peers))
              (update-in [:item :fields] (fn [fields]
                                           (mapv (fn [[k v]]
                                                   [k (if (= k "Related")
                                                        (item/render-related (concat (item/related-entries v) peers))
                                                        v)]) fields))))]
    (assoc group :row row)))

(defn- apply-group! [ws draft? {:keys [rows row preview]}]
  (let [peers (:peers row)
        result (if draft? row (apply-row! ws row))]
    (for [r rows :when (not (:reason r))]
      (cond-> (merge r (select-keys result [:action :id :path :resources]))
        preview (assoc :group (assoc preview :related peers))))))

(defn- complete-plans [plans]
  ;; A skipped or missing peer may carry a newer snapshot. Keep the whole
  ;; document untouched until every active member can be refreshed together.
  (let [reused (group-by :id (filter #(= :reuse (:action %)) plans))]
    (mapv (fn [{:keys [original id] :as row}]
            (if-let [members (and original (history/members original))]
              (if (= (set (map :review-key (remove :context members)))
                     (set (map :review-key (reused id))))
                row
                (skip (dissoc row :id :path) :incomplete-group))
              row))
          plans)))

(defn- journal [ws]
  (fs/path (files/ids-dir ws) ".review-split.json"))

(defn- recover-split! [ws]
  ;; Before the original's atomic rewrite it still owns every split
  ;; review. Afterwards even a claim or an edit to Related is harmless.
  (when-let [text (fsx/read-regular-text-nofollow (journal ws))]
    (let [{:keys [parent children moved]} (json/parse-string-strict text true)]
      (when-not (every? ids/parse-key (cons parent (map :id children)))
        (u/fail! u/exit-manual "invalid review split journal"))
      (files/with-item-write ws parent 30000
        (fn []
          (let [it (files/get-item! ws parent)
                keys-held (set (cons (history/item-key it)
                                     (map :review-key (remove :context (history/members it)))))
                retained (filter keys-held moved)]
            (when (and (seq retained) (not= (count retained) (count moved)))
              (u/fail! u/exit-manual "partial review split, inspect the original group"))
            (when (empty? retained)
              (doseq [{:keys [id text]} children :when (not (files/find-item ws id))]
                (files/create-item! ws id text)))
            (fsx/delete! (journal ws))))))))

(defn- apply-batches! [ws draft? ids batches]
  (let [splits (group-by #(get-in % [:row :split-from]) batches)]
    (mapcat
     (fn [batch]
       (let [batch (link-group ids batch)
             id (get-in batch [:row :id])
             children (when id (mapv #(link-group ids %) (splits id)))]
         (if (or draft? (empty? children))
           (apply-group! ws draft? batch)
           (files/with-item-write ws id 30000
             (fn []
               ;; Journal the exact creations before committing the split.
               ;; A claim or edit before this lock must abort all children.
               (let [pending (mapv (fn [{{:keys [id item]} :row}]
                                     {:id id :text (item/new-item-text (assoc item :id id))})
                                   children)
                     moved (mapv :review-key (remove :reason (mapcat :rows children)))
                     parent (update-in batch [:row :peers] #(distinct (concat % (map :id pending))))]
                 (fsx/atomic-write! (journal ws) (json/generate-string {:parent id :children pending :moved moved}))
                 (let [result (apply-group! ws false parent)
                       created (mapv #(apply-group! ws false %) children)]
                   (fsx/delete! (journal ws))
                   (concat result (mapcat identity created)))))))))
     (if draft? batches (splits nil)))))

(defn- select-reviews [ws adapter rows observed draft? limits evidence]
  (when-not draft? (recover-split! ws))
  (let [existing (live-reviews ws)
        baselines (history/baselines ws)
        plans (complete-plans (mapv #(plan-row ws adapter existing baselines observed %) rows))
        ;; Only reserve sibling IDs early for split items that need links.
        order (zipmap (map :ref (remove :reason plans)) (range))
        batches (->> (groups/groups limits evidence plans)
                     (sort-by #(apply min (keep (comp order :ref) (:rows %))))
                     (mapv #(prepare-group ws %)))
        batches (mapv #(if (or draft? (get-in % [:row :id])) %
                           (assoc-in % [:row :id] (delay (files/new-id! ws)))) batches)
        ids (into {} (for [{:keys [rows row]} batches r rows :when (not (:reason r))]
                       [(:ref r) (:id row)]))
        results (into {} (map (juxt :ref identity)) (apply-batches! ws draft? ids batches))]
    (mapv #(if (:reason %) % (results (:ref %))) plans)))

(defn- report [results draft?]
  (let [ids (vec (distinct (keep :id results)))
        failed? (some #(= :api-error (:reason %)) results)]
    (doseq [{:keys [ref reason http-status]} results :when (#{:api-error :unknown-review-state} reason)]
      (u/warn! (str (or ref "review discovery") ": " (name reason)
                    (when http-status (str " (" http-status ")")))))
    {:data {:draft draft? :selected-ids ids :results results}
     :text (str/join "\n"
                     (concat (for [{:keys [ref action checkout id reason path resources group]} results]
                               (str/join "  " (remove nil? [(name action) (or ref "-") checkout id
                                                            (when (seq resources) (str/join "," resources))
                                                            (some-> reason name) path
                                                            (when group (json/generate-string group))])))
                             [(str "selected IDs: " (if (seq ids) (str/join "," ids) "-"))]))
     :exit (if failed? u/exit-error u/exit-ok)}))

(defn import-reviews
  "Preview or import live reviews for the configured account. Only imports
  serialize the local scan and writes. Never hold a lock across network reads."
  [ctx draft?]
  (when (get-in ctx [:opts :q])
    (u/fail! u/exit-error "mr import-reviews needs live data. Run without -q"))
  (let [ws (cmd/ws! ctx)
        job (when-not draft? (get-in ctx [:opts :notify-empty]))
        _ (when job (notify/check-job-id! job))
        cfg (get-in ws [:config :git-host])
        adapter (or (host/adapter cfg)
                    (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
        info (plan/parse-git-host-config! cfg)
        limits (groups/limits cfg)
        observed (into {} (map (juxt :id :doc)) (mapcat val (live-reviews ws)))
        mrs (try ((:review-candidates adapter)) (catch Exception e e))]
    (if (instance? Exception mrs)
      (report [(api-error {:host (review-ref/authority info)} mrs)] draft?)
      (let [rows (discover ws adapter info mrs)
            evidence (groups/evidence adapter (get-in ws [:config :tickets]) rows)
            results (cond
                      (every? :reason rows) rows
                      draft? (select-reviews ws adapter rows observed true limits evidence)
                      :else (files/with-item-write ws "import-reviews" 30000
                              #(select-reviews ws adapter rows observed false limits evidence)))
            response (report (mapv #(dissoc % :review-key :listed-sha :target :matching-checkouts :previous-revision
                                            :text :title :diff-refs :source :doc :original :index :context-refs :split-from :schedule)
                                   (remove :context-only results)) draft?)]
        (when job (notify/discovery! ctx job response))
        response))))
