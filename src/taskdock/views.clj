(ns taskdock.views
  "The read-only views that look at ticket systems and git hosts: `refs`, `tickets`, `mrs`,
  and the merge-request states in the BLOCKED part of `status`. They read live state through
  taskdock.lookups (cache, `-q`) and never write to a server.

  Each command takes the ctx of taskdock.commands and returns {:text :data :exit}."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.deps :as deps]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.lookups :as lk]
            [taskdock.report :as report]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn- env [ctx ws] (lk/env ws (get-in ctx [:opts :q])))

(defn- live-items [ws] (filter #(deps/live-states (:state %)) (files/load-all ws)))

(defn- cache-header
  "`(cached 3m ago)` when an answer came from the cache, else nil."
  [cached-at]
  (when cached-at (str "(cached " (lk/age-text cached-at) " ago)")))

;; ------------------------------------------------------------- refs

(defn item-refs
  "The live state of every ticket and MR ref in item it:
  {:tickets [{:ref :key :ticket}] :mrs [{:ref :key :mr}]}. A GitHub `owner/repo#N` that the
  issues API says is a pull request moves from :tickets to :mrs."
  [e it]
  (let [text (lk/item-text it)
        trefs (lk/ticket-refs e text)
        mrefs (lk/mr-refs e text)
        ts (lk/tickets! e trefs)
        trows (mapv (fn [r] (let [k (lk/ticket-key e r)] {:ref r :key k :ticket (get ts k)})) trefs)
        ;; The same PR can occur as an issue number and an explicit link.
        linked (set (map #(lk/mr-key e %) mrefs))
        prs (distinct (for [{:keys [key ticket]} trows :when (:pull-request ticket)
                            :let [pr (lk/github-pr-key e key)] :when (and pr (not (linked pr)))]
                        pr))
        ms (lk/mrs! e mrefs {:github-prs prs})]
    {:tickets (vec (remove #(get-in % [:ticket :pull-request]) trows))
     :mrs (vec (concat (map (fn [r]
                              (let [k (lk/mr-key e r)
                                    mr (get ms k)]
                                 ;; An unaliased GitLab slug gets its full path only from
                                 ;; the live or cached result. Keep the original display ref.
                                {:ref (if (= :github (get-in e [:host :kind])) k r)
                                 :key (if-let [full (:ref mr)] (lk/mr-key e full) k) :mr mr}))
                            mrefs)
                       (map (fn [key] {:ref key :key key :mr (get ms key)}) prs)))}))

(defn refs
  "`taskdock refs ID`: each ticket and MR ref of the item, with its live state."
  [ctx]
  (let [ws (cmd/ws! ctx)
        it (files/get-item! ws (cmd/canon! ws (cmd/arg! ctx 0 "ID")))
        e (env ctx ws)
        {:keys [tickets mrs]} (item-refs e it)
        rows (concat (for [{:keys [ref ticket]} tickets]
                       [[ref "ticket" (lk/ticket-state-text ticket) (u/truncate (or (:title ticket) "") 60) (or (:url ticket) "")]
                        (:error ticket)])
                     (for [{:keys [ref mr]} mrs]
                       [[ref "mr" (lk/mr-state-text mr) (u/truncate (or (:title mr) "") 60) (or (:url mr) "")]
                        (:error mr)]))]
    {:text (if (empty? rows)
             (str (:id it) ": no ticket or merge request refs")
             (str/join "\n" (mapcat (fn [line [_ err]] (cons line (when err [(str "    " err)])))
                                    (report/table (mapv first rows) "")
                                    rows)))
     :data {:id (:id it)
            :tickets (mapv (fn [{:keys [ref key ticket]}] (assoc (dissoc ticket :cached-at) :ref ref :key key)) tickets)
            :mrs (mapv (fn [{:keys [ref key mr]}] (assoc (dissoc mr :cached-at) :ref ref :key key)) mrs)}}))

;; ------------------------------------------------------------- tickets

(defn version-key
  "Sort key for versions: numeric parts compared as numbers (`9.10` after `9.9`); no version
  last."
  [v]
  (if (str/blank? v)
    [1 []]
    [0 (mapv #(if (re-matches #"\d+" %) [0 (parse-long %) ""] [1 0 %])
             (remove str/blank? (str/split v #"[^0-9A-Za-z]+|(?<=\d)(?=\D)|(?<=\D)(?=\d)")))]))

(defn- md-cell [s] (str/replace (str s) "|" "\\|"))

(defn- md-table [header rows]
  (str/join "\n" (concat [(str "| " (str/join " | " header) " |")
                          (str "|" (str/join "|" (repeat (count header) "---")) "|")]
                         (map #(str "| " (str/join " | " (map md-cell %)) " |") rows))))

(defn- mentions
  "{ticket-key [item ids]} over the live items."
  [e items]
  (reduce (fn [acc it]
            (reduce (fn [a r] (update a (lk/ticket-key e r) (fnil conj []) (:id it)))
                    acc (lk/ticket-refs e (lk/item-text it))))
          {} items))

(defn- ticket-order
  "In-progress tickets first, then by number."
  [t]
  [(if (= :in-progress (:status-category t)) 0 1) (ids/sort-key (:id t))])

(defn- source-text
  "A short name for a ticket system or git host config, for a block header: the adapter and
  its repo, project or URL."
  [c]
  (str/join " " (remove nil? [(some-> (:adapter c) name) (some c [:repo :project :base-url])])))

(defn- grouped
  "The view's workspaces whose config has a source (key, from ws->key; nil: none), grouped by
  that key in first-seen order. Without --all-workspaces: just this workspace, whatever its key,
  so the view fails as before when it has no source."
  [ctx ws->key]
  (if-not (get-in ctx [:opts :all-workspaces])
    [[(cmd/ws! ctx)]]
    (let [groups (u/group-in-order ws->key (filter ws->key (cmd/view-workspaces ctx)))]
      ;; No workspace has one: the single-workspace error of this workspace (or of the first).
      (if (seq groups) groups [[(or (:ws ctx) (first (cmd/view-workspaces ctx)))]]))))

(defn- in-blocks
  "Run view (group -> {:text :data}) on each group. Without --all-workspaces: the one group's
  result. With it: a header per group (its workspaces and source) over its text, and :data a
  vector of the groups' data, each with :workspaces."
  [ctx groups source view]
  (if-not (get-in ctx [:opts :all-workspaces])
    (view (first groups))
    (let [per (mapv (fn [g] [g (view g)]) groups)]
      {:text (str/join "\n\n" (for [[g r] per]
                                (str (cmd/group-header (map :name g) (source (first g))) "\n" (:text r))))
       :data (mapv (fn [[g r]] (assoc (:data r) :workspaces (mapv :name g))) per)})))

(defn- tickets-query
  "The query tickets runs in ws: --query, else the workspace's :tickets :query (nil: mine)."
  [ctx ws]
  (or (get-in ctx [:opts :query]) (get-in ws [:config :tickets :query])))

(defn- ticket-line
  "Use the mapped release line or the project name in project mode, else the target version."
  [{:keys [group-by project-lines]} ticket]
  (if (= :project group-by)
    (let [project (:project ticket)]
      (get project-lines project (or project "")))
    (or (:version ticket) "")))

(defn- tickets-of
  "The tickets view of workspaces that share a ticket config and query: the query runs once,
  and each ticket lists the items of every workspace that covers it."
  [ctx group]
  (let [ws (first group)
        e (env ctx ws)
        {:keys [opts]} ctx
        q (tickets-query ctx ws)
        {ts :tickets cached-at :cached-at} (lk/query! e q)
        ;; Each workspace reads its items' refs with its own config, as `refs` would.
        per-ws (mapv (fn [w] [(env ctx w) (live-items w)]) group)
        ment (apply merge-with into (map (fn [[ew items]] (mentions ew items)) per-ws))
        wanted (not-empty (u/split-lists (:versions opts)))
        tcfg (:tcfg e)
        missing-label (if (= :project (:group-by tcfg)) "no project" "no version")
        by-v (group-by #(ticket-line tcfg %) ts)
        shown (if wanted (distinct wanted) (sort-by version-key (keys by-v)))
        hidden (when wanted (sort-by version-key (remove (set wanted) (keys by-v))))
        part1 (for [v shown
                    :let [vts (sort-by ticket-order (get by-v v))]]
                {:version v
                 :tickets (mapv (fn [t] (assoc (dissoc t :cached-at) :items (get ment (lk/ticket-key e (:id t)) []))) vts)})
        ;; Part 2: live items whose ticket refs are all done or closed. Their tickets need not
        ;; be in the query, so they are looked up on their own.
        done-items (vec (for [[ew items] per-ws
                              :let [irefs (into {} (map (fn [it] [it (lk/ticket-refs ew (lk/item-text it))]) items))
                                    states (lk/tickets! ew (mapcat val irefs))]
                              it items
                              :let [rs (get irefs it)]
                              :when (and (seq rs)
                                         (every? #(lk/ticket-done? (get states (lk/ticket-key ew %))) rs))]
                          {:id (:id it) :title (:title it) :tickets rs}))
        text (str/join
              "\n\n"
              (concat
               (when-let [h (cache-header cached-at)] [h])
               (for [{:keys [version tickets]} part1]
                 (str "## " (if (= "" version) (str/capitalize missing-label) version)
                      ": " (count (remove lk/ticket-done? tickets)) " open"
                      (when (seq tickets)
                        (str "\n\n"
                             (md-table ["Ticket" "Status" "Last note" "Items" "Subject"]
                                       (for [t tickets]
                                         [(:id t) (:status t)
                                          (if-let [n (:last-note t)] (str (subs (str (:at n)) 0 (min 10 (count (str (:at n))))) " " (:author n)) "-")
                                          (if (seq (:items t)) (str/join ", " (:items t)) "-")
                                          (u/truncate (:title t) 90)]))))))
               (when (seq hidden)
                 [(str "Not shown: " (str/join ", " (map #(str (if (= "" %) missing-label %) " " (count (get by-v %))) hidden)))])
               [(str "## Items whose tickets are all done or closed: " (count done-items)
                     (when (seq done-items)
                       (str "\n\n" (md-table ["Item" "Tickets" "Title"]
                                             (map (juxt :id #(str/join ", " (:tickets %)) :title) done-items)))))]))]
    {:text text
     :data {:versions (vec part1) :not-shown (vec hidden) :done-items done-items
            :cached-at cached-at}}))

(defn tickets
  "`taskdock tickets [--versions 8.1,9.0] [--query Q] [--all-workspaces]`: the query's tickets
  (or yours) by target version or project line, with the items that cover them, then the items
  whose tickets are all done. `--versions` matches whole group names. In version mode a ticket
  counts under its first version only (README, Limits). --all-workspaces: one block per ticket
  config and query; workspaces without a ticket system are left out."
  [ctx]
  (let [tkey (fn [w] (let [c (get-in w [:config :tickets])]
                       (when (not= :none (:adapter c :none)) (assoc c :query (tickets-query ctx w)))))]
    (in-blocks ctx (grouped ctx tkey)
               (fn [w] (source-text (get-in w [:config :tickets])))
               #(tickets-of ctx %))))

;; ------------------------------------------------------------- mrs

(defn- counted [n one many] (when n (str n " " (if (= n 1) one many))))

(defn- re-check-text
  "Show reasons in a stable order even after a cache round trip."
  [{:keys [review-requested new-commits head-changed replies resolved-threads]}]
  (str "re-check: "
       (str/join ", " (keep identity [(when review-requested "review requested again")
                                      (counted new-commits "new commit" "new commits")
                                      (when head-changed "head changed")
                                      (counted replies "reply" "replies")
                                      (counted resolved-threads "resolved thread" "resolved threads")]))))

(defn- review-text [{:keys [review-state review-reasons]}]
  (case review-state
    :waiting-on-author "waiting on author"
    :re-check (re-check-text review-reasons)
    :changes-requested (str "changes-requested" (when review-reasons
                                                  (str " (" (re-check-text review-reasons) ")")))
    (name review-state)))

(defn- author-reason [{:keys [needs-you review-reasons reviewers hidden-reviewers]}]
  (if needs-you
    (let [{:keys [changes-requested open-threads general-comments conflicts failed-checks]} review-reasons]
      (str/join ", " (keep identity [(when changes-requested "changes requested")
                                     (counted open-threads "open thread" "open threads")
                                     (counted general-comments "general comment" "general comments")
                                     (when conflicts "merge conflict")
                                     (when failed-checks "failed checks")])))
    (cond
      hidden-reviewers "awaiting review"
      (empty? reviewers) "no reviewers"
      (every? #(= :approved (:state %)) reviewers) "all approved"
      (some #(= :unreviewed (:state %)) reviewers) "awaiting review"
      :else "no unanswered comments")))

(defn- author-text [{:keys [checks] :as m}]
  (str (author-reason m) (case checks
                           "unknown" ", checks unknown"
                           "none yet" ", no checks yet"
                           nil)))

(defn- unreadable-lines
  "MRs whose details the host refused, so nobody can tell from here who has to act."
  [rows]
  (when (seq rows)
    (cons (str "UNREADABLE (" (count rows) ")")
          (report/table (mapv (fn [{:keys [ref items title error]}]
                                [ref (if (seq items) (str/join "," items) "-") (u/truncate title 80)
                                 (u/truncate (str/replace error #"\s+" " ") 160)])
                              rows)
                        "  "))))

(defn- open-lines [all-rows reviewing?]
  (let [{unreadable true rows false} (group-by (comp boolean :error) all-rows)
        line (fn [{:keys [ref draft items title reviewers hidden-reviewers] :as m}]
               (cond-> [ref (if draft "draft" "opened")]
                 reviewing? (conj (review-text m))
                 true (conj (if (seq items) (str/join "," items) "-") (u/truncate title 80))
                 (not reviewing?) (conj (author-text m)
                                        (str/join ", " (concat
                                                        (for [{:keys [username state]} reviewers]
                                                          (str username " (" (name state) ")"))
                                                        (when hidden-reviewers
                                                          [(counted hidden-reviewers "unreadable reviewer"
                                                                    "unreadable reviewers")]))))))
        table #(report/table (mapv line %) "  ")]
    (concat
     (if reviewing?
       (table rows)
       (let [groups (group-by :needs-you rows)]
         (mapcat (fn [[key label]]
                   (let [ms (groups key)]
                     (cons (str label " (" (count ms) ")") (table ms))))
                 [[true "NEEDS YOU"] [false "WAITS ON THE REVIEWERS"]])))
     (unreadable-lines unreadable))))

(defn- completion-refs [it rows]
  ;; item-refs scans every field, including Produced MRs. Match the stored spelling
  ;; so a second mention under another alias cannot enter the summary.
  (if-let [produced (item/produced-mrs (:doc it))]
    (let [by-ref (into {} (map (juxt :ref identity)) rows)]
      (mapv by-ref produced))
    rows))

(defn- all-closed-items [refs-of]
  ;; Open items can mention earlier work or dependencies before work on the item begins.
  ;; Keep them in the open MR rows, but leave them out of this summary.
  (let [items (for [[it rows] refs-of
                    :when (#{:in-progress :blocked} (:state it))
                    :let [rs (completion-refs it rows)]
                    :when (and (seq rs) (every? #(lk/mr-closed? (:mr %)) rs))]
                {:id (:id it) :state (:state it) :title (:title it)
                 :mrs (mapv (fn [{:keys [ref mr]}] {:ref ref :state (lk/mr-state-text mr)}) rs)})]
    (vec (sort-by #(ids/sort-key (:id %)) items))))

(defn- all-closed-lines [items]
  (cons (str "ITEMS WITH ALL MRS MERGED OR CLOSED (" (count items) ")")
        (report/table (mapv (fn [{:keys [id state title mrs]}]
                              [id (name state) (u/truncate title 60)
                               (str/join ", " (map #(str (:ref %) " " (:state %)) mrs))])
                            items)
                      "  ")))

(defn- mrs-of
  "Open merge requests authored or reviewed by the user, with covering items from the group."
  [ctx group]
  (let [e (env ctx (first group))
        reviewing? (boolean (get-in ctx [:opts :reviewing]))
        {ms :mrs cached-at :cached-at} (lk/my-mrs! e reviewing?)
        known (into {} (map (fn [m] [(lk/mr-key e (:ref m)) m])) ms)
        ms (if (get-in ctx [:opts :hide-approved]) (remove #(= :approved (:review-state %)) ms) ms)
        ;; Each workspace reads its items' refs with its own config, as `refs` would.
        refs-of (into {} (for [w group
                               :let [ew (assoc (env ctx w) :open-mrs known)]
                               it (live-items w)]
                           [it (:mrs (item-refs ew it))]))
        ment (reduce (fn [acc [it rs]]
                       (reduce #(update %1 %2 (fnil conj []) (:id it)) acc (distinct (map :key rs))))
                     {} refs-of)
        rows (mapv (fn [m] (assoc (dissoc m :cached-at) :items (get ment (lk/mr-key e (:ref m)) []))) ms)
        closed (if reviewing? [] (all-closed-items refs-of))]
    {:text (str/join "\n"
                     (concat
                      (when-let [h (cache-header cached-at)] [h])
                      [(str (if reviewing? "OPEN MERGE REQUESTS FOR REVIEW (" "OPEN MERGE REQUESTS (")
                            (count rows) ")")]
                      (open-lines rows reviewing?)
                      (when-not reviewing? (all-closed-lines closed))))
     :data {:mrs rows :all-closed closed :cached-at cached-at}}))

(defn mrs
  "`taskdock mrs [--reviewing [--hide-approved]] [--all-workspaces]`: open merge requests you authored or review,
  with the items that mention them. Unless reviewing, also list in-progress and blocked items
  whose produced MRs (all mentions for legacy items) are merged or closed.
  --all-workspaces groups workspaces by git host and skips those without one."
  [ctx]
  (when (and (get-in ctx [:opts :hide-approved]) (not (get-in ctx [:opts :reviewing])))
    (u/fail! u/exit-error "--hide-approved only with --reviewing"))
  (let [hkey (fn [w] (let [c (get-in w [:config :git-host])]
                       (when (not= :none (:adapter c :none)) c)))]
    (in-blocks ctx (grouped ctx hkey)
               (fn [w] (source-text (get-in w [:config :git-host])))
               #(mrs-of ctx %))))

;; ------------------------------------------------------------- status

(defn blocked-mrs
  "Add MR states to the BLOCKED rows of a status: every MR ref in an item's `Blocked by` or
  `Waits on` gets its state (looked up in parallel), and an item whose refs are all merged or
  closed and whose waits are met gets :unblocked? true. Rows are left as they are when the
  workspace has no git host, or no blocked item names an MR."
  [ctx ws items rows]
  (let [e (try (env ctx ws) (catch Exception _ nil))]
    (if-not (and e (:host e))
      rows
      (let [by-id (into {} (map (juxt :id identity) items))
            refs-of (into {} (for [r rows
                                   :let [it (by-id (:id r))
                                         text (str (:blocked-by it) "\n" (item/field (:doc it) "Waits on"))]]
                               [(:id r) (lk/mr-refs e text)]))
            all (distinct (mapcat val refs-of))
            states (if (seq all) (lk/mrs! e all) {})]
        (mapv (fn [r]
                (let [rs (get refs-of (:id r))
                      ms (mapv (fn [ref] (let [m (get states (lk/mr-key e ref))]
                                           {:ref ref :state (lk/mr-state-text m) :closed (boolean (lk/mr-closed? m))}))
                               rs)]
                  (cond-> r
                    (seq ms) (assoc :mrs ms)
                    (and (seq ms) (every? :closed ms) (:waits-met r)) (assoc :unblocked? true))))
              rows)))))
