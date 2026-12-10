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
        prs (filter #(get-in % [:ticket :pull-request]) trows)
        ms (lk/mrs! e mrefs {:github-prs (map :key prs)})]
    {:tickets (vec (remove #(get-in % [:ticket :pull-request]) trows))
     :mrs (vec (concat (map (fn [r] (let [k (lk/mr-key e r)] {:ref r :key k :mr (get ms k)})) mrefs)
                       (map (fn [{:keys [ref key]}] {:ref ref :key key :mr (get ms key)}) prs)))}))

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

(defn tickets
  "`taskdock tickets [--versions 8.1,9.0] [--query Q]`: the query's tickets (or yours) by
  version with the items that cover them, then the items whose tickets are all done (spec 4.2).
  Versions are whole names as the ticket system has them: `--versions` matches them exactly and
  a ticket counts under its first version only. A documented limit, kept on purpose (spec 4.2)."
  [ctx]
  (let [ws (cmd/ws! ctx)
        e (env ctx ws)
        {:keys [opts]} ctx
        q (or (:query opts) (get-in ws [:config :tickets :query]))
        {ts :tickets cached-at :cached-at} (lk/query! e q)
        items (live-items ws)
        ment (mentions e items)
        wanted (some->> (:versions opts) u/split-list)
        by-v (group-by #(or (:version %) "") ts)
        shown (if wanted (distinct wanted) (sort-by version-key (keys by-v)))
        hidden (when wanted (sort-by version-key (remove (set wanted) (keys by-v))))
        part1 (for [v shown
                    :let [vts (sort-by ticket-order (get by-v v))]]
                {:version v
                 :tickets (mapv (fn [t] (assoc (dissoc t :cached-at) :items (get ment (lk/ticket-key e (:id t)) []))) vts)})
        ;; Part 2: live items whose ticket refs are all done or closed. Their tickets need not
        ;; be in the query, so they are looked up on their own.
        irefs (into {} (map (fn [it] [it (lk/ticket-refs e (lk/item-text it))]) items))
        states (lk/tickets! e (mapcat val irefs))
        done-items (vec (for [it items
                              :let [rs (get irefs it)]
                              :when (and (seq rs)
                                         (every? #(lk/ticket-done? (get states (lk/ticket-key e %))) rs))]
                          {:id (:id it) :title (:title it) :tickets rs}))
        text (str/join
              "\n\n"
              (concat
               (when-let [h (cache-header cached-at)] [h])
               (for [{:keys [version tickets]} part1]
                 (str "## " (if (= "" version) "No version" version) ": " (count tickets) " open"
                      (when (seq tickets)
                        (str "\n\n"
                             (md-table ["Ticket" "Status" "Last note" "Items" "Subject"]
                                       (for [t tickets]
                                         [(:id t) (:status t)
                                          (if-let [n (:last-note t)] (str (subs (str (:at n)) 0 (min 10 (count (str (:at n))))) " " (:author n)) "-")
                                          (if (seq (:items t)) (str/join ", " (:items t)) "-")
                                          (u/truncate (:title t) 90)]))))))
               (when (seq hidden)
                 [(str "Not shown: " (str/join ", " (map #(str (if (= "" %) "no version" %) " " (count (get by-v %))) hidden)))])
               [(str "## Items whose tickets are all done or closed: " (count done-items)
                     (when (seq done-items)
                       (str "\n\n" (md-table ["Item" "Tickets" "Title"]
                                             (map (juxt :id #(str/join ", " (:tickets %)) :title) done-items)))))]))]
    {:text text
     :data {:versions (vec part1) :not-shown (vec hidden) :done-items done-items
            :cached-at cached-at}}))

;; ------------------------------------------------------------- mrs

(defn mrs
  "`taskdock mrs`: your open merge requests with the items that mention them, then the live
  items whose MR refs are all merged or closed (spec 4.3)."
  [ctx]
  (let [ws (cmd/ws! ctx)
        e (env ctx ws)
        {ms :mrs cached-at :cached-at} (lk/my-mrs! e)
        items (live-items ws)
        refs-of (into {} (map (fn [it] [it (:mrs (item-refs e it))]) items))
        ment (reduce (fn [acc [it rs]] (reduce #(update %1 (:key %2) (fnil conj []) (:id it)) acc rs))
                     {} refs-of)
        rows (mapv (fn [m] (assoc (dissoc m :cached-at) :items (get ment (lk/mr-key e (:ref m)) []))) ms)
        closed (vec (for [[it rs] refs-of
                          :when (and (seq rs) (every? #(lk/mr-closed? (:mr %)) rs))]
                      {:id (:id it) :title (:title it)
                       :mrs (mapv (fn [{:keys [ref mr]}] {:ref ref :state (lk/mr-state-text mr)}) rs)}))
        closed (vec (sort-by #(ids/sort-key (:id %)) closed))]
    {:text (str/join "\n"
                     (concat
                      (when-let [h (cache-header cached-at)] [h])
                      [(str "OPEN MERGE REQUESTS (" (count rows) ")")]
                      (report/table (mapv (fn [m] [(:ref m) (if (:draft m) "draft" "opened")
                                                   (if (seq (:items m)) (str/join "," (:items m)) "-")
                                                   (u/truncate (:title m) 80)])
                                          rows)
                                    "  ")
                      [(str "ITEMS WHOSE MRS ARE ALL MERGED OR CLOSED (" (count closed) ")")]
                      (report/table (mapv (fn [c] [(:id c) (u/truncate (:title c) 60)
                                                   (str/join ", " (map #(str (:ref %) " " (:state %)) (:mrs c)))])
                                          closed)
                                    "  ")))
     :data {:mrs rows :all-closed closed :cached-at cached-at}}))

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
