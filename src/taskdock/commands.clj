(ns taskdock.commands
  "What each subcommand does. Each takes a ctx {:opts :args :ws :by ...} and returns
  {:text ... :data ... :exit n} for the CLI to print.

  :text goes to stdout (stderr with :to-err), :data is printed instead with --json, :exit
  defaults to 0. Errors are thrown with `u/fail!`. Commands never print results themselves;
  warnings (cycles, skips, waiting) go straight to stderr."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.githost.core :as githost]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.report :as report]
            [taskdock.store.files :as files]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]))

;; ------------------------------------------------------------- context helpers
;; Each `x!` helper returns a required value from ctx or fails with a message saying how to
;; supply it.

(defn ws!
  "The workspace, or exit 1 listing the ways to choose one."
  [{:keys [ws]}]
  (or ws (u/fail! u/exit-error
                  "no workspace: pass --root DIR or --workspace NAME, set TASKDOCK_ROOT, add a .taskdock.edn, or set :default-workspace in the user config")))

(defn files-ws!
  "The workspace, which must be file-backed."
  [ctx]
  (let [ws (ws! ctx)]
    (when-not (config/files? ws)
      (u/fail! u/exit-error "ticket-backed workspaces are not built yet (phase 4)"))
    ws))

(defn by!
  "The session name (--by or TASKDOCK_BY), checked against `u/by-pattern`."
  [{:keys [by]}]
  (when-not by
    (u/fail! u/exit-error "who are you? Pass --by BY or set TASKDOCK_BY (taskdock session new --agent <agent>)"))
  (when-not (re-matches u/by-pattern by)
    (u/fail! u/exit-error (str "bad --by " by ": use 3-64 of A-Z a-z 0-9 . _ -")))
  by)

(defn canon!
  "The canonical id for s as typed (`26`, `t26`, `T26`), or exit 1."
  [ws s]
  (or (ids/canonical (config/prefix ws) s)
      (u/fail! u/exit-error (str "bad id: " s))))

(defn arg!
  "Positional argument i, or exit 1 saying `missing <what>`."
  [{:keys [args]} i what]
  (or (get args i) (u/fail! u/exit-error (str "missing " what))))

(defn opt!
  "Option k, or exit 1 when it is absent, blank or given without a value."
  [{:keys [opts]} k]
  (let [v (get opts k)]
    (when (or (nil? v) (and (string? v) (str/blank? v)) (true? v))
      (u/fail! u/exit-error (str "missing --" (name k))))
    v))

(defn lookup-fn
  "id -> item, over the given items."
  [items]
  (let [m (into {} (map (juxt :id identity) items))] #(get m %)))

(defn cycle-warnings!
  "Warn about every wait cycle among items. Commands that change waits, or list items, call
  this, so a cycle is noticed as soon as it is made."
  [items]
  (doseq [c (deps/cycles items (lookup-fn items))]
    (u/warn! (deps/cycle-warning c))))

(defn- id-list
  "Ids from a flag that is repeatable and takes comma lists and ranges, such as
  `--waits-on T1-T3 --waits-on T7`. Exit 1 on anything that is not an id."
  [ws vals]
  (let [{:keys [ids bad]} (ids/parse-list (files/waits-ctx ws) (str/join "," (flatten [vals])))]
    (when (seq bad) (u/fail! u/exit-error (str "bad id or range: " (str/join ", " bad))))
    ids))

(defn filters
  "The filter options of claim, next and list (--skip, --skip-version, --where) as the map
  `deps/skip-reason` takes."
  [ws opts]
  {:skip (set (id-list ws (:skip opts)))
   :skip-versions (set (mapcat u/split-list (:skip-version opts)))
   :where (mapv (fn [w]
                  (let [[_ n v] (re-matches #"([^=]+)=(.*)" (str w))]
                    (when-not n (u/fail! u/exit-error (str "bad --where " w ": use NAME=VALUE")))
                    [(str/trim n) (str/trim v)]))
                (:where opts))})

(defn versions-cfg [ws] (get-in ws [:config :versions]))

(defn- locks-dir [ws] (:locks-dir ws))

;; ------------------------------------------------------------- extra fields
;; Extra fields are a workspace's own item fields (team, area, ...). The config may define them
;; under :fields with allowed :values, a :default, or :required; undefined ones are allowed too.

(defn field-defs [ws] (get-in ws [:config :fields]))

(defn field-def
  "The config definition of field n (case-insensitive), or nil."
  [ws n]
  (first (filter #(= (str/lower-case (:name %)) (str/lower-case n)) (field-defs ws))))

(defn check-field-value!
  "Exit 1 unless n may be set to v: not a built-in field, a name that fits the field line
  syntax, a one-line value, and one of the defined :values if there are any."
  [ws n v]
  (when (item/reserved-field? n)
    (u/fail! u/exit-error (str "\"" n "\" is a built-in field; use the command for it")))
  (when-not (re-matches #"[^\r\n:*]+" n)
    (u/fail! u/exit-error (str "bad field name: " n)))
  (when (re-find #"[\r\n]" (str v))
    (u/fail! u/exit-error "a field value is one line"))
  (when-let [allowed (:values (field-def ws n))]
    (when-not (some #(= (str/lower-case %) (str/lower-case (str/trim v))) allowed)
      (u/fail! u/exit-error (str n " must be one of: " (str/join ", " allowed))))))

;; The name as the config spells it, so `--field team=x` writes `Team:` when the config says Team.
(defn canonical-field-name [ws n] (or (:name (field-def ws n)) (str/trim n)))

;; ------------------------------------------------------------- add

(defn- read-prompt
  "The new item's prompt: the --prompt-file text (`-` reads stdin) followed by each --include
  block from <root>/blocks/, joined by blank lines. Exit 1 if that is empty."
  [{:keys [prompt-file include]} ws]
  (let [main (when prompt-file
               (if (= "-" prompt-file)
                 (slurp *in*)
                 (or (some-> prompt-file fs/expand-home str (#(when (fs/exists? %) (slurp % :encoding "UTF-8"))))
                     (u/fail! u/exit-error (str "no prompt file " prompt-file)))))
        blocks (mapv (fn [b]
                       (let [p (fs/path (:root ws) "blocks" (str (str/replace b #"\.md$" "") ".md"))]
                         (if (fs/exists? p)
                           (slurp (str p) :encoding "UTF-8")
                           (u/fail! u/exit-error (str "no block " p)))))
                     include)
        parts (remove str/blank? (cons main blocks))]
    (when (empty? parts)
      (u/fail! u/exit-error "the item needs a prompt: --prompt-file F (or - for stdin), or --include BLOCK"))
    (str/join "\n\n" (map str/trim parts))))

(defn add
  "Add an item to open/. Everything is checked before the id is made, so a mistake does not
  use up an id. --blocks makes existing items wait on the new one."
  [ctx]
  (let [ws (files-ws! ctx)
        {:keys [opts]} ctx
        title (str/trim (str (opt! ctx :title)))
        _ (when (re-find #"[\r\n]" title) (u/fail! u/exit-error "the title is one line"))
        items (files/load-all ws)
        known (set (map :id items))
        resources (when-not (u/no-value? (:resources opts))
                    (config/check-resources! ws (u/split-list (:resources opts))))
        waits (id-list ws (:waits-on opts))
        blocks (id-list ws (:blocks opts))
        _ (when-let [bad (seq (remove known (concat waits blocks)))]
            (u/fail! u/exit-error (str "no such item: " (str/join ", " bad))))
        _ (when-let [bad (seq (remove #(deps/live-states (:state ((lookup-fn items) %))) blocks))]
            (u/fail! u/exit-error (str "--blocks needs live items: " (str/join ", " bad))))
        given (mapv (fn [f]
                      (let [[_ n v] (re-matches #"([^=]+)=(.*)" (str f))]
                        (when-not n (u/fail! u/exit-error (str "bad --field " f ": use NAME=VALUE")))
                        (check-field-value! ws (str/trim n) v)
                        [(canonical-field-name ws n) (str/trim v)]))
                    (:field opts))
        ;; Defined fields come first, in config order, with a given value, else the default;
        ;; a missing required one is an error. Undefined --field values follow, as given.
        given-m (into {} (map (fn [[n v]] [(str/lower-case n) [n v]]) given))
        from-defs (keep (fn [d]
                          (let [k (str/lower-case (:name d))]
                            (cond
                              (given-m k) (given-m k)
                              (:default d) [(:name d) (:default d)]
                              (:required d) (u/fail! u/exit-error (str "field " (:name d) " is required: --field " (:name d) "=VALUE")))))
                        (field-defs ws))
        def-names (set (map (comp str/lower-case :name) (field-defs ws)))
        extra (concat from-defs (remove #(def-names (str/lower-case (first %))) given))
        prompt (read-prompt opts ws)
        ;; Only now take the id: every check above has passed.
        id (files/new-id! ws)
        text (item/new-item-text
              {:id id :title title :prompt prompt
               :fields (concat [["Added" (u/date-str)]
                                ["Related" (or (not-empty (str/trim (str (:related opts)))) "-")]
                                ["Waits on" (ids/render-list waits)]
                                ["Resources" (if (seq resources) (str/join ", " resources) "none")]
                                ["Needs from the user" (or (not-empty (str/trim (str (:needs opts)))) "None known")]
                                ["Done when" (or (not-empty (str/trim (str (:done opts)))) "-")]]
                               extra)})
        it (files/create-item! ws id text)]
    ;; --blocks: add the new id to each blocked item's `Waits on`, after the new file exists,
    ;; so no item ever waits on an id that is not there.
    (doseq [b blocks]
      (files/rewrite! ws b {:update (fn [doc]
                                      (let [cur (:ids (ids/parse-list (files/waits-ctx ws) (item/field doc "Waits on")))]
                                        (item/set-field doc "Waits on" (ids/render-list (conj cur id)))))}))
    (cycle-warnings! (files/load-all ws))
    {:text (:path it) :data {:id id :path (:path it)}}))

;; ------------------------------------------------------------- claim and lifecycle

(defn- claim-update
  "The rewrite after a claim: `Claimed: by, stamp`, and phase `asking`: a fresh claim starts by
  reading the item and asking the user anything unclear."
  [by]
  (fn [doc]
    (-> doc
        (item/set-field "Claimed" (str by ", " (u/stamp-str)))
        (item/set-field "Phase" (files/phase-value "asking" nil) {:after "Claimed"}))))

(defn- claim-one! [ws id by]
  (files/transition! ws id {:from #{:open} :to :in-progress :verb "claim" :update (claim-update by)}))

(defn claim
  "Claim an item: the given ID if it is ready, else the first ready item that passes the
  filters. Without an ID, losing a race for one candidate just moves on to the next."
  [ctx]
  (let [ws (files-ws! ctx)
        by (by! ctx)
        {:keys [opts]} ctx]
    (when (:start opts)
      (u/fail! u/exit-error "claim --start comes with start in phase 2"))
    (when (and (:wait opts) (not (:start opts)))
      (u/fail! u/exit-error "--wait only with --start and an ID"))
    (let [items (files/load-all ws)
          lookup (lookup-fn items)
          it (if-let [raw (first (:args ctx))]
               (let [id (canon! ws raw)
                     it (files/get-item! ws id)]
                 (when (and (= :in-progress (:state it)))
                   (u/fail! u/exit-conflict (str id " is already claimed by " (:claimed-by it))))
                 (files/check-state! it #{:open} "claim")
                 (when-let [unmet (seq (deps/unmet-waits it lookup))]
                   (u/fail! u/exit-unavailable (str id " is not ready: waits on " (report/waits-text unmet))))
                 (claim-one! ws id by))
               (let [fl (filters ws opts)
                     cands (filter #(and (deps/ready? % lookup) (not (deps/skip-reason % fl (versions-cfg ws)))) items)]
                 ;; Another session may claim a candidate between our read and our rename; that is
                 ;; exit 3 from transition!, and we try the next one.
                 (or (some (fn [c]
                             (try (claim-one! ws (:id c) by)
                                  (catch clojure.lang.ExceptionInfo e
                                    (if (= u/exit-conflict (u/exit-code e)) nil (throw e)))))
                           cands)
                     (u/fail! u/exit-unavailable "nothing ready to claim"))))]
      {:text (:path it) :data {:id (:id it) :path (:path it) :by by}})))

;; The item's new path, plus the locks that were released with it.
(defn- released-text [path released]
  (str path (when (seq released) (str "\nreleased: " (str/join ", " released)))))

(defn- finish!
  "The shared part of done, drop, block, unblock and release: check state and holder, move the
  item, then release every lock taken for it."
  [ctx {:keys [from to verb update]}]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        it (files/get-item! ws id)]
    (files/check-state! it from verb)
    (files/check-holder! ws it (:by ctx))
    (let [it' (files/transition! ws id {:from from :to to :verb verb :update update})
          ;; Locks go after the move: if the move fails, the session still holds its locks.
          released (lock/release-item-locks! (locks-dir ws) (:name ws) id)]
      {:text (released-text (:path it') released)
       :data {:id id :path (:path it') :state (report/state-name to) :released released}})))

(defn- one-line!
  "Option k as one trimmed line; exit 1 when it is missing or has a line break (it becomes a
  field value)."
  [ctx k]
  (let [v (str/trim (str (opt! ctx k)))]
    (when (re-find #"[\r\n]" v) (u/fail! u/exit-error (str "--" (name k) " is one line")))
    v))

(defn done
  "Move an item to done/ with `Result: date: text`."
  [ctx]
  (let [r (one-line! ctx :result)]
    (finish! ctx {:from #{:open :in-progress :blocked} :to :done :verb "close"
                  :update #(-> % (item/set-field "Result" (str (u/date-str) ": " r))
                               (item/remove-field "Phase"))})))

(defn drop-item
  "Move an item to dropped/ with `Result: date: text`. (`drop` is taken in clojure.core.)"
  [ctx]
  (let [r (one-line! ctx :result)]
    (finish! ctx {:from #{:open :in-progress :blocked} :to :dropped :verb "drop"
                  :update #(-> % (item/set-field "Result" (str (u/date-str) ": " r))
                               (item/remove-field "Phase"))})))

(defn block
  "Move an item to blocked/ with `Blocked by: date: reason`. The claim is removed: whoever
  unblocks it later may be another session."
  [ctx]
  (let [r (one-line! ctx :reason)]
    (finish! ctx {:from #{:open :in-progress} :to :blocked :verb "block"
                  :update #(-> % (item/set-field "Blocked by" (str (u/date-str) ": " r))
                               (item/remove-field "Phase")
                               (item/remove-field "Claimed"))})))

(defn unblock
  "Move a blocked item back to open/. `Blocked by:` stays as history."
  [ctx]
  (finish! ctx {:from #{:blocked} :to :open :verb "unblock" :update identity}))

(defn release
  "Give a claimed item back: to open/, without Claimed and Phase."
  [ctx]
  (finish! ctx {:from #{:in-progress} :to :open :verb "release"
                :update #(-> % (item/remove-field "Claimed") (item/remove-field "Phase"))}))

;; ------------------------------------------------------------- content

(defn show
  "The item's text as it is on disk; with --json, its parsed fields and prompt."
  [ctx]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        items (files/load-all ws)
        it (or ((lookup-fn items) id) (u/fail! u/exit-error (str "no item " id)))]
    {:text (str/trimr (item/render (:doc it)))
     :data (assoc (report/item-data it (lookup-fn items)) :prompt (item/prompt (:doc it)))}))

(defn path
  "The item's file path, wherever it is now."
  [ctx]
  (let [ws (files-ws! ctx)
        it (files/get-item! ws (canon! ws (arg! ctx 0 "ID")))]
    {:text (:path it) :data {:id (:id it) :path (:path it)}}))

(defn depend
  "Add (--on) or remove (--off) waits of an item. Ids that could not be parsed are kept in the
  line, so a hand-written entry is never lost."
  [ctx]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        on (id-list ws (:on opts))
        off (set (id-list ws (:off opts)))
        _ (when (and (empty? on) (empty? off)) (u/fail! u/exit-error "give --on IDS or --off IDS"))
        items (files/load-all ws)
        known (set (map :id items))
        _ (when-let [bad (seq (remove known (concat on off)))]
            (u/fail! u/exit-error (str "no such item: " (str/join ", " bad))))
        _ (when (some #{id} on) (u/fail! u/exit-error (str id " cannot wait on itself")))
        it (files/rewrite! ws id
                           {:update (fn [doc]
                                      (let [{cur :ids bad :bad} (ids/parse-list (files/waits-ctx ws) (item/field doc "Waits on"))
                                            new (remove off (distinct (concat cur on)))
                                            v (ids/render-list new)
                                            v (if (seq bad) (str (if (= v "-") "" (str v ", ")) (str/join ", " bad)) v)]
                                        (item/set-field doc "Waits on" v)))})
        v (item/field (:doc it) "Waits on")]
    (cycle-warnings! (files/load-all ws))
    {:text v :data {:id id :waits-on (:waits it) :value v :path (:path it)}}))

(defn link
  "Add ticket and merge-request refs to `Related:`, without duplicates. Refs are checked
  against the workspace's adapter patterns."
  [ctx]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        tcfg (get-in ws [:config :tickets])
        hcfg (get-in ws [:config :git-host])
        ts (map str/trim (:ticket opts))
        ms (map str/trim (:mr opts))]
    (when (and (empty? ts) (empty? ms)) (u/fail! u/exit-error "give --ticket REF or --mr REF"))
    (doseq [t ts] (when-not (tickets/valid-ref? tcfg t) (u/fail! u/exit-error (str "not a ticket ref: " t))))
    (doseq [m ms] (when-not (githost/valid-ref? hcfg m) (u/fail! u/exit-error (str "not a merge request ref: " m))))
    (let [it (files/rewrite! ws id
                             {:update (fn [doc]
                                        (let [cur (let [v (item/field doc "Related")]
                                                    (if (u/no-value? v) [] (u/split-list v)))
                                              new (reduce (fn [acc r] (if (some #{r} acc) acc (conj acc r)))
                                                          (vec cur) (concat ts ms))]
                                          (item/set-field doc "Related" (str/join ", " new) {:after "Added"})))})
          v (item/field (:doc it) "Related")]
      {:text v :data {:id id :related v :path (:path it)}})))

(defn set-field
  "Set an extra field: `taskdock set ID NAME VALUE`."
  [ctx]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        n (str/trim (arg! ctx 1 "NAME"))
        v (str/trim (arg! ctx 2 "VALUE"))
        _ (check-field-value! ws n v)
        n (canonical-field-name ws n)
        it (files/rewrite! ws id {:update #(item/set-field % n v)})]
    {:text (:path it) :data {:id id :field n :value v :path (:path it)}}))

(defn unset-field
  "Remove an extra field. Built-in and required fields cannot be removed this way."
  [ctx]
  (let [ws (files-ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        n (str/trim (arg! ctx 1 "NAME"))]
    (when (item/reserved-field? n)
      (u/fail! u/exit-error (str "\"" n "\" is a built-in field")))
    (when (:required (field-def ws n))
      (u/fail! u/exit-error (str "field " n " is required")))
    (let [it (files/rewrite! ws id {:update #(item/remove-field % n)})]
      {:text (:path it) :data {:id id :field n :path (:path it)}})))

;; ------------------------------------------------------------- views

(defn list-items
  "Items in the live states (or --state, or --all), minus those the filters skip."
  [ctx]
  (let [ws (files-ws! ctx)
        {:keys [opts]} ctx
        _ (when (:query opts) (u/fail! u/exit-error "--query is only for ticket-backed workspaces"))
        items (files/load-all ws)
        lookup (lookup-fn items)
        states (if-let [s (:state opts)]
                 (set (map #(or (files/parse-state %) (u/fail! u/exit-error (str "bad state: " %)))
                           (mapcat u/split-list s)))
                 (if (:all opts) (set files/states) deps/live-states))
        fl (filters ws opts)
        shown (filter #(and (states (:state %)) (not (deps/skip-reason % fl (versions-cfg ws)))) items)]
    (cycle-warnings! items)
    {:text (str/join "\n" (report/table (mapv #(report/item-row % lookup) shown) ""))
     :data (mapv #(report/item-data % lookup) shown)}))

(defn next-items
  "The first n ready items, in claim order, without claiming them. Exit 2 when there are none.
  Skipped items are reported on stderr, so it is clear why an item was passed over."
  [ctx]
  (let [ws (files-ws! ctx)
        {:keys [opts]} ctx
        n (let [n (or (:n opts) 1)] (if (and (integer? n) (pos? n)) n (u/fail! u/exit-error "-n must be a positive number")))
        items (files/load-all ws)
        lookup (lookup-fn items)
        fl (filters ws opts)
        ready (filter #(deps/ready? % lookup) items)
        picked (loop [[it & more] ready acc []]
                 (if (or (nil? it) (>= (count acc) n))
                   acc
                   (if-let [why (deps/skip-reason it fl (versions-cfg ws))]
                     (do (u/warn! (str "skip " (:id it) ": " why)) (recur more acc))
                     (recur more (conj acc it)))))]
    (cycle-warnings! items)
    (if (empty? picked)
      {:text "nothing ready" :data [] :exit u/exit-unavailable :to-err true}
      {:text (str/join "\n" (report/table (mapv #(report/item-row % lookup) picked) ""))
       :data (mapv #(report/item-data % lookup) picked)})))

(defn status
  "The overview screen: what needs the user, what runs, what is ready, waiting, blocked, and
  which locks are held."
  [ctx]
  (let [ws (files-ws! ctx)
        {:keys [opts]} ctx
        only (some-> (:section opts) str/lower-case keyword)
        _ (when (and only (not (some #(= only (first %)) report/section-titles)))
            (u/fail! u/exit-error (str "bad --section; use one of: " (str/join ", " (map (comp name first) report/section-titles)))))
        items (files/load-all ws)
        lookup (lookup-fn items)
        locks (lock/list-locks (locks-dir ws))
        sections (report/status-sections items lookup locks)]
    {:text (report/status-text sections only)
     :data (if only {only (get sections only)} sections)}))

;; ------------------------------------------------------------- locks and resources

(defn- wait-printer
  "on-wait for lock take: say on stderr what we wait for and who holds it."
  [r]
  (u/warn! (str "waiting for " (:held r) ":"))
  (when-let [l (:lock r)]
    (u/warn! (str/trimr (lock/render-body l)))))

(defn lock-take
  "Take one or more resource locks, all or nothing. Without --wait, exit 2 when one is held;
  with --wait, block until all are free (exit 2 if --timeout passes first)."
  [ctx]
  (let [ws (ws! ctx)
        by (by! ctx)
        {:keys [opts args]} ctx
        _ (when (empty? args) (u/fail! u/exit-error "name at least one resource"))
        names (mapv lock/check-name! (config/check-resources! ws (mapcat u/split-list args)))
        item-id (some->> (:item opts) (canon! ws))
        timeout-ms (u/parse-duration-ms (:timeout opts))
        _ (when (and timeout-ms (not (:wait opts))) (u/fail! u/exit-error "--timeout only with --wait"))
        r (lock/take! (locks-dir ws) names
                      {:holder by :item item-id :workspace (:name ws) :why (:why opts)}
                      {:wait (:wait opts) :timeout-ms timeout-ms :on-wait wait-printer})]
    (if (:ok r)
      {:text (str "locked: " (str/join ", " (:taken r))) :data {:locked (:taken r)}}
      {:text (str (if (:timeout r) "timed out: " "held: ") (lock/holder-line r))
       :data {:held (:held r) :lock (:lock r) :timeout (boolean (:timeout r))}
       :exit u/exit-unavailable :to-err true})))

(defn lock-release
  "Release named locks, or --all of this session's. Another holder's lock needs --force."
  [ctx]
  (let [ws (ws! ctx)
        by (by! ctx)
        {:keys [opts args]} ctx
        names (if (:all opts)
                (map :name (filter #(= (:holder %) by) (lock/list-locks (locks-dir ws))))
                (map (comp str/lower-case str/trim) (mapcat u/split-list args)))
        _ (when (and (empty? names) (not (:all opts))) (u/fail! u/exit-error "name a resource, or --all"))
        r (lock/release! (locks-dir ws) names by (:force opts))]
    {:text (str "released: " (if (seq (:released r)) (str/join ", " (:released r)) "-")
                (when (seq (:not-held r)) (str "\nnot held: " (str/join ", " (:not-held r)))))
     :data r}))

(defn- lock-stale?
  "A lock looks stale when its item, in this workspace, is no longer in progress: the session
  probably ended without releasing it. Only a hint (`STALE?`): taskdock never breaks a lock."
  [ws lookup l]
  (cond
    (nil? (:item l)) false   ; taken by hand, not for an item: nothing to compare
    ;; Another workspace's item: we cannot see it from here.
    (and (:workspace l) (not= (:workspace l) (:name ws))) false
    :else (not= :in-progress (:state (lookup (:item l))))))

(defn lock-list
  "Every held lock, with age and the STALE? hint."
  [ctx]
  (let [ws (ws! ctx)
        lookup (if (config/files? ws) (lookup-fn (files/load-all ws)) (constantly nil))
        locks (lock/list-locks (locks-dir ws))
        rows (mapv (fn [l] (assoc l :age (u/age-since (:since l)) :stale (lock-stale? ws lookup l))) locks)]
    {:text (str/join "\n" (report/table (mapv #(vector (:name %) (or (:workspace %) "-") (or (:item %) "-")
                                                       (:age %) (or (:holder %) "?") (or (:why %) "-")
                                                       (if (:stale %) "STALE?" ""))
                                              rows) ""))
     :data rows}))

(defn resources
  "Every known resource, free or held."
  [ctx]
  (let [ws (ws! ctx)
        spec (config/resource-spec ws)
        locks (into {} (map (juxt :name identity) (lock/list-locks (locks-dir ws))))
        ;; Pattern-matched resources have no fixed list; show those that are held right now.
        names (sort (distinct (concat (:names spec) (filter #(config/known-resource? spec %) (keys locks)))))
        rows (mapv (fn [n]
                     (let [l (locks n)]
                       {:name n :free (nil? l) :holder (:holder l) :item (:item l)
                        :workspace (:workspace l) :age (when l (u/age-since (:since l))) :why (:why l)
                        :waiters 0}))   ; the queue comes in phase 2
                   names)]
    {:text (str/join "\n" (report/table (mapv (fn [r]
                                                (if (:free r)
                                                  [(:name r) "free"]
                                                  [(:name r) "held" (str (:holder r) (when (:item r) (str " for " (:item r))))
                                                   (:age r) (or (:why r) "")]))
                                              rows) ""))
     :data rows}))
