(ns taskdock.commands
  "What each subcommand does. Each takes a ctx {:opts :args :ws :by ...} and returns
  {:text ... :data ... :exit n} for the CLI to print.

  :text goes to stdout (stderr with :to-err), :data is printed instead with --json, :exit
  defaults to 0. Errors are thrown with `u/fail!`. Commands never print results themselves;
  warnings (cycles, skips, waiting) go straight to stderr."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.config :as config]
            [taskdock.deps :as deps]
            [taskdock.gates :as gates]
            [taskdock.githost.core :as githost]
            [taskdock.ids :as ids]
            [taskdock.item :as item]
            [taskdock.lock :as lock]
            [taskdock.lookups :as lookups]
            [taskdock.queue :as queue]
            [taskdock.repos :as repos]
            [taskdock.report :as report]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]
            [taskdock.watch :as watch]
            [taskdock.workspaces :as wss]))

;; ------------------------------------------------------------- context helpers
;; Each `x!` helper returns a required value from ctx or fails with a message saying how to
;; supply it.

(defn ws!
  "The workspace, or exit 1 listing the ways to choose one."
  [{:keys [ws]}]
  (or ws (u/fail! u/exit-error
                  "no workspace: pass --root DIR or --workspace NAME, set TASKDOCK_ROOT, add a .taskdock.edn, or set :default-workspace in the user config")))

(defn by!
  "The session name (--by or TASKDOCK_BY), checked against `u/by-pattern`."
  [{:keys [by]}]
  (when-not by
    (u/fail! u/exit-error "who are you? Pass --by BY or set TASKDOCK_BY (taskdock session new --agent <agent>)"))
  (when-not (re-matches u/by-pattern by)
    (u/fail! u/exit-error (str "bad --by " by ": use 3-64 of A-Z a-z 0-9 . _ -")))
  by)

(defn session!
  "by! for a command that changes state, here or on a ticket or git host: also records the
  session and the workspace it used (`session end` cleans up there later)."
  [ctx]
  (let [by (by! ctx)]
    (session/touch! by (:ws ctx))
    by))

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
  "id -> item, over the given items only."
  [items]
  (let [m (into {} (map (juxt :id identity) items))] #(get m %)))

(defn lookup
  "id -> item over ws's items, then over the registered workspace an id names."
  [ctx ws items]
  (wss/lookup ws items (or (:user-config ctx) {})))

(defn cycle-warnings!
  "Warn about every wait cycle among items. Commands that change waits, or list items, call
  this, so a cycle is noticed as soon as it is made."
  ([items] (cycle-warnings! items (lookup-fn items)))
  ([items lookup]
   (doseq [c (deps/cycles items lookup)]
     (u/warn! (deps/cycle-warning c)))))

(defn id-list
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
   :skip-versions (set (u/split-lists (:skip-version opts)))
   :where (mapv (fn [w]
                  (let [[_ n v] (re-matches #"([^=]+)=(.*)" (str w))]
                    (when-not n (u/fail! u/exit-error (str "bad --where " w ": use NAME=VALUE")))
                    [(str/trim n) (str/trim v)]))
                (:where opts))})

(defn versions-cfg
  "Return the workspace's :versions configuration map."
  [ws]
  (get-in ws [:config :versions]))

(defn- select-items
  "Restrict candidates, preserving each workspace's full dependency lookup. Check unknown
  ids across the whole view so an id in another workspace is only reported if absent there too."
  [workspaces opts]
  (if-let [values (:items opts)]
    (let [requested (into #{} (mapcat #(id-list (:ws %) values)) workspaces)
          selected (mapv #(update % :items (fn [items] (filterv (comp requested :id) items))) workspaces)
          found (into #{} (map :id) (mapcat :items selected))]
      (when (empty? requested)
        (u/fail! u/exit-error "--items needs an id or range"))
      (doseq [id (ids/sort-ids (remove found requested))]
        (u/warn! (str id ": unknown item")))
      selected)
    workspaces))

(defn- unavailable-reason [it lookup now]
  (case (:state it)
    :in-progress (str "in progress by " (:claimed-by it))
    :open (if (deps/deferred? it now)
            (str "not before " (:not-before it))
            (when-let [waits (seq (deps/unmet-waits it lookup))]
              (str "waits on " (report/waits-text waits))))
    (report/state-name (:state it))))

(defn- explain-unavailable!
  "Explain items that never reached the ready queue. Lock failures are reported at start."
  [items lookup now]
  (doseq [it items
          :let [why (unavailable-reason it lookup now)]
          :when why]
    (u/warn! (str (:id it) ": " why))))

(defn- locks-dir [ws] (:locks-dir ws))

;; ------------------------------------------------------------- extra fields
;; Extra fields are a workspace's own item fields (team, area, ...). The config may define them
;; under :fields with allowed :values, a :default, or :required; undefined ones are allowed too.

(defn field-defs
  "Return the workspace's configured custom item field definitions."
  [ws]
  (get-in ws [:config :fields]))

(defn field-def
  "The config definition of field n (case-insensitive), or nil."
  [ws n]
  (first (filter #(= (str/lower-case (:name %)) (str/lower-case n)) (field-defs ws))))

(defn- check-not-before! [v]
  (when-not (u/parse-not-before v)
    (u/fail! u/exit-error "Not before must be a local date or timestamp (YYYY-MM-DD or YYYY-MM-DD HH:MM)"))
  v)

(defn- check-one-line-field!
  "Validate a non-empty, single-line built-in field value (Branch, Base)."
  [field-name v]
  (let [s (str v)]
    (when (re-find #"[\r\n]" s)
      (u/fail! u/exit-error (str field-name " is one line")))
    (let [trimmed (str/trim s)]
      (when (str/blank? trimmed)
        (u/fail! u/exit-error (str field-name " cannot be empty")))
      trimmed)))

(defn check-field-value!
  "Exit 1 unless n may be set to v: not a built-in field, a name that fits the field line
  syntax, a one-line value, and one of the defined :values if there are any. Priority has
  built-in values unless the workspace defines the field itself, with or without :values."
  [ws n v]
  (when (item/reserved-field? n)
    (let [command (case (item/field-key n)
                    "not before" "add --not-before D"
                    "checkout" "add --checkout R or set ID checkout R"
                    "branch" "add --branch B or set ID branch B"
                    "base" "add --base REF or set ID base REF"
                    "resources" "resource ID --add R or --remove R"
                    "needs from the user" "edit ID --needs T"
                    "done when" "edit ID --done T"
                    nil)]
      (u/fail! u/exit-error (str "\"" n "\" is a built-in field"
                                 (when command (str ". Use taskdock " command))))))
  (when-not (re-matches #"[^\r\n:*]+" n)
    (u/fail! u/exit-error (str "bad field name: " n)))
  (when (re-find #"[\r\n]" (str v))
    (u/fail! u/exit-error "a field value is one line"))
  (when-let [allowed (if-let [field (field-def ws n)]
                       (:values field)
                       (when (= "priority" (str/lower-case n)) (keys deps/priority-rank)))]
    (when-not (some #(= (str/lower-case %) (str/lower-case (str/trim v))) allowed)
      (u/fail! u/exit-error (str n " must be one of: " (str/join ", " allowed))))))

(defn canonical-field-name
  "Return the field name as spelled in the workspace config, or trimmed n when undefined."
  [ws n]
  (or (:name (field-def ws n)) (str/trim n)))

;; ------------------------------------------------------------- add

(defn- read-title!
  "Read the required one-line --title."
  [ctx]
  (let [title (str/trim (str (opt! ctx :title)))]
    (when (re-find #"[\r\n]" title)
      (u/fail! u/exit-error "the title is one line"))
    title))

(defn- read-input-file!
  "Read a UTF-8 file or stdin."
  [file label]
  (if (= "-" file)
    (slurp *in*)
    (let [path (fs/expand-home file)]
      (if (fs/exists? path)
        (slurp (str path) :encoding "UTF-8")
        (u/fail! u/exit-error (str "no " label " file " file))))))

(defn- read-prompt
  "The new item's prompt: the --prompt-file text (`-` reads stdin) followed by each --include
  block (repeatable, comma lists) from <root>/blocks/, joined by blank lines. Exit 1 if that is empty."
  [{:keys [prompt-file include]} ws]
  (let [main (when prompt-file (read-input-file! prompt-file "prompt"))
        blocks (mapv (fn [b]
                       (let [p (fs/path (:root ws) "blocks" (str (str/replace b #"\.md$" "") ".md"))]
                         (if (fs/exists? p)
                           (slurp (str p) :encoding "UTF-8")
                           (u/fail! u/exit-error (str "no block " p)))))
                     (u/split-lists include))
        parts (remove str/blank? (cons main blocks))]
    (when (empty? parts)
      (u/fail! u/exit-error "the item needs a prompt: --prompt-file F (or - for stdin), or --include BLOCK"))
    (str/join "\n\n" (map str/trim parts))))

(defn- one-line-values!
  "The trimmed, non-blank values of a repeatable flag (--needs, --done, --related; and
  --ticket, --mr, --related-item before their comma lists are split). Exit 1 when
  one has a line break: each value becomes one line of the item (a bullet, or part of the
  Related line), and the item parser ends a field's bullets at the first unindented line, so
  a second line would drop that value's rest and every value after it."
  [opts k]
  (let [values (remove str/blank? (map str/trim (get opts k)))]
    (when (some #(re-find #"[\r\n]" %) values)
      (u/fail! u/exit-error (str "--" (name k) " values are one line each; repeat the flag for more")))
    values))

(defn- list-field-value!
  "For add and edit, write the default for an empty list, one value inline or several as bullets."
  [opts k]
  (let [entries (vec (one-line-values! opts k))]
    (case (count entries)
      0 (case k :needs "None known" :done "-")
      1 (first entries)
      entries)))

(defn- render-resources [names]
  (if (seq names) (str/join ", " names) "none"))

(defn- check-refs-exist!
  "With a ticket system or git host configured (and without -q), ask it about each new ref:
  exit 1 when it says the ref does not exist, so a typo does not end up in `Related`. A ref
  that cannot be checked (server down, no rights) gets a warning and is kept. Return the
  MR refs to save, expanding any short name that needs live discovery first."
  [ctx ws ts ms]
  (let [offline? (get-in ctx [:opts :q])
        ;; Offline adds don't require a configured ticket server. Only inspect the git
        ;; host if there's an MR ref to pin.
        e (if offline?
            (when (seq ms) {:host (githost/adapter (get-in ws [:config :git-host]) true)})
            (lookups/env ws false))
        ms (mapv #(githost/pin-ref! (:host e) % offline?) ms)
        check (fn [kind refs states key-fn]
                (doseq [r refs :let [v (get states (key-fn r))]]
                  (cond
                    (:missing v) (u/fail! u/exit-error (str r ": no such " kind))
                    (:error v) (u/warn! (str "warning: could not check " r ": " (:error v))))))]
    (when-not offline?
      (when (and (:tickets e) (seq ts))
        (check "ticket" ts (lookups/tickets! e ts) #(lookups/ticket-key e %)))
      (when (and (:host e) (seq ms))
        (check "merge request" ms (lookups/mrs! e ms) #(lookups/mr-key e %))))
    ms))

(defn- related-entries!
  "Return checked Related entries and the subset produced by this item (nil if unspecified).
  Order: --ticket, --mr, --produced-mr, --related-item, --related, without duplicates.
  Tickets and MRs must match the adapter patterns and exist on the server (see
  check-refs-exist!). Item ids are made canonical and must name an item of this or a
  registered workspace (lk). --ticket, --mr and --related-item also take comma lists.
  --related text is kept as given: no split, no check, no warning. It may hold commas but no
  double quote, as item/render-related quotes text with a comma."
  [ctx ws lk opts]
  (let [tcfg (get-in ws [:config :tickets])
        hcfg (get-in ws [:config :git-host])
        ts (mapv #(tickets/check-ref! tcfg %) (u/split-lists (one-line-values! opts :ticket)))
        raw-produced (u/split-lists (one-line-values! opts :produced-mr))
        produced (if (= ["-"] raw-produced) [] raw-produced)
        ms (distinct (concat (u/split-lists (one-line-values! opts :mr)) produced))
        raw-items (u/split-lists (one-line-values! opts :related-item))
        texts (one-line-values! opts :related)]
    (doseq [m ms] (when-not (githost/valid-ref? hcfg m) (u/fail! u/exit-error (str "not a merge request ref: " m))))
    (doseq [t texts] (when (str/includes? t "\"") (u/fail! u/exit-error (str "--related text cannot hold a double quote: " t))))
    (let [items (map (fn [r] [r (ids/canonical (config/prefix ws) r)]) raw-items)]
      (when-let [bad (seq (distinct (keep (fn [[r id]] (when-not (and id (lk id)) r)) items)))]
        (u/fail! u/exit-error (str "no such item: " (str/join ", " bad))))
      (let [pinned (check-refs-exist! ctx ws (distinct ts) ms)]
        {:related (vec (distinct (concat ts pinned (map second items) texts)))
         :produced (when (seq raw-produced)
                     (vec (distinct (map (zipmap ms pinned) produced))))}))))

(defn new-extra-fields!
  "Validate extra fields for a new item, applying workspace spelling, order,
  defaults and required fields before allocating an ID."
  [ws fields]
  (let [given (mapv (fn [[n v]]
                      (check-field-value! ws n v)
                      [(canonical-field-name ws n) (str/trim v)])
                    fields)
        given-m (into {} (map (fn [[n v]] [(str/lower-case n) [n v]]) given))
        from-defs (keep (fn [d]
                          (let [k (str/lower-case (:name d))]
                            (cond
                              (given-m k) (given-m k)
                              (:default d) [(:name d) (:default d)]
                              (:required d) (u/fail! u/exit-error (str "field " (:name d) " is required: --field " (:name d) "=VALUE")))))
                        (field-defs ws))
        def-names (set (map (comp str/lower-case :name) (field-defs ws)))]
    (into (vec from-defs) (remove #(def-names (str/lower-case (first %))) given))))

(defn add
  "Add an item to open/. Everything is checked before the id is made, so a mistake does not
  use up an id. --blocks makes existing items wait on the new one."
  [ctx]
  (let [ws (ws! ctx)
        {:keys [opts]} ctx
        title (read-title! ctx)
        not-before (when (contains? opts :not-before)
                     (check-not-before! (str/trim (opt! ctx :not-before))))
        checkout (when (contains? opts :checkout)
                   (config/check-checkout! ws (opt! ctx :checkout)))
        branch (when (contains? opts :branch)
                 (check-one-line-field! "Branch" (opt! ctx :branch)))
        base (when (contains? opts :base)
               (check-one-line-field! "Base" (opt! ctx :base)))
        items (files/load-all ws)
        lk (lookup ctx ws items)
        known (comp some? lk)
        resources (some->> (seq (remove u/no-value? (u/split-lists (:resources opts))))
                           (config/check-resources! ws)
                           distinct vec)
        waits (id-list ws (:waits-on opts))
        blocks (id-list ws (:blocks opts))
        _ (when-let [bad (seq (remove known (concat waits blocks)))]
            (u/fail! u/exit-error (str "no such item: " (str/join ", " bad))))
        _ (when-let [bad (seq (remove #(and (= (config/prefix ws) (ids/id-prefix %))
                                            (deps/live-states (:state (lk %))))
                                      blocks))]
            (u/fail! u/exit-error (str "--blocks needs live items of this workspace: " (str/join ", " bad))))
        given (map (fn [f]
                     (let [[_ n v] (re-matches #"([^=]+)=(.*)" (str f))]
                       (when-not n (u/fail! u/exit-error (str "bad --field " f ": use NAME=VALUE")))
                       [(str/trim n) v]))
                   (:field opts))
        extra (new-extra-fields! ws given)
        prompt (read-prompt opts ws)
        ;; Related: every check runs before the id is taken, as `link` runs them.
        {:keys [related produced]} (related-entries! ctx ws lk opts)
        needs (list-field-value! opts :needs)
        done (list-field-value! opts :done)
        ;; Only now take the id: every check above has passed.
        id (files/new-id! ws)
        text (item/new-item-text
              {:id id :title title :prompt prompt
               :fields (concat [["Added" (u/date-str)]
                                ["Related" (or (not-empty (item/render-related related)) "-")]]
                               (when produced [["Produced MRs" (item/render-produced nil produced)]])
                               [["Waits on" (ids/render-list waits)]]
                               (when not-before [["Not before" not-before]])
                               [["Resources" (render-resources resources)]]
                               (when checkout [["Checkout" checkout]])
                               (when branch [["Branch" branch]])
                               (when base [["Base" base]])
                               [["Needs from the user" needs]
                                ["Done when" done]]
                               extra)})
        it (files/create-item! ws id text)]
    ;; --blocks: add the new id to each blocked item's `Waits on`, after the new file exists,
    ;; so no item ever waits on an id that is not there.
    (doseq [b blocks]
      (files/rewrite! ws b {:update (fn [doc]
                                      (let [cur (:ids (ids/parse-list (files/waits-ctx ws) (item/field doc "Waits on")))]
                                        (item/set-field doc "Waits on" (ids/render-list (conj cur id)))))}))
    (let [all (files/load-all ws)] (cycle-warnings! all (lookup ctx ws all)))
    {:text (:path it) :data {:id id :path (:path it)}}))

;; ------------------------------------------------------------- claim and lifecycle

(defn- one-line-opt!
  "Option k as one trimmed line; exit 1 when it is missing or has a line break (it becomes a
  field value)."
  [ctx k]
  (let [v (str/trim (str (opt! ctx k)))]
    (when (re-find #"[\r\n]" v) (u/fail! u/exit-error (str "--" (name k) " is one line")))
    v))

(defn- one-line-source!
  "The one-line text of --K or --K-file (`-` reads stdin), as a function that reads it: call it
  after the state checks, so a refused call does not block on stdin. Exit 1 unless exactly one
  of the two is given; the read exits 1 when the text is blank or has more than one line after
  trimming. The error names the flag that was given."
  [ctx k]
  (let [fk (keyword (str (name k) "-file"))
        opts (:opts ctx)]
    (when (= (contains? opts k) (contains? opts fk))
      (u/fail! u/exit-error (str "give exactly one of --" (name k) " and --" (name fk))))
    (if (contains? opts k)
      (let [v (one-line-opt! ctx k)] (fn [] v))
      (let [path (opt! ctx fk)]
        (fn []
          (let [v (str/trim (if (= "-" path)
                              (slurp *in*)
                              (let [p (fs/expand-home path)]
                                (if (fs/exists? p)
                                  (slurp (str p) :encoding "UTF-8")
                                  (u/fail! u/exit-error (str "no file " path))))))]
            (when (str/blank? v) (u/fail! u/exit-error (str "missing --" (name k))))
            ;; The value becomes one field line of the item: see item/field-re.
            (when (re-find #"[\r\n]" v)
              (u/fail! u/exit-error (str "--" (name fk) " must hold one line; put details in the"
                                         " merge request or ticket and link it")))
            v))))))

(defn- claim-update
  "The rewrite after a claim: `Claimed: by, stamp, uuid`. No phase: the item shows under NEEDS YOU
  only once the agent runs `ask`."
  [by]
  (fn [doc]
    ;; The same session can release and reclaim the item within the same minute.
    (item/set-field doc "Claimed" (str by ", " (u/stamp-str) ", " (random-uuid)))))

(defn- claim-one! [ws id by deferred-exit]
  ;; A concurrent set can postpone a candidate after we read the queue. Check again
  ;; under the item write lock. Only a plain claim by id overrides the date.
  (files/transition! ws id
                     {:from #{:open} :to :in-progress :verb "claim" :update (claim-update by)
                      :check (when deferred-exit
                               (fn [it]
                                 (when (deps/deferred? it (u/now))
                                   (u/fail! deferred-exit (str id " is not ready: not before " (:not-before it))))))}))

(defn check-claim!
  "Exit 3 if the original claim no longer owns the item."
  [claim current]
  (when-not (= (:claimed claim) (:claimed current))
    (u/fail! u/exit-conflict (str (:id claim) " is no longer held by this claim"))))

;; How long give-back! waits for the item's write lock. Other writers hold it for milliseconds,
;; so a longer wait means a stopped process (Ctrl-Z, a debugger) holds it.
(def ^:private give-back-wait-ms 30000)

(defn- give-back!
  "Undo our own claim: in-progress back to open, without Claimed and Phase. If the item's write
  lock stays held for give-back-wait-ms, exit 3: the item stays in progress, claimed by this
  session, and the message says to release it. The error's data then has :kept-claim true."
  [ws claim]
  (try
    (files/transition! ws (:id claim)
                       {:from #{:in-progress} :to :open :verb "give back"
                        ;; Rollback should finish even if the phase write timed out, so it waits
                        ;; much longer than that write, but not forever.
                        :write-wait-ms give-back-wait-ms :check (partial check-claim! claim)
                        :update #(-> % (item/remove-field "Claimed") (item/remove-field "Phase"))})
    (catch clojure.lang.ExceptionInfo e
      (if (= :busy (:write-lock (ex-data e)))
        (u/fail! u/exit-conflict
                 (str "could not give " (:id claim) " back: another session held its write lock for "
                      (u/fmt-wait give-back-wait-ms) "; it stays claimed by you: taskdock release "
                      (:id claim))
                 {:kept-claim true})
        (throw e)))))

(defn- set-phase!
  "Write a phase on an in-progress item. A start waits out competing writes and checks
  under the item write lock that it still has the same claim and resource list."
  ([ws id phase note] (set-phase! ws id phase note nil))
  ([ws id phase note claim]
   (files/rewrite! ws id {:states #{:in-progress} :verb (str "set phase " phase)
                          :write-wait-ms (when claim 5000)
                          :check (when claim
                                   (fn [current]
                                     (check-claim! claim current)
                                     ;; A resource or checkout edit can win the race before start
                                     ;; queues or takes its locks. Never report success with the old set.
                                     (when (or (not= (:resources claim) (:resources current))
                                               (not= (:checkout claim) (:checkout current)))
                                       (u/fail! u/exit-conflict (str id " resources changed. Run taskdock start " id " again")))))
                          :update #(item/set-field % "Phase" (files/phase-value phase note) {:after "Claimed"})})))

(defn fair? [ws] (= :fifo (get-in ws [:config :fairness])))

(defn- wait-key
  "The key a wait's first queue time is stored under in the session file (keep-place)."
  [ws item-id names]
  (if item-id
    (str (:name ws) "/" item-id)
    (str (:name ws) "/locks:" (str/join "," (sort names)))))

(defn- wait-printer
  "on-wait: say on stderr what we wait for, once per change."
  [r]
  (u/warn! (str "waiting for " (:held r) ":"))
  (if-let [e (:queued r)]
    (u/warn! (str "queued behind " (:by e) (when (:item e) (str " for " (:item e)))
                  (when (:workspace e) (str " (" (:workspace e) ")"))))
    (when-let [l (:lock r)]
      ;; The take id means nothing to a reader.
      (u/warn! (str/trimr (lock/render-body (dissoc l :take)))))))

(defn- repo-dirs-or-none
  "`config/repo-dirs`, or {} when it fails, for example on a malformed resources.edn. For use
  while locks are held or about to be freed: they matter more than the repo check, which is then
  skipped."
  [ws]
  (try (config/repo-dirs ws) (catch Exception _ {})))

(defn- release-checked!
  "Free locks (bodies from `lock/read-lock`) and print a reminder for each repo among them that is
  not fit to hand over. repos is {name path}. Returns the names freed, in the order of locks.
  A repo must be checked before its lock is freed (see `repos/check`), but the check must not keep
  a lock held: other locks go first, and the repo locks go whatever the check does."
  [dir repos locks]
  (let [repo? #(contains? repos (:name %))
        others (lock/release-locks! dir (remove repo? locks))
        repo-locks (filter repo? locks)
        freed (volatile! nil)
        found (try (repos/check dir repos repo-locks)
                   (catch Exception _ nil)
                   (finally (vreset! freed (lock/release-locks! dir repo-locks))))
        released (filterv (set (concat others @freed)) (map :name locks))]
    (repos/remind! found released)
    released))

(defn take-locks!
  "lock/take! for a session, with the fair queue and keep-place: the first queue time of this
  wait is stored in the session file the first time it has to wait, reused when it runs again
  after a --timeout, and cleared once it holds the locks. on-wait is called besides the printer.
  A wait that had to wait ends with `waited 5s for checkout` on stderr, before the caller
  prints `locked:`, so the log shows how long it took.
  Each repo taken gets a snapshot of its untracked files, for the check when it is freed."
  [ws by names body {:keys [wait timeout-ms on-wait key]}]
  (let [fair (fair? ws)
        ;; Every lock names its acquisition, so a snapshot is never used for a later one.
        body (update body :take #(or % (str (random-uuid))))
        stored (when (and wait fair) (session/queue-since by key))
        since (or stored (u/epoch-ms))
        waited? (atom false)
        r (lock/take! (:locks-dir ws) names body
                      {:wait wait :timeout-ms timeout-ms :fair fair :since-ms since
                       :on-wait (fn [r]
                                  (reset! waited? true)
                                  ;; A start checks the claim and resources here. A stale
                                  ;; attempt must not save a queue place for the new set.
                                  (when on-wait (on-wait r))
                                  (when (and wait fair (not stored))
                                    (session/set-queue-since! by key since))
                                  (wait-printer r))})]
    ;; Only now that we hold the locks: before, a repo could show the last holder's work.
    (when (:ok r)
      (repos/snapshot! (:locks-dir ws) (repo-dirs-or-none ws) (:taken r) (:take body)))
    (when (and (:ok r) wait fair)
      (session/clear-queue-since! by key))
    ;; Counted from the first queue time, so a wait run again after --timeout reports its
    ;; whole wait, not only the last run.
    (when (and (:ok r) (or @waited? stored))
      (u/warn! (str "waited " (u/fmt-wait (- (u/epoch-ms) since)) " for " (str/join ", " (:taken r)))))
    r))

(defn- mine
  "Names of the locks in ws's locks folder held by by."
  [ws by]
  (set (map :name (filter #(= (:holder %) by) (lock/list-locks (:locks-dir ws))))))

(defn effective-locks!
  "Effective resource locks for an item under in-place execution: its declared Resources
  plus its Checkout repo resource (when set and not \"none\"). Validates both Resources
  and Checkout against the workspace config."
  [ws it]
  (let [resources (config/check-resources! ws (:resources it))
        checkout (some->> (:checkout it) (config/check-checkout! ws))]
    (vec (distinct (concat resources (when (and checkout (not= "none" checkout)) [checkout]))))))

(defn start-item!
  "Lock every effective resource of in-progress item it for by, all or nothing. Returns the
  take result plus :item (the item after its phase change); with nothing to take, {:ok true}.
  - No resources, or by holds them all already (back from await-approval): phase working.
  - Holding some but not all: with --wait that would hold some while waiting for others, the
    one thing that can deadlock; refuse (exit 1). Without --wait, take the rest.
  - While waiting: phase waiting-locks, the note names what it waits for."
  [ws it by {:keys [wait timeout-ms why]}]
  (let [id (:id it)
        names (effective-locks! ws it)
        held (mine ws by)
        missing (vec (remove held names))]
    (when (and wait (seq missing) (some held names))
      (u/fail! u/exit-error
               (str "you hold " (str/join ", " (filter held names)) " but not " (str/join ", " missing)
                    ": release them (taskdock lock release NAMES) and start again, so you never hold some while you wait")))
    (if (empty? missing)
      {:ok true :taken [] :item (set-phase! ws id "working" nil it)}
      (let [;; Names this acquisition, so the cleanup below never deletes a lock that the
            ;; same session took again for the same item after this item was released.
            take-id (str (random-uuid))
            r (take-locks! ws by missing
                           {:holder by :item id :workspace (:name ws) :why (or why (:title it))
                            :take take-id}
                           {:wait wait :timeout-ms timeout-ms :key (wait-key ws id nil)
                            :on-wait (fn [r] (set-phase! ws id "waiting-locks" (str "waits for " (lock/wait-line r)) it))})]
        (if (:ok r)
          ;; The item may have been released or blocked by the user while we waited. Then the
          ;; locks are for nothing: give them back before reporting the conflict.
          (try (assoc r :item (set-phase! ws id "working" nil it))
               (catch Exception e
                 (lock/release-taken! (:locks-dir ws) (:taken r) take-id)
                 (throw e)))
          r)))))

(defn- start-claim!
  "Start a fresh claim, undoing it on errors or unavailable resources. A timeout keeps it."
  [ws it by opts]
  (let [r (try
            (start-item! ws it by opts)
            (catch Exception e
              (try
                (give-back! ws it)
                (catch Exception cleanup
                  (.addSuppressed e cleanup)
                  ;; A conflict usually means the claim is no longer ours: nothing to say.
                  ;; But a give-back that ran out of time leaves the item claimed by us.
                  (cond
                    (:kept-claim (ex-data cleanup)) (u/warn! (ex-message cleanup))
                    (not= u/exit-conflict (u/exit-code cleanup))
                    (u/warn! (str "could not give " (:id it) " back: " (ex-message cleanup))))))
              (throw e)))]
    (when-not (or (:ok r) (:timeout r))
      (give-back! ws it))
    r))

(defn- locked-text [it r]
  (str (:path (:item r) (:path it))
       (when (seq (:taken r)) (str "\nlocked: " (str/join ", " (:taken r))))))

(defn- not-locked
  "The exit-2 result of a start that did not get its locks."
  [id r & [extra]]
  {:text (str (if (:timeout r) "still waiting for " "held: ") (lock/wait-line r) extra)
   :data {:id id :held (:held r) :lock (:lock r) :queued (some-> (:queued r) (dissoc :path))
          :timeout (boolean (:timeout r))}
   :exit u/exit-unavailable :to-err true})

(defn- wait-opts
  "--wait and --timeout as start-item! options; --timeout needs --wait."
  [ctx]
  (let [{:keys [opts]} ctx
        timeout-ms (u/parse-duration-ms (:timeout opts))]
    (when (and timeout-ms (not (:wait opts))) (u/fail! u/exit-error "--timeout only with --wait"))
    {:wait (:wait opts) :timeout-ms timeout-ms :why (:why opts)}))

(defn- try-claim! [ws id by opts lookup now]
  (try
    (claim-one! ws id by u/exit-conflict)
    (catch clojure.lang.ExceptionInfo e
      (when-not (= u/exit-conflict (u/exit-code e)) (throw e))
      ;; The snapshot still says open. Read the winner's claim for the diagnostic.
      (when (:items opts)
        (let [why (some-> (files/find-item ws id) (unavailable-reason lookup now))]
          (u/warn! (str id ": " (or why "changed during claim")))))
      nil)))

(defn claim
  "Claim the given open ID, or the first ready item that passes the
  filters. Without an ID, losing a race for one candidate just moves on to the next.
  --start also locks its resources in the same call."
  [ctx]
  (let [ws (ws! ctx)
        by (session! ctx)
        {:keys [opts]} ctx
        start? (:start opts)
        wo (wait-opts ctx)]
    (when (and (:items opts) (first (:args ctx)))
      (u/fail! u/exit-error "use either a claim ID or --items"))
    (when (and (:wait opts) (not (and start? (first (:args ctx)))))
      (u/fail! u/exit-error "--wait only with --start and an ID"))
    (let [items (files/load-all ws)
          lk (lookup ctx ws items)
          ok (fn [it r] {:text (if r (locked-text it r) (:path it))
                         :data (cond-> {:id (:id it) :path (:path (:item r) (:path it)) :by by}
                                 r (assoc :locked (:taken r)))})]
      (if-let [raw (first (:args ctx))]
        (let [id (canon! ws raw)
              it (files/get-item! ws id)]
          (when (= :in-progress (:state it))
            (u/fail! u/exit-conflict (str id " is already claimed by " (:claimed-by it))))
          (files/check-state! it #{:open} "claim")
          (let [unmet (not-empty (deps/unmet-waits it lk))]
            (when (and start? unmet)
              (u/fail! u/exit-unavailable (str id " is not ready: waits on " (report/waits-text unmet))))
            (let [it (claim-one! ws id by (when start? u/exit-unavailable))]
              (if-not start?
                (let [deferred (deps/deferred? it (u/now))]
                  (when-not (:json opts)
                    (when unmet (u/warn! (str id " waits on " (report/waits-text unmet))))
                    (when deferred (u/warn! (str id " not before " (:not-before it)))))
                  (cond-> (ok it nil)
                    unmet (assoc-in [:data :waits] unmet)
                    deferred (assoc-in [:data :not-before] (:not-before it))))
                (let [r (start-claim! ws it by wo)]
                  (cond
                    (:ok r) (ok it r)
                    ;; A --timeout waiter keeps its claim (and its place in the queue): the next
                    ;; round is `start`, since the item is now claimed.
                    (:timeout r) (not-locked id r (str "\nthe claim stays: run taskdock start " id " --wait --timeout ..."))
                    :else (not-locked id r (str "\ngave " id " back"))))))))
        (let [fl (filters ws opts)
              now (u/now)
              selected (:items (first (select-items [{:ws ws :items items}] opts)))
              ready (deps/ready-items selected lk now)
              skip #(deps/skip-reason % fl (versions-cfg ws))
              cands (remove skip ready)]
          ;; Another session may claim a candidate between our read and our rename; that is
          ;; exit 3 from transition!, and we try the next one. With --start, a candidate whose
          ;; resources are held is given back, and we try the next one too.
          (or (some (fn [c]
                      (when-let [it (try-claim! ws (:id c) by opts lk now)]
                        (if-not start?
                          (ok it nil)
                          (let [r (start-claim! ws it by (dissoc wo :wait :timeout-ms))]
                            (if (:ok r)
                              (ok it r)
                              (do (u/warn! (str "skip " (:id it) ": " (lock/wait-line r)))
                                  nil))))))
                    cands)
              (do
                (when (:items opts)
                  (explain-unavailable! selected lk now)
                  (doseq [it ready :let [why (skip it)] :when why]
                    (u/warn! (str (:id it) ": " why))))
                (u/fail! u/exit-unavailable (if start? "nothing ready to claim and start" "nothing ready to claim")))))))))

(defn- in-progress-of!
  "The item named by arg 0, checked to be in progress and held by by (or the user)."
  [ctx ws by verb]
  (let [id (canon! ws (arg! ctx 0 "ID"))
        it (files/get-item! ws id)]
    (files/check-state! it #{:in-progress} verb)
    (files/check-holder! ws it by)
    it))

(defn- dependency-watch-dirs
  "Watch the live folders that can lose a dependency to an atomic done/drop rename,
  and the current workspace where the waiting item can be edited or released."
  [ctx ws unmet]
  (let [roots (into #{(:root ws)}
                    (keep #(some-> (wss/for-id (:user-config ctx) (:id %)) :root fs/path))
                    unmet)]
    (vec (for [root roots
               state deps/live-states
               :let [dir (files/state-dir {:root root} state)]
               :when (fs/directory? dir)]
           dir))))

(defn- wait-for-dependencies!
  "Return the current item and any unfinished dependencies at the deadline. Arm and recheck
  before sleeping, so a completion between the initial read and the watch is seen."
  [ctx ws by wait deadline]
  (let [snapshot (fn []
                   (let [it (in-progress-of! ctx ws by "start")]
                     [it (when (seq (:waits it))
                           (deps/unmet-waits it (wss/current-lookup ws (:user-config ctx))))]))]
    (loop [previous nil]
      (let [[it unmet] (snapshot)
            remaining (when deadline (- deadline (u/epoch-ms)))]
        (if (or (empty? unmet) (not wait) (and remaining (<= remaining 0)))
          [it unmet]
          (do
            (when-not previous
              (when (seq (mine ws by))
                (u/fail! u/exit-error "release your locks before waiting on dependencies"))
              (watch/check-available!))
            (when (not= previous unmet)
              (let [note (str "waits on " (report/waits-text unmet))]
                (set-phase! ws (:id it) "waiting-items" note)
                (u/warn! (str (:id it) " " note))))
            (watch/wait-for-change! (dependency-watch-dirs ctx ws unmet) remaining
                                    #(let [[_ current] (snapshot)] (not= unmet current)))
            (recur unmet)))))))

(defn start
  "Wait for a claimed item's dependencies, then lock its resources. Also
  \"back to work\" after await-approval: when the session holds them all, it only sets working."
  [ctx]
  (let [ws (ws! ctx)
        by (session! ctx)
        {:keys [wait timeout-ms] :as wo} (wait-opts ctx)
        deadline (when timeout-ms (+ (u/epoch-ms) timeout-ms))
        [it unmet] (wait-for-dependencies! ctx ws by wait deadline)
        id (:id it)]
    (if (seq unmet)
      {:text (str id (if wait " is still waiting on " " waits on ") (report/waits-text unmet))
       :data {:id id :waits unmet :timeout (boolean wait)}
       :exit u/exit-unavailable :to-err true}
      (let [remaining (when deadline (max 0 (- deadline (u/epoch-ms))))
            r (start-item! ws it by (assoc wo :timeout-ms remaining))]
        (if (:ok r)
          {:text (locked-text it r) :data {:id id :path (:path (:item r)) :locked (:taken r)}}
          (not-locked id r))))))

(defn notify!
  "Run :notify-cmd with the message as its last argument. Never wait for it: a slow or broken
  notifier must not hold up an agent. Only a failure to start it is seen; that is one warning."
  [ws msg]
  (when-let [cmd (seq (get-in ws [:config :notify-cmd]))]
    (try (p/process (conj (vec cmd) msg) {:in :inherit :out :discard :err :discard})
         (catch Exception e
           (u/warn! (str "warning: notify-cmd failed: " (ex-message e)))))))

(defn- phase-cmd
  "ask and await-approval: set the phase with the note, notify the user."
  [ctx phase verb]
  (let [ws (ws! ctx)
        by (session! ctx)
        it (in-progress-of! ctx ws by verb)
        note (one-line-opt! ctx :note)
        it' (set-phase! ws (:id it) phase note)]
    (notify! ws (str (:id it) " " phase ": " (:title it) ": " note))
    {:text (:path it') :data {:id (:id it) :path (:path it') :phase phase :note note}}))

(defn ask
  "Phase asking: the agent waits for the user's answers. Shows under NEEDS YOU."
  [ctx]
  (phase-cmd ctx "asking" "ask about"))

(defn await-approval
  "Phase approval: a draft waits for the user's yes. Shows under NEEDS YOU; locks are kept."
  [ctx]
  (phase-cmd ctx "approval" "await approval for"))

(defn grant
  "Record gates the user granted ahead for this item (README, Concepts: Grants):
  `Granted: commit, push (2026-12-07: note)`. Only gates in :grantable; a second grant adds to
  the line. `none` records that the user granted nothing (`Granted: none (2026-12-07: note)`),
  so the answer is on the item like any other and the next agent does not ask again."
  [ctx]
  (let [ws (ws! ctx)
        by (session! ctx)
        gs (gates/parse-gates (str/join " " (rest (:args ctx))))
        _ (when (empty? gs)
            (u/fail! u/exit-error "name the gates: taskdock grant ID commit,push (or none)"))
        none? (= [:none] gs)
        _ (when (and (not none?) (some #{:none} gs))
            (u/fail! u/exit-error "none goes alone: taskdock grant ID none"))
        eff (gates/effective (get-in ws [:config :gates]))
        known (set (map :id (concat (:approval eff) (:forbidden eff))))
        ;; The checks below skip `none`: it names no gate.
        gs (if none? [] gs)
        _ (when-let [bad (seq (remove known gs))]
            (u/fail! u/exit-error (str "unknown gate: " (str/join ", " (map name bad)))))
        _ (when-let [bad (seq (remove (set (:grantable eff)) gs))]
            (u/fail! u/exit-error (str "not grantable: " (str/join ", " (map name bad))
                                       ". Grantable: " (str/join ", " (map name (:grantable eff)))
                                       ". Other gates need a fresh yes each time.")))
        note (some-> (get-in ctx [:opts :note]) str str/trim not-empty)
        _ (when (and note (re-find #"[\r\n]" note)) (u/fail! u/exit-error "--note is one line"))
        it (in-progress-of! ctx ws by "grant gates for")
        entry (str (if none? "none" (str/join ", " (map gates/gate-name gs)))
                   " (" (u/date-str) (when note (str ": " note)) ")")
        it' (files/rewrite! ws (:id it)
                            {:update (fn [doc]
                                       (let [cur (item/field doc "Granted")]
                                         (item/set-field doc "Granted"
                                                         (if (u/no-value? cur) entry (str cur "; " entry))
                                                         {:after "Claimed"})))})]
    {:text (:path it') :data {:id (:id it) :path (:path it') :granted (mapv gates/gate-name gs)}}))

(defn answer
  "Record the user's answers on an open, blocked or in-progress item. Append a dated heading
   at the end of the file. Each call adds its own block, so later answers never overwrite earlier
   ones and the next session that takes the item reads them all."
  [ctx]
  (let [ws (ws! ctx)
        by (session! ctx)
        {:keys [text text-file]} (:opts ctx)
        _ (when (= (some? text) (some? text-file))
            (u/fail! u/exit-error "give exactly one of --text and --text-file"))
        id (canon! ws (arg! ctx 0 "ID"))
        verb "record answers for"
        check-holder #(files/check-holder! ws % by)
        it (files/get-item! ws id)
        ;; Check before reading stdin so a refused call does not wait for input.
        _ (files/check-state! it deps/live-states verb)
        _ (check-holder it)
        text (str/trim (str (if text-file
                              (if (= "-" text-file)
                                (slurp *in*)
                                (let [p (fs/expand-home text-file)]
                                  (if (fs/exists? p)
                                    (slurp (str p) :encoding "UTF-8")
                                    (u/fail! u/exit-error (str "no file " text-file)))))
                              text)))
        _ (when (str/blank? text) (u/fail! u/exit-error "the answers are empty"))
        heading (str "**Answers:** (" (u/stamp-str) ")")
        ;; The item may be closed or claimed while we read. Check again under its write lock.
        it' (files/rewrite! ws id {:states deps/live-states :verb verb :check check-holder
                                   :update #(item/append-block % heading text)})]
    {:text (:path it') :data {:id id :path (:path it')}}))

;; The item's new path, plus the locks that were released with it.
(defn- released-text [path released]
  (str path (when (seq released) (str "\nreleased: " (str/join ", " released)))))

(defn- finish!
  "The shared part of done, drop, block, unblock and release: check state and holder, move the
  item, then release every lock taken for it, with a reminder for each repo left dirty.
  :text, when given, is called after the checks (it may read stdin) and :update gets its value."
  [ctx {:keys [from to verb update text check same-claim?]}]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        it (files/get-item! ws id)]
    (files/check-state! it from verb)
    (files/check-holder! ws it (:by ctx))
    (let [update (if text (update (text)) update)
          ;; Reading a status from stdin can outlast the claim we checked above.
          check (fn [current]
                  (when same-claim? (check-claim! it current))
                  (when check (check current)))
          it' (files/transition! ws id {:from from :to to :verb verb :update update :check check})
          ;; Locks go after the move: if the move fails, the session still holds its locks.
          dir (locks-dir ws)
          ;; Read the locks once, straight after the move. The item may be open now, and while
          ;; the repos are checked another session can start it and lock the same resources:
          ;; those locks are not ours to release.
          locks (lock/item-locks dir (:name ws) id)
          released (release-checked! dir (repo-dirs-or-none ws) locks)]
      {:text (released-text (:path it') released)
       :data {:id id :path (:path it') :state (report/state-name to) :released released}})))

(defn- result-update
  [result]
  (fn [doc]
    (-> doc
        (item/set-field "Result" (str (u/date-str) ": " result))
        (item/remove-field "Phase"))))

(defn done-update
  "Record the dated result and clear Phase and Blocked by on completion."
  [result]
  (comp #(item/remove-field % "Blocked by") (result-update result)))

(def ^:private close-action {:from #{:open :in-progress :blocked} :to :done :verb "close"})

(defn drop-item
  "Move an item to dropped/ with `Result: date: text`. (`drop` is taken in clojure.core.)"
  [ctx]
  (let [text (one-line-source! ctx :result)]
    (finish! ctx {:from #{:open :in-progress :blocked} :to :dropped :verb "drop" :text text
                  :update result-update})))

(defn block-update
  "Pure doc transform for `block`: write `Blocked by: YYYY-MM-DD: reason` and remove `Phase`,
  `Claimed` and `Granted`."
  [reason]
  (fn [doc]
    (-> doc
        (item/set-field "Blocked by" (str (u/date-str) ": " reason))
        (item/remove-field "Phase")
        (item/remove-field "Claimed")
        ;; Grants were given to the session that held the item; whoever
        ;; unblocks it asks again.
        (item/remove-field "Granted"))))

(defn block
  "Move an item to blocked/ with `Blocked by: date: reason`. The claim is removed: whoever
  unblocks it later may be another session. A batch can check the verified item under the
  write lock immediately before the move."
  ([ctx] (block ctx nil))
  ([ctx check]
   (let [text (one-line-source! ctx :reason)]
     (finish! ctx {:from #{:open :in-progress} :to :blocked :verb "block" :text text :check check
                   :update block-update}))))

(defn unblock
  "Move a blocked item back to open/. `Blocked by:` stays as history, marked
  `(unblocked YYYY-MM-DD)`."
  [ctx]
  (finish! ctx {:from #{:blocked} :to :open :verb "unblock"
                ;; Kept as history, but an agent that claims the item later reads the item's
                ;; text: an unmarked "Blocked by: wait for X" reads like an order still in force.
                ;; A later `block` replaces the whole line. An item put into blocked/ by hand may
                ;; have no `Blocked by:`; then there is nothing to mark.
                :update (fn [doc]
                          (if-let [b (item/field doc "Blocked by")]
                            (item/set-field doc "Blocked by"
                                            (str b " (unblocked " (u/date-str) ")"))
                            doc))}))

(defn- release-note! [{:keys [note note-file]}]
  (when (and note note-file)
    (u/fail! u/exit-error "give only one of --note and --note-file"))
  (when-let [s (or note (when note-file (read-input-file! note-file "note")))]
    (when (str/blank? s) (u/fail! u/exit-error "the status note is empty"))
    s))

(defn release
  "Return the item to open, optionally leaving a dated status. Grants end with the claim."
  [ctx]
  (let [removed? (volatile! false)
        give-back (fn [status doc]
                    ;; Report the grant actually present under the write lock.
                    (vreset! removed? (some? (item/field doc "Granted")))
                    (cond-> (-> doc (item/remove-field "Claimed") (item/remove-field "Phase")
                                (item/remove-field "Granted"))
                      status (item/append-block (str "**Status:** (" (u/stamp-str) ")") status)))
        result (finish! ctx {:from #{:in-progress} :to :open :verb "release" :same-claim? true
                             :text #(release-note! (:opts ctx))
                             :update #(partial give-back %)})]
    (cond-> result
      @removed? (update :text str "\ngrant removed: the next session must ask again")
      @removed? (assoc-in [:data :grant-removed] true))))

;; ------------------------------------------------------------- content

(defn show
  "Print the state above the item text. With --json, return parsed fields and prompt."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        items (files/load-all ws)
        lk (lookup ctx ws items)
        it (or (some #(when (= id (:id %)) %) items) (u/fail! u/exit-error (str "no item " id)))]
    {:text (str/trimr (str (report/item-state-line it) "\n\n" (item/render (:doc it))))
     :data (merge (report/item-data it lk (u/now)) (item/content (:doc it)))}))

(defn path
  "The item's file path, wherever it is now."
  [ctx]
  (let [ws (ws! ctx)
        it (files/get-item! ws (canon! ws (arg! ctx 0 "ID")))]
    {:text (:path it) :data {:id (:id it) :path (:path it)}}))

(defn depend
  "Add (--on) or remove (--off) waits of an item. Ids that could not be parsed are kept in the
  line, so a hand-written entry is never lost."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        on (id-list ws (:on opts))
        off (set (id-list ws (:off opts)))
        _ (when (and (empty? on) (empty? off)) (u/fail! u/exit-error "give --on IDS or --off IDS"))
        items (files/load-all ws)
        lk (lookup ctx ws items)
        ;; --off may name an id that no longer exists, to clean up a stale wait.
        _ (when-let [bad (seq (remove #(some? (lk %)) on))]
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
    (let [all (files/load-all ws)] (cycle-warnings! all (lookup ctx ws all)))
    ;; Like every command that changes an item, print its path; --json keeps the new value.
    {:text (:path it) :data {:id id :waits-on (:waits it) :value v :path (:path it)}}))

(defn- prepare-resource-change!
  "Refuse a live wait or held locks. Forget a timed-out wait's place for the old set."
  [ws {:keys [id claimed-by]}]
  (let [dir (locks-dir ws)]
    ;; Check the queue first. A successful waiter takes its locks before leaving the queue.
    (when (some #(and (= id (:item %))
                      (or (nil? (:workspace %)) (= (:name ws) (:workspace %)))
                      (not (queue/stale? %)))
                (queue/entries dir))
      (u/fail! u/exit-conflict (str id " is queued for locks. Stop the wait or let it time out first.")))
    (when-let [locks (seq (lock/item-locks dir (:name ws) id))]
      (u/fail! u/exit-conflict (str id " holds locks. Release them first with taskdock lock release "
                                    (str/join "," (map :name locks)))))
    ;; Never use an unchecked name from a hand-edited item as a session file name.
    (when (and claimed-by (re-matches u/by-pattern claimed-by))
      (session/clear-queue-since! claimed-by (wait-key ws id nil)))))

(defn resource
  "Change the resources for the next start of an open or claimed item. As with depend,
  removals may name stale entries and take precedence over additions."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        additions (remove u/no-value? (u/split-lists (:add opts)))
        removals (set (map str/lower-case (u/split-lists (:remove opts))))
        _ (when (and (empty? additions) (empty? removals))
            (u/fail! u/exit-error "give --add R or --remove R"))
        checked (when (seq additions) (mapv lock/check-name! (config/check-resources! ws additions)))
        revised #(remove removals (distinct (concat % checked)))
        it (files/rewrite!
            ws id
            {:states #{:open :in-progress} :verb "change resources for"
             :check (fn [it]
                      (when (= :in-progress (:state it))
                        (files/check-holder! ws it (by! ctx)))
                      (when (not= (:resources it) (revised (:resources it)))
                        (prepare-resource-change! ws it)))
             :update (fn [doc]
                       (let [cur (files/split-names (item/field doc "Resources"))
                             names (revised cur)]
                         (if (= cur names)
                           doc
                           (cond-> (item/set-field doc "Resources" (render-resources names) {:after "Waits on"})
                             ;; A previous start's phase describes the old set of locks.
                             (#{"waiting-locks" "working"} (:phase (report/phase-info (item/field doc "Phase"))))
                             (item/remove-field "Phase")))))})]
    {:text (:path it) :data {:id id :resources (:resources it) :path (:path it)}}))

(defn- unclassified-mrs [ws doc entries known-issues]
  ;; Use the same title and fields as the legacy completion summary. Read them
  ;; from the locked document in case another session edited it during mr open.
  (let [text (lookups/item-text (assoc (item/header doc) :doc doc))
        {:keys [git-host tickets]} (:config ws)
        possible-prs (when (= :github (:adapter tickets))
                       (remove known-issues (tickets/refs tickets text)))]
    (seq (remove (set entries) (concat (githost/refs git-host text) possible-prs)))))

(defn add-related
  "Pure document transform behind `add-related!`: append already checked entries to doc's
  Related field (and optionally Produced MRs), skipping entries already present. Returns
  {:doc doc' :skipped [...] :unclassified seq-or-nil}. When :opened? is true and doc has no
  Produced MRs field yet, any earlier MR refs found in doc are returned under :unclassified
  and Produced MRs is omitted so legacy completion summaries keep counting them."
  ([doc entries] (add-related doc entries nil))
  ([doc entries {:keys [ws produced opened? known-issues] :or {known-issues #{}}}]
   (let [cur (item/field doc "Related")
         present (set (item/related-entries cur))
         new (vec (distinct (remove present entries)))
         outputs (item/produced-mrs doc)
         unclassified (when (and opened? (nil? outputs))
                        (unclassified-mrs ws doc entries known-issues))
         cur (when-not (u/no-value? cur) (str/trim cur))
         add (not-empty (item/render-related new))
         v (cond (nil? add) cur
                 (str/blank? cur) add
                 :else (str cur ", " add))
         doc' (cond-> (item/set-field doc "Related" (or v "-") {:after "Added"})
                (and produced (not unclassified))
                (item/set-field "Produced MRs" (item/render-produced outputs produced)
                                {:after "Related"}))]
     {:doc doc'
      :skipped (vec (filter present entries))
      :unclassified unclassified})))

(defn- completion-mr! [{:keys [ws opts] :as ctx}]
  (let [raw (one-line-opt! ctx :produced-mr)
        cfg (get-in ws [:config :git-host])
        policy (get-in ws [:config :done-at])
        offline? (:q opts)]
    (when-not (and (githost/valid-ref? cfg raw) (not (str/includes? raw ",")))
      (u/fail! u/exit-error (str "not a merge request ref: " raw)))
    (let [env (if offline? {:host (githost/adapter cfg true)} (lookups/env ws false))
          ref (githost/pin-ref! (:host env) raw offline?)
          key (lookups/mr-key env ref)
          mr (when (and (:host env) (not offline?))
               (get (lookups/mrs! env [ref]) key))]
      (when (:missing mr) (u/fail! u/exit-error (str ref ": no such merge request")))
      (when (:error mr) (u/fail! u/exit-error (str "could not check " ref ": " (:error mr))))
      ;; Canonical lookup keys omit the host. Check URLs before accepting either
      ;; the supplied ref or an existing spelling from the item.
      (when (and mr (not (githost/same-host? ref (:url mr))))
        (u/fail! u/exit-error "the MR URL does not match the configured git host"))
      (when (or (and (= :mr-merged policy) (not= :merged (:state mr)))
                (and (= :mr-open policy) (not (#{:opened :merged} (:state mr)))))
        (u/fail! u/exit-conflict (str ref ": cannot verify completion under :done-at " policy)))
      ;; Keep the spelling already used in each field, including configured aliases.
      {:ref ref :matches? #(and (githost/valid-ref? cfg %)
                                (or (nil? mr) (githost/same-host? % (:url mr)))
                                (= key (lookups/mr-key env %)))})))

(defn- with-completion-links [doc {:keys [matches? ref]}]
  (let [related (first (filter matches? (item/related-entries (item/field doc "Related"))))
        produced (first (filter matches? (item/produced-mrs doc)))
        link (or related produced ref)]
    (if (and related produced)
      doc
      (:doc (add-related doc [link] {:produced [link]})))))

(defn- completion-items! [{:keys [opts args by] :as ctx}]
  (when (and (:items opts) (seq args))
    (u/fail! u/exit-error "give positional ids or --items, not both"))
  (let [ws (ws! ctx)
        ids (id-list ws (or (:items opts) args))]
    (when (empty? ids) (u/fail! u/exit-error "missing item ids"))
    (mapv (fn [id]
            (when-not (= (config/prefix ws) (ids/id-prefix id))
              (u/fail! u/exit-error (str id ": select items in one workspace")))
            (let [it (files/get-item! ws id)]
              (files/check-state! it (conj (:from close-action) :done) "close")
              (files/check-holder! ws it by)
              it))
          ids)))

(defn- check-completion! [it mr result]
  ;; A retry may cross midnight. Compare the result without its original date.
  (when (or (and (or (= :done (:state it)) (not (u/no-value? (:result it))))
                 (not= result (str/replace-first (str (:result it)) #"^\d{4}-\d\d-\d\d: " "")))
            (and (= :done (:state it))
                 (not= (:doc it) (with-completion-links (:doc it) mr))))
    (u/fail! u/exit-conflict (str (:id it) " has different completion links or result"))))

(defn- finish-selection! [ctx items mr result]
  ;; Keep successful paths for both text and JSON if a later transition fails.
  (loop [[it & more] items, completed []]
    (let [attempt (when it
                    (try
                      (finish! (assoc ctx :args [(:id it)])
                               (assoc close-action
                                      :check #(do (check-claim! it %)
                                                  (check-completion! % mr result))
                                      :update (comp (done-update result) #(with-completion-links % mr))))
                      (catch Exception e
                        (u/warn! (str "taskdock: " (:id it) ": " (ex-message e)))
                        {:exit (or (u/exit-code e) u/exit-error)})))]
      (if (:data attempt)
        (recur more (conj completed attempt))
        {:exit (:exit attempt)
         :text (str/join "\n" (map :text completed))
         :data (mapv :data completed)}))))

(defn done
  "Close one item or record a shared MR and result on a selection. The batch runner
  supplies its own verification under the write lock for a single item."
  ([{:keys [opts args] :as ctx}]
   (if (and (nil? (:items opts)) (nil? (:produced-mr opts)) (<= (count args) 1))
     (done ctx nil)
     (let [text (one-line-source! ctx :result)
           items (completion-items! ctx)
           mr (completion-mr! ctx)
           result (text)]
       (doseq [it items] (check-completion! it mr result))
       (finish-selection! ctx (remove #(= :done (:state %)) items) mr result))))
  ([ctx check]
   (finish! ctx (assoc close-action :text (one-line-source! ctx :result) :check check
                       :update done-update))))

(defn add-related!
  "Append already checked entries to an item's Related field in one atomic rewrite. The current
  value is kept as it is. An entry equal to a whole entry already in it is skipped
  (item/related-entries splits the value). Returns the rewritten item, with :skipped, the
  entries that were already there. On MR creation, return any :unclassified refs that
  prevented starting a produced list. Explicit links always record the requested outputs.
  With :claim, only link to the original in-progress claim. With :check, run (check current)
  under the item write lock (alongside :claim if given) before rewriting."
  [ws id entries & [{:keys [produced opened? known-issues claim check] :or {known-issues #{}}}]]
  (let [result (volatile! nil)
        combined-check (when (or claim check)
                         (fn [current]
                           (when claim (check-claim! claim current))
                           (when check (check current))))
        it (files/rewrite!
            ws id
            {:check combined-check
             :states (when claim #{:in-progress})
             :verb "link"
             :update (fn [doc]
                       (let [{:keys [doc skipped unclassified]}
                             (add-related doc entries {:ws ws :produced produced :opened? opened?
                                                       :known-issues known-issues})]
                         (vreset! result {:skipped skipped :unclassified unclassified})
                         doc))})]
    (merge it @result)))

(defn link
  "Add tickets, merge requests, item ids and text to `Related:`, without duplicates, with the
  same checks as `add` (see related-entries!)."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        self? (some #(= id (ids/canonical (config/prefix ws) %))
                    (u/split-lists (get opts :related-item)))
        _ (when self? (u/fail! u/exit-error (str "--related-item " id ": no item can name itself")))
        {:keys [related produced]} (related-entries! ctx ws (lookup ctx ws (files/load-all ws)) opts)]
    (when (and (empty? related) (nil? produced))
      (u/fail! u/exit-error "give --ticket REF, --mr REF, --produced-mr REF, --related-item ID or --related TEXT"))
    (let [it (add-related! ws id related {:produced produced})]
      (doseq [e (:skipped it)] (u/warn! (str e ": already in Related")))
      ;; Print the path like every changing command; --json has the Related entries as a list.
      {:text (:path it)
       :data {:id id :related (item/related-entries (item/field (:doc it) "Related"))
              :produced-mrs (item/produced-mrs (:doc it)) :path (:path it)}})))

(defn edit
  "Replace the supplied parts of an open item. Each list replaces all its previous entries."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        {:keys [opts]} ctx
        _ (when-not (some opts [:title :prompt-file :needs :done])
            (u/fail! u/exit-error "give --title, --prompt-file, --needs or --done"))
        title (when (contains? opts :title) (read-title! ctx))
        needs (when (:needs opts) (list-field-value! opts :needs))
        done (when (:done opts) (list-field-value! opts :done))
        prompt-file (when (contains? opts :prompt-file) (opt! ctx :prompt-file))]
    ;; Refuse closed or claimed items before potentially blocking on stdin. The store
    ;; rechecks the state when writing, as the item can be claimed while we read.
    (files/check-state! (files/get-item! ws id) #{:open} "edit")
    (let [prompt (when prompt-file (str/trim (read-input-file! prompt-file "prompt")))]
      (when (and prompt-file (str/blank? prompt))
        (u/fail! u/exit-error "the item needs a non-blank prompt"))
      (let [replace-content (fn [doc]
                              (let [header (item/header-index doc)
                                    marker (item/prompt-index doc)]
                                (when-not (and header (or (nil? marker) (< header marker)))
                                  (u/fail! u/exit-manual (str id " has no item header: fix it by hand")))
                                (cond-> doc
                                  title (item/replace-title title)
                                  prompt (item/replace-prompt prompt)
                                  needs (item/set-field "Needs from the user" needs {:after "Resources"})
                                  done (item/set-field "Done when" done {:after "Needs from the user"}))))
            it (files/rewrite! ws id {:states #{:open} :verb "edit" :update replace-content})]
        {:text (:path it) :data {:id id :path (:path it)}}))))

(def ^:private settable-builtin-fields
  {"not before" "Not before"
   "checkout" "Checkout"
   "branch" "Branch"
   "base" "Base"})

(defn- builtin-field-after
  "Where to insert a newly set optional built-in field in doc."
  [doc n]
  (case n
    "Checkout" {:after "Resources"}
    "Branch" {:after (if (item/field doc "Checkout") "Checkout" "Resources")}
    "Base" {:after (cond
                     (item/field doc "Branch") "Branch"
                     (item/field doc "Checkout") "Checkout"
                     :else "Resources")}
    nil))

(defn set-field
  "Set an extra field or an optional built-in field (Not before, Checkout, Branch, Base).
  Refuses changing Checkout on an in-progress item so active lock invariants hold."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        raw-n (str/trim (arg! ctx 1 "NAME"))
        raw-v (arg! ctx 2 "VALUE")
        k (item/field-key raw-n)
        [n v] (case k
                "not before" ["Not before" (check-not-before! (str/trim raw-v))]
                "checkout" ["Checkout" (config/check-checkout! ws raw-v)]
                "branch" ["Branch" (check-one-line-field! "Branch" raw-v)]
                "base" ["Base" (check-one-line-field! "Base" raw-v)]
                (do (check-field-value! ws raw-n raw-v)
                    [(canonical-field-name ws raw-n) (str/trim raw-v)]))
        it (files/rewrite! ws id
                           {:check (when (= "Checkout" n)
                                     (fn [current]
                                       (when (= :in-progress (:state current))
                                         (u/fail! u/exit-conflict
                                                  (str id " is in-progress: cannot change Checkout while claimed")))))
                            :update (fn [doc]
                                      (item/set-field doc n v (builtin-field-after doc n)))})]
    {:text (:path it) :data {:id id :field n :value v :path (:path it)}}))

(defn unset-field
  "Remove an extra field or an optional built-in field (Not before, Checkout, Branch, Base).
  Refuses removing Checkout on an in-progress item so active lock invariants hold."
  [ctx]
  (let [ws (ws! ctx)
        id (canon! ws (arg! ctx 0 "ID"))
        raw-n (str/trim (arg! ctx 1 "NAME"))
        k (item/field-key raw-n)
        n (or (settable-builtin-fields k) raw-n)]
    (when (and (item/reserved-field? n) (not (contains? settable-builtin-fields k)))
      (u/fail! u/exit-error (str "\"" n "\" is a built-in field")))
    (when (:required (field-def ws n))
      (u/fail! u/exit-error (str "field " n " is required")))
    (let [it (files/rewrite! ws id
                             {:check (when (= "Checkout" n)
                                       (fn [current]
                                         (when (= :in-progress (:state current))
                                           (u/fail! u/exit-conflict
                                                    (str id " is in-progress: cannot change Checkout while claimed")))))
                              :update #(item/remove-field % n)})]
      {:text (:path it) :data {:id id :field n :path (:path it)}})))

;; ------------------------------------------------------------- views

(defn view-workspaces
  "The workspaces a view covers: with --all-workspaces every registered one, else this one."
  [ctx]
  (let [wss (if (get-in ctx [:opts :all-workspaces])
              (wss/scope (:ws ctx) (:user-config ctx) true)
              [(ws! ctx)])]
    ;; No registry and no workspace here: the usual "no workspace" error.
    (when (empty? wss) (ws! ctx))
    wss))

(defn- scope
  "The workspaces a view covers (`view-workspaces`), each with its items and its
  cross-workspace lookup."
  [ctx]
  (vec (for [w (view-workspaces ctx)]
         (let [items (files/load-all w)]
           {:ws w :items items :lookup (lookup ctx w items)}))))

(defn group-header
  "`== a, b (where)`: the header of one block of a multi-workspace view, for the workspaces
  that share one source (a locks folder, a ticket system, a git host)."
  [names where]
  (str "== " (str/join ", " names) " (" where ")"))

(defn list-items
  "Items in the live states (or --state, or --all), minus those the filters skip. With
  --all-workspaces, every registered workspace, with a workspace column."
  [ctx]
  (let [{:keys [opts]} ctx
        all? (:all-workspaces opts)
        now (u/now)
        states (if-let [s (:state opts)]
                 (set (map #(or (files/parse-state %) (u/fail! u/exit-error (str "bad state: " %)))
                           (u/split-lists s)))
                 (if (:all opts) (set files/states) deps/live-states))
        rows (vec (for [{:keys [ws items lookup]} (select-items (scope ctx) opts)
                        :let [_ (cycle-warnings! items lookup)
                              fl (filters ws opts)]
                        it items
                        :when (and (states (:state it)) (not (deps/skip-reason it fl (versions-cfg ws))))]
                    [it lookup]))]
    {:text (str/join "\n" (report/table (mapv (fn [[it lk]] (report/item-row it lk all?)) rows) ""))
     :data (mapv (fn [[it lk]] (report/item-data it lk now)) rows)}))

(defn next-items
  "The first n ready items, in claim order, without claiming them. Exit 2 when there are none.
  Skipped items are reported on stderr, so it is clear why an item was passed over. With
  --all-workspaces: each workspace's claim order, workspace by workspace in registry order."
  [ctx]
  (let [{:keys [opts]} ctx
        all? (:all-workspaces opts)
        now (u/now)
        n (let [n (or (:n opts) 1)] (if (and (integer? n) (pos? n)) n (u/fail! u/exit-error "-n must be a positive number")))
        selected (select-items (scope ctx) opts)
        cands (for [{:keys [ws items lookup]} selected
                    :let [_ (cycle-warnings! items lookup)
                          fl (filters ws opts)]
                    it (deps/ready-items items lookup now)]
                [it lookup (deps/skip-reason it fl (versions-cfg ws))])
        picked (loop [[[it lk why :as c] & more] cands acc []]
                 (if (or (nil? c) (>= (count acc) n))
                   acc
                   (if why
                     (do (u/warn! (str "skip " (:id it) ": " why)) (recur more acc))
                     (recur more (conj acc [it lk])))))]
    (if (empty? picked)
      (do
        (when (:items opts)
          (doseq [{:keys [items lookup]} selected]
            (explain-unavailable! items lookup now)))
        {:text "nothing ready" :data [] :exit u/exit-unavailable :to-err true})
      {:text (str/join "\n" (report/table (mapv (fn [[it lk]] (report/item-row it lk all?)) picked) ""))
       :data (mapv (fn [[it lk]] (report/item-data it lk now)) picked)})))

(defn status
  "The overview screen: what needs the user, what runs, what is ready, waiting, blocked, and
  which locks are held. --all-workspaces: one block per workspace (with --json, one set of
  sections whose rows carry their workspace)."
  [ctx]
  (let [{:keys [opts]} ctx
        all? (:all-workspaces opts)
        only (some-> (:section opts) str/lower-case keyword)
        _ (when (and only (not (some #(= only (first %)) report/section-titles)))
            (u/fail! u/exit-error (str "bad --section; use one of: " (str/join ", " (map (comp name first) report/section-titles)))))
        per (vec (for [{:keys [ws items lookup]} (scope ctx)]
                   (let [;; Waiters show under the lock they want. A read-only view may
                         ;; delete stale queue entries.
                         locks (queue/with-waiters (lock/list-locks (locks-dir ws))
                                 (queue/live-entries! (locks-dir ws)))
                         ;; Several workspaces may share one locks folder: in a multi-workspace
                         ;; view each lock shows once, under the workspace that took it.
                         locks (if all? (filter #(or (nil? (:workspace %)) (= (:workspace %) (:name ws))) locks) locks)]
                     ;; The BLOCKED rows get their merge-request states from the git host
                     ;; (taskdock.views/blocked-mrs, passed in by the CLI: this namespace
                     ;; does no network reads of its own).
                     [ws (update (report/status-sections items lookup locks) :blocked
                                 #((or (:blocked-hook ctx) (fn [_ _ _ rows] rows)) ctx ws items %))])))]
    (if-not all?
      (let [sections (second (first per))]
        {:text (report/status-text sections only)
         :data (report/status-data sections only)})
      {:text (str/join "\n\n" (for [[ws sections] per]
                                (str "== " (:name ws) " (" (:root ws) ")\n" (report/status-text sections only))))
       :data (let [merged (apply merge-with into (map second per))]
               (report/status-data merged only))})))

;; ------------------------------------------------------------- locks and resources

(defn lock-take
  "Take one or more resource locks, all or nothing. Without --wait, exit 2 when one is held (or
  an older waiter in the queue needs it); with --wait, block until all are free (exit 2 if
  --timeout passes first; running it again keeps the place in the queue)."
  [ctx]
  (let [ws (ws! ctx)
        by (session! ctx)
        {:keys [opts args]} ctx
        _ (when (empty? args) (u/fail! u/exit-error "name at least one resource"))
        names (mapv lock/check-name! (config/check-resources! ws (mapcat u/split-list args)))
        item-id (some->> (:item opts) (canon! ws))
        {:keys [wait timeout-ms]} (wait-opts ctx)
        r (take-locks! ws by names
                       {:holder by :item item-id :workspace (:name ws) :why (:why opts)}
                       {:wait wait :timeout-ms timeout-ms :key (wait-key ws item-id names)})]
    (if (:ok r)
      {:text (str "locked: " (str/join ", " (:taken r))) :data {:locked (:taken r)}}
      {:text (str (if (:timeout r) "still waiting for " "held: ") (lock/wait-line r))
       :data {:held (:held r) :lock (:lock r) :queued (some-> (:queued r) (dissoc :path))
              :timeout (boolean (:timeout r))}
       :exit u/exit-unavailable :to-err true})))

(defn lock-release
  "Release named locks, or --all of this session's. Another holder's lock needs --force."
  [ctx]
  (let [ws (ws! ctx)
        by (by! ctx)
        {:keys [opts args]} ctx
        names (if (:all opts)
                (map :name (filter #(= (:holder %) by) (lock/list-locks (locks-dir ws))))
                (distinct (map (comp str/lower-case str/trim) (mapcat u/split-list args))))
        _ (when (and (empty? names) (not (:all opts))) (u/fail! u/exit-error "name a resource, or --all"))
        dir (locks-dir ws)
        locks (lock/releasable! dir names by (:force opts))
        released (release-checked! dir (repo-dirs-or-none ws) locks)
        ;; A lock that was not held, or that someone else released first, is reported as not held.
        r {:released released :not-held (vec (remove (set released) names))}]
    {:text (str "released: " (if (seq (:released r)) (str/join ", " (:released r)) "-")
                (when (seq (:not-held r)) (str "\nnot held: " (str/join ", " (:not-held r)))))
     :data r}))

(defn kept-repo-lock?
  "true for a lock that `session end` keeps: a repo lock (name in repo-dirs, from
  `config/repo-dirs`) whose item is still in progress, claimed by the lock's holder. lookup:
  id -> item."
  [repo-dirs lookup l]
  (boolean (and (contains? repo-dirs (:name l)) (:item l)
                (let [it (lookup (:item l))]
                  (and (= :in-progress (:state it)) (= (:holder l) (:claimed-by it)))))))

(defn- lock-stale?
  "A lock looks stale when its holder's session has ended, or its item, in this workspace, is no
  longer in progress: the session probably stopped without releasing it. Only a hint (`STALE?`):
  taskdock never breaks a lock. A repo lock that `session end` kept is not stale."
  [ws repo-dirs lookup l]
  (cond
    (kept-repo-lock? repo-dirs lookup l) false
    (and (:holder l) (session/ended? (:holder l))) true
    (nil? (:item l)) false   ; taken by hand, not for an item: nothing to compare
    ;; Another workspace's item: we cannot see it from here.
    (and (:workspace l) (not= (:workspace l) (:name ws))) false
    :else (not= :in-progress (:state (lookup (:item l))))))

(defn- lock-groups
  "The view's workspaces (each as `scope` gives it), grouped by locks folder in first-seen
  order: workspaces that share a folder share its locks, so the folder is read once."
  [ctx]
  (u/group-in-order #(str (locks-dir (:ws %))) (scope ctx)))

(defn- lock-rows
  "The held locks of one group's folder, with age and the STALE? hint. A lock is judged in the
  workspace that took it when that workspace is in the group, else in the group's first."
  [group]
  (let [dir (locks-dir (:ws (first group)))
        by-name (into {} (map (juxt (comp :name :ws) identity) group))
        ;; A read-only view, but it may delete stale queue entries.
        locks (queue/with-waiters (lock/list-locks dir) (queue/live-entries! dir))]
    (mapv (fn [l]
            (let [{w :ws lk :lookup} (get by-name (:workspace l) (first group))]
              (assoc l :age (u/age-since (:since l)) :stale (lock-stale? w (config/repo-dirs w) lk l))))
          locks)))

(defn- group-blocks
  "One view's result over lock groups: without --all-workspaces the single group's lines; with
  it, a header per group (`group-header`, its workspaces and folder) over its lines. Each row of
  :data gets :locks-dir with --all-workspaces."
  [ctx groups rows-of lines-of]
  (let [all? (get-in ctx [:opts :all-workspaces])
        per (mapv (fn [g] [g (rows-of g)]) groups)]
    (if-not all?
      (let [rows (second (first per))]
        {:text (str/join "\n" (lines-of rows)) :data rows})
      {:text (str/join "\n\n" (for [[g rows] per]
                                (str/join "\n" (cons (group-header (map (comp :name :ws) g) (str (locks-dir (:ws (first g)))))
                                                     (lines-of rows)))))
       :data (vec (for [[g rows] per r rows] (assoc r :locks-dir (str (locks-dir (:ws (first g)))))))})))

(defn lock-list
  "Every held lock, with age, the STALE? hint, and under it the sessions that wait for it.
  --all-workspaces: one block per locks folder, so a shared folder's locks show once."
  [ctx]
  (group-blocks ctx (lock-groups ctx) lock-rows
                (fn [rows]
                  ;; with-notes indents by two; this table never did, so trim that back off.
                  (map #(subs % 2)
                       (report/with-notes (mapv #(vector (:name %) (or (:workspace %) "-") (or (:item %) "-")
                                                         (:age %) (or (:holder %) "?") (or (:why %) "-")
                                                         (if (:stale %) "STALE?" ""))
                                                rows)
                         (mapv :waiters rows))))))

(defn- resource-rows
  "Every resource the group's workspaces know (their own lists and the folder's shared one):
  free or held, and how many waiters queue for it."
  [group]
  (let [dir (locks-dir (:ws (first group)))
        specs (mapv (comp config/resource-spec :ws) group)
        locks (into {} (map (juxt :name identity) (lock/list-locks dir)))
        ;; A read-only view, but it may delete stale queue entries, so the count is
        ;; of waiters that still run.
        waiting (queue/waiter-counts (queue/live-entries! dir))
        ;; Pattern-matched resources have no fixed list; show those that are held right now.
        names (sort (distinct (concat (mapcat :names specs)
                                      (filter (fn [n] (some #(config/known-resource? % n) specs)) (keys locks)))))]
    (mapv (fn [n]
            (let [l (locks n)]
              {:name n :free (nil? l) :holder (:holder l) :item (:item l)
               :workspace (:workspace l) :age (when l (u/age-since (:since l))) :why (:why l)
               :waiters (get waiting n 0)}))
          names)))

(defn resources
  "Every known resource: free or held, and how many waiters queue for it. --all-workspaces: one
  block per locks folder, with the resources of every workspace that uses it."
  [ctx]
  (group-blocks ctx (lock-groups ctx) resource-rows
                (fn [rows]
                  (report/table (mapv (fn [r]
                                        (into (if (:free r)
                                                [(:name r) "free"]
                                                [(:name r) "held" (str (:holder r) (when (:item r) (str " for " (:item r))))
                                                 (:age r) (or (:why r) "")])
                                              (when (pos? (:waiters r)) [(str (:waiters r) " waiting")])))
                                      rows) ""))))

;; ------------------------------------------------------------- sessions

(defn session-new
  "Print a fresh session id `<agent>-YYYYMMDD-HHMM-<4 hex>` and record the session. The id is
  the only output, so `export TASKDOCK_BY=$(taskdock session new --agent codex)` works."
  [ctx]
  (let [agent (str/lower-case (str/trim (str (opt! ctx :agent))))
        _ (when-not (re-matches session/agent-re agent)
            (u/fail! u/exit-error (str "bad --agent " agent ": claude, codex, copilot, opencode, antigravity or other")))
        ;; create-exclusive: two sessions started in the same minute draw a new suffix on a clash.
        id (loop [i 0]
             (let [id (session/new-id agent)]
               (cond (session/create! id agent) id
                     (< i 20) (recur (inc i))
                     :else (u/fail! u/exit-error "cannot make a new session id"))))]
    (when-let [ws (:ws ctx)] (session/touch! id ws))
    {:text id :data {:id id :agent agent}}))

(defn- session-workspaces
  "Every workspace session by may have used: those in its session file, every registered one,
  and the current one. Loaded, de-duplicated by root. The registry is included because a session
  file update can be lost (see `session/update!`), and a missed workspace would keep locks."
  [ctx by]
  (let [ucfg (:user-config ctx)
        recorded (keep (fn [{:keys [root name]}]
                         (when (fs/exists? root)
                           (try (config/load-workspace root ucfg {:name name})
                                (catch Exception _ nil))))
                       (:workspaces (session/read-session by)))
        all (concat (when (:ws ctx) [(:ws ctx)]) recorded (wss/registered ucfg))]
    (vals (into (array-map) (map (juxt #(str (:root %)) identity) all)))))

(defn- in-progress-by
  "In-progress items of ws claimed by by."
  [ws by]
  (filter #(and (= :in-progress (:state %)) (= by (:claimed-by %))) (files/load-all ws)))

(defn- kept-item
  "The in-progress item a lock of by stays with at `session end`, or nil when the lock goes.
  Kept: a repo lock (a resource from :git-repos-under) whose item is still in progress for by,
  because the clone may hold changes not yet committed. Every other lock is only needed while
  the agent works, so it goes. items: by's in-progress items in the workspaces of this locks
  folder, with :ws-name. A lock without a workspace (an older body) matches any of them."
  [repo-dirs items l]
  (when (contains? repo-dirs (:name l))
    (some #(when (and (= (:item l) (:id %))
                      (or (nil? (:workspace l)) (= (:workspace l) (:ws-name %))))
             %)
          items)))

(defn session-end
  "End this session: in every workspace and locks folder it used, release the locks it holds
  and delete its queue entries; mark it ended; list the items it still has in progress. Those
  stay where they are: the agent closes, blocks or releases them, or tells the user.
  Repo locks of those items are kept (see `kept-item`) until the item is closed, blocked or
  released, or the lock is released by hand. Every repo lock freed here is checked for
  uncommitted changes and new untracked files."
  [ctx]
  (let [by (by! ctx)
        wss (session-workspaces ctx by)
        items (vec (mapcat (fn [w] (map #(assoc % :ws-name (:name w)) (in-progress-by w by))) wss))
        ;; Several workspaces can share one locks folder: per folder, the repos of all of them
        ;; and their items.
        per-dir (for [[d ws-group] (group-by #(str (:locks-dir %)) wss)
                      :let [names (set (map :name ws-group))]]
                  {:dir d
                   :repos (apply merge (reverse (map config/repo-dirs ws-group)))
                   :items (filter #(names (:ws-name %)) items)})
        results (vec (for [{:keys [dir repos items]} per-dir
                           :let [kept (vec (keep (fn [l] (when (= (:holder l) by)
                                                           (when-let [it (kept-item repos items l)]
                                                             {:name (:name l) :item (:id it)
                                                              :workspace (:ws-name it) :phase (:phase it)})))
                                                 (lock/list-locks dir)))
                                 keep? (set (map :name kept))
                                 locks (filterv #(and (= (:holder %) by) (not (keep? (:name %))))
                                                (lock/list-locks dir))]]
                       {:released (release-checked! dir repos locks) :kept kept}))
        released (vec (mapcat :released results))
        kept (vec (mapcat :kept results))
        dequeued (vec (mapcat (fn [d] (keep #(when (and (= by (:by %)) (queue/dequeue! %)) (:path %))
                                            (queue/entries d)))
                              (map :dir per-dir)))
        ended (session/end! by)]
    {:text (str/join "\n"
                     (concat [(str "released: " (if (seq released) (str/join ", " released) "-"))]
                             (when (seq kept)
                               [(str "kept: " (str/join ", " (map #(str (:name %) " (" (:item %)
                                                                        (when (:phase %) (str ", " (:phase %)))
                                                                        ")")
                                                                  kept)))])
                             (when (seq dequeued) [(str "left the queue: " (count dequeued) " waits")])
                             [(str "still in progress: "
                                   (if (seq items)
                                     (str (str/join ", " (map #(str (:id %) " (" (:ws-name %) ")") items))
                                          ". Close, block or release them, or tell the user.")
                                     "-"))
                              (str "session " by (if ended " ended" " was not recorded; nothing to end"))]))
     :data {:by by :released released :kept kept :dequeued (count dequeued)
            :in-progress (mapv #(hash-map :id (:id %) :workspace (:ws-name %) :path (:path %)) items)
            :ended (boolean ended)}}))

(defn session-list
  "Live sessions: id, agent, workspaces, items with their phase, age, locks held. A session is
  live until `session end`, or while it holds a lock, a claim or a queue entry, so
  a --by that never ran `session new` shows up too, with agent `?`, and an ended session that
  kept repo locks shows up marked `ended`. Without --all-workspaces,
  only sessions that used or hold something in this workspace."
  [ctx]
  (let [all? (get-in ctx [:opts :all-workspaces])
        wss (if all? (wss/scope (:ws ctx) (:user-config ctx) true) [(ws! ctx)])
        roots (set (map #(str (:root %)) wss))
        dirs (distinct (map #(str (:locks-dir %)) wss))
        ;; What each holder has, read from the workspaces themselves.
        locks (group-by :holder (mapcat lock/list-locks dirs))
        queued (group-by :by (mapcat queue/live-entries! dirs))
        items (group-by :claimed-by (mapcat (fn [w] (filter #(= :in-progress (:state %))
                                                            (files/load-all w)))
                                            wss))
        recorded (into {} (map (juxt :id identity) (session/all-sessions)))
        holds? #(or (seq (locks %)) (seq (queued %)) (seq (items %)))
        ids (sort (distinct (concat (filter (fn [id]
                                              (let [s (recorded id)]
                                                (and (= :live (:state s))
                                                     (or all? (some #(roots (:root %)) (:workspaces s))))))
                                            (keys recorded))
                                    (filter some? (concat (keys locks) (keys queued) (keys items))))))
        rows (vec (for [id ids :let [s (recorded id)] :when (or (= :live (:state s)) (holds? id))]
                    {:id id :agent (or (:agent s) "?")
                     :workspaces (vec (distinct (concat (map :name (:workspaces s)) (map :workspace (items id)))))
                     :items (mapv #(str (:id %) " " (or (:phase %) "-")) (items id))
                     :age (if (:started s) (u/age-since (:started s)) "-")
                     :locks (mapv :name (locks id))
                     :waiting (count (queued id))
                     :state (name (or (:state s) :unknown))}))]
    {:text (if (empty? rows)
             "no live sessions"
             (str/join "\n" (report/table (mapv (fn [r] [(:id r) (:agent r) (str/join "," (:workspaces r))
                                                         (if (seq (:items r)) (str/join ", " (:items r)) "-")
                                                         (:age r)
                                                         (if (seq (:locks r)) (str "locks: " (str/join "," (:locks r))) "")
                                                         (if (pos? (:waiting r)) "waiting" "")
                                                         ;; Ended, but still holding something:
                                                         ;; kept repo locks, or a claim.
                                                         (if (= "ended" (:state r)) "ended" "")])
                                                rows) "")))
     :data rows}))
