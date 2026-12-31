(ns taskdock.tickets.read
  "Search tickets and display full tickets and status lists through the workspace's adapter."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.report :as report]
            [taskdock.tickets.adf :as adf]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]))

(defn- adapter! [cfg]
  (or (tickets/adapter cfg)
      (u/fail! u/exit-error "no ticket system configured: set :tickets :adapter in config.edn")))

(defn- display [value]
  (cond
    (nil? value) "-"
    (string? value) value
    :else (json/generate-string value)))

(defn- body-text [body]
  (if (= "doc" (:type body))
    (adf/->text body)
    (str body)))

(defn- change-line [{:keys [field from to]}]
  ;; A journal entry without a note still shows what changed, one line per field.
  (str field ": " (pr-str from) " → " (pr-str to)))

(defn- note-text [{:keys [author at text system changes]}]
  (str (display author) "  " (display at) (when system "  [system]")
       (when-let [body (not-empty (body-text text))] (str "\n" body))
       (when (seq changes) (str "\n" (str/join "\n" (map change-line changes))))))

(defn- optional-line
  "A detail line for a name or a list of names. Empty without a value: not every tracker has the
  field, so a `-` would suggest one that can be set."
  [label value]
  (when-let [text (not-empty (if (coll? value) (str/join ", " value) value))]
    (str "\n" label ": " text)))

(defn- render [{:keys [id title type status priority project assignees versions labels components url
                       description custom-fields attachments related notes]}]
  (str id "  " title
       (optional-line "Type" type)
       "\nStatus: " (display status)
       (optional-line "Priority" priority)
       "\nProject: " (display project)
       "\nAssignees: " (display (not-empty (str/join ", " assignees)))
       "\nVersions: " (display (not-empty (str/join ", " versions)))
       (optional-line "Labels" labels)
       (optional-line "Components" components)
       "\nURL: " (display url)
       (when (seq custom-fields)
         (str "\n\nCustom fields:\n"
              (str/join "\n" (for [{:keys [name value]} custom-fields]
                               (str name ": " (display value))))))
       (when (seq attachments)
         (str "\n\nAttachments:\n" (str/join "\n" attachments)))
       (when (seq related)
         (str "\n\nRelated tickets:\n"
              (str/join "\n" (for [{:keys [ref type direction]} related]
                               (str ref "  " type (when direction (str " (" direction ")")))))))
       (when-let [body (not-empty (body-text description))]
         (str "\n\nDescription:\n" body))
       (when (seq notes)
         (str "\n\nNotes:\n" (str/join "\n\n" (map note-text notes))))))

(defn- matches
  "{:tickets, :truncated?} for all terms: distinct tickets with the :terms that found them.
  :truncated? means that a search stopped at limit, so more tickets match."
  [search terms project open? limit]
  ;; Preserve the tracker's order within each term, even when later terms match earlier hits.
  (let [results (mapv #(search % project open? limit) terms)
        hits (for [[term tickets] (map vector terms results)
                   ticket tickets]
               (assoc (select-keys ticket [:id :status :project :title :url]) :term term))
        ;; GitLab can return a project-local #N when references.full is absent.
        ticket-key (juxt :project :id)
        by-ticket (group-by ticket-key hits)]
    {:truncated? (boolean (some (comp :truncated? meta) results))
     :tickets (for [k (distinct (map ticket-key hits))
                    :let [group (by-ticket k)]]
                (assoc (dissoc (first group) :term) :terms (vec (distinct (map :term group)))))}))

(defn find-tickets
  "Search each term separately and limit the combined list of distinct tickets."
  [{:keys [opts args] :as ctx}]
  (let [{:keys [state limit project all-projects] :or {state "all" limit 20}} opts
        terms (distinct (map str/trim args))]
    (when (:q opts)
      (u/fail! u/exit-unavailable "ticket search is unavailable with -q"))
    (when (or (empty? terms) (some str/blank? terms))
      (u/fail! u/exit-error "give one or more non-empty search terms"))
    (when (and project all-projects)
      (u/fail! u/exit-error "use either --project or --all-projects"))
    (when (and project (str/blank? project))
      (u/fail! u/exit-error "--project cannot be blank"))
    (when-not (#{"all" "open"} state)
      (u/fail! u/exit-error "--state must be open or all"))
    (when-not (pos? limit)
      (u/fail! u/exit-error "--limit must be a positive integer"))
    (let [cfg (get-in (cmd/ws! ctx) [:config :tickets])
          scope (when-not all-projects
                  (or project (get-in cfg [:create :project]) (:repo cfg) (:project cfg)))
          label (if scope (str "project " (pr-str scope)) "all accessible projects")
          ;; One more than we show, so that a search cut short always leaves a rest to report.
          {found :tickets truncated? :truncated?}
          (matches (:find (adapter! cfg)) terms scope (= state "open") (inc limit))
          tickets (vec (take limit found))
          more (- (count found) (count tickets))
          heading (if (or (seq tickets) truncated?)
                    (str "Matching tickets in " label ":")
                    (str "No matching tickets in " label "."
                         (when scope " Use --project to search another project or --all-projects to search all accessible projects.")))
          footer (cond
                   (pos? more) (str (when truncated? "at least ") more " more")
                   truncated? "Search truncated. Narrow the search to see more results.")
          rows (for [{:keys [id status project title url terms]} tickets]
                 (cond-> (mapv #(str/replace (display %) #"[\r\n\t]+" " ")
                               [id status project title url])
                   (next args) (conj (str "matched: " (str/join ", " (map pr-str terms))))))]
      {:data (cond-> {:project scope :tickets tickets :more more} truncated? (assoc :truncated true))
       :text (str/join "\n" (concat [heading] (report/table rows "") (when footer [footer])))})))

(defn show
  "Show a fresh ticket and its notes, optionally limited to the latest N."
  [{:keys [opts] :as ctx}]
  (let [raw-ref (cmd/arg! ctx 0 "ticket ref")
        n (:notes opts)]
    (when (:q opts)
      (u/fail! u/exit-unavailable "full tickets are unavailable with -q"))
    (when (and n (neg? n))
      (u/fail! u/exit-error "--notes must be a non-negative integer"))
    (let [cfg (get-in (cmd/ws! ctx) [:config :tickets])
          adapter (adapter! cfg)
          ref (tickets/check-ref! cfg (str/trim raw-ref))
          ticket ((:show adapter) ref)
          ticket (cond-> ticket n (update :notes #(vec (take-last n %))))]
      (if (:json opts)
        {:data ticket}
        {:text (render ticket)}))))

(defn statuses
  "List the tracker's statuses and which ones count as closed."
  [{:keys [opts] :as ctx}]
  (when (:q opts)
    (u/fail! u/exit-unavailable "ticket statuses are unavailable with -q"))
  (let [adapter (adapter! (get-in (cmd/ws! ctx) [:config :tickets]))
        fetch (or (:statuses adapter)
                  (u/fail! u/exit-error "only Redmine and Jira support ticket statuses"))
        data (fetch)
        rows (for [{:keys [id name closed category]} data]
               (cond-> [id (str/replace name #"[\r\n\t]+" " ") (str "closed=" (display closed))]
                 category (conj (str "category=" category))))]
    {:data data :text (str/join "\n" (report/table rows ""))}))
