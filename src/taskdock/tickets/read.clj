(ns taskdock.tickets.read
  "Fetch a full ticket through the workspace's adapter and render it for the CLI."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.tickets.adf :as adf]
            [taskdock.tickets.core :as tickets]
            [taskdock.util :as u]))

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

(defn- render [{:keys [id title status project assignees versions url description custom-fields
                       attachments related notes]}]
  (str id "  " title
       "\nStatus: " (display status)
       "\nProject: " (display project)
       "\nAssignees: " (display (not-empty (str/join ", " assignees)))
       "\nVersions: " (display (not-empty (str/join ", " versions)))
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
          adapter (or (tickets/adapter cfg)
                      (u/fail! u/exit-error "no ticket system configured: set :tickets :adapter in config.edn"))
          ref (tickets/check-ref! cfg (str/trim raw-ref))
          ticket ((:show adapter) ref)
          ticket (cond-> ticket n (update :notes #(vec (take-last n %))))]
      (if (:json opts)
        {:data ticket}
        {:text (render ticket)}))))
