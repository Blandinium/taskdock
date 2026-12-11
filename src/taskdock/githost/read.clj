(ns taskdock.githost.read
  "The mr show and mr threads commands. Adapters normalize host data for text and JSON."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.githost.core :as host]
            [taskdock.util :as u]))

(defn- fetch!
  "Fetch a command's data or report a usage or lookup error."
  [{:keys [args opts] :as ctx} operation]
  (let [ref (cmd/arg! ctx 0 "merge request ref")
        ws (cmd/ws! ctx)]
    (when (> (count args) 1)
      (u/fail! u/exit-error "expected one merge request ref"))
    (when (:q opts)
      (u/fail! u/exit-error "merge request details and threads are unavailable with -q"))
    (let [adapter (or (host/adapter (get-in ws [:config :git-host]))
                      (u/fail! u/exit-error "no git host configured: set :git-host :adapter in config.edn"))
          result ((operation adapter) ref)]
      (cond
        (:error result) (u/fail! u/exit-error (:error result))
        (:missing result) (u/fail! u/exit-error (str "merge request not found: " ref))
        :else result))))

(defn- display
  "One value on a labeled line, using a dash for unavailable data."
  [v]
  (if (nil? v) "-" (str/replace (if (keyword? v) (name v) (str v)) #"\s+" " ")))

(defn show
  "Show one merge request and its review and merge status."
  [ctx]
  (let [{:keys [title state source target author checks approvals mergeability url description]
         :as mr} (fetch! ctx :mr-detail)
        lines [["Title" title] ["State" state] ["Source" source] ["Target" target]
               ["Author" author] ["Checks" checks]
               ["Approvals" (str (display (:given approvals)) " / " (display (:required approvals)))]
               ["Mergeability" mergeability] ["URL" url]]]
    {:data mr
     :text (str (str/join "\n" (map (fn [[label value]] (str label ": " (display value))) lines))
                (when (seq description) (str "\n\n" description)))}))

(defn threads
  "Show one block per thread, optionally limited to open review discussions."
  [ctx]
  (let [result (fetch! ctx :mr-threads)
        rows (if (get-in ctx [:opts :unresolved])
               (filterv #(false? (:resolved %)) result)
               result)]
    {:data rows
     :text (str/join "\n\n"
                     (for [{:keys [id resolved file line notes]} rows]
                       (str id "  " (case resolved true "resolved" false "unresolved" "note")
                            (when file (str "  " file (when line (str ":" line))))
                            (apply str (for [{:keys [author date text]} notes]
                                         (str "\n" (display author) "  " (display date) "\n" text))))))}))
