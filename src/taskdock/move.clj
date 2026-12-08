(ns taskdock.move
  "`taskdock move ID --to WORKSPACE` (spec 4.7), between file-backed workspaces.

  The item gets a new id in the target, with a `Moved from:` line. The old item gets
  `Moved to:` and goes to dropped/ with Result `moved to <new id>`. Waits on the old id follow
  the move (deps/follow-moves), so nothing that waited on it is lost.

  Without --apply it only prints the draft (gate :move-item: the agent shows it to the user
  first). Ticket-backed workspaces come in phase 4."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]
            [taskdock.workspaces :as wss]))

(defn- target!
  "The target workspace by registry name, file-backed and not the source."
  [ctx ws n]
  (let [ucfg (:user-config ctx)
        p (or (get (config/registry ucfg) n)
              (u/fail! u/exit-error (str "unknown workspace \"" n "\". Registered: "
                                         (str/join ", " (keys (config/registry ucfg))))))
        t (wss/with-prefixes (config/load-workspace p ucfg {:name n}) ucfg)]
    (when (= (str (:root t)) (str (:root ws)))
      (u/fail! u/exit-error (str "the item is in " n " already")))
    (when-not (config/files? t)
      (u/fail! u/exit-error "moves to ticket-backed workspaces come in phase 4"))
    t))

(defn- moved-doc
  "The text the item gets in the target: the source doc with the new id in its header, a
  `Moved from:` line, and none of the lines that belong to its old life here (Moved to, the
  Result the move itself writes)."
  [doc new-id old-id]
  (-> doc
      (item/set-header-id new-id)
      (item/remove-field "Moved to")
      (item/remove-field "Result")
      (item/set-field "Moved from" old-id)))

(defn move
  "Move an open or blocked item to another registered file-backed workspace."
  [ctx]
  (let [ws (cmd/files-ws! ctx)
        id (cmd/canon! ws (cmd/arg! ctx 0 "ID"))
        to (cmd/opt! ctx :to)
        t (target! ctx ws to)
        it (files/get-item! ws id)
        _ (when (= :in-progress (:state it))
            (u/fail! u/exit-conflict (str id " is in progress (claimed by " (:claimed-by it) "): release it first")))
        _ (files/check-state! it #{:open :blocked} "move")
        ;; The target must know every resource, or `start` fails there later. Check it before
        ;; anything moves, in the draft too.
        _ (config/check-resources! t (:resources it))
        draft (str "move " id " (" (files/state-names (:state it)) ") from " (:name ws) " to " to
                   ":\n  new item in " to "/" (files/state-names (:state it)) " with a new id and `Moved from: " id "`"
                   "\n  " id " goes to dropped/ with `Moved to:` and Result `moved to <new id>`"
                   "\n  gate: move-item (the user's yes first)")]
    (if-not (get-in ctx [:opts :apply])
      {:text (str draft "\ndraft only: nothing written. Run again with --apply.")
       :data {:id id :to to :draft true}}
      ;; Order matters:
      ;; 1. Reserve the new id in the target (a marker; an unused one only burns a number).
      ;; 2. Drop the source with one atomic rename: if another session claimed or moved it
      ;;    meanwhile, the rename fails (exit 3) and nothing exists in the target yet.
      ;; 3. Write the target item from the dropped file's text.
      ;; A crash between 2 and 3 leaves `Moved to:` pointing at a missing item, which doctor
      ;; reports as a wait on an id that does not exist; nothing is lost from the source file.
      (let [new-id (files/new-id! t)
            dropped (files/transition! ws id {:from #{:open :blocked} :to :dropped :verb "move"
                                              :update #(-> %
                                                           (item/set-field "Moved to" new-id)
                                                           (item/set-field "Result" (str (u/date-str) ": moved to " new-id)))})
            created (files/create-item! t new-id (item/render (moved-doc (:doc dropped) new-id id)) (:state it))]
        {:text (str (:path created) "\n" id " -> " new-id " (" to "); old item: " (:path dropped))
         :data {:id id :new-id new-id :to to :path (:path created) :old-path (:path dropped)}}))))
