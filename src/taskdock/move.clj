(ns taskdock.move
  "`taskdock move ID --to WORKSPACE` and `taskdock move draft ID --to WORKSPACE`, between
  registered workspaces.

  The item gets a new id in the target, with a `Moved from:` line. The old item gets
  `Moved to:` and goes to dropped/ with Result `moved to <new id>`. Waits on the old id follow
  the move (deps/follow-moves), so nothing that waited on it is lost.

  `move draft` only prints the draft and writes nothing; `move` moves at once. Moving is the
  approval gate :move-item, so an agent shows the draft to the user first. The draft is its own
  command, not a flag, so a permission rule can allow `taskdock move draft` and ask before
  `taskdock move`."
  (:require [clojure.string :as str]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.util :as u]))

(defn- target!
  "The target workspace by registry name; not the source."
  [ctx ws n]
  (let [ucfg (:user-config ctx)
        p (or (get (config/registry ucfg) n)
              (u/fail! u/exit-error (str "unknown workspace \"" n "\". Registered: "
                                         (str/join ", " (keys (config/registry ucfg))))))
        t (config/load-workspace p ucfg {:name n})]
    (when (= (str (:root t)) (str (:root ws)))
      (u/fail! u/exit-error (str "the item is in " n " already")))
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

(defn- run-move
  "Check the move, then show its draft (mode :draft) or move the item (mode :write)."
  [ctx mode]
  (let [ws (cmd/ws! ctx)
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
    (if (= :draft mode)
      {:text (str draft "\ndraft only: nothing written. To move: taskdock move " id " --to " (u/shell-quote to))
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

(defn draft
  "`move draft ID --to W`: check the move and show its draft; writes nothing."
  [ctx]
  (run-move ctx :draft))

(defn move
  "`move ID --to W`: move an open or blocked item to another registered workspace."
  [ctx]
  (run-move ctx :write))
