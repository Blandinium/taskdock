(ns taskdock.batch-recovery-test
  "Tests for pure scheduling/recovery derivation, 3-state :completing crash recovery, :done-at policies, dirty worktree recovery, worker liveness, and writes.log side-effect gating."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.exec :as bexec]
            [taskdock.batch.policy :as policy]
            [taskdock.batch.reconcile :as reconcile]
            [taskdock.batch.store :as bstore]
            [taskdock.batch-test-util :refer [check-git-guidance git git-init! setup! command start latest newest finished-count item-by report resume-draft ready failing-origin! write! content bare-origin! interrupt! tracked-files! partial-work! partial-paths path-in-dir? set-done-at! git-in ready-in init-bare-and-clone! init-git-repo!]]
            [taskdock.commands :as cmd]
            [taskdock.config :as config]
            [taskdock.fsx :as fsx]
            [taskdock.item :as item]
            [taskdock.session :as session]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [run-cli add!]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]
            [taskdock.writes :as writes]))

(deftest derive-item-status-and-shared-branch-head-gating
  (let [repo "/tmp/repo"
        base-item (fn [id & [overrides]]
                    (merge {:id id
                            :mode :shared-branch
                            :checkout "app"
                            :repo repo
                            :branch "feature"
                            :grants #{:commit}
                            :locks ["app"]
                            :execution {:stage :pending :by nil :ready nil}
                            :publication {:stage :pending :pushed-sha nil}
                            :completion {:stage :pending :target-state nil}
                            :history []}
                           overrides))
        items {"T1" (base-item "T1")
               "T2" (base-item "T2")
               "T3" (base-item "T3")}
        cursor {:repo repo :branch "feature" :push? false :order ["T1" "T2" "T3"]
                :head "aaa111" :upstream nil}
        sbs {repo cursor}
        now (java.time.LocalDateTime/of 2026 12 29 12 0)
        derive (fn [m]
                 (policy/derive-item-status
                  (merge {:run-id "run-1"
                          :items items
                          :shared-branches sbs
                          :unmet-waits []
                          :now now
                          :git-state {:branch "feature" :head "aaa111" :dirty? false :descends-cursor? true}
                          :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{}}}
                         m)))]
    (testing "shared-branch cursor head advances past :done, :blocked and :skipped"
      (is (= "T1" (policy/shared-branch-head-id items cursor)))
      (is (= "T2" (policy/shared-branch-head-id
                   (assoc-in items ["T1" :completion :stage] :done) cursor)))
      (is (= "T3" (policy/shared-branch-head-id
                   (-> items
                       (assoc-in ["T1" :completion :stage] :blocked)
                       (assoc-in ["T2" :completion :stage] :skipped))
                   cursor)))
      (is (nil? (policy/shared-branch-head-id
                 (-> items
                     (assoc-in ["T1" :completion :stage] :done)
                     (assoc-in ["T2" :completion :stage] :skipped)
                     (assoc-in ["T3" :completion :stage] :done))
                 cursor))))

    (testing "shared-branch-paused? is derived from whether cursor head is :failed"
      (is (true? (policy/shared-branch-paused? items cursor {"T1" {:status :failed} "T2" {:status :waiting}})))
      (is (false? (policy/shared-branch-paused? items cursor {"T1" {:status :runnable} "T2" {:status :waiting}})))
      (is (false? (policy/shared-branch-paused? items cursor {"T1" {:status :waiting} "T2" {:status :waiting}})))
      ;; State drift on an earlier :done item keeps it as cursor head and pauses the branch.
      (let [done-items (assoc-in items ["T1" :completion :stage] :done)
            live-map {"T1" {:id "T1" :state :open} "T2" {:id "T2" :state :open}}]
        (is (= "T1" (policy/shared-branch-head-id done-items cursor live-map)))
        (is (= {:status :waiting :reason :waiting-branch}
               (select-keys (derive {:items done-items
                                     :item-facts (done-items "T2")
                                     :live-item (live-map "T2")
                                     :live-items live-map})
                            [:status :reason])))
        (is (true? (policy/shared-branch-paused? done-items cursor
                                                 {"T1" {:status :failed} "T2" {:status :waiting}}
                                                 live-map)))))

    (testing "active item derives :running"
      (is (= :running (:status (derive {:item-facts (items "T1")
                                        :live-item {:id "T1" :state :in-progress}
                                        :active? true})))))

    (testing "cursor head item is :runnable; later items on the shared branch are :waiting (:waiting-branch)"
      (is (= {:status :runnable :action :run-item}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open}})
                          [:status :action])))
      (is (= {:status :waiting :reason :waiting-branch}
             (select-keys (derive {:item-facts (items "T2")
                                   :live-item {:id "T2" :state :open}
                                   ;; Even when the shared checkout is dirty, T2 waits behind T1.
                                   :git-state {:branch "feature" :head "aaa111" :dirty? true
                                               :dirty-paths [[" M" "a.txt"]] :descends-cursor? true}})
                          [:status :reason]))))

    (testing "waiting sub-reasons: :blocked, :waiting-on-dep, :waiting-external"
      (is (= {:status :waiting :reason :blocked}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :blocked}})
                          [:status :reason])))
      (is (= {:status :waiting :reason :waiting-on-dep}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open}
                                   :unmet-waits [{:id "T9" :state :open}]})
                          [:status :reason])))
      (is (= {:status :waiting :reason :waiting-external}
             (select-keys (derive {:item-facts (items "T1")
                                   :live-item {:id "T1" :state :open :not-before "2099-01-01"}})
                          [:status :reason]))))

    (testing "recovery obligations: dirty tree, claimed-by-other, Needs from the user, stale :ready, state drift"
      (let [interrupted-t1 (assoc-in (items "T1") [:execution :stage] :worker-started)
            dirty-git {:branch "feature" :head "aaa111" :dirty? true
                       :dirty-paths [[" M" "x.clj"]] :descends-cursor? true}
            d-fail (derive {:item-facts interrupted-t1 :live-item {:id "T1" :state :in-progress :claimed-by nil}
                            :git-state dirty-git})
            d-ok (derive {:item-facts interrupted-t1 :live-item {:id "T1" :state :in-progress :claimed-by nil}
                          :git-state dirty-git :resume-opts {:recover-worktree #{"T1"} :retry-item #{} :skip-item #{}}})]
        (is (= [:failed :dirty-worktree u/exit-error] [(:status d-fail) (:reason d-fail) (:exit d-fail)]))
        (is (= [:runnable :run-item true] [(:status d-ok) (:action d-ok) (:recover? d-ok)])))

      (let [claimed (derive {:item-facts (assoc-in (items "T1") [:execution :by] "codex-1")
                             :live-item {:id "T1" :state :in-progress :claimed-by "other-session"}})]
        (is (= [:failed :claimed-by-other] [(:status claimed) (:reason claimed)])))

      (let [needs (derive {:item-facts (items "T1")
                           :live-item {:id "T1" :state :open :needs "Which API?" :path "/tmp/T1.md"}})]
        (is (= [:failed :needs-from-user] [(:status needs) (:reason needs)])))

      (let [verified-t1 (assoc (items "T1") :execution {:stage :verified :by "codex-1"
                                                        :ready {:sha "bbb222" :summary "ok" :work-digest "d1"}})
            stale (derive {:item-facts verified-t1
                           :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                           :live-work-digest "d2"})
            retried (derive {:item-facts verified-t1
                             :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                             :live-work-digest "d2"
                             :resume-opts {:recover-worktree #{} :retry-item #{"T1"} :skip-item #{}}})]
        (is (= [:failed :stale-ready u/exit-manual] [(:status stale) (:reason stale) (:exit stale)]))
        (is (= [:runnable :retry-item] [(:status retried) (:action retried)])))

      (doseq [stage [:done :skipped :blocked]]
        (let [drifted-t1 (assoc-in (items "T1") [:completion :stage] stage)
              d (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}})
              d-skip (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}
                              :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{"T1"}}})
              d-retry (derive {:item-facts drifted-t1 :live-item {:id "T1" :state :open}
                               :resume-opts {:recover-worktree #{} :retry-item #{"T1"} :skip-item #{}}})]
          (is (= [:failed :state-drift u/exit-manual] [(:status d) (:reason d) (:exit d)]) stage)
          (is (= [:runnable :skip-item] [(:status d-skip) (:action d-skip)]) stage)
          (is (= [:runnable :retry-item] [(:status d-retry) (:action d-retry)]) stage))))

    (testing "derive-terminal-status covers :done, :paused, :waiting, :failed (exit 1 & exit 4)"
      (is (= {:status :done :exit u/exit-ok}
             (policy/derive-terminal-status ["T1" "T2"]
                                            {"T1" {:status :finished} "T2" {:status :finished}} false)))
      (is (= {:status :paused :exit u/exit-ok}
             (policy/derive-terminal-status ["T1" "T2"]
                                            {"T1" {:status :finished} "T2" {:status :runnable}} true)))
      (is (= {:status :waiting :exit u/exit-unavailable}
             (policy/derive-terminal-status ["T1" "T2"]
                                            {"T1" {:status :finished} "T2" {:status :waiting}} false)))
      (is (= {:status :failed :exit u/exit-error}
             (policy/derive-terminal-status ["T1" "T2"]
                                            {"T1" {:status :failed :exit u/exit-error} "T2" {:status :waiting}} true)))
      (is (= {:status :failed :exit u/exit-manual}
             (policy/derive-terminal-status ["T1" "T2"]
                                            {"T1" {:status :failed :exit u/exit-manual} "T2" {:status :waiting}} false))))

    (testing "live readiness failures keep question text out of recovery messages"
      (let [it {:id "T1" :state :in-progress :path (str (fs/path "in-progress" "T1.md"))
                :needs "Which port?"}
            message (policy/needs-message it)]
        (is (str/includes? message "taskdock answer T1 --text"))
        (is (str/includes? message (str "set the field to \"None known\" in " (:path it))))
        (is (not (str/includes? message (:needs it))))))))

(deftest resume-draft-leaves-stop-and-missing-locks-alone
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            id (interrupt! root "commit" (fn []))
            file (fs/path root "config.edn")
            missing (fs/path root "new-locks")]
        (with-open [_ (bstore/acquire-run-lock! id)]
          (is (zero? (:exit (command root "stop" id))))
          (let [preview (resume-draft root id)]
            (is (= "running" (:status preview)))
            (is (nil? (:command preview)))))
        (spit (str file) (pr-str (assoc (config/read-edn-file file) :locks-dir "new-locks" :done-at :manual)))
        (doseq [args [["runs" "--json"] ["report" id "--json"]]]
          (is (zero? (:exit (apply command root args))))
          (is (not (fs/exists? missing))))
        (let [preview (resume-draft root id "-q")]
          (is (= "blocked" (get-in preview [:items 0 :target-state])))
          (is (not (fs/exists? missing))))
        (spit (str file) (pr-str (assoc-in (config/read-edn-file file) [:gates :grantable] [])))
        (let [preview (resume-draft root id)]
          (is (= ["configuration"] (get-in preview [:items 0 :blockers])))
          (is (nil? (:command preview))))))))

(deftest resume-draft-predicts-manual-closures
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          targets ["done" "skipped" "blocked"]]
      (set-done-at! root :manual)
      (dotimes [i 3] (add! root (str "change " i)))
      (with-redefs [worker/run (constantly "READY verified")]
        (is (= 2 (:exit (command root "run" "codex" "--items" "T1-T3" "--no-repo" "--grant" "none")))))
      (let [id (:id (latest root))]
        (is (zero? (:exit (run-cli "done" "T1" "--root" root "--result" "finished"))))
        (is (zero? (:exit (run-cli "drop" "T2" "--root" root "--result" "obsolete"))))
        (doseq [flags [[] ["-q"]]]
          (let [rows (:items (apply resume-draft root id flags))
                text (:out (apply command root "resume" "draft" id flags))]
            (is (= targets (mapv :target-state rows)))
            (is (= ["done" "dropped" "blocked"] (mapv :live-state rows)))
            (is (every? #(= "blocked" (get-in % [:outcomes :completion])) rows))
            (is (str/includes? text "T1  completion  reconcile-blocked-finished  target=done"))
            (is (str/includes? text "T2  completion  reconcile-blocked-finished  target=skipped"))
            (is (str/includes? text "T3  none  wait  blocked  target=blocked"))
            (is (= 3 (count (re-seq #"saved  .*completion=blocked" text))))))
        (is (= 2 (:exit (command root "resume" id))) "T3 still waits")
        (is (= targets (mapv #(get-in % [:outcomes :completion]) (:item-summaries (report root id)))))))))

(deftest externally-blocked-then-unblocked-preserves-obligations
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            id (interrupt! root "commit" partial-work!)
            by (item-by (latest root) "T1")
            ckpt-path (fs/path (config/state-dir) "runs" (str id ".edn"))]
        ;; Externally block the interrupted dirty item.
        (is (zero? (:exit (run-cli "block" "--root" root "--by" by "T1" "--reason" "waiting on infra"))))
        ;; Resume sees T1 is blocked -> :waiting (exit 2), preserving :execution facts intact!
        (let [r (command root "resume" id)]
          (is (= u/exit-unavailable (:exit r)) r)
          (is (= "waiting" (:status (latest root)))))
        (let [saved (config/read-edn-file ckpt-path)]
          (is (= :worker-started (get-in saved [:items "T1" :execution :stage])))
          (is (= by (get-in saved [:items "T1" :execution :by]))))
        ;; Unblock T1 -> plain resume automatically re-derives dirty-worktree obligation!
        (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
        (with-redefs [worker/run (fn [& _] (is false "must not start worker without --recover-worktree"))]
          (let [r (command root "resume" id)]
            (is (= u/exit-error (:exit r)) r)
            (is (str/includes? (:err r) "working tree has changes"))
            (is (str/includes? (:err r) "--recover-worktree T1"))))
        ;; Passing --recover-worktree T1 recovers the dirty files and completes the run.
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (when (= "T1" item)
                                     (check-git-guidance prompt)
                                     (apply git "add" partial-paths)
                                     (git "commit" "-qm" "recovered"))
                                   (ready))]
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))))))))

(deftest state-drift-recovery
  (when (fs/which "git")
    (testing "reopening a completed item fails with exit 4 and clears on restore, --skip-item, or --retry-item"
      (doseq [resolution [:restore :skip :retry]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo")
                calls (atom [])]
            (with-redefs [worker/run (fn [{:keys [id item]} _]
                                       (swap! calls conj item)
                                       (when (= "T1" item)
                                         (git "commit" "--allow-empty" "-qm" "t1")
                                         (is (zero? (:exit (command root "stop" id)))))
                                       (ready))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature"
                                         "--items" "T1,T2" "--grant" "commit")))))
            (let [id (:id (latest root))
                  done-file (first (fs/glob (fs/path root "done") "**/T1.md"))
                  open-file (fs/path root "open" "T1.md")]
              (is (some? done-file))
              ;; Simulate reopening T1 back to open/ (state drift).
              (fs/move done-file open-file)
              (with-redefs [worker/run (fn [& _] (is false "no worker on state drift"))]
                (let [r (command root "resume" id)]
                  (is (= u/exit-manual (:exit r)) (pr-str [resolution r]))
                  (is (str/includes? (:err r) "was done in this run but is now open"))))
              (case resolution
                :restore
                (do
                  (fs/move open-file done-file)
                  (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
                    (let [r (command root "resume" id)]
                      (is (zero? (:exit r)) r)
                      (is (= ["T1" "T2"] @calls))
                      (is (= "done" (:status (latest root)))))))

                :skip
                ;; Pause on T2 once to verify a subsequent plain resume does NOT re-trigger
                ;; state drift on the explicitly skipped T1.
                (with-redefs [worker/run (fn [{:keys [item]} _]
                                           (swap! calls conj item)
                                           (if (= 2 (count @calls)) "BLOCKED needs a decision" (ready)))]
                  (let [r (command root "resume" id "--skip-item" "T1")]
                    (is (= 1 (:exit r)) r)
                    (is (fs/exists? open-file) "T1 stays open in workspace"))
                  (let [r (command root "resume" id)]
                    (is (zero? (:exit r)) r)
                    (is (fs/exists? open-file) "T1 still open in workspace")
                    (is (= "done" (:status (latest root))))
                    (is (= 2 (finished-count (latest root))))))

                :retry
                (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
                  (let [r (command root "resume" id "--retry-item" "T1")]
                    (is (zero? (:exit r)) r)
                    (is (= ["T1" "T1" "T2"] @calls))
                    (is (= "done" (:status (latest root))))))))))))))

(deftest waiting-on-external-dependency-then-resume
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            calls (atom [])]
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (swap! calls conj item)
                                   (when (= "T1" item)
                                     (add! root "external blocker")
                                     (is (zero? (:exit (run-cli "depend" "--root" root "T2" "--on" "T3")))))
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit")
                run (latest root)]
            (is (= u/exit-unavailable (:exit r)) r)
            (is (str/includes? (:err r) "T2 waits on T3"))
            (is (= "waiting" (:status run)))
            (is (= 1 (finished-count run)))
            (is (= ["T1"] @calls))
            ;; Plain resume while T3 is still open remains :waiting (exit 2).
            (let [r2 (command root "resume" (:id run))]
              (is (= u/exit-unavailable (:exit r2)) r2)
              (is (= ["T1"] @calls)))
            ;; Finish T3 externally, then resume completes T2.
            (is (zero? (:exit (run-cli "claim" "--root" root "--by" "alice-1" "T3"))))
            (is (zero? (:exit (run-cli "done" "--root" root "--by" "alice-1" "T3" "--result" "done"))))
            (let [r3 (command root "resume" (:id run))]
              (is (zero? (:exit r3)) r3)
              (is (= "done" (:status (latest root))))
              (is (= ["T1" "T2"] @calls)))))))))

(deftest resume-flags-and-skip-item
  (when (fs/which "git")
    (tu/with-isolated-config
      (git-init!)
      (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
            _ (add! root "first" "--resources" "repo")
            _ (add! root "second" "--resources" "repo")
            base (git "rev-parse" "HEAD")
            calls (atom [])]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "--allow-empty" "-qm" "unverified")
                                   "BLOCKED needs a decision")]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature"
                                   "--items" "T1,T2" "--grant" "commit")))))
        (let [id (:id (latest root))]
          (testing "unknown IDs and conflicting flag combinations are refused"
            (doseq [args [["resume" id "--skip-item" "T99"]
                          ["resume" id "--retry-item" "T99"]
                          ["resume" id "--recover-worktree" "T99"]]]
              (let [r (apply command root args)]
                (is (= 1 (:exit r)) r)
                (is (str/includes? (:err r) "not in run"))))
            (let [r (command root "resume" id "--skip-item" "T1" "--retry-item" "T1")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "cannot combine --skip-item with --retry-item")))
            (let [r (command root "resume" id "--skip-item" "T1" "--recover-worktree" "T1")]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "cannot combine --skip-item with --recover-worktree"))))

          (testing "--skip-item on :shared-branch refuses unverified commits ahead of cursor :head"
            (let [r (command root "resume" id "--skip-item" "T1")]
              (is (= 1 (:exit r)) r)
              (is (str/includes? (:err r) "unverified commits ahead of checkpoint"))))

          (testing "after resetting HEAD to cursor, --skip-item releases locks without changing T1's state and runs T2"
            (git "reset" "-q" "--hard" base)
            (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) (ready))]
              (let [r (command root "resume" id "--skip-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= ["T2"] @calls))
                (is (= "done" (:status (latest root))))
                (is (= 2 (finished-count (latest root))))
                ;; T1 remains in-progress in the workspace, and its lock was released.
                (is (fs/exists? (fs/path root "in-progress" "T1.md")))
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))))))))))

(deftest done-at-policy-helpers-and-classify-completing
  (testing "target-completion-state matches all 5 policies across commit, push, open-mr, and :no-repo"
    (let [code-commit {:mode :shared-branch :grants #{:commit}}
          code-push {:mode :shared-branch :grants #{:commit :push}}
          code-mr {:mode :own-branch :grants #{:commit :push :open-mr}}
          no-repo {:mode :no-repo :grants #{}}]
      (doseq [[policy expected]
              [[:commit [:done :done :done :done]]
               [:push [:blocked :done :done :done]]
               [:mr-open [:blocked :blocked :done :done]]
               [:mr-merged [:blocked :blocked :blocked :done]]
               [:manual [:blocked :blocked :blocked :blocked]]]]
        (is (= expected
               (mapv #(policy/target-completion-state policy %) [code-commit code-push code-mr no-repo]))
            policy))))

  (testing "blocked-reason-text matches :done-at table verbatim and never leaks worker summary"
    (let [mk (fn [mode grants]
               {:mode mode :branch "feature" :grants grants
                :execution {:ready {:sha "abc123" :summary "private worker prose"}}
                :publication {:mr {:ref "org/repo!7"}}})]
      (is (= "abc123 on feature; push manually"
             (policy/blocked-reason-text :push (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; push and open MR manually"
             (policy/blocked-reason-text :mr-open (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; open MR manually"
             (policy/blocked-reason-text :mr-open (mk :shared-branch #{:commit :push}))))
      (is (= "abc123 on feature; push, open MR and wait for merge"
             (policy/blocked-reason-text :mr-merged (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; open MR and wait for merge"
             (policy/blocked-reason-text :mr-merged (mk :shared-branch #{:commit :push}))))
      (is (= "waiting for merge of org/repo!7 (abc123)"
             (policy/blocked-reason-text :mr-merged (mk :own-branch #{:commit :push :open-mr}))))
      (is (= "abc123 on feature; confirm Done when and close manually"
             (policy/blocked-reason-text :manual (mk :shared-branch #{:commit}))))
      (is (= "abc123 on feature; confirm Done when and close manually"
             (policy/blocked-reason-text :manual (mk :shared-branch #{:commit :push}))))
      (is (= "MR opened (org/repo!7, abc123); confirm Done when and close manually"
             (policy/blocked-reason-text :manual (mk :own-branch #{:commit :push :open-mr}))))
      (is (= "completed; confirm Done when and close manually"
             (policy/blocked-reason-text :manual (mk :no-repo #{}))))
      (is (not (str/includes? (policy/blocked-reason-text :manual (mk :shared-branch #{:commit})) "private")))))

  (testing "done-at-warning covers all 5 policies with exact blocked and transitive dependent counts"
    (let [mk-items (fn [grants]
                     {"T1" {:id "T1" :mode :shared-branch :grants grants}
                      "T2" {:id "T2" :mode :shared-branch :grants grants}
                      "T3" {:id "T3" :mode :shared-branch :grants grants}
                      "T4" {:id "T4" :mode :shared-branch :grants grants}
                      "T5" {:id "T5" :mode :shared-branch :grants grants}})
          order ["T1" "T2" "T3" "T4" "T5"]
          live {"T1" {:id "T1" :waits []}
                "T2" {:id "T2" :waits []}
                "T3" {:id "T3" :waits []}
                "T4" {:id "T4" :waits ["T1"]}
                "T5" {:id "T5" :waits ["T4"]}}
          no-deps (into {} (map (fn [id] [id {:id id :waits []}])) order)]
      (is (nil? (policy/done-at-warning :commit order (mk-items #{:commit}) live)))
      (is (nil? (policy/done-at-warning :push order (mk-items #{:commit :push}) live)))
      (is (= "warning: done-at is push, but this run does not push.\n3 items will be blocked after committing. 2 dependent items will wait for manual completion."
             (policy/done-at-warning :push order (mk-items #{:commit}) live)))
      (is (= "warning: done-at is mr-open, but this run cannot open MRs.\n3 items will be blocked after committing. 2 dependent items will wait for manual completion."
             (policy/done-at-warning :mr-open order (mk-items #{:commit}) live)))
      (is (= "warning: done-at is mr-open, but this run cannot open MRs.\n3 items will be blocked after pushing. 2 dependent items will wait for manual completion."
             (policy/done-at-warning :mr-open order (mk-items #{:commit :push}) live)))
      (is (= "warning: done-at is mr-merged, but this run cannot open MRs.\n3 items will be blocked after pushing. 2 dependent items will wait for manual completion."
             (policy/done-at-warning :mr-merged order (mk-items #{:commit :push}) live)))
      ;; :mr-merged with open-mr and :manual: no warning without dependents, warning with dependents.
      (let [mr-items (into {} (map (fn [id] [id {:id id :mode :own-branch :grants #{:commit :push :open-mr}}])) order)]
        (is (nil? (policy/done-at-warning :mr-merged order mr-items no-deps)))
        (is (str/includes? (policy/done-at-warning :mr-merged order mr-items live)
                           "3 items will be blocked waiting for merge. 2 dependent items will wait for manual completion.")))
      (is (nil? (policy/done-at-warning :manual order (mk-items #{:commit :push}) no-deps)))
      (is (str/includes? (policy/done-at-warning :manual order (mk-items #{:commit :push}) live)
                         "3 items will be blocked for manual confirmation. 2 dependent items will wait for manual completion."))))

  (testing "classify-completing distinguishes all 3 states, external finish, external block, and digest drift"
    (let [mk-facts (fn [target-state]
                     {:id "T1"
                      :execution {:stage :verified :by "codex-1"
                                  :ready {:sha "aaa111" :summary "ok" :work-digest "d1"}}
                      :completion {:stage :completing :target-state target-state}})]
      ;; State 1
      (is (= :state-1-ready (policy/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "codex-1"} "d1")))
      (is (= :state-1-stale (policy/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "codex-1"} "d2")))
      (is (= :manual-reconciliation (policy/classify-completing (mk-facts :done) {:state :in-progress :claimed-by "other"} "d1")))
      ;; :done State 2 & State 3 & errors
      (is (= :state-2-rewrite (policy/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result nil :phase "working"} "d1")))
      (is (= :manual-reconciliation (policy/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result nil :phase "working"} "d2")))
      (is (= :state-3-cleanup (policy/classify-completing (mk-facts :done) {:state :done :claimed-by "codex-1" :result "2026-12-30: ok" :phase nil} "d1")))
      (is (= :manual-reconciliation (policy/classify-completing (mk-facts :done) {:state :blocked :claimed-by nil} "d1")))
      ;; :blocked State 2 (even with historical Blocked by from prior unblock) & State 3 & external finish
      (is (= :state-2-rewrite (policy/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by "codex-1" :blocked-by "2026-12-28: old (unblocked 2026-12-29)"} "d1")))
      (is (= :manual-reconciliation (policy/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by "codex-1" :blocked-by "old"} "d2")))
      (is (= :state-3-cleanup (policy/classify-completing (mk-facts :blocked) {:state :blocked :claimed-by nil :blocked-by "2026-12-30: new"} "d2")))
      (is (= :external-after-block (policy/classify-completing (mk-facts :blocked) {:state :done :result "2026-12-30: manual"} "d2")))
      (is (= :external-after-block (policy/classify-completing (mk-facts :blocked) {:state :dropped :result "2026-12-30: dropped"} "d2")))
      (is (= :manual-reconciliation (policy/classify-completing (mk-facts :blocked) {:state :open} "d1"))))))

(deftest completing-3-state-crash-recovery-done
  (when (fs/which "git")
    (testing "State 1 (before move), State 2 (after move before rewrite), and State 3 (after rewrite before cleanup) for cmd/done"
      (doseq [boundary [:state-1 :state-2 :state-3]]
        (tu/with-isolated-config
          (let [root (setup!)
                calls (atom [])
                orig-move fsx/move!
                orig-rewrite @#'files/rewrite-path!
                orig-end cmd/session-end
                _ (when (= boundary :state-3)
                    (files/rewrite! (config/load-workspace root {} nil) "T1"
                                    {:states #{:open} :verb "prepare"
                                     :update #(item/set-field % "Blocked by" "old (unblocked)")}))
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (ready))]
            (with-redefs [worker/run worker-fn
                          fsx/move! (if (= :state-1 boundary)
                                      (fn [src dst]
                                        (if (path-in-dir? dst "done")
                                          (u/fail! 1 "crash before move")
                                          (orig-move src dst)))
                                      orig-move)
                          files/rewrite-path! (if (= :state-2 boundary)
                                                (fn [p f]
                                                  (if (path-in-dir? p "done")
                                                    (u/fail! 1 "crash before rewrite")
                                                    (orig-rewrite p f)))
                                                orig-rewrite)
                          cmd/session-end (if (= :state-3 boundary)
                                            (fn [_]
                                              (u/fail! 1 "crash before cleanup"))
                                            orig-end)]
              (let [r (start root "codex" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [boundary r]))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
                  ws (config/load-workspace root {} nil)
                  t1-before (files/get-item! ws "T1")]
              (is (= {:stage :completing :target-state :done} (dissoc (get-in ckpt [:items "T1" :completion]) :done-digest)) boundary)
              (case boundary
                :state-1
                (do
                  (is (= :in-progress (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))))

                :state-2
                (do
                  (is (= :done (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (nil? (:result t1-before)))
                  (is (some? (:phase t1-before)))
                  (is (nil? (:reconcile-items run)))
                  (is (str/includes? (:err (command root "reconcile" id)) "agent resume"))
                  (is (= ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))))
                  (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))))

                :state-3
                (do
                  (is (= :done (:state t1-before)))
                  (is (some? (:result t1-before)))
                  (is (nil? (:phase t1-before)))
                  (is (= :live (:state (session/read-session by))))))
              ;; Resume without injected crash: recovers T1 cleanly without re-running T1's worker, then finishes T2.
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) (pr-str [boundary r]))))
              (let [t1-after (files/get-item! ws "T1")
                    done-run (latest root)]
                (is (= ["T1" "T2"] @calls) (str boundary ": T1 worker must not re-run"))
                (is (= :done (:state t1-after)) boundary)
                (is (some? (:result t1-after)) boundary)
                (is (nil? (:phase t1-after)) boundary)
                (is (= :ended (:state (session/read-session by))) boundary)
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)) boundary)
                (is (= "done" (:status done-run)) boundary)
                (is (= 2 (finished-count done-run)) boundary)))))))

    (testing "external block during :done completion fails with exit 4 (distinct from runner block)"
      (tu/with-isolated-config
        (let [root (setup!)
              orig-move fsx/move!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        fsx/move! (fn [src dst]
                                    (if (path-in-dir? dst "done")
                                      (u/fail! 1 "crash before move")
                                      (orig-move src dst)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")]
            (is (zero? (:exit (run-cli "block" "--root" root "--by" by "T1" "--reason" "blocked by human"))))
            (with-redefs [worker/run (fn [& _] (is false "no worker on manual reconciliation"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "completing as done"))))))))

    (testing "concurrent edit in State 2 for :done fails with exit 4"
      (tu/with-isolated-config
        (let [root (setup!)
              orig-rewrite @#'files/rewrite-path!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        files/rewrite-path! (fn [p f]
                                              (if (path-in-dir? p "done")
                                                (u/fail! 1 "crash before rewrite")
                                                (orig-rewrite p f)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))
                done-file (first (fs/glob (fs/path root "done") "**/T1.md"))]
            (is (some? done-file))
            (spit (str done-file) (str (slurp (str done-file)) "\nConcurrent edit\n"))
            (let [r (command root "resume" id)]
              (is (= u/exit-manual (:exit r)) r)
              (is (str/includes? (:err r) "completing as done")))))))))

(deftest completing-3-state-crash-recovery-block-including-previously-unblocked
  (when (fs/which "git")
    (testing "State 1, State 2, and State 3 for cmd/block on a previously unblocked item"
      (doseq [boundary [:state-1 :state-2 :state-3]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]} :done-at :push}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo")
                ;; Block and unblock T1 so it carries a historical `Blocked by: ... (unblocked YYYY-MM-DD)` line.
                _ (is (zero? (:exit (run-cli "block" "--root" root "T1" "--reason" "earlier blocker"))))
                _ (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
                calls (atom [])
                t1-sha (atom nil)
                orig-move fsx/move!
                orig-rewrite @#'files/rewrite-path!
                orig-end cmd/session-end
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (when (= "T1" item) (reset! t1-sha (git "rev-parse" "HEAD")))
                            (ready))]
            (with-redefs [worker/run worker-fn
                          fsx/move! (if (= :state-1 boundary)
                                      (fn [src dst]
                                        (if (path-in-dir? dst "blocked")
                                          (u/fail! 1 "crash before move")
                                          (orig-move src dst)))
                                      orig-move)
                          files/rewrite-path! (if (= :state-2 boundary)
                                                (fn [p f]
                                                  (if (path-in-dir? p "blocked")
                                                    (u/fail! 1 "crash before rewrite")
                                                    (orig-rewrite p f)))
                                                orig-rewrite)
                          cmd/session-end (if (= :state-3 boundary)
                                            (fn [_] (u/fail! 1 "crash before cleanup"))
                                            orig-end)]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit")]
                (is (= 1 (:exit r)) (pr-str [boundary r]))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")
                  ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))
                  ws (config/load-workspace root {} nil)
                  t1-before (files/get-item! ws "T1")]
              (is (= :completing (get-in ckpt [:items "T1" :completion :stage])) boundary)
              (is (= :blocked (get-in ckpt [:items "T1" :completion :target-state])) boundary)
              (case boundary
                :state-1
                (do
                  (is (= :in-progress (:state t1-before)))
                  (is (= by (:claimed-by t1-before))))

                :state-2
                ;; Key invariant: T1 ALREADY has a non-nil historical Blocked by line!
                (do
                  (is (= :blocked (:state t1-before)))
                  (is (= by (:claimed-by t1-before)))
                  (is (str/includes? (:blocked-by t1-before) "earlier blocker (unblocked "))
                  (is (some? (:phase t1-before)))
                  (is (some? (:granted t1-before))))

                :state-3
                (do
                  (is (= :blocked (:state t1-before)))
                  (is (nil? (:claimed-by t1-before)))
                  (is (str/includes? (:blocked-by t1-before) (str @t1-sha " on feature; push manually")))
                  (is (= :live (:state (session/read-session by))))))
              ;; Resume recovers T1 cleanly, advances cursor so independent T2 runs and stacks, and exits 2 (:waiting).
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (= u/exit-unavailable (:exit r)) (pr-str [boundary r]))))
              (let [t1-after (files/get-item! ws "T1")
                    t2-after (files/get-item! ws "T2")
                    waiting-run (latest root)]
                (is (= ["T1" "T2"] @calls) (str boundary ": T1 worker must not re-run; T2 runs after cursor advance"))
                (is (= :blocked (:state t1-after)) boundary)
                (is (nil? (:claimed-by t1-after)) boundary)
                (is (nil? (:phase t1-after)) boundary)
                (is (nil? (:granted t1-after)) boundary)
                (is (str/includes? (:blocked-by t1-after) (str @t1-sha " on feature; push manually")) boundary)
                (is (not (str/includes? (:blocked-by t1-after) "earlier blocker")) boundary)
                (is (= :blocked (:state t2-after)) boundary)
                (is (= :ended (:state (session/read-session by))) boundary)
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)) boundary)
                (is (= "waiting" (:status waiting-run)) boundary)))))))

    (testing "external :done and :dropped after runner :blocked during :completing"
      (doseq [[ext-cmd expected-stage] [[["done" "T1" "--result" "pushed manually"] :done]
                                        [["drop" "T1" "--result" "dropped manually"] :skipped]]]
        (tu/with-isolated-config
          (let [root (setup!)
                _ (set-done-at! root :push)
                calls (atom [])
                worker-fn (fn [{:keys [item]} _]
                            (swap! calls conj item)
                            (git "commit" "--allow-empty" "-qm" item)
                            (ready))]
            (with-redefs [worker/run worker-fn
                          cmd/session-end (fn [_] (u/fail! 1 "crash before cleanup"))]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              (is (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1")))
              (is (zero? (:exit (apply run-cli (concat ext-cmd ["--root" root])))))
              (is (= (name expected-stage) (get-in (resume-draft root id "-q") [:items 0 :target-state])))
              (set-done-at! root :commit)
              (with-redefs [worker/run worker-fn]
                (let [r (command root "resume" id)]
                  (is (zero? (:exit r)) (pr-str [ext-cmd r]))))
              (let [ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                (is (= expected-stage (get-in ckpt [:items "T1" :completion :stage])) ext-cmd)
                (is (not (fs/exists? (fs/path (config/state-dir) "runs" id "work" "T1"))))
                (is (= :ended (:state (session/read-session by))) ext-cmd)
                (is (= ["T1" "T2"] @calls) ext-cmd)
                (is (= "done" (:status (latest root))) ext-cmd)))))))

    (testing "concurrent edit in State 2 for :blocked fails with exit 4"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (set-done-at! root :push)
              orig-rewrite @#'files/rewrite-path!]
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))
                        files/rewrite-path! (fn [p f]
                                              (if (path-in-dir? p "blocked")
                                                (u/fail! 1 "crash before rewrite")
                                                (orig-rewrite p f)))]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))
                blocked-file (fs/path root "blocked" "T1.md")]
            (is (fs/exists? blocked-file))
            (spit (str blocked-file) (str (slurp (str blocked-file)) "\nConcurrent edit\n"))
            (let [r (command root "resume" id)]
              (is (= u/exit-manual (:exit r)) r)
              (is (str/includes? (:err r) "completing as blocked")))))))

    (testing "concurrent edit in State 1 for :blocked fails with exit 4 (:stale-ready) and resolves with --retry-item"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (set-done-at! root :push)
              orig-move fsx/move!
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (git "commit" "--allow-empty" "-qm" "work") (ready))
                        fsx/move! (fn [src dst]
                                    (if (path-in-dir? dst "blocked")
                                      (u/fail! 1 "crash before move")
                                      (orig-move src dst)))]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")]
            (is (zero? (:exit (run-cli "answer" "--root" root "--by" by "T1" "--text" "extra detail"))))
            (let [plain (command root "resume" id)]
              (is (= u/exit-manual (:exit plain)) plain)
              (is (str/includes? (:err plain) "--retry-item T1"))
              (is (= 1 @calls)))
            (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
              (let [retried (command root "resume" id "--retry-item" "T1")]
                (is (= u/exit-unavailable (:exit retried)) retried)
                (is (= 2 @calls))
                (is (fs/exists? (fs/path root "blocked" "T1.md")))))))))))

(deftest done-at-policies-end-to-end
  (when (fs/which "git")
    (testing "draft END-STATE and mismatch warnings across all 5 policies with commit and commit,push"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (add! root "third" "--resources" "repo")
              draft (fn [done-at grants]
                      (set-done-at! root done-at)
                      (command root "run" "draft" "codex" "--branch" "feature"
                               "--items" "T1,T3,T2" "--grant" grants))]
          ;; :commit -> done, no warning
          (let [r (draft :commit "commit")]
            (is (zero? (:exit r)) r)
            (is (str/blank? (:err r)))
            (is (str/includes? (:out r) "no  done  first")))
          ;; :push + commit -> blocked + warning naming 2 blocked items and 1 dependent item
          (let [r (draft :push "commit")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is push, but this run does not push"))
            (is (str/includes? (:err r) "2 items will be blocked after committing. 1 dependent item will wait for manual completion.")))
          ;; :push + commit,push -> done, no warning
          (let [r (draft :push "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/blank? (:err r)))
            (is (str/includes? (:out r) "no  done  first")))
          ;; :mr-open + commit,push -> blocked + warning
          (let [r (draft :mr-open "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is mr-open, but this run cannot open MRs"))
            (is (str/includes? (:err r) "2 items will be blocked after pushing. 1 dependent item will wait for manual completion.")))
          ;; :mr-merged + commit,push -> blocked + warning
          (let [r (draft :mr-merged "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is mr-merged, but this run cannot open MRs")))
          ;; :manual + commit,push -> blocked + warning because T2 waits on T1
          (let [r (draft :manual "commit,push")]
            (is (zero? (:exit r)) r)
            (is (str/includes? (:out r) "no  blocked  first"))
            (is (str/includes? (:err r) "done-at is manual"))
            (is (str/includes? (:err r) "1 dependent item will wait for manual completion."))))))

    (testing "lower :done-at (:commit) with commit,push still pushes and verifies before closing done"
      (tu/with-isolated-config
        (let [root (setup!)
              remote (bare-origin!)]
          (set-done-at! root :commit)
          (with-redefs [worker/run (fn [{:keys [item]} _]
                                     (git "commit" "--allow-empty" "-qm" item)
                                     (ready))]
            (let [r (start root "codex" "--grant" "commit,push")]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= (git "rev-parse" "HEAD")
                     (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))

    (testing "higher :done-at blocks with exact reason, pushes when granted, advances shared-branch cursor for independent item, holds dependent waiting, then resumes after manual close"
      (doseq [[policy grants push? expected-fragment]
              [[:push "commit" false "; push manually"]
               [:mr-open "commit" false "; push and open MR manually"]
               [:mr-open "commit,push" true "; open MR manually"]
               [:mr-merged "commit,push" true "; open MR and wait for merge"]
               [:manual "commit,push" true "; confirm Done when and close manually"]]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]} :done-at policy}})
                _ (add! root "first" "--resources" "repo")
                _ (add! root "second" "--resources" "repo" "--waits-on" "T1")
                _ (add! root "third" "--resources" "repo")
                remote (when push? (bare-origin!))
                calls (atom [])
                shas (atom {})]
            (with-redefs [worker/run (fn [{:keys [item]} _]
                                       (swap! calls conj item)
                                       (git "commit" "--allow-empty" "-qm" item)
                                       (let [s (git "rev-parse" "HEAD")]
                                         (swap! shas assoc item s)
                                         (str "READY " s " verified")))]
              ;; Order: T1 (independent), T3 (independent), T2 (waits on T1).
              (let [r (command root "run" "codex" "--branch" "feature"
                               "--items" "T1,T3,T2" "--grant" grants)
                    run (latest root)
                    id (:id run)
                    ws (config/load-workspace root {} nil)]
                (is (= u/exit-unavailable (:exit r)) (pr-str [policy grants r]))
                ;; T1 and independent T3 both ran and stacked; dependent T2 waited.
                (is (= ["T1" "T3"] @calls) (pr-str [policy grants]))
                (is (= "waiting" (:status run)) (pr-str [policy grants]))
                (is (= 0 (finished-count run)) (pr-str [policy grants]))
                (is (= 3 (get-in run [:counts :waiting])) (pr-str [policy grants]))
                (is (str/includes? (:out (command root "runs")) (str id "  waiting  0/3  feature  0/3/0")))
                ;; Locks released and both T1 and T3 are in blocked/ with expected reason text.
                (is (empty? (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true)))
                (doseq [item-id ["T1" "T3"]]
                  (let [it (files/get-item! ws item-id)]
                    (is (= :blocked (:state it)) (pr-str [policy item-id]))
                    (is (nil? (:claimed-by it)) (pr-str [policy item-id]))
                    (is (str/includes? (:blocked-by it) (str (@shas item-id) " on feature" expected-fragment)) (pr-str [policy item-id]))))
                (is (= :open (:state (files/get-item! ws "T2"))))
                ;; If push was granted, commits were pushed and verified before blocking.
                (when push?
                  (is (= (@shas "T3") (git "--git-dir" remote "rev-parse" "refs/heads/feature")) (pr-str [policy grants])))
                ;; Report shows :blocked outcomes for T1 and T3, :pending for T2.
                (let [rep (report root id)]
                  (is (= ["verified" "verified" "pending"] (mapv #(get-in % [:outcomes :worker]) (:item-summaries rep))))
                  (is (= ["blocked" "blocked" "pending"] (mapv #(get-in % [:outcomes :completion]) (:item-summaries rep))))
                  (is (= 2 (get-in rep [:summary :outcomes :worker-success])))
                  (is (zero? (get-in rep [:summary :outcomes :completed])))
                  (is (= ["blocked" "blocked" "pending"] (mapv :outcome (:attempts rep))) (pr-str [policy grants])))
                ;; Manually close T1 and T3, switch :done-at to :commit -> live config takes effect on resume!
                (is (zero? (:exit (run-cli "done" "--root" root "T1" "--result" "manually closed"))))
                (is (zero? (:exit (run-cli "done" "--root" root "T3" "--result" "manually closed"))))
                (when push?
                  (let [rows (:items (resume-draft root id "-q"))]
                    (is (= [nil nil] (mapv :remote (take 2 rows)))
                        "cleanup does not depend on the pushed branch still existing")))
                (set-done-at! root :commit)
                (let [r2 (command root "resume" id)
                      final-run (latest root)
                      ckpt (config/read-edn-file (fs/path (config/state-dir) "runs" (str id ".edn")))]
                  (is (zero? (:exit r2)) (pr-str [policy grants r2]))
                  (is (= ["T1" "T3" "T2"] @calls) (pr-str [policy grants]))
                  (is (= "done" (:status final-run)) (pr-str [policy grants]))
                  (is (= 3 (finished-count final-run)) (pr-str [policy grants]))
                  (is (= :done (get-in ckpt [:items "T1" :completion :stage])))
                  (is (= :done (get-in ckpt [:items "T3" :completion :stage])))
                  (is (= :done (get-in ckpt [:items "T2" :completion :stage])))
                  (is (= :done (:state (files/get-item! ws "T2")))))))))))

    (testing "state drift when a runner-blocked item is externally unblocked back to open"
      (tu/with-isolated-config
        (let [root (setup!)]
          (set-done-at! root :push)
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "t1") (ready))]
            (is (= u/exit-unavailable (:exit (start root "codex" "--grant" "commit")))))
          (let [id (:id (latest root))]
            (is (zero? (:exit (run-cli "unblock" "--root" root "T1"))))
            (with-redefs [worker/run (fn [& _] (is false "must not run worker on state drift"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "T1 was blocked in this run but is now open"))))
            ;; Changing :done-at to :commit and retrying T1 completes the whole run cleanly.
            (set-done-at! root :commit)
            (with-redefs [worker/run (fn [_ _] (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))))))))

(deftest completing-state-1-failure-preserves-locks-and-resumes-across-modes
  (when (fs/which "git")
    (testing "transient cmd/done failure in :completing State 1 keeps locks and resumes cleanly on :own-branch (in-place & worktree) and :no-repo"
      (tu/with-isolated-config
        (let [repos-parent (tu/temp-dir)
              remote (tu/temp-dir)
              _backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
              root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]
                                                     :static ["staging-1" "staging-2"]}
                                         :gates {:grantable [:commit]}}})
              _ (add! root "own branch state 1" "--checkout" "backend" "--resources" "staging-1")
              _ (add! root "no repo state 1" "--checkout" "none" "--resources" "staging-2")
              orig-done cmd/done
              fail-once (atom #{"T1" "T2"})]
          (spit (str (fs/path root "AGENTS.md")) "Workspace agent guidance")
          (spit (str (fs/path root "RULES.md")) "Workspace rule text")
          (with-redefs [worker/run (fn [{:keys [repo no-repo? item]} prompt]
                                     (is (str/includes? prompt "Workspace agent guidance"))
                                     (is (str/includes? prompt "Workspace rule text"))
                                     (if no-repo?
                                       "READY [tests=passed] no-repo ok"
                                       (do
                                         (spit (str (fs/path repo (str item ".txt"))) "work\n")
                                         (git-in repo "add" (str item ".txt"))
                                         (git-in repo "commit" "-qm" (str "Implement " item))
                                         (ready-in repo))))
                        cmd/done (fn [ctx & more]
                                   (let [id (first (:args ctx))]
                                     (if (contains? @fail-once id)
                                       (do (swap! fail-once disj id)
                                           (u/fail! u/exit-conflict "simulated transient write-lock busy"))
                                       (apply orig-done ctx more))))]
            (let [r1 (command root "run" "copilot" "--branch-per-item" "--base" "main"
                              "--items" "T1,T2" "--grant" "T1=commit" "--grant" "T2=none")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              ;; Resume finishes State 1 without "lost resource lock" and without re-running workers.
              (with-redefs [worker/validate-scratch! (fn [& _] (is false "no scratch validation during completion"))
                            worker/run (fn [& _] (is false "must not re-run worker during :completing State 1"))]
                (let [r2 (command root "resume" (:id run1))]
                  (is (zero? (:exit r2)) r2)
                  (is (= "done" (:status (newest root))))
                  (is (= 2 (finished-count (newest root))))
                  ;; Empty scratch parent directory cleaned up on finalize.
                  (is (not (fs/exists? (fs/path (config/state-dir) "runs" (:id run1))))))))))

        (testing "deleted worktree in :completing State 1 still verifies branch ref and completes cleanly"
          (tu/with-isolated-config
            (let [repos-parent (tu/temp-dir)
                  remote (tu/temp-dir)
                  backend (init-bare-and-clone! remote (fs/path repos-parent "backend") "main")
                  root (tu/make-ws {:config {:resources {:git-repos-under [repos-parent]
                                                         :static ["staging-1"]}
                                             :gates {:grantable [:commit]}}})
                  _ (add! root "worktree state 1 deleted" "--checkout" "backend" "--resources" "staging-1")
                  orig-done cmd/done
                  failed? (atom false)]
              (with-redefs [worker/run (fn [{:keys [repo]} _]
                                         (spit (str (fs/path repo "wt.txt")) "work\n")
                                         (git-in repo "add" "wt.txt")
                                         (git-in repo "commit" "-qm" "Worktree work")
                                         (ready-in repo))
                            cmd/done (fn [ctx & more]
                                       (if (compare-and-set! failed? false true)
                                         (u/fail! u/exit-conflict "simulated crash before move")
                                         (apply orig-done ctx more)))]
                (let [r1 (command root "run" "codex" "--branch-per-item" "--worktrees" "--base" "main"
                                  "--items" "T1" "--grant" "commit")
                      run1 (newest root)
                      wt (get-in run1 [:items :T1 :worktree])]
                  (is (= 1 (:exit r1)) r1)
                  (is (fs/exists? wt))
                ;; User removes worktree directory while item is in :completing State 1.
                  (fs/delete-tree wt)
                  (with-redefs [worker/run (fn [& _] (is false "must not re-run worker"))]
                    (let [r2 (command root "resume" (:id run1))]
                      (is (zero? (:exit r2)) r2)
                      (is (= "done" (:status (newest root))))
                    ;; Worktree metadata pruned so main checkout can check out the branch!
                      (let [branch (get-in run1 [:items :T1 :branch])]
                        (git-in backend "checkout" "-q" branch)
                        (is (= branch (git-in backend "branch" "--show-current")))))))))))))))

(deftest recover-crashed-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            base (git "rev-parse" "HEAD")
            ref "refs/heads/feature"
            file (fs/path config/*cwd* "change")]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _]
                                   (spit (str file) "work")
                                   (git "add" "change")
                                   (git "commit" "-qm" "work")
                                   (u/fail! 1 "worker crashed"))]
          (is (str/includes? (:err (command root "run" "codex" "--branch" "feature"
                                            "--items" "T1" "--grant" "commit,push")) "worker crashed")))
        (let [sha (git "rev-parse" "HEAD")
              id (:id (latest root))
              resume #(command root "resume" id)
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ prompt]
                                     (swap! calls inc)
                                     (is (str/includes? prompt (str base ".." (git "rev-parse" "HEAD"))))
                                     (is (str/includes? prompt "BLOCKED if any change is unrelated"))
                                     (if (= sha (git "rev-parse" "HEAD")) (ready) "BLOCKED unrelated change"))]
            (git "checkout" "-qb" "other")
            (is (str/includes? (:err (resume)) "expected checked-out branch feature"))
            (git "commit" "--allow-empty" "-qm" "remote change")
            (git "checkout" "-q" "feature")
            (git "config" "status.showUntrackedFiles" "no")
            (let [extra (fs/path config/*cwd* "extra")]
              (spit (str extra) "unrelated")
              (is (str/includes? (:err (resume)) "working tree has changes"))
              (git "add" "extra")
              (git "commit" "-qm" "unrelated"))
            (git "push" "-q" "origin" (str "other:" ref))
            (is (str/includes? (:err (resume)) "remote branch changed since checkpoint"))
            (is (zero? @calls))
            (git "--git-dir" remote "update-ref" "-d" ref)
            ;; Even a fast-forward from the checkpoint can contain unrelated work.
            (is (str/includes? (:err (resume)) "BLOCKED: unrelated change"))
            (is (= 1 @calls))
            (is (empty? (git "ls-remote" "origin" ref)))
            (git "reset" "-q" "--hard" sha)
            (with-redefs [cmd/done (fn [& _] (u/fail! 1 "interrupted after push"))]
              (is (str/includes? (:err (resume)) "interrupted after push")))
            (is (= sha (git "--git-dir" remote "rev-parse" ref)))
            ;; A second push would fail, even if it sent the same commit.
            (git "config" "remote.origin.receivepack" "missing-receive-pack")
            (is (zero? (:exit (resume))))
            (is (= 2 @calls))
            (is (= sha (git "rev-parse" "HEAD")))
            (is (= "done" (:status (latest root))))))))))

(deftest changed-item-after-failed-push
  (when (fs/which "git")
    (doseq [change [:reclaim :edit :answer]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (failing-origin!)
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ prompt]
                                     (swap! prompts conj prompt)
                                     (git "commit" "--allow-empty" "-qm" "change")
                                     (ready))]
            (is (str/includes? (:err (command root "run" "codex" "--branch" "feature"
                                              "--items" "T1" "--grant" "commit,push")) "git push failed"))
            (let [run (latest root)
                  id (:id run)
                  by (item-by run "T1")]
              (if (= :answer change)
                (is (zero? (:exit (run-cli "answer" "--root" root "--by" by "T1" "--text" "Use v2"))))
                (do
                  (is (zero? (:exit (run-cli "release" "--root" root "--by" by "T1"))))
                  (when (= :edit change)
                    (is (zero? (:exit (run-cli "edit" "--root" root "T1" "--done" "Use v2")))))))
              (git "config" "--unset" "remote.origin.receivepack")
              ;; Plain resume stops with exit 4 on stale :ready digest mismatch.
              (let [plain (command root "resume" id)]
                (is (= u/exit-manual (:exit plain)) (pr-str [change plain]))
                (is (str/includes? (:err plain) "changed since verification"))
                (is (str/includes? (:err plain) "--retry-item T1"))
                (is (= 1 (count @prompts)) change))
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= 2 (count @prompts)) change)
                (when (not= :reclaim change)
                  (is (str/includes? (last @prompts) "Use v2")))
                (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))))

(deftest changed-item-after-successful-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)
            done cmd/done
            calls (atom 0)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _] (swap! calls inc) (git "commit" "--allow-empty" "-qm" "change") (ready))]
          ;; An answer arrives after the push, just before done takes its write lock.
          (with-redefs [cmd/done (fn [ctx check]
                                   (is (zero? (:exit (run-cli "answer" "--root" root "--by" (:by ctx)
                                                              "T1" "--text" "Use v2"))))
                                   (done ctx check))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,push")]
              (is (str/includes? (:err r) "changed since verification") r)
              (is (fs/exists? (fs/path root "in-progress" "T1.md")))))
          (let [id (:id (latest root))
                plain (command root "resume" id)]
            (is (= u/exit-manual (:exit plain)) plain)
            (is (str/includes? (:err plain) "--retry-item T1"))
            (is (= 1 @calls)))
          (let [r (command root "resume" (:id (latest root)) "--retry-item" "T1")]
            (is (zero? (:exit r)) r)
            (is (= 2 @calls))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest closed-by-hand-before-push
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (failing-origin!)]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "-qm" "change" "--allow-empty")
                                   (ready))]
          (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,push")))))
        (let [run (latest root)
              id (:id run)
              by (item-by run "T1")]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" by "T1" "--result" "closed by hand"))))
          (is (str/includes? (:err (command root "resume" id)) "git push failed"))
          (is (= 0 (finished-count (latest root))))
          (git "config" "--unset" "remote.origin.receivepack")
          (let [r (command root "resume" id)]
            (is (zero? (:exit r)) r)
            (is (= "done" (:status (latest root))))
            (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature")))))))))

(deftest finished-by-hand-without-result
  (when (fs/which "git")
    (doseq [finish [["done" "T1" "--result" "closed by hand"] ["drop" "T1" "--result" "not needed"]]]
      (tu/with-isolated-config
        (let [root (setup!)
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _]
                                     (git "commit" "--allow-empty" "-qm" "partial")
                                     "BLOCKED needs a decision")]
            (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
          (let [run (latest root)
                id (:id run)
                by (item-by run "T1")
                r (apply run-cli (concat finish ["--root" root "--by" by]))]
            (is (zero? (:exit r)) r)
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (git "checkout" "-qb" "wrong")
              (is (str/includes? (:err (command root "resume" id)) "expected checked-out branch feature"))
              (git "checkout" "-q" "feature")
              (let [r (command root "resume" id)]
                (is (zero? (:exit r)) r)
                (is (str/includes? (:err r) "skipped"))))
            (let [done-run (latest root)]
              (is (= ["done" 2] [(:status done-run) (finished-count done-run)])))
            (is (= 1 (count @prompts)))
            (is (str/starts-with? (first @prompts) "Handle only T2"))
            (is (not (str/includes? (first @prompts) "left commits after")))))))))

(deftest reconcile-interrupted-shared-branch
  (when (fs/which "git")
    (doseq [push? [false true]]
      (tu/with-isolated-config
        (let [root (setup!)
              calls (atom [])]
          (when push? (bare-origin!))
          (with-redefs [worker/run (fn [_ _]
                                     (git "commit" "--allow-empty" "-qm" "partial")
                                     "BLOCKED needs a decision")]
            (is (= 1 (:exit (start root "codex" "--grant" (if push? "commit,push" "commit"))))))
          (let [run (latest root)
                id (:id run)]
            (is (zero? (:exit (run-cli "done" "--root" root "--by" (item-by run "T1")
                                       "T1" "--result" "closed by hand"))))
            (is (zero? (:exit (command root "reconcile" id "-q"))))
            (with-redefs [worker/run (fn [{:keys [item]} _]
                                       (swap! calls conj item)
                                       (git "commit" "--allow-empty" "-qm" "second")
                                       (ready))]
              (when push?
                (is (not (zero? (:exit (command root "resume" id)))))
                (is (empty? @calls))
                (is (empty? (git "ls-remote" "origin" "refs/heads/feature")))
                (git "push" "-q" "origin" "feature"))
              (let [r (command root "resume" id)]
                (is (zero? (:exit r)) r))
              (is (= ["T2"] @calls))
              (is (= 2 (finished-count (latest root)))))))))))

(deftest finished-by-hand-with-unpushed-commits
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (tu/temp-dir)]
        (git "init" "--bare" "-q" remote)
        (git "remote" "add" "origin" remote)
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "--allow-empty" "-qm" "partial")
                                   "BLOCKED needs a decision")]
          (is (= 1 (:exit (start root "codex" "--grant" "commit,push")))))
        (let [run (latest root)
              id (:id run)
              by (item-by run "T1")]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" by "T1" "--result" "closed by hand"))))
          (with-redefs [worker/run (fn [_ _] (git "commit" "--allow-empty" "-qm" "change") (ready))]
            (is (str/includes? (:err (command root "resume" id)) "Push its commits or remove them"))
            (is (= 0 (finished-count (latest root))))
            (is (empty? (git "ls-remote" "origin" "refs/heads/feature")) "never pushes unverified work")
            (git "push" "-q" "origin" "feature")
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)
              (is (= "done" (:status (latest root))))
              (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))))

(deftest closed-shared-item-requires-verified-head
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (failing-origin!)
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "--allow-empty" "-qm" "verified")
                                   (ready))]
          (is (= 1 (:exit (start root "codex" "--grant" "commit,push")))))
        (let [run (latest root)]
          (is (zero? (:exit (run-cli "done" "--root" root "--by" (item-by run "T1")
                                     "T1" "--result" "closed manually"))))
          (git "commit" "--allow-empty" "-qm" "later change")
          (let [preview (resume-draft root (:id run) "-q")]
            (is (= (git "rev-parse" "HEAD") (get-in preview [:items 0 :head])))
            (is (= ["git-state"] (get-in preview [:items 0 :blockers])))
            (is (nil? (:command preview)))))))))

(deftest retry-push
  (when (fs/which "git")
    (doseq [agent ["codex" "claude" "copilot" "opencode" "antigravity"]]
      (tu/with-isolated-config
        (let [root (setup!)
              remote (failing-origin!)
              sessions (atom 0)]
          (with-redefs [worker/run (fn [batch prompt]
                                     (is (= agent (:agent batch)))
                                     (is (str/includes? prompt "Granted:** commit ("))
                                     (is (not (str/includes? prompt "Granted:** commit, push")))
                                     (swap! sessions inc)
                                     (git "commit" "-qm" "change" "--allow-empty")
                                     (ready))]
            (let [r (start root agent "--grant" "commit" "--grant" "push")]
              (is (str/includes? (:err r) "git push failed") r)
              (is (= 1 @sessions))
              (is (= 0 (finished-count (latest root)))))
            (git "config" "--unset" "remote.origin.receivepack")
            (let [r (command root "resume" (:id (latest root)))]
              (is (zero? (:exit r)) r)
              (is (= 2 @sessions))
              (let [[failed resumed] (:attempts (report root (:id (latest root))))]
                (is (= "git push failed" (:failure failed)))
                (is (= (:sha failed) (:sha resumed)))
                (is (= "reused verified result" (:verification resumed)))
                (is (nil? (:session resumed))))
              (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" "refs/heads/feature"))))))))))

(deftest resume-rechecks-old-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (failing-origin!)]
        (with-redefs [worker/run (fn [_ _] (ready))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit,push")) "git push failed")))
        (let [id (:id (latest root))
              path (fs/path (config/state-dir) "runs" (str id ".edn"))
              old (assoc-in (config/read-edn-file path) [:items "T1" :execution :ready :summary]
                            "[ tests=failed ] private")]
          (spit (str path) (pr-str old))
          (git "config" "--unset" "remote.origin.receivepack")
          (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
            (is (str/includes? (:err (command root "resume" id)) "BLOCKED: tests failed"))
            (is (zero? (finished-count (latest root))))
            (is (empty? (git "ls-remote" "origin")))))))))

(deftest resume-after-push-rechecks-old-test-markers
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            remote (failing-origin!)
            pushed #(git "--git-dir" remote "rev-parse" "refs/heads/feature")]
        (with-redefs [worker/run (fn [_ _]
                                   (git "commit" "-qm" "change" "--allow-empty")
                                   (ready))]
          (is (str/includes? (:err (start root "codex" "--grant" "commit,push")) "git push failed")))
        ;; An older runner that pushed its commit, then stopped before it closed the item.
        (git "config" "--unset" "remote.origin.receivepack")
        (git "push" "-q" "origin" "feature")
        (let [id (:id (latest root))
              sha (git "rev-parse" "HEAD")
              path (fs/path (config/state-dir) "runs" (str id ".edn"))
              calls (atom 0)]
          (is (= sha (pushed)))
          (spit (str path) (pr-str (assoc-in (config/read-edn-file path)
                                             [:items "T1" :execution :ready :summary]
                                             "[tests=unknown] private")))
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)))
          (is (= 2 @calls) "the worker runs again for T1, then for T2")
          (is (= "done" (:status (latest root))))
          (is (= sha (pushed))))))))

(deftest combined-worktree-recovery
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos (tu/temp-dir)
            _ (init-git-repo! (fs/path repos "app") "main")
            root (tu/make-ws {:name "example"
                              :config {:resources {:git-repos-under [repos]}
                                       :gates {:grantable [:commit :deploy :ticket-create]}}})
            ids (mapv #(add! root (str "Change " %) "--checkout" "app") (range 6))
            order "T5,T3,T4,T2,T6,T1"
            dirty #{"T3" "T4" "T6" "T1"}
            run (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                           (when (dirty item)
                                             (spit (str (fs/path repo "draft.txt")) item))
                                           "BLOCKED tests failed")]
                  (command root "run" "codex" "--branch-per-item" "--base" "main" "--worktrees"
                           "--parallel" "2" "--items" order "--grant" "commit"
                           "--grant" "T2,T4=commit,deploy" "--grant" "T6=commit,ticket-create"))
            {:keys [id items failure]} (latest root)
            wt #(get-in items [(keyword %) :worktree])
            prefix (str "taskdock --workspace example agent resume " id)
            expected (str prefix " --retry-item T4,T2,T6 --recover-worktree T3,T4,T6,T1")
            ;; T5 must not restart while its dependent still needs consent.
            _ (is (zero? (:exit (run-cli "depend" "--root" root "T4" "--on" "T5"))))
            snapshot #(mapv (fn [item] (slurp (str (fs/path root "in-progress" (str item ".md"))))) ids)
            before (snapshot)]
        (is (= 1 (:exit run)) run)
        (is (str/ends-with? failure expected))
        (is (not (str/includes? failure "draft.txt")))
        (let [preview (resume-draft root id)
              rows (:items preview)]
          (is (= expected (:command preview)))
          (is (= order (str/join "," (map :item rows))))
          (is (= "rerun-worker" (:action (first rows))))
          (is (= ["--retry-item" "--recover-worktree"] (:recovery-flags (nth rows 2))))
          (is (= "dirty" (get-in rows [2 :worktree :state])))
          (is (not (str/includes? (pr-str preview) "draft.txt"))))
        (let [summaries (:item-summaries (report root id))
              both ["--retry-item" "--recover-worktree"]
              out (:out (command root "report" id))]
          (is (= [[] ["--recover-worktree"] both ["--retry-item"] both ["--recover-worktree"]]
                 (mapv :recovery-flags summaries)))
          (is (str/includes? out "--retry-item T4 --recover-worktree T4"))
          (is (not (str/includes? out "draft.txt")))
          (doseq [{:keys [item live-worktree]} summaries :when (dirty item)]
            (is (= {:path (wt item) :state "dirty" :changed-files 1 :untracked 1} live-worktree))
            (is (str/includes? out (wt item)))))
        (with-redefs [worker/run (fn [& _] (is false "no workers during resume validation"))]
          (doseq [r [run (command root "resume" id)
                     (command root "resume" id "--recover-worktree" "T3,T6,T1" "--retry-item" "T2,T6")
                     (command root "resume" id "--recover-worktree" "T3,T4" "--retry-item" "T2,T4")]]
            (is (str/ends-with? (:err r) expected) r)
            (is (= 1 (count (re-seq #"agent resume " (:err r)))))
            (is (str/includes? (:err r) "No item flags needed for T5"))
            (is (str/includes? (:err r) "Verify external state"))
            (doseq [item dirty]
              (is (str/includes? (:err r) (wt item)))
              (is (= item (slurp (str (fs/path (wt item) "draft.txt")))))))
          ;; Read current Git and audit state. Do not execute a requested skip or
          ;; recommend either consent for an item whose audit log cannot be read.
          (fs/delete (fs/path (wt "T1") "draft.txt"))
          (with-redefs [writes/read-audit-since (fn [& _] (throw (ex-info "unreadable" {})))]
            (let [by-id (into {} (map (juxt :item identity)) (:item-summaries (report root id)))]
              (is (= "clean" (get-in by-id ["T1" :live-worktree :state])))
              (is (= [] (get-in by-id ["T1" :recovery-flags])))
              (is (= "audit-log-error" (get-in by-id ["T6" :recovery-blocker])))
              (is (= [] (get-in by-id ["T6" :recovery-flags]))))
            (let [r (command root "resume" id "--skip-item" "T3")]
              (is (= u/exit-manual (:exit r)) r)
              (is (str/includes? (:err r) "cannot inspect writes.log for T6"))
              (is (str/includes? (:err r) "Resolve blockers before resuming T6"))
              (is (str/ends-with? (:err r) (str prefix " --retry-item T4,T2 --recover-worktree T4 --skip-item T3")))))
          (is (= before (snapshot)))
          (is (= "pending" (get-in (latest root) [:items :T3 :completion :stage]))))
        (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                   (spit (str (fs/path repo "draft.txt")) item)
                                   (git-in repo "add" "draft.txt")
                                   (git-in repo "commit" "-qm" "Finish change")
                                   (ready-in repo))]
          (let [r (run-cli "--workspace" "example" "agent" "resume" id
                           "--retry-item" "T4,T2,T6" "--recover-worktree" "T3,T4,T6")]
            (is (zero? (:exit r)) (pr-str r))
            (is (= 6 (finished-count (latest root))))))))))

(deftest recovery-checks-beyond-the-first-obligation
  (let [input {:item-facts {:id "T1" :mode :own-branch :grants #{:commit :deploy}
                            :execution {:stage :worker-started :worker-exited? false}}
               :live-item {:state :open}
               :git-state {:dirty? true}}
        r (policy/recovery-requirements input)]
    (is (and (:retry? r) (:recover? r)))
    (is (= [:uncertain-liveness :uncertain-side-effects :dirty-worktree]
           (mapv :type (:obligations r))))
    (doseq [[reason blocked]
            [[:dirty-worktree (assoc-in input [:git-state :other-branch-dirty?] true)]
             [:git-state (assoc-in input [:git-state :error] "missing branch")]
             [:claimed-by-other (assoc input :live-item {:state :in-progress :claimed-by "alice"})]
             [:live-worker (-> input
                               (assoc :liveness-env {:host "example.com" :pid-ns nil :alive-fn (constantly true)})
                               (assoc-in [:item-facts :execution :worker-proc] {:pid 123 :host "example.com"}))]]]
      (let [result (policy/recovery-requirements blocked)]
        (is (= reason (get-in result [:obligations 0 :type])))
        (is (:manual? result))
        (is (not (or (:retry? result) (:recover? result))))))))

(deftest dirty-worker
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)]
        (with-redefs [worker/run (fn [_ _]
                                   (spit (str (fs/path config/*cwd* "untracked")) "unfinished")
                                   (ready))]
          (let [r (start root "codex" "--grant" "commit")]
            (is (str/includes? (:err r) "working tree has changes") r)
            (is (= 0 (finished-count (latest root))))
            (is (fs/exists? (fs/path root "open" "T2.md")))))))))

(deftest recover-interrupted-work
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            remote (bare-origin!)
            base (git "rev-parse" "HEAD")
            ref "refs/heads/feature"
            id (interrupt! root "commit,push" partial-work!)
            before (git "status" "--porcelain")
            prompts (atom [])]
        (with-redefs [worker/run (fn [{:keys [item]} prompt]
                                   (swap! prompts conj [item prompt])
                                   (when (= "T1" item)
                                     (apply git "add" partial-paths)
                                     (git "commit" "-qm" "finished"))
                                   (ready))]
          ;; Plain resume keeps refusing, also a second time, and says how to go on.
          (dotimes [_ 2]
            (let [r (command root "resume" id)]
              (is (= 1 (:exit r)))
              (is (str/includes? (:err r) "working tree has changes"))
              (is (str/includes? (:err r) (str "taskdock --root " (u/shell-quote root)
                                               " agent resume " id " --recover-worktree T1")))))
          (is (empty? @prompts))
          (is (= before (git "status" "--porcelain")))
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (zero? (:exit r)) r)))
        (is (= ["T1" "T2"] (map first @prompts)))
        (let [[[_ recovery] [_ later]] @prompts]
          (doseq [line ["M  \"staged.txt\"" " M \"unstaged.txt\"" "?? \"assets/my scene.bin\""]]
            (is (str/includes? recovery (str "\n" line "\n"))))
          (is (str/includes? recovery "check it against T1"))
          (is (not (str/includes? later "uncommitted changes"))))
        (is (= ["interrupted" "failed" "failed" "done" "done"]
               (mapv :outcome (:attempts (report root id)))))
        (is (= (git "rev-parse" "HEAD") (git "--git-dir" remote "rev-parse" ref)))
        (is (= (set partial-paths)
               (set (str/split-lines (git "diff" "--name-only" base "HEAD")))))))))

(deftest recovery-keeps-unrelated-work
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            _ (bare-origin!)
            id (interrupt! root "commit,push" #(do (partial-work!) (write! "notes.txt" "mine")))
            recover #(command root "resume" id "--recover-worktree" "T1")
            before (git "status" "--porcelain")
            unpushed? #(empty? (git "ls-remote" "origin"))]
        (with-redefs [worker/run (fn [_ prompt]
                                   (is (str/includes? prompt "?? \"notes.txt\""))
                                   "BLOCKED unrelated change")]
          (let [r (recover)]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "BLOCKED: unrelated change"))
            (is (str/includes? (:err r) "Move out what does not belong to T1"))
            (is (str/includes? (:err r) (str id " --recover-worktree T1")))))
        (is (= before (git "status" "--porcelain")))
        (is (= "mine" (content "notes.txt")))
        ;; A worker that commits its part but leaves a change behind is not done.
        (with-redefs [worker/run (fn [_ _]
                                   (apply git "add" partial-paths)
                                   (git "commit" "-qm" "finished")
                                   (ready))]
          (is (str/includes? (:err (recover)) "verification failed: working tree has changes")))
        (is (= "mine" (content "notes.txt")))
        ;; Neither is one that gets a clean tree by throwing a change away.
        (with-redefs [worker/run (fn [_ _]
                                   (fs/delete (fs/path config/*cwd* "notes.txt"))
                                   (ready))]
          (let [r (recover)]
            (is (str/includes? (:err r) "the commits leave out changes"))
            (is (str/includes? (:err r) "\"notes.txt\""))
            (is (not (str/includes? (str (report root id)) "notes.txt")))))
        (is (unpushed?))
        (is (zero? (finished-count (latest root))))))))

(deftest recovery-keeps-other-checks
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            _ (bare-origin!)
            base (git "rev-parse" "HEAD")
            id (interrupt! root "commit,push" partial-work!)
            before (git "status" "--porcelain")
            refused (fn [message]
                      (let [r (command root "resume" id "--recover-worktree" "T1")]
                        (is (= 1 (:exit r)))
                        (is (str/includes? (:err r) message) r)))]
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (git "checkout" "-qb" "other")
          (refused "expected checked-out branch feature")
          (git "checkout" "-q" "feature")
          ;; Another history on the branch, with the changes still in place.
          (let [orphan (git "commit-tree" "-m" "unrelated" "HEAD^{tree}")]
            (git "update-ref" "refs/heads/feature" orphan)
            (refused "local HEAD changed since checkpoint")
            (git "push" "-q" "origin" (str orphan ":refs/heads/feature"))
            (git "update-ref" "refs/heads/feature" base)
            (refused "remote branch changed since checkpoint")))
        (is (= before (git "status" "--porcelain")))))))

(deftest recovery-is-for-the-interrupted-item-only
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [root (setup!)
            _ (tracked-files!)
            id (interrupt! root "commit" partial-work!)
            workers (atom [])
            refused #(let [r (command root "resume" id "--recover-worktree" "T2")]
                       (is (= 1 (:exit r)))
                       (is (str/includes? (:err r) "No worker was interrupted on T2") r))]
        ;; Changes that appear between the items are nobody's interrupted work.
        (with-redefs [cmd/session-end (let [end cmd/session-end]
                                        (fn [ctx] (write! "late.txt" "mine") (end ctx)))
                      worker/run (fn [{:keys [item]} _]
                                   (swap! workers conj item)
                                   (apply git "add" partial-paths)
                                   (git "commit" "-qm" "finished")
                                   (ready))]
          (let [r (command root "resume" id "--recover-worktree" "T1")]
            (is (= 1 (:exit r)))
            (is (str/includes? (:err r) "working tree has changes"))))
        (is (= [["T1"] 1] [@workers (finished-count (latest root))]))
        (with-redefs [worker/run (fn [& _] (is false "no worker may start"))]
          (refused)
          (refused))
        (is (= "mine" (content "late.txt")))
        (fs/delete (fs/path config/*cwd* "late.txt"))
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (swap! workers conj item)
                                   (ready))]
          (is (zero? (:exit (command root "resume" id)))))
        (is (= ["T1" "T2"] @workers))))))

(deftest worker-liveness-gate
  (when (fs/which "git")
    (testing "live worker refuses resume, --retry-item, --recover-worktree, and --skip-item with exit 1 printing PID"
      (tu/with-isolated-config
        (let [root (setup!)
              ckpt-path #(fs/path (config/state-dir) "runs" (str % ".edn"))
              ;; Spawn a real sleeping child process in an empty dir (avoiding repo bb.edn).
              sleeper (p/process {:dir (tu/temp-dir) :out :discard :err :discard :shutdown p/destroy-tree}
                                 "bb" "-e" "(Thread/sleep 30000)")
              _ (is (p/alive? sleeper))
              live-pid (.pid ^Process (:proc sleeper))
              live-start (u/process-start live-pid)]
          (try
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [id (:id (latest root))
                  p (ckpt-path id)
                  saved (config/read-edn-file p)]
              ;; Simulate runner killed while worker process is still alive.
              (spit (str p) (pr-str (-> saved
                                        (assoc :status :running :pid 999999999)
                                        (assoc-in [:items "T1" :execution :stage] :worker-started)
                                        (assoc-in [:items "T1" :execution :worker-exited?] false)
                                        (assoc-in [:items "T1" :execution :worker-proc]
                                                  {:pid live-pid :start live-start
                                                   :host (u/hostname) :pid-ns (u/pid-namespace)}))))
              (with-redefs [worker/check-available! (constantly true)
                            worker/run (fn [& _] (is false "must not start worker while old worker is alive"))]
                (let [preview (resume-draft root id)
                      row (first (:items preview))]
                  (is (= ["live-worker"] (:blockers row)))
                  (is (= "blocked" (:action row)))
                  (is (empty? (:recovery-flags row)))
                  (is (nil? (:command preview))))
                (doseq [args [["resume" id "--agent" "claude"] ["resume" id]
                              ["resume" id "--retry-item" "T1"]
                              ["resume" id "--recover-worktree" "T1"]
                              ["resume" id "--skip-item" "T1"]]]
                  (let [r (apply command root args)]
                    (is (= u/exit-error (:exit r)) (pr-str [args r]))
                    (is (str/includes? (:err r) (str live-pid)) (pr-str [args r]))
                    (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                        "locks must remain held while worker is alive")))))
            ;; Stop the surviving worker; now resume sees it is dead and finishes cleanly!
            (p/destroy-tree sleeper)
            @sleeper
            (with-redefs [worker/run (fn [_ _] (ready))]
              (let [r (command root "resume" (:id (latest root)))]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))))
            (finally
              (when (p/alive? sleeper) (p/destroy-tree sleeper)))))))

    (testing "uncertain liveness (nil :worker-proc, different :host, or different :pid-ns) refuses with exit 4 until --retry-item ID"
      (doseq [[label worker-proc]
              [[:missing-proc nil]
               [:different-host {:pid 12345 :start "2026-01-01T00:00:00Z"
                                 :host "other-host.example.com" :pid-ns (u/pid-namespace)}]
               [:different-pid-ns {:pid 12345 :start "2026-01-01T00:00:00Z"
                                   :host (u/hostname) :pid-ns "pid:[9999999999]"}]]]
        (tu/with-isolated-config
          (let [root (setup!)
                ckpt-path #(fs/path (config/state-dir) "runs" (str % ".edn"))]
            (with-redefs [worker/run (fn [_ _] "BLOCKED tests failed")]
              (is (= 1 (:exit (start root "codex" "--grant" "commit")))))
            (let [id (:id (latest root))
                  p (ckpt-path id)
                  saved (config/read-edn-file p)]
              (spit (str p) (pr-str (-> saved
                                        (assoc :status :running :pid 999999999)
                                        (assoc-in [:items "T1" :execution :stage] :worker-started)
                                        (assoc-in [:items "T1" :execution :worker-exited?] false)
                                        (assoc-in [:items "T1" :execution :worker-proc] worker-proc))))
              (with-redefs [worker/run (fn [& _] (is false "no worker before --retry-item"))]
                (doseq [args [["resume" id]
                              ["resume" id "--recover-worktree" "T1"]
                              ["resume" id "--skip-item" "T1"]]]
                  (let [r (apply command root args)]
                    (is (= u/exit-manual (:exit r)) (pr-str [label args r]))
                    (is (str/includes? (:err r) "--retry-item T1") (pr-str [label args r]))
                    (is (seq (json/parse-string (:out (run-cli "lock" "list" "--root" root "--json")) true))
                        "locks must not be released on uncertain liveness"))))
              (with-redefs [worker/run (fn [_ _] (ready))]
                (let [r (command root "resume" id "--retry-item" "T1")]
                  (is (zero? (:exit r)) (pr-str [label r]))
                  (is (= "done" (:status (latest root))) label))))))))))

(deftest post-worker-ticket-create-writes-log-verification
  (when (fs/which "git")
    (testing "confirmed and partial ticket-create entries advance work-digest and complete cleanly"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create]}}})
              _ (add! root "first" "--resources" "repo")
              ws (config/load-workspace root {} nil)]
          (with-redefs [worker/run (fn [{:keys [by item]} _]
                                     (let [it (files/get-item! ws item)]
                                       ;; First confirmed create + second partial create (links failed after create).
                                       (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-10"
                                                                 :gate :ticket-create :basis :grant
                                                                 :change {:op :create :title "secret title 1"}})
                                       (cmd/add-related! ws item ["PROJ-10"] {:claim it})
                                       (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-11"
                                                                 :gate :ticket-create :basis :grant
                                                                 :change {:op :create :title "secret title 2" :partial true}})
                                       (cmd/add-related! ws item ["PROJ-11"] {:claim (files/get-item! ws item)}))
                                     (ready))]
            (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,ticket-create")]
              (is (zero? (:exit r)) r)
              (let [done-it (files/get-item! ws "T1")]
                (is (= :done (:state done-it)))
                (is (= "PROJ-10, PROJ-11" (item/field (:doc done-it) "Related")))))))))

    (testing "unconfirmed create, unconfirmed-links, missing link, unrelated edit, or corrupted writes.log fails with exit 4"
      (doseq [[label grants worker-action expected]
              [[:unconfirmed "commit,ticket-create"
                (fn [ws by item]
                  (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref nil
                                            :gate :ticket-create :basis :grant
                                            :change {:op :create :unconfirmed true}}))
                "unconfirmed ticket create"]
               [:unconfirmed-links "commit,ticket-create"
                (fn [ws by item]
                  (let [it (files/get-item! ws item)]
                    (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-20"
                                              :gate :ticket-create :basis :grant
                                              :change {:op :create :unconfirmed-links [{:kind "relates" :ref "PROJ-1"}]}})
                    (cmd/add-related! ws item ["PROJ-20"] {:claim it})))
                "unconfirmed ticket create"]
               [:missing-related-link "commit,ticket-create"
                (fn [ws by item]
                  (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-21"
                                            :gate :ticket-create :basis :grant
                                            :change {:op :create :title "t"}}))
                "missing from Related:"]
               [:unrelated-edit-with-create "commit,ticket-create"
                (fn [ws by item]
                  (let [it (files/get-item! ws item)]
                    (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-22"
                                              :gate :ticket-create :basis :grant
                                              :change {:op :create :title "t"}})
                    (cmd/add-related! ws item ["PROJ-22"] {:claim it})
                    (spit (:path it) (str (slurp (:path it)) "\nSneaky body edit\n"))))
                "beyond confirmed ticket-create links"]
               [:edit-without-grant "commit"
                (fn [ws _by item]
                  (let [it (files/get-item! ws item)]
                    (spit (:path it) (str (slurp (:path it)) "\nUnauthorized edit\n"))))
                "without ticket-create grant"]
               [:malformed-writes-log "commit,ticket-create"
                (fn [ws _by _item]
                  (spit (str (writes/audit-path ws)) "{not-json\n"))
                "malformed JSON"]
               [:truncated-writes-log "commit,ticket-create"
                (fn [ws _by _item]
                  (spit (str (writes/audit-path ws)) ""))
                "truncated below saved offset"]]]
        (tu/with-isolated-config
          (git-init!)
          (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                           :gates {:grantable [:commit :ticket-create]}}})
                _ (add! root "first" "--resources" "repo")
                ws (config/load-workspace root {} nil)]
            ;; Seed writes.log for truncation test so pre-worker offset > 0.
            (when (= :truncated-writes-log label)
              (writes/append-audit! ws {:time (u/utc-str) :by "earlier" :item "T0" :gate :ticket-note
                                        :change {:op :note}}))
            (with-redefs [worker/run (fn [{:keys [by item]} _]
                                       (worker-action ws by item)
                                       (ready))]
              (let [r (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" grants)]
                (is (= u/exit-manual (:exit r)) (pr-str [label r]))
                (is (str/includes? (:err r) expected) (pr-str [label r]))
                (is (= :in-progress (:state (files/get-item! ws "T1"))) label)))))))))

(deftest side-effect-retry-gating-class-2-and-class-3
  (when (fs/which "git")
    (testing "audited remote-write grant (ticket-create) with flushed writes.log: plain resume refuses with metadata only, --retry-item passes metadata to prompt"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create :ticket-note]}}})
              _ (add! root "first" "--resources" "repo")
              ws (config/load-workspace root {} nil)
              prompts (atom [])]
          (with-redefs [worker/run (fn [{:keys [by item]} _]
                                     (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-77"
                                                               :gate :ticket-create :basis :grant
                                                               :approval "SECRET_APPROVAL_TOKEN"
                                                               :change {:op :create :title "SECRET_TICKET_TITLE"}})
                                     (writes/append-audit! ws {:time (u/utc-str) :by by :item item :ref "PROJ-78"
                                                               :gate :ticket-note :basis :grant
                                                               :change {:op :note :first-line "SECRET_NOTE_BODY"
                                                                        :unconfirmed true}})
                                     "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,ticket-create,ticket-note")))))
          (let [id (:id (latest root))]
            ;; Plain resume refuses (exit 4) with structured metadata only, NEVER leaking secrets!
            (with-redefs [worker/run (fn [& _] (is false "must not auto-retry audited remote-write grant"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "- gate=ticket-create op=create ref=PROJ-77 status=confirmed"))
                (is (str/includes? (:err r) "- gate=ticket-note op=note ref=PROJ-78 status=unconfirmed"))
                (is (str/includes? (:err r) "--retry-item T1"))
                (is (not (str/includes? (:err r) "SECRET_")))))
            ;; --retry-item T1 succeeds and passes ONLY structured metadata into replacement worker prompt.
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (= 1 (count @prompts)))
                (let [p (first @prompts)]
                  (is (str/includes? p "- gate=ticket-create op=create ref=PROJ-77 status=confirmed"))
                  (is (str/includes? p "- gate=ticket-note op=note ref=PROJ-78 status=unconfirmed"))
                  (is (str/includes? p "Reconcile live state on the server"))
                  (is (not (str/includes? p "SECRET_"))))))))))

    (testing "audited remote-write grant with 0 flushed writes.log entries AND dirty worktree requires BOTH --retry-item and --recover-worktree"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:grantable [:commit :ticket-create]}}})
              _ (add! root "first" "--resources" "repo")
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _]
                                     (write! "dirty.txt" "partial")
                                     "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,ticket-create")))))
          (let [id (:id (latest root))]
            (with-redefs [worker/run (fn [& _] (is false "no worker until both flags given"))]
              ;; Plain resume -> exit 4, warns 0 entries + crashed before flushing + both flags.
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "no audit entry was recorded in writes.log"))
                (is (str/includes? (:err r) "ticket-create"))
                (is (str/includes? (:err r) "before flushing writes.log"))
                (is (str/includes? (:err r) "--retry-item T1 --recover-worktree T1")))
              ;; Only --recover-worktree -> still exit 4 (needs --retry-item).
              (let [r (command root "resume" id "--recover-worktree" "T1")]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "--retry-item T1")))
              ;; Only --retry-item -> exit 1 (still needs --recover-worktree).
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (= u/exit-error (:exit r)) r)
                (is (str/includes? (:err r) "--recover-worktree T1"))))
            ;; Both --retry-item and --recover-worktree -> runs replacement worker with BOTH prompts!
            (with-redefs [worker/run (fn [_ prompt]
                                       (swap! prompts conj prompt)
                                       (git "add" "dirty.txt")
                                       (git "commit" "-qm" "finish dirty work")
                                       (ready))]
              (let [r (command root "resume" id "--retry-item" "T1" "--recover-worktree" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (let [p (first @prompts)]
                  (is (str/includes? p "No audit entries were recorded in writes.log"))
                  (is (str/includes? p "?? \"dirty.txt\"")))))))))

    (testing "external grant (deploy and custom workspace gate): plain resume refuses (exit 4), --retry-item warns replacement worker"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}
                                         :gates {:approval [:commit :deploy {:id :custom-sync :desc "sync"}]
                                                 :grantable [:commit :deploy :custom-sync]}}})
              _ (add! root "first" "--resources" "repo")
              prompts (atom [])]
          (with-redefs [worker/run (fn [_ _] "BLOCKED service unavailable")]
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1"
                                     "--grant" "commit,deploy,custom-sync")))))
          (let [id (:id (latest root))]
            (with-redefs [worker/run (fn [& _] (is false "must not auto-retry external grant"))]
              (let [r (command root "resume" id)]
                (is (= u/exit-manual (:exit r)) r)
                (is (str/includes? (:err r) "custom-sync, deploy"))
                (is (str/includes? (:err r) "--retry-item T1"))))
            (with-redefs [worker/run (fn [_ prompt] (swap! prompts conj prompt) (ready))]
              (let [r (command root "resume" id "--retry-item" "T1")]
                (is (zero? (:exit r)) r)
                (is (= "done" (:status (latest root))))
                (is (str/includes? (first @prompts) "external grants (custom-sync, deploy)"))
                (is (str/includes? (first @prompts) "Verify current external state before repeating"))))))))

    (testing "external-grant failure before :worker-started auto-retries cleanly"
      (tu/with-isolated-config
        (git-init!)
        (let [root (tu/make-ws {:config {:resources {:static ["repo"]}}})
              _ (add! root "first" "--resources" "repo")
              calls (atom 0)]
          (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
            ;; Inject dirty file BEFORE first worker starts so it fails in work! before :worker-started.
            (write! "pre.txt" "x")
            (is (= 1 (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,deploy"))))
            ;; Fail after start? No, start failed before checkpointing; test failure during acquire/pre-worker!
            (fs/delete (fs/path config/*cwd* "pre.txt")))
          ;; Run with failing remote before :worker-started.
          (let [remote (bare-origin!)]
            (git "commit" "--allow-empty" "-qm" "ahead")
            (git "push" "-q" "origin" "feature")
            (with-redefs [worker/run (fn [_ _] (swap! calls inc) (ready))]
              (is (zero? (:exit (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit,deploy")))))
            ;; Verify pure derivation: :stage :acquired with :deploy auto-retries as :runnable!
            (let [d (policy/derive-item-status
                     {:run-id "r1"
                      :item-facts {:id "T1" :mode :shared-branch :repo "/tmp/r" :branch "feature"
                                   :grants #{:commit :deploy}
                                   :execution {:stage :acquired :by "codex-1" :ready nil}
                                   :publication {:stage :pending}
                                   :completion {:stage :pending}}
                      :items {"T1" {:id "T1" :completion {:stage :pending}}}
                      :shared-branches {"/tmp/r" {:repo "/tmp/r" :branch "feature" :order ["T1"] :head "aaa"}}
                      :live-item {:id "T1" :state :in-progress :claimed-by "codex-1"}
                      :live-items {"T1" {:id "T1" :state :in-progress :claimed-by "codex-1"}}
                      :unmet-waits []
                      :git-state {:branch "feature" :head "aaa" :dirty? false :descends-cursor? true}
                      :resume-opts {:recover-worktree #{} :retry-item #{} :skip-item #{}}})]
              (is (= :runnable (:status d)))
              (is (false? (:side-effect-retry? d))))
            (is (some? remote))))))))

(deftest verify-post-worker-exit4-not-bypassed-and-class2-unconfirmed-and-sticky-offset
  (when (fs/which "git")
    (testing "unauthorized item edit on Class-1 item persists :verify-failed so plain resume refuses (exit 4) until --retry-item"
      (tu/with-isolated-config
        (let [root (setup!)
              calls (atom 0)]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (swap! calls inc)
                                     (when (= 1 @calls)
                                       ;; Tamper with item Prompt without ticket-create grant.
                                       (let [p (fs/path root "in-progress" (str item ".md"))]
                                         (spit (str p) (str (slurp (str p)) "\nTampered line.\n"))))
                                     (spit (str (fs/path repo (str "c" @calls ".txt"))) "x\n")
                                     (git-in repo "add" (str "c" @calls ".txt"))
                                     (git-in repo "commit" "-qm" (str "Commit " @calls))
                                     (ready-in repo))]
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")
                  run1 (newest root)]
              (is (= 4 (:exit r1)) r1)
              (is (= 1 @calls))
              ;; Plain resume MUST fail exit 4 without launching a second worker!
              (let [r2 (command root "resume" (:id run1))]
                (is (= 4 (:exit r2)) r2)
                (is (= 1 @calls) "plain resume must not silently bypass exit-4 verify failure"))
              ;; Explicit --retry-item T1 retries and completes!
              (let [r3 (command root "resume" (:id run1) "--retry-item" "T1")]
                (is (zero? (:exit r3)) r3)
                (is (= 2 @calls))
                (is (= "done" (:status (newest root))))))))))

    (testing "verify-post-worker-item! rejects unconfirmed non-ticket-create writes (e.g. ticket-note) and repeated Class-2 crashes preserve earlier audit entries"
      (tu/with-isolated-config
        (let [root (setup!)
              _ (let [cfile (str (fs/path root "config.edn"))]
                  (spit cfile (pr-str (assoc (config/read-edn-file cfile)
                                             :gates {:grantable [:commit :ticket-note]}))))
              ws (config/load-workspace root {} nil)
              attempt (atom 0)
              prompts (atom [])]
          (with-redefs [worker/run (fn [{:keys [by item repo]} p]
                                     (swap! prompts conj p)
                                     (let [n (swap! attempt inc)]
                                       (cond
                                         (= 1 n)
                                         (do
                                           (writes/append-audit! ws {:by by :item item :gate "ticket-note"
                                                                     :ref "PROJ-123"
                                                                     :change {:op "note" :unconfirmed true}})
                                           (spit (str (fs/path repo "n1.txt")) "x\n")
                                           (git-in repo "add" "n1.txt")
                                           (git-in repo "commit" "-qm" "Note attempt")
                                           (ready-in repo))

                                         (= 2 n)
                                         ;; Second attempt crashes before writing anything new to writes.log.
                                         (u/fail! u/exit-error "simulated crash on retry")

                                         :else
                                         (ready-in repo))))]
            ;; Attempt 1: unconfirmed ticket-note -> exit 4!
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1"
                              "--grant" "commit,ticket-note")
                  run1 (newest root)]
              (is (= 4 (:exit r1)) r1)
              (is (str/includes? (:err r1) "unconfirmed remote write") r1)
              ;; Attempt 2 via --retry-item crashes without writing to writes.log.
              (let [r2 (command root "resume" (:id run1) "--retry-item" "T1")]
                (is (= 1 (:exit r2)) r2))
              ;; Next plain resume MUST still report Attempt 1's PROJ-123 audit entry (via sticky :first-writes-log-offset)!
              (let [r3 (command root "resume" (:id run1))]
                (is (= 4 (:exit r3)) r3)
                (is (str/includes? (:err r3) "PROJ-123") r3)
                (is (not (str/includes? (:err r3) "no audit entry was recorded")) r3)))))))))

(deftest shared-branch-pause-skip-blocked-and-completing-state3-regressions
  (testing "classify-completing rejects :done State 3 when claimed-by or work-digest changed"
    (let [facts {:id "T1"
                 :execution {:stage :verified :by "codex-1"
                             :ready {:sha "aaa111" :summary "ok" :work-digest "d1"}}
                 :completion {:stage :completing :target-state :done}}]
      (is (= :state-3-cleanup
             (policy/classify-completing facts {:state :done :claimed-by "codex-1" :result "ok" :phase nil} "d1")))
      (is (= :manual-reconciliation
             (policy/classify-completing facts {:state :done :claimed-by "other" :result "ok" :phase nil} "d1")))
      (is (= :manual-reconciliation
             (policy/classify-completing facts {:state :done :claimed-by "codex-1" :result "ok" :phase nil} "d2")))))

  (testing "shared-branch-paused? checks only the cursor head and does not stall healthy T1 when trailing T2 is claimed elsewhere"
    (when (fs/which "git")
      (tu/with-isolated-config
        (let [root (setup!)
              seen (atom [])
              calls (atom 0)]
          ;; First run pauses after T1 fails once, then T2 is claimed by another session while T1 is healthy.
          (with-redefs [worker/run (fn [{:keys [item repo]} _]
                                     (let [n (swap! calls inc)]
                                       (if (= 1 n)
                                         (u/fail! u/exit-error "transient T1 failure")
                                         (do
                                           (swap! seen conj item)
                                           (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                           (git-in repo "add" (str item ".txt"))
                                           (git-in repo "commit" "-qm" (str "Work " item))
                                           (ready-in repo)))))]
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1,T2" "--grant" "commit")
                  run1 (newest root)]
              (is (= 1 (:exit r1)) r1)
              ;; T2 is now claimed by another session, while T1 (cursor head) is healthy and runnable!
              (is (zero? (:exit (run-cli "--root" root "--by" "other-1" "claim" "T2"))))
              (let [r2 (command root "resume" (:id run1))
                    run2 (newest root)]
                (is (= 1 (:exit r2)) r2)
                (is (= ["T1"] @seen) "T1 must run before T2's claimed-elsewhere failure pauses the branch")
                (is (= "done" (get-in run2 [:items :T1 :completion :stage]))))))))))

  (testing "--skip-item drops a runner-blocked :shared-branch item instead of exiting 2 waiting"
    (when (fs/which "git")
      (tu/with-isolated-config
        (let [root (setup!)
              _ (let [cfile (str (fs/path root "config.edn"))]
                  (spit cfile (pr-str (assoc (config/read-edn-file cfile)
                                             :done-at :push
                                             :gates {:grantable [:commit]}))))]
          (with-redefs [worker/run (fn [{:keys [repo item]} _]
                                     (spit (str (fs/path repo (str item ".txt"))) "ok\n")
                                     (git-in repo "add" (str item ".txt"))
                                     (git-in repo "commit" "-qm" (str "Work " item))
                                     (ready-in repo))]
            ;; T1 finishes as :blocked under :done-at :push with --grant commit.
            (let [r1 (command root "run" "codex" "--branch" "feature" "--items" "T1" "--grant" "commit")
                  run1 (newest root)]
              (is (= 2 (:exit r1)) r1)
              (is (= "blocked" (get-in run1 [:items :T1 :completion :stage])))
              ;; --skip-item T1 must drop T1 from the run cleanly and finish :done!
              (let [r2 (command root "resume" (:id run1) "--skip-item" "T1")
                    run2 (newest root)]
                (is (zero? (:exit r2)) r2)
                (is (= "done" (:status run2)))
                (is (= "skipped" (get-in run2 [:items :T1 :completion :stage])))))))))))

(deftest preflight-checks-retry-before-saving
  (let [input {:item-facts {:id "T1" :mode :own-branch
                            :execution {:stage :verified :ready {:work-digest "old" :sha "abc" :summary "Ready"}}}
               :live-item {:state :open} :live-work-digest "new"
               :git-state {:error "missing branch"}
               :resume-opts {:retry-item #{"T1"}}}
        summary (policy/recovery-requirements input)]
    (is (:manual? summary))
    (is (not (:retry? summary)))
    (is (= :git-state (:reason (policy/recovery-status input))))
    (is (= :retry-item (:action (policy/recovery-status (dissoc input :git-state)))))))

(deftest recovery-command-keeps-pending-consents
  (let [waiting {:item-facts {:id "T3" :mode :own-branch :grants #{:deploy}
                              :execution {:stage :worker-started :worker-exited? true}}
                 :live-item {:state :open} :unmet-waits [{:id "T4"}]
                 :git-state {:dirty? true}}
        consent {:retry-item #{"T3"} :recover-worktree #{"T3"}}
        input (assoc waiting :resume-opts consent)
        derived {"T1" {:status :waiting :reason :waiting-branch
                       :input {:item-facts {:id "T1"} :resume-opts {:skip-item #{"T1"}}}}
                 "T2" {:status :runnable :action :reconcile-opening
                       :input {:item-facts {:id "T2"} :resume-opts {:retry-item #{"T2"}}}}
                 "T3" (assoc (policy/recovery-status input) :input input)}
        summary (reconcile/recovery-summary {} {:id "run" :workspace "example" :order ["T1" "T2" "T3"]}
                                            derived {})]
    (is (= :uncertain-side-effects (:reason (policy/recovery-status waiting))))
    (is (= :dirty-worktree (:reason (policy/recovery-status
                                     (assoc waiting :resume-opts (dissoc consent :recover-worktree))))))
    (is (= :waiting-on-dep (get-in derived ["T3" :reason])))
    (is (str/ends-with? (:command summary) " --retry-item T2,T3 --recover-worktree T3 --skip-item T1"))))

(deftest missing-branch-blocks-retry-before-dispatch
  (when (fs/which "git")
    (tu/with-isolated-config
      (let [repos (tu/temp-dir)
            repo (fs/path repos "app")
            remote (tu/temp-dir)
            root (tu/make-ws {:config {:resources {:git-repos-under [repos]}
                                       :gates {:grantable [:commit :push]}}})]
        (init-git-repo! repo "main")
        (git-in repo "init" "--bare" "-q" remote)
        (git-in repo "remote" "add" "origin" remote)
        (git-in repo "config" "remote.origin.receivepack" "missing-receive-pack")
        (add! root "first" "--checkout" "app")
        (add! root "independent" "--checkout" "none")
        (with-redefs [worker/run (fn [{:keys [item]} _]
                                   (if (= item "T1")
                                     (do (git-in repo "commit" "--allow-empty" "-qm" "change")
                                         (ready-in repo))
                                     "BLOCKED tests failed"))]
          (let [r (command root "run" "codex" "--branch-per-item" "--base" "main"
                           "--items" "T1,T2" "--grant" "T1=commit,push" "--grant" "T2=none")]
            (is (str/includes? (:err r) "git push failed") r)))
        (let [run (latest root)
              branch (get-in run [:items :T1 :branch])
              calls (atom [])]
          (git-in repo "branch" "-m" branch "renamed")
          (is (zero? (:exit (run-cli "answer" "--root" root "--by" (item-by run "T1") "T1" "--text" "Use v2"))))
          (with-redefs [worker/run (fn [{:keys [item]} _] (swap! calls conj item) "BLOCKED unexpected")]
            (doseq [args [[] ["--retry-item" "T1"]]]
              (let [r (apply command root "resume" (:id run) args)]
                (is (str/includes? (:err r) (str "expected local branch " branch)) r)
                (is (not (str/includes? (:err r) "--retry-item T1")))
                (is (= (:items run) (:items (latest root))))
                (is (empty? @calls))))))))))

(defn- retained-run!
  "Build a waiting checkpoint with private scratch and a session for each synthetic item."
  [root n]
  (let [id (str (random-uuid))
        order (mapv #(add! root (str "change " %)) (range n))
        item (fn [item-id]
               (let [by (str "worker-" item-id)]
                 (session/create! by "codex")
                 (bstore/reset-scratch-dir! id item-id)
                 {:id item-id :mode :shared-branch :grants #{:commit :push :open-mr}
                  :execution {:stage :verified :by by :ready {:work-digest "before-link"}}
                  :publication {:stage :pushed}
                  :completion {:stage :blocked :target-state :blocked}
                  :history [{:by by :outcome :blocked}]}))]
    (bstore/save! {:id id :workspace root :agent "codex" :order order :status :waiting
                   :items (zipmap order (map item order))})))

(deftest reconcile-manually-linked-batch
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          {:keys [id order] :as run} (retained-run! root 12)
          saved #(config/read-edn-file (bstore/path id ".edn"))]
      (doseq [item order]
        (is (zero? (:exit (run-cli "link" item "--root" root "--mr" "owner/repo/pull/12"))))
        (is (zero? (:exit (run-cli "done" item "--root" root "--result" "combined change")))))
      (is (= order (:reconcile-items (latest root)) (:reconcile-items (report root id))))
      (doseq [r [(command root "runs") (command root "report" id)]]
        (is (str/includes? (:out r) (str "agent reconcile " id)))
        (is (str/includes? (:out r) "0/12")))
      (with-open [_ (bstore/acquire-run-lock! id)]
        (is (str/includes? (:err (command root "reconcile" id)) "run already active")))
      (is (= run (saved)))
      (is (= 12 (count (:scratch (report root id)))))
      (with-redefs [worker/run (fn [& _] (is false "launched a worker"))
                    bexec/publish-git! (fn [& _] (is false "published commits"))]
        (let [r (command root "reconcile" id "-q")]
          (is (zero? (:exit r)) r)
          (is (str/includes? (:out r) "done  12/12"))))
      (let [final (saved)
            rep (report root id)]
        (is (= "done" (:status (latest root)) (:status rep)))
        (is (= 12 (finished-count (latest root)) (get-in rep [:summary :outcomes :completed])))
        (is (nil? (:reconcile-items rep)))
        (is (zero? (get-in rep [:summary :outcomes :mr-verified])))
        (is (not (fs/exists? (fs/path (bstore/folder) id))))
        (doseq [item order]
          (is (= :ended (:state (session/read-session (str "worker-" item)))))
          (is (= (dissoc (get-in run [:items item]) :completion)
                 (dissoc (get-in final [:items item]) :completion))))
        (is (zero? (:exit (command root "reconcile" id))))
        (is (= final (saved)))))))

(deftest reconcile-partial-and-interrupted-cleanup
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          {:keys [id] :as run} (retained-run! root 3)
          pending (assoc-in run [:items "T3" :completion] {:stage :pending})
          saved #(config/read-edn-file (bstore/path id ".edn"))
          cleanup bstore/cleanup-scratch-dir!]
      (is (zero? (:exit (run-cli "done" "T1" "--root" root "--result" "finished"))))
      (is (zero? (:exit (run-cli "drop" "T2" "--root" root "--result" "obsolete"))))
      (bstore/save! (assoc-in pending [:items "T1" :execution]
                              {:stage :worker-started :worker-exited? false :by "worker-T1"}))
      (is (str/includes? (:err (command root "reconcile" id)) "running worker"))
      (is (= 3 (count (:scratch (report root id)))))
      (bstore/save! pending)
      (with-redefs [bstore/cleanup-scratch-dir!
                    (fn [run-id item]
                      (cleanup run-id item)
                      (when (= item "T2") (u/fail! u/exit-manual "interrupted")))]
        (is (= u/exit-manual (:exit (command root "reconcile" id)))))
      (is (= ["T2"] (:reconcile-items (latest root))))
      (is (zero? (:exit (command root "reconcile" id))))
      (let [partial (saved)]
        (is (= :waiting (:status partial)))
        (is (= [:done :skipped :pending]
               (mapv #(get-in partial [:items % :completion :stage]) (:order run))))
        (is (= (get-in pending [:items "T3"]) (get-in partial [:items "T3"])))
        (is (= :live (:state (session/read-session "worker-T3"))))
        (is (= [:T3] (keys (:scratch (report root id)))))
        (is (zero? (:exit (command root "reconcile" id))))
        (is (= partial (saved)))))))

(deftest reconcile-interrupted-run-and-final-save
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          {:keys [id] :as run} (retained-run! root 2)
          save bstore/save!]
      (save (assoc run :status :running :pid 1))
      (is (zero? (:exit (run-cli "done" "T1" "--root" root "--result" "finished"))))
      (let [r (command root "reconcile" id "--json")]
        (is (zero? (:exit r)) r)
        (is (= "interrupted" (:status (json/parse-string (:out r) true)))))
      (is (zero? (:exit (run-cli "done" "T2" "--root" root "--result" "finished"))))
      (with-redefs [bstore/save! (fn [r]
                                   (if (= :done (:status r))
                                     (u/fail! u/exit-manual "interrupted")
                                     (save r)))]
        (is (= u/exit-manual (:exit (command root "reconcile" id)))))
      (is (= [] (:reconcile-items (latest root))))
      (is (zero? (:exit (command root "reconcile" id))))
      (is (= "done" (:status (latest root)))))))
