(ns taskdock.test-runner
  "Run the namespaces selected by bb test in its isolated process."
  (:require [clojure.test :as t]))

(def test-namespaces
  '[taskdock.ids-test
    taskdock.item-test
    taskdock.deps-test
    taskdock.config-test
    taskdock.store.files-test
    taskdock.lock-test
    taskdock.cli-test
    taskdock.version-test
    taskdock.quota-test
    taskdock.preflight-test
    taskdock.worker-test
    taskdock.hooks-test
    taskdock.batch-test
    taskdock.batch-skills-test
    taskdock.batch-report-test
    taskdock.batch-recovery-test
    taskdock.batch-scheduler-test
    taskdock.batch-branch-mr-test
    taskdock.findings-test
    taskdock.follow-ups-test
    taskdock.batch-ticket-note-test
    taskdock.phase2-test
    taskdock.adapters-test
    taskdock.adf-test
    taskdock.ticket-write-test
    taskdock.draft-hash-test
    taskdock.jira-fields-test
    taskdock.redmine-write-test
    taskdock.ticket-read-test
    taskdock.views-test
    taskdock.import-reviews-test
    taskdock.review-groups-test
    taskdock.mr-test
    taskdock.github-drafts-test
    taskdock.gitlab-drafts-test
    taskdock.smoke-test
    taskdock.concurrency-test])

(defn -main
  "Run all tests, or the namespaces named in args (e.g. `bb test taskdock.ids-test`)."
  [& args]
  (let [nss (if (seq args) (map symbol args) test-namespaces)]
    (apply require nss)
    (let [{:keys [fail error]} (apply t/run-tests nss)]
      (when (pos? (+ fail error))
        (throw (ex-info (str fail " failed, " error " errors") {:babashka/exit 1}))))))
