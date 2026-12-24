(ns taskdock.config-test
  (:require [babashka.fs :as fs]
            [clojure.test :refer [deftest is]]
            [taskdock.config :as config]
            [taskdock.test-util :as tu]))

(deftest config-checks
  (is (empty? (:errors (config/check {}))))
  (is (= ["unknown config key :colour (ignored)"] (:warnings (config/check {:colour "red"}))))
  (is (= ["config key :items is gone (every workspace is file-backed): delete the line"]
         (:warnings (config/check {:items :files}))))
  (is (re-find #"id-prefix" (first (:errors (config/check {:id-prefix "T1"})))))
  (is (re-find #"resources :static" (first (:errors (config/check {:resources {:static "x"}})))))
  (is (re-find #"clashes with a built-in" (first (:errors (config/check {:fields [{:name "Waits on"}]})))))
  (is (re-find #"fairness" (first (:errors (config/check {:fairness :random}))))))

(deftest gitlab-project-namespace
  (let [errors #(:errors (config/check {:git-host {:adapter :gitlab :project-namespace %}}))]
    (is (empty? (errors "group/subgroup")))
    (doseq [invalid ["" "group/" "group//sub" ["group"]]]
      (is (re-find #"project-namespace" (first (errors invalid)))))))

(deftest redmine-ticket-defaults
  (let [errors #(:errors (config/check {:tickets {:adapter :redmine :create {:fields %}}}))]
    (is (empty? (errors {"proj" {"Release channel" "stable"
                                 :trackers {"Bug" {"12" ["linux" "macos"]}}}})))
    (doseq [invalid [[:not-a-map]
                     {:proj {"Field" "value"}}
                     {"proj" {"Field" 1}}
                     {"proj" {"Field" ["valid" 2]}}
                     {"proj" {"Field" []}}
                     {"proj" {:trackers "Bug"}}
                     {"proj" {:trackers {"Bug" {"Field" :invalid}}}}]]
      (is (some #(re-find #"tickets :create :fields.*Redmine only" %) (errors invalid))
          (pr-str invalid)))))

(deftest find-workspace-rules
  (tu/with-isolated-config
    (let [a (tu/make-ws) b (tu/make-ws {:prefix "OPS"})
          ucfg {:workspaces {"a" a "b" b} :default-workspace "b"}]
      (is (= "--root" (:rule (config/find-workspace {:root a :workspace "b"} ucfg))))
      (is (= [b "--workspace"] ((juxt :root :rule) (config/find-workspace {:workspace "b"} ucfg))))
      (is (= "user config :default-workspace" (:rule (config/find-workspace {} ucfg))))
      (is (thrown? clojure.lang.ExceptionInfo (config/find-workspace {:workspace "nope"} ucfg))))))

(deftest resources
  (tu/with-isolated-config
    (let [repos (tu/temp-dir)
          _ (fs/create-dirs (fs/path repos "Server" ".git"))
          _ (fs/create-dirs (fs/path repos "notes"))
          root (tu/make-ws {:config {:resources {:static ["Staging-1"] :git-repos-under [repos] :pattern "^shared-.*$"}}})
          ws (config/load-workspace root)]
      (spit (str (fs/path (:locks-dir ws) "resources.edn")) (pr-str {:static ["device-a"]}))
      (is (= ["staging-1" "server" "device-a" "shared-x"]
             (config/check-resources! ws ["staging-1" "SERVER" "Device-A" "shared-x"])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown resource: notes"
                            (config/check-resources! ws ["notes"]))))))
