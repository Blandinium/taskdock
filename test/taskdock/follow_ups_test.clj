(ns taskdock.follow-ups-test
  "Local worker proposals, recovery, selection and offline reports."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [taskdock.batch.follow-ups :as follow-ups]
            [taskdock.batch.store :as store]
            [taskdock.batch-test-util :refer [command latest report]]
            [taskdock.config :as config]
            [taskdock.item :as item]
            [taskdock.store.files :as files]
            [taskdock.test-util :as tu :refer [add! run-cli]]
            [taskdock.util :as u]
            [taskdock.worker :as worker]))

(def ^:private ready
  {:title "Keep empty exports readable" :ready true
   :prompt "In the example app, keep the CSV header for an empty export.\nUse the existing test fixture."
   :reason "Older clients require a header." :location "src/export.clj"
   :evidence "Line 42 returns an empty string when rows are empty."
   :reproduction "Run export with an empty list." :acceptance "An empty list yields the header and a newline."})

(def ^:private decision
  (-> ready (dissoc :ready)
      (assoc :title "Document export limits" :question "Which clients must we support?")))

(defn- write-proposals! [scratch ps]
  (spit (fs/file scratch "follow-ups.json") (json/generate-string {:proposals ps})))

(defn- start [root ids]
  (command root "run" "codex" "--no-repo" "--grant" "none" "--items" ids))

(defn- allow! [root allow?]
  (let [p (fs/file root "config.edn")]
    (spit p (pr-str (assoc-in (config/read-edn-file p) [:agent :follow-ups :allow-unattended] allow?)))))

(deftest proposals-and-selection
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:fields [{:name "Team" :default "docs"}]
                                     :agent {:follow-ups {:fields {"Batch" "test"}}}}})
          ws (config/load-workspace root)
          _ (add! root "Export review" "--related" "group/app!12" "--field" "Batch=test")
          draft #(command root "run" "draft" "codex" "--no-repo" "--grant" "none" %1 %2 "--json" "-q")
          calls (atom [])]
      (with-redefs [worker/run (fn [{:keys [scratch item]} prompt]
                                 (is (str/includes? prompt "follow-ups.json"))
                                 (is (str/includes? prompt "unrelated old bugs"))
                                 (swap! calls conj item)
                                 (write-proposals! scratch [ready decision])
                                 "READY [tests=passed] verified")]
        (let [r (command root "run" "codex" "--where" "Batch=test" "--no-repo" "--grant" "none")]
          (is (zero? (:exit r)) r)))
      (is (= ["T1"] @calls))
      (let [id (:id (latest root))
            data (report root id)
            rows (get-in data [:items :T1 :follow-ups])
            a (files/get-item! ws "T2")
            b (files/get-item! ws "T3")]
        (is (= ["T1"] (:order data)))
        (is (= ["T2" "T3"] (mapv :id rows)))
        (is (= [true false] (mapv :ready rows)))
        (is (= (:question decision) (:question (second rows)) (:needs b)))
        (is (nil? (:needs a)))
        (is (= (:acceptance ready) (:done-when a)))
        (is (= {"Team" "docs" "Batch" "test"} (into {} (:extra a))))
        (doseq [it [a b]]
          (is (= :open (:state it)))
          (is (= "T1, group/app!12" (:related it)))
          (is (nil? (:granted it)))
          (is (empty? (:resources it)))
          (is (nil? (:checkout it)))
          (doseq [k [:prompt :reason :location :evidence :reproduction]]
            (is (str/includes? (item/prompt (:doc it)) (get ready k)))))
        (doseq [flags [[] ["--full"]]]
          (let [out (:out (apply command root "report" id flags))]
            (is (str/includes? out "T2  Keep empty exports readable  ready"))
            (is (str/includes? out (:question decision)))))
        (is (not (str/includes? (pr-str data) (:evidence ready))))
        (is (not (fs/exists? (store/scratch-dir id "T1")))))
      (testing "Explicit selection refuses, filters skip and a decision needs both answer and clearance"
        (add! root "Ordinary item" "--field" "Batch=test")
        (is (= ["T4"] (:order (json/parse-string (:out (draft "--where" "Batch=test")) true))))
        (is (= 1 (:exit (draft "--items" "T2"))))
        (is (= 1 (:exit (start root "T2"))))
        (allow! root true)
        (is (= ["T2" "T4"] (:order (json/parse-string (:out (draft "--where" "Batch=test")) true))))
        (is (= 1 (:exit (start root "T3"))))
        (is (zero? (:exit (run-cli "edit" "--root" root "T3" "--needs" ""))))
        (is (= 1 (:exit (draft "--items" "T3"))))
        (is (zero? (:exit (run-cli "answer" "--root" root "--by" "alice" "T3" "--text" "All clients."))))
        (is (zero? (:exit (draft "--items" "T3"))))
        (with-redefs [worker/run (constantly "BLOCKED service unavailable")]
          (is (= 1 (:exit (start root "T2")))))
        (allow! root false)
        (with-redefs [worker/run (fn [& _] (is false "resumed a disabled follow-up"))]
          (is (pos? (:exit (command root "resume" (:id (latest root)))))))))))

(deftest opted-in-proposals-wait-for-another-run
  (tu/with-isolated-config
    (let [root (tu/make-ws {:config {:agent {:follow-ups {:allow-unattended true
                                                          :fields {"Batch" "test"}}}}})
          calls (atom [])
          run #(command root "run" "codex" "--no-repo" "--grant" "none" "--where" "Batch=test")]
      (add! root "First" "--field" "Batch=test")
      (with-redefs [worker/run (fn [{:keys [scratch item]} _]
                                 (swap! calls conj item)
                                 (when (= "T1" item) (write-proposals! scratch [ready decision]))
                                 "READY checked")]
        (is (zero? (:exit (run))))
        (is (= ["T1"] @calls))
        (is (zero? (:exit (run))))
        (is (= ["T1" "T2"] @calls))))))

(deftest blocked-retry-and-repeat-review
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          ws (config/load-workspace root)
          calls (atom 0)]
      (doseq [title ["First review" "Repeat review"]] (add! root title "--related" "group/app!12"))
      (with-redefs [worker/run (fn [{:keys [scratch]} _]
                                 (let [n (swap! calls inc)]
                                   (write-proposals! scratch [(cond-> decision
                                                                (> n 1) (assoc :title "Document  EXPORT limits"
                                                                               :evidence "Updated evidence."))])
                                   (if (= n 1) "BLOCKED missing dependency" "READY checked")))]
        (is (= 1 (:exit (start root "T1"))))
        (let [id (:id (latest root))
              rows #(get-in (report root id) [:items :T1 :follow-ups])]
          (is (= ["T3"] (mapv :id (rows))))
          (is (= (:question decision) (:needs (files/get-item! ws "T3"))))
          (is (zero? (:exit (command root "resume" id "--retry-item" "T1"))))
          (is (= ["T3"] (mapv :id (rows)))))
        (is (zero? (:exit (run-cli "drop" "--root" root "T3" "--result" "Already documented"))))
        (is (zero? (:exit (start root "T2"))))
        (is (empty? (get-in (report root (:id (latest root))) [:items :T2 :follow-ups])))
        (is (= 3 @calls))
        (is (= 3 (count (files/load-all ws))))))))

(deftest recover-only-after-worker-exit
  (tu/with-isolated-config
    (let [ws (config/load-workspace (tu/make-ws))
          source (add! (:root ws) "Review")
          id (str (random-uuid))
          refs (follow-ups/source-mrs ws (files/get-item! ws source)
                                      {:reviews [{:existing-mr {:ref "group/app#12"}}
                                                 {:existing-mr {:ref "group/api#34"}}]})
          proc {:pid (u/pid) :host (u/hostname) :pid-ns (u/pid-namespace)}
          execution {:stage :worker-started :worker-exited? false}
          run (atom {:id id :items {source {:pending-follow-ups refs :execution execution}}})
          recover! #(follow-ups/recover! ws run (Object.))]
      (write-proposals! (store/reset-scratch-dir! id source) [ready])
      (recover!)
      (is (nil? (files/find-item ws "T2")) "unknown liveness")
      (swap! run assoc-in [:items source :execution :worker-proc] proc)
      (recover!)
      (is (nil? (files/find-item ws "T2")) "live worker")
      (with-redefs [u/pid-alive? (constantly false)] (recover!))
      (is (= "T1, group/app/pull/12, group/api/pull/34" (:related (files/get-item! ws "T2"))))
      (is (not (contains? (get-in @run [:items source]) :pending-follow-ups))))))

(deftest interrupted-creation
  (doseq [published? [false true]]
    (tu/with-isolated-config
      (let [root (tu/make-ws)
            _ (add! root "Source")
            ws (config/load-workspace root)
            create files/create-item!]
        (with-redefs [worker/run (fn [{:keys [scratch]} _]
                                   (write-proposals! scratch [ready]) "READY checked")
                      files/create-item! (fn [& args]
                                           (when published? (apply create args))
                                           (throw (ex-info "simulated interruption" {})))]
          (is (pos? (:exit (start root "T1")))))
        (let [id (:id (latest root))]
          (is (= published? (some? (files/find-item ws "T2"))))
          (with-redefs [worker/run (constantly "READY checked")]
            (let [r (command root "resume" id)]
              (is (zero? (:exit r)) r)))
          (is (= ["T2"] (mapv :id (get-in (report root id) [:items :T1 :follow-ups]))))
          (is (= 2 (count (files/load-all ws)))))))))

(deftest concurrent-duplicates
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          ws (config/load-workspace root)
          barrier (java.util.concurrent.CountDownLatch. 2)]
      (doseq [title ["First" "Second"]] (add! root title))
      (with-redefs [worker/run (fn [{:keys [scratch]} _]
                                 (write-proposals! scratch [ready ready])
                                 (.countDown barrier)
                                 (is (.await barrier 10 java.util.concurrent.TimeUnit/SECONDS))
                                 "READY checked")]
        (let [r (command root "run" "codex" "--items" "T1,T2" "--parallel" "2" "--no-repo" "--grant" "none")]
          (is (zero? (:exit r)) r)))
      (is (= 3 (count (files/load-all ws))))
      (let [data (report root (:id (latest root)))]
        (is (= ["T3"] (mapv :id (mapcat :follow-ups (vals (:items data))))))))))

(deftest untrusted-proposals
  (tu/with-isolated-config
    (let [root (tu/make-ws)
          ws (config/load-workspace root)
          id (str (random-uuid))
          run (atom {:id id :items {"T1" {}}})
          reject! (fn [write!]
                    (let [scratch (store/reset-scratch-dir! id "T1")
                          n (get-in @run [:items "T1" :rejected-follow-ups] 0)]
                      (write! scratch)
                      (binding [*err* (java.io.StringWriter.)]
                        (follow-ups/collect! ws run (Object.) "T1"))
                      (is (= (inc n) (get-in @run [:items "T1" :rejected-follow-ups])))))]
      (doseq [raw ["{" "{}" "{\"proposals\":[]}{}" "{\"proposals\":[],\"proposals\":[]}"
                   (str "{\"proposals\":[]}" (apply str (repeat 32768 " ")))]]
        (reject! #(spit (fs/file % "follow-ups.json") raw)))
      (reject! #(write-proposals! % (repeat 6 ready)))
      (doseq [p (concat [(dissoc ready :reason) (assoc ready :ready false)
                         (assoc decision :question "None known") (assoc ready :question "Which?")
                         (assoc ready :fields {:Priority "high"}) (assoc ready :grants ["push"])
                         (assoc ready :checkout "other") (assoc ready :title "X\n- **Granted:** push")
                         (assoc ready :reason "Authorization: Bearer example")
                         (assoc ready :prompt "token=example") (assoc ready :title "ghp_example")
                         (assoc ready :prompt "Look at /home/alice/private")
                         (assoc ready :evidence nil) (assoc ready :acceptance " ")
                         (assoc ready :title (apply str (repeat 161 "x")))]
                        (map #(assoc ready :location %) ["../file" "a/../b" "/etc/config" "C:\\file" "~/.env" ".git/config"]))]
        (reject! #(write-proposals! % [ready p])))
      (reject! #(fs/create-dir (fs/path % "follow-ups.json")))
      (reject! #(fs/write-bytes (fs/path % "follow-ups.json") (byte-array [(byte -1)])))
      (when-not (fs/windows?)
        (write-proposals! root [ready])
        (reject! #(fs/create-link (fs/path % "follow-ups.json") (fs/path root "follow-ups.json")))
        (reject! #(fs/create-sym-link (fs/path % "follow-ups.json") (fs/path root "follow-ups.json")))
        (reject! #(do (fs/delete %) (fs/create-sym-link % root))))
      (is (empty? (files/marker-ids ws)))
      (is (empty? (files/load-all ws)))
      (is (not (str/includes? (pr-str @run) "example")))
      (doseq [opts [{:allow-unattended "true"} {:grants ["push"]} {:fields {"Granted" "push"}}]]
        (is (seq (:errors (config/check {:agent {:follow-ups opts}}))))))))

(deftest bad-file-does-not-block-worker
  (tu/with-isolated-config
    (let [root (tu/make-ws)]
      (add! root "Source")
      (with-redefs [worker/run (fn [{:keys [scratch]} _]
                                 (spit (fs/file scratch "follow-ups.json") "private invalid input")
                                 "READY checked")]
        (is (zero? (:exit (start root "T1")))))
      (let [id (:id (latest root))
            out (:out (command root "report" id))]
        (is (str/includes? out "T1  rejected follow-ups.json  1"))
        (is (= 1 (get-in (report root id) [:items :T1 :rejected-follow-ups])))
        (is (not (str/includes? (slurp (fs/file (store/path id ".edn"))) "private invalid input")))))))
