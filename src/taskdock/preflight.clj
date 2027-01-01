(ns taskdock.preflight
  "Check unattended CLI support without a workspace. Only --live starts a model turn."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [taskdock.fsx :as fsx]
            [taskdock.util :as u]
            [taskdock.worker :as worker])
  (:import [java.util.concurrent TimeUnit]))

(defn- help-output [dir command]
  ;; Some workers write help to stderr. Keep both streams private.
  (try
    (let [proc (p/process (conj command "--help")
                          {:dir dir :env (worker/build-env {}) :in "" :out :string
                           :err :out :shutdown p/destroy-tree})]
      (if (.waitFor ^Process (:proc proc) 10 TimeUnit/SECONDS)
        (let [{:keys [exit out]} @proc]
          (when (zero? exit) out))
        (p/destroy-tree proc {:force true})))
    (catch Exception _ nil)))

(defn- check-flags! [dir batch]
  ;; Include both repository and repo-free options. Never pass a prompt or
  ;; permission flags to the CLI during the local check.
  (let [args (worker/argv (assoc batch :scratch "scratch" :no-repo? false) "output")
        command (vec (take-while #(not (str/starts-with? % "-")) args))
        help (help-output dir command)
        flags #(re-seq #"(?<![\w-])--?[a-zA-Z][\w-]*" %)
        required (distinct (mapcat flags (concat args (worker/argv batch "output"))))]
    (when-not (string? help)
      (u/fail! u/exit-error "Cannot read CLI help. Check the installation and startup permissions."))
    (let [missing (remove (set (flags help)) required)]
      (when (seq missing)
        (u/fail! u/exit-error (str "CLI help does not list " (str/join ", " missing)
                                   ". Check the CLI version and update before running unattended."))))))

(def ^:private prompt
  (str "Unattended permission test. Stay in this temporary directory. "
       "Read challenge.txt and run exactly 'bb probe.clj' in the shell. "
       "Do nothing else. No edits, Git, network or other commands. "
       "Reply with only the file value and the printed value separated by a space. "
       "If a permission is denied reply DENIED."))

(defn- live-error [e]
  ;; Never relay an exception, provider text or the worker's answer.
  (case (get-in (ex-data e) [::worker/provider-error :category])
    :authentication "Authentication failed. Sign in to the worker CLI and check model access."
    :permission "Permission denied. Check model access and unattended tool permissions."
    :quota-exhausted "Quota exhausted. Check agent quota before retrying."
    :throttled "Provider rate limit reached. Retry later."
    (if (str/includes? (or (::worker/failure (ex-data e)) "") "auto mode")
      "Could not confirm auto mode. Check CLI version, model support and organization permissions."
      "Live probe failed. Check CLI options, sign-in, model access and unattended mode.")))

(defn- probe! [dir batch]
  (let [challenge (str (random-uuid))
        proof (fs/path dir "proof.txt")
        timed-out? (atom false)
        watch (fn [proc]
                (future
                  (when-not (.waitFor ^Process (:proc proc) 120 TimeUnit/SECONDS)
                    (reset! timed-out? true)
                    (p/destroy-tree proc {:force true}))))]
    ;; The shell value only exists after execution. Reading the script or
    ;; echoing the prompt cannot supply it.
    (fsx/create-exclusive! (fs/path dir "challenge.txt") challenge)
    (fsx/create-exclusive! (fs/path dir "probe.clj")
                           "(let [v (str (random-uuid))] (spit \"proof.txt\" v) (println v))")
    (let [answer (try (worker/run (assoc batch :repo (str dir) :on-process watch) prompt)
                      (catch Exception e
                        (when-not @timed-out? (u/fail! u/exit-error (live-error e)))))]
      (cond
        @timed-out? (u/fail! u/exit-error "Live probe timed out. Check for interactive prompts.")
        (= "DENIED" answer) (u/fail! u/exit-error "Worker reported permission denial. Check read and shell rules.")
        :else
        (let [value (when (and (fs/regular-file? proof {:nofollow-links true})
                               (= 36 (fs/size proof)))
                      (fsx/read-text proof))]
          (when-not (and value (parse-uuid value) (= answer (str challenge " " value)))
            (u/fail! u/exit-error "Read or shell unverified. Check bb on PATH and unattended tool permissions.")))))))

(defn preflight
  "Check the selected worker locally and optionally verify a scratch read and shell command."
  [agent {:keys [live q reasoning]}]
  (let [batch {:agent agent :reasoning reasoning :no-repo? true}]
    (when (and live q) (u/fail! u/exit-error "--live cannot be combined with -q"))
    (worker/validate! batch)
    (worker/check-available! agent)
    (let [dir (fs/create-temp-dir {:prefix "taskdock-preflight-"})]
      (try
        (check-flags! dir batch)
        (when live (probe! dir batch))
        (finally (fs/delete-tree dir))))
    (let [status (if live "verified" "unknown")]
      {:data {:agent agent :cli "found" :flags "listed" :model-response status
              :scratch-read status :shell status :workspace "unknown" :checkout "unknown" :git "unknown"}
       :text (str agent "  CLI found  flags listed in help\n"
                  "model response, scratch read and shell (bb)  " status
                  (when-not live " (use --live, may consume quota)")
                  "\nworkspace reads, checkout edits and Git permissions  unknown")})))
