(ns taskdock.githost.github
  "GitHub pull requests, read only: the state of one PR, PR refs in text, my open PRs.

  Refs: `owner/repo/pull/123` or a full PR URL. `owner/repo#123` may be an issue or a PR (they
  share numbers); the views ask the issues API, and a ref that turns out to be a PR is looked up
  here (see taskdock.lookups)."
  (:require [clojure.string :as str]
            [taskdock.githost.core :as core]
            [taskdock.http :as http]
            [taskdock.tickets.github :as tg]))

(defn parse-ref
  "A PR ref -> {:repo \"owner/repo\" :num 123}, or {:error why}."
  [ref]
  (let [ref (str/trim (str ref))]
    (or (when-let [[_ r n] (re-matches #"(?:https?://[^/]+/)?([\w.-]+/[\w.-]+)/pull/(\d+)/?" ref)]
          {:repo r :num (parse-long n)})
        (when-let [[_ r n] (re-matches #"([\w.-]+/[\w.-]+)#(\d+)" ref)]
          {:repo r :num (parse-long n)})
        {:error (str "not a GitHub pull request ref: " ref)})))

(defn ref-key
  "The canonical form of a PR ref, `owner/repo#123`, so the URL and the short forms match."
  [ref]
  (let [{:keys [repo num]} (parse-ref ref)]
    (when repo (str repo "#" num))))

(defn ->mr
  "One GitHub pull request (from the pulls API) as the map `:mr-info`
  returns (see taskdock.githost.core)."
  [pr]
  {:ref (str (get-in pr [:base :repo :full_name]) "#" (:number pr))
   :state (cond (:merged_at pr) :merged (= "closed" (:state pr)) :closed :else :opened)
   :merged-at (:merged_at pr)
   :title (:title pr)
   :url (:html_url pr)
   :draft (boolean (:draft pr))
   :updated (:updated_at pr)})

(defn adapter
  "The GitHub git-host adapter for cfg (`:git-host` of the workspace config)."
  [cfg]
  (let [c (delay (tg/client cfg))]
    {:kind :github
     :refs (fn [text] (core/refs cfg text))
     :ref-key ref-key
     :mr-info (fn [ref]
                (let [{:keys [repo num error]} (parse-ref ref)]
                  (if error
                    {:ref ref :error error}
                    (try
                      (->mr (http/json! @c {:path (str "/repos/" repo "/pulls/" num)}))
                      (catch Exception e
                        (if (http/not-found? e) {:ref ref :missing true} (throw e)))))))
     ;; Search results are issue-shaped: no merged_at and no base repo, so the ref is rebuilt
     ;; from repository_url. Open PRs are never merged, so :opened is right.
     :my-open-mrs (fn []
                    (mapv (fn [it] (let [t (tg/->ticket it)]
                                     {:ref (:id t) :state :opened :title (:title it) :url (:html_url it)
                                      :draft (boolean (:draft it)) :updated (:updated_at it)}))
                          (tg/search-issues @c "is:pr is:open author:@me")))}))
