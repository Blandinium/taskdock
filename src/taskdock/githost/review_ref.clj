(ns taskdock.githost.review-ref
  "Canonical review identity and browser link checks shared by discovery,
  planning, review history and offline reports. Never construct a missing URL."
  (:require [clojure.string :as str])
  (:import [java.net URI]))

(defn authority
  "Normalized browser host and optional non-default port."
  [{:keys [host port]}]
  (str host (when port (str ":" port))))

(defn instance
  "Distinguish installations under different web roots on the same host."
  [{:keys [kind path-prefix]}]
  (str (name kind) path-prefix))

(defn review-key
  "Match one account and target across aliases, pages, runs and retries."
  [info reviewer-id repo number]
  [(authority info) (instance info) (str reviewer-id)
   (str/lower-case repo) (str number)])

(defn format-ref
  "Unambiguous request spelling accepted by both --mr and MR commands."
  [kind repo number]
  (str repo (case kind :github "/pull/" :gitlab "!") number))

(defn browser-ref
  "Read a direct MR or PR link relative to the configured browser root.
  Compare the raw path so encoded separators or traversal cannot change
  the target when a browser follows the link."
  [{:keys [kind path-prefix] :as info} url]
  (when-let [uri (when (string? url)
                   (try (URI. url) (catch java.net.URISyntaxException _ nil)))]
    (let [scheme (.getScheme uri)
          path (.getRawPath uri)
          prefix (str path-prefix "/")
          p (.getPort uri)
          port (when-not (or (= -1 p) (= p (if (= "https" scheme) 443 80))) (str p))]
      (when (and (#{"http" "https"} scheme) (.getHost uri)
                 (= (authority info) (authority {:host (str/lower-case (.getHost uri)) :port port}))
                 (nil? (.getRawUserInfo uri)) (nil? (.getRawQuery uri)) (nil? (.getRawFragment uri))
                 (str/starts-with? path prefix)
                 (re-matches #"/[\w./-]+" path)
                 (not-any? #{"." ".."} (str/split path #"/")))
        (let [pattern (case kind
                        :gitlab #"([\w.-]+(?:/[\w.-]+)+)/-/merge_requests/([1-9]\d*)/?"
                        :github #"([\w.-]+/[\w.-]+)/pull/([1-9]\d*)/?")]
          (when-let [[_ repo number] (re-matches pattern (subs path (count prefix)))]
            (format-ref kind repo number)))))))

(defn safe-url
  "Only retain a host-supplied link to the exact pinned request."
  [info ref url]
  (when (and ref (= (str/lower-case ref) (some-> (browser-ref info url) str/lower-case)))
    url))
