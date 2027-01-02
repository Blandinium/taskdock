(ns taskdock.fsx
  "File primitives: create-exclusive, atomic rename, atomic rewrite, retries for Windows.

  Everything taskdock does to shared state goes through these. Two agents can race on any file,
  so nothing here checks first and acts second: the file system itself decides who wins
  (CREATE_NEW fails if the file exists; ATOMIC_MOVE fails if the source is gone)."
  (:require [babashka.fs :as fs]
            [clojure.string :as str])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path CopyOption StandardCopyOption OpenOption StandardOpenOption
            FileAlreadyExistsException NoSuchFileException]
           [java.nio.file.attribute BasicFileAttributes]))

(defn expand-home
  "Expand a leading `~` to the home folder."
  [s]
  (let [s (str s)]
    (if (or (= s "~") (str/starts-with? s "~/") (str/starts-with? s "~\\"))
      (str (fs/path (fs/home) (subs s (min 2 (count s)))))
      s)))

(defn resolve-path
  "Resolve s (with `~`) against base when it is relative. Returns an absolute, normalized Path."
  ^Path [base s]
  (let [p (fs/path (expand-home s))]
    (fs/normalize (fs/absolutize (if (fs/absolute? p) p (fs/path base p))))))

;; ------------------------------------------------------------- retries

;; Windows refuses to delete or rename a file another process has open (a virus scanner, an
;; editor, another agent reading it). Those errors pass after a moment, so they are retried.
;; The classes are matched by name because babashka cannot resolve them as classes.
(def ^:private retry-classes
  #{"java.nio.file.AccessDeniedException" "java.nio.file.FileSystemException"})

(defn- retryable?
  "true for the transient Windows errors above. Missing source and existing target are real
  answers (someone else won the race), never retried."
  [e]
  (and (instance? java.io.IOException e)
       (not (instance? NoSuchFileException e))
       (not (instance? FileAlreadyExistsException e))
       (contains? retry-classes (.getName (class e)))))

;; Pause before each retry; the last entry is never slept, so this is 5 tries.
(def ^:private backoff-ms [50 100 200 250 400])

(defn with-retry*
  "Call f; on a transient file-system error try again, 5 tries over about 1 s."
  [f]
  (loop [i 0]
    ;; `recur` cannot sit inside `try`, so the try returns ::retry and the loop decides.
    (let [r (try {:v (f)}
                 (catch java.io.IOException e
                   (if (and (retryable? e) (< i (dec (count backoff-ms))))
                     ::retry
                     (throw e))))]
      (if (= r ::retry)
        (do (Thread/sleep (long (nth backoff-ms i))) (recur (inc i)))
        (:v r)))))

(defmacro with-retry
  "Run body with `with-retry*`."
  [& body]
  `(with-retry* (fn [] ~@body)))

;; ------------------------------------------------------------- primitives

(defn ensure-dir!
  "Create folder p and its parents if missing. Returns p."
  [p]
  (fs/create-dirs p)
  p)

(defn create-exclusive!
  "Create file p with content, failing if it exists (O_EXCL). true when created, false when it
  existed. This is how locks, claims and id markers are taken: exactly one caller gets true."
  [p ^String content]
  (try
    (with-open [o (Files/newOutputStream (fs/path p)
                                         (into-array OpenOption [StandardOpenOption/CREATE_NEW
                                                                 StandardOpenOption/WRITE]))]
      (.write o (.getBytes content "UTF-8")))
    true
    (catch FileAlreadyExistsException _ false)))

(defn- atomic-move* [src dst]
  (Files/move (fs/path src) (fs/path dst)
              (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE])))

(defn temp-name
  "A temp file name next to p. It starts with a dot, so listings skip it (see `temp-file?`),
  and has a random part, so two writers never share one."
  [p]
  (str "." (fs/file-name p) ".tmp-" (subs (str (random-uuid)) 0 8)))

(defn temp-file?
  "true for dot files: temp files from `atomic-write!` and other hidden files."
  [p]
  (str/starts-with? (str (fs/file-name p)) "."))

(defn atomic-write!
  "Write content to p through a temp file in the same folder and an atomic rename.
  Readers see either the old file or the new one, never half of it. The temp file must be in
  the same folder so the rename stays on one file system and is atomic. With :private?
  restrict the file before writing any bytes. Windows inherits the directory ACL."
  [p ^String content & [{:keys [private?]}]]
  (let [p (fs/path p)
        dir (fs/parent p)
        tmp (fs/path dir (temp-name p))]
    (ensure-dir! dir)
    ;; Create outside the cleanup handler so a collision never deletes another writer's file.
    (when private?
      (fs/create-file tmp (if (fs/windows?) {} {:posix-file-permissions "rw-------"})))
    (try
      (spit (str tmp) content :encoding "UTF-8")
      (with-retry (atomic-move* tmp p))
      (catch Throwable t
        ;; Do not leave the temp file behind on failure.
        (try (Files/deleteIfExists tmp) (catch Exception _ nil))
        (throw t)))
    p))

(defn move!
  "Atomic rename src -> dst. Returns :ok, :gone (src vanished: someone else moved it) or
  :target-exists (dst is there; nothing touched)."
  [src dst]
  (ensure-dir! (fs/parent dst))
  ;; ATOMIC_MOVE may replace an existing target on some systems, so check first. The check is
  ;; only a guard against overwriting: the race that matters (two movers, one source) is decided
  ;; by the move itself, where the loser gets NoSuchFileException.
  (if (fs/exists? dst)
    ;; dst being there usually means another session has just renamed src to it, between our
    ;; read and this call: src is then gone, and that is a lost race, not two copies. Only when
    ;; src is still there too are there really two copies of one file. The rename moves both
    ;; names at once, so checking src after dst cannot see neither.
    (if (fs/exists? src) :target-exists :gone)
    (try
      (with-retry (atomic-move* src dst))
      :ok
      (catch NoSuchFileException _ :gone))))

(defn delete!
  "Delete p if it exists. true when this call deleted it."
  [p]
  (with-retry (Files/deleteIfExists (fs/path p))))

(defn read-text
  "File content as a string, or nil if it is gone."
  [p]
  (try (slurp (str p) :encoding "UTF-8")
       (catch java.io.FileNotFoundException _ nil)
       (catch NoSuchFileException _ nil)))

(defn- read-nofollow-attrs
  "Read BasicFileAttributes for path p without following symbolic links, or nil if absent."
  ^BasicFileAttributes [^Path p]
  (try
    (Files/readAttributes p BasicFileAttributes (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
    (catch NoSuchFileException _ nil)))

(defn- check-regular-nofollow!
  "Throw an ex-info marked :fsx/not-regular-file when attrs describes a symlink or non-regular file."
  [^BasicFileAttributes attrs]
  (when (or (.isSymbolicLink attrs) (not (.isRegularFile attrs)))
    (throw (ex-info (if (.isSymbolicLink attrs) "path is a symbolic link" "path is not a regular file")
                    {:fsx/not-regular-file true :fsx/symlink? (.isSymbolicLink attrs)}))))

(defn read-regular-text-nofollow
  "Read UTF-8 text from regular file p without following symbolic links.
  Returns nil when p does not exist (even as a dangling symlink). Throws ex-info with
  `:fsx/not-regular-file true` (and `:fsx/symlink?`) if p is a symbolic link, directory, or
  other non-regular file, or IOException if p is swapped for a symlink while opening.
  With a byte limit, reject oversized or malformed UTF-8 input."
  ([p] (read-regular-text-nofollow p nil))
  ([p limit]
   (let [p (fs/path p)]
     (when-let [attrs (read-nofollow-attrs p)]
       (check-regular-nofollow! attrs)
       (try
         (with-open [in (try
                          (Files/newInputStream p (into-array OpenOption [StandardOpenOption/READ
                                                                          LinkOption/NOFOLLOW_LINKS]))
                          (catch UnsupportedOperationException _
                           ;; Windows NIO does not support NOFOLLOW_LINKS on newInputStream;
                           ;; re-verify link attributes right before opening.
                            (if-let [recheck (read-nofollow-attrs p)]
                              (do (check-regular-nofollow! recheck)
                                  (Files/newInputStream p (into-array OpenOption [StandardOpenOption/READ])))
                              (throw (NoSuchFileException. (str p))))))]
           (if limit
            ;; Check the actual read, even if the file grows after the stat.
             (let [data (.readNBytes in (int (inc limit)))]
               (when (> (alength data) limit)
                 (throw (ex-info "file too large" {})))
               (str (.decode (.newDecoder StandardCharsets/UTF_8) (java.nio.ByteBuffer/wrap data))))
             (String. (.readAllBytes in) StandardCharsets/UTF_8)))
         (catch NoSuchFileException _ nil))))))

(defn list-files
  "Regular files directly in dir (no temp files), sorted by name. Empty if dir is missing.
  With ext, only names ending in it."
  ([dir] (list-files dir nil))
  ([dir ext]
   (if (fs/directory? dir)
     (->> (fs/list-dir dir)
          (filter fs/regular-file?)
          (remove temp-file?)
          (filter #(or (nil? ext) (str/ends-with? (str (fs/file-name %)) ext)))
          (sort-by str)
          vec)
     [])))

(defn list-dirs
  "Folders directly in dir (no dot folders), sorted by name. Empty if dir is missing."
  [dir]
  (if (fs/directory? dir)
    (->> (fs/list-dir dir) (filter fs/directory?) (remove temp-file?) (sort-by str) vec)
    []))

;; ------------------------------------------------------------- file stores
;; A rename is only atomic within one file system, so the item folders and the locks folder
;; must share one. These helpers check that and spot network file systems, where
;; create-exclusive is not always reliable.

(defn file-store [p]
  (Files/getFileStore (fs/path p)))

(defn same-file-store?
  "true when a and b are on the same file system."
  [a b]
  (= (file-store a) (file-store b)))

(defn fs-type
  "The file system type of p, such as ext4, btrfs, nfs4, or nil.
  babashka does not allow FileStore's `.type`, so this reads it from the store's string form,
  which looks like `/home (/dev/sda2) (ext4)` on Linux."
  [p]
  (try (second (re-find #"\(([^()]*)\)\s*$" (str (file-store p))))
       (catch Exception _ nil)))

(def network-fs-types #{"nfs" "nfs4" "cifs" "smb" "smb2" "smb3" "smbfs" "9p" "fuse.sshfs" "sshfs"
                        "afpfs" "webdav" "davfs" "ncpfs"})

(defn network-fs?
  "true when p is on a known network file system."
  [p]
  (contains? network-fs-types (some-> (fs-type p) str/lower-case)))
