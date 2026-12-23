# backup.janet -- this home kept whole: a backup made now, the backups kept,
# one brought back as a profile beside it; and the profile routes.
#
# SPDX-License-Identifier: MIT
#
# Upstream `store/backup.lisp` and the profile routes of
# `gateway/control.lisp`.  A backup is the whole archive
# `profiles/export-home` writes -- all this home holds but what is made or
# minted again, the keys and secrets with it, and the store as it reads now --
# kept in this home's backups/, 0700, each archive 0600 beside a small JSON
# note saying what it holds and what it leaves out.  Bringing one back is `profiles/import-archive`: a profile of its
# own beside this home, never this home overwritten.  A job is read as it
# goes; one runs at a time, and an archive is sent from its file, never
# read into the image.
#
#   /api/gateway/backups          GET the backups and the job; POST make one;
#                                 DELETE ?name= take one out
#   /api/gateway/backups/file     GET ?name=: the archive
#   /api/gateway/backups/restore  POST {name, profile}
#   /api/gateway/profiles         GET the roster; POST {name, clone, from,
#                                 description, soul}; DELETE ?name=
#   /api/gateway/profiles/use     POST {name}
#   /api/gateway/profiles/soul    GET ?name=; POST {name, content}
#   /api/gateway/profiles/export  GET ?name=: the archive

(import ./util)
(import ./json)
(import ./paths)
(import ./gateway)
(import ./profiles)
(import ./organism)
(import ./store)

# Kept as the module loads, put on the gateway by `install!` (api.janet's
# calls it): this module rides the image packed with api.janet's.
(def- routes "[path f] for each route, in the order declared." @[])
(defn- route [path f] (array/push routes [path f]) path)
(def- refuse gateway/refuse)

(defn backups-dir "Where this home keeps its backups." [] (paths/home "backups"))

(defn- name-char? [c]
  (or (and (>= c 48) (<= c 57)) (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))
      (index-of c [46 45 95])))

(defn- note-path [name]
  (util/path-join (backups-dir) (string (string/slice name 0 (- (length name) 7)) ".json")))


(defn backup-file
  "The archive NAME under backups/, or a refusal: a name no backup is made
  under, or one that is not there."
  [name]
  (unless (and (string? name) (string/has-suffix? ".tar.gz" name) (not (string/has-prefix? "." name))
               (all name-char? name))
    (refuse 400 "invalid_request" (string (string/format "%j" (string (or name ""))) " names no backup")))
  (def path (util/path-join (backups-dir) name))
  (unless (util/file? path) (refuse 404 "unknown_backup" (string "no backup named " name)))
  path)

(defn make-backup
  "This home as one archive under backups/, with a note beside it. STEP is
  called with what it is doing. => the archive's name."
  [&opt step]
  (def d (os/date (os/time) true))
  (def profile-label (string/join (map |(if (name-char? $) (string/from-bytes $) "-") (paths/profile-name)) ""))
  (def name (string/format "nodecode-%s-%04d-%02d-%02d-%02d%02d%02d.tar.gz" profile-label
                           (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes) (d :seconds)))
  (def archive (util/path-join (backups-dir) name))
  (when (util/exists? archive) (refuse 409 "backup_exists" (string "a backup named " name " was made this second")))
  (util/mkdirp (backups-dir))
  ((util/archive 'sweep) (backups-dir))
  (util/owner-only! (backups-dir) 8r700)
  (def store-file (if-let [st (organism/state :store)] (st :path) (paths/store-path)))
  (def [_ holds left] (profiles/export-home (paths/home) archive :whole true :store store-file :step step))
  (def note @{"created_at" (util/iso-time) "profile" (paths/profile-name)
              "version" organism/version "holds" holds "left_out" left})
  (when-let [st (and (index-of "history.jsonl" holds) (organism/state :store))]
    (put note "sessions" (length (store/sessions st))))
  (util/write-atomic (note-path name) (json/encode note))
  (util/owner-only! (note-path name) 8r600)
  name)

(defn backups
  "Every backup kept, newest first: what its note says, with name and bytes."
  []
  (def rows (seq [f :in (util/list-dir (backups-dir))
                  :when (and (string/has-suffix? ".tar.gz" f) (not (string/has-prefix? "." f)))
                  :let [p (util/path-join (backups-dir) f)]]
              [(or (os/stat p :modified) 0) f p]))
  (seq [[_ name p] :in (sort rows (fn [a b] (> (a 0) (b 0))))]
    (def note (try (json/decode (slurp (note-path name))) ([_] nil)))
    (merge (if (dictionary? note) note {}) {"name" name "bytes" (os/stat p :size)})))

(defn delete-backup
  "Remove the backup NAME and its note."
  [name]
  (os/rm (backup-file name))
  (try (os/rm (note-path name)) ([_] nil)))

# ------------------------------------------------------------------ the job

(var job
  "The backup or restore this process runs, or ran last: {:verb :state :step
  :name :profile :text :error :started :ended}. Each change is a fresh table
  laid over the last."
  nil)

(defn- note-job [& pairs] (set job (merge job (table ;pairs))))

(defn start-job
  "Run WORK, a function of the step function that answers what it did, as
  the job VERB; PAIRS say what it is over. Refused while one runs."
  [verb work & pairs]
  (when (and job (= :running (job :state)))
    (refuse 409 "job_running" (string "a " (job :verb) " is running; one at a time")))
  (set job (merge (table ;pairs) {:verb verb :state :running :step "starting" :started (os/time)}))
  # What a shell that quits leaves running is finished before the organism
  # it started ends (main.janet's auto-exit).
  (put organism/state :job-running true)
  (ev/spawn
    (defer (put organism/state :job-running nil)
     (try (let [text (work (fn [step] (note-job :step step)))]
           (note-job :state :done :text text :ended (os/time)))
      ([e] (note-job :state :failed :error (string (if (table? e) (or (get-in e [:refusal :body "error" "message"]) e) e))
                     :ended (os/time)))))))

(defn backups-json
  "The backups kept and the job, as the routes answer them."
  []
  (def out @{"folder" (backups-dir) "backups" (backups)})
  (when job
    (def j @{"verb" (string (job :verb)) "state" (string (job :state)) "step" (job :step)
             "seconds" (- (or (job :ended) (os/time)) (job :started))})
    (each k [:name :profile :text :error] (when (job k) (put j (string k) (job k))))
    (put out "job" j))
  out)

(defn- query [req k] (get-in req [:query k]))

(route "/api/gateway/backups"
       (fn [req]
         (case (req :method)
           "POST" (start-job :backup (fn [step]
                                       (def name (make-backup step))
                                       (string name " · " (util/size-text (os/stat (backup-file name) :size)))))
           "DELETE" (delete-backup (query req "name")))
         (backups-json)))

(route "/api/gateway/backups/file"
       (fn [req]
         (def name (query req "name"))
         (gateway/file-response 200 (backup-file name)
                                @{"content-type" "application/gzip"
                                  "content-disposition" (string "attachment; filename=\"" name "\"")})))

(route "/api/gateway/backups/restore"
       (fn [req]
         (unless (= "POST" (req :method)) (refuse 405 "method_not_allowed" "restore is a POST"))
         (def body (gateway/request-json req))
         (def name (body "name"))
         (def profile (body "profile"))
         (unless (and (string? name) (string? profile) (not (util/blank? name)) (not (util/blank? profile)))
           (refuse 400 "invalid_request" "name and profile must be non-empty strings"))
         (def path (backup-file name))
         (when (try (profiles/find-profile profile) ([e] (refuse 400 "invalid_profile" (string e))))
           (refuse 409 "profile_exists" (string "a profile named " profile " already exists")))
         (start-job :restore (fn [step]
                               (step "unpacking")
                               (profiles/import-archive path :name profile)
                               (string "`nodecode -p " profile "' opens it"))
                    :name name :profile profile)
         (backups-json)))

# ------------------------------------------------------------- the profiles

(defn- refused
  "Run F; a profile's refusal answers 400 refused."
  [f]
  (try (f)
    ([e fib] (if (and (table? e) (e :refusal)) (propagate e fib) (refuse 400 "refused" (string e))))))

(def- clones {"settings" :settings "all" :all "blank" :blank})

(route "/api/gateway/profiles"
       (fn [req]
         (refused
           (fn []
             (profiles/profiles-json
               (case (req :method)
                 "POST"
                 (let [body (gateway/request-json req)
                       name (body "name")
                       word (or (body "clone") "settings")
                       clone (or (clones word) (refuse 400 "invalid_request" (string "clone is settings, all or blank, not " (string/format "%j" word))))
                       from (body "from")
                       soul (body "soul")]
                   (unless (and (string? name) (not (util/blank? name)))
                     (refuse 400 "invalid_request" "name must be a non-empty string"))
                   (def home (profiles/create-profile name :clone clone :from from :description (body "description")))
                   (string (profiles/created-text name home clone from)
                           (if (and (string? soul) (not (util/blank? soul)))
                             (string "; " (profiles/save-soul name soul)) "")))
                 "DELETE"
                 (let [name (query req "name")]
                   (when (util/blank? name) (refuse 400 "invalid_request" "name=NAME says which profile"))
                   (profiles/delete-profile name)
                   (string "deleted " name ": its whole home is gone"))))))))

(route "/api/gateway/profiles/use"
       (fn [req]
         (unless (= "POST" (req :method)) (refuse 405 "method_not_allowed" "use is a POST"))
         (refused
           (fn []
             (def name ((gateway/request-json req) "name"))
             (unless (and (string? name) (not (util/blank? name)))
               (refuse 400 "invalid_request" "name must be a non-empty string"))
             (profiles/use-profile name)
             (profiles/profiles-json (string name " boots by default from the next launch on; this gateway stays on "
                                             (paths/profile-name)))))))

(route "/api/gateway/profiles/soul"
       (fn [req]
         (refused
           (fn []
             (def post (= "POST" (req :method)))
             (def body (when post (gateway/request-json req)))
             (def name (if post (body "name") (query req "name")))
             (unless (and (string? name) (not (util/blank? name)))
               (refuse 400 "invalid_request" "name must be a non-empty string"))
             (def text (when post
                         (def content (body "content"))
                         (unless (string? content) (refuse 400 "invalid_request" "content must be a string"))
                         (profiles/save-soul name content)))
             (def path (profiles/soul-path name))
             (def present (util/file? path))
             (def out @{"name" name "file" path "present" present "content" (if present (string (slurp path)) "")})
             (when text (put out "text" text))
             out))))

(route "/api/gateway/profiles/export"
       (fn [req]
         (refused
           (fn []
             (def name (query req "name"))
             (when (util/blank? name) (refuse 400 "invalid_request" "name=NAME says which profile"))
             (def path (util/path-join (paths/cache-dir) (string "profile-export-" (util/token 5) ".tar.gz")))
             (defer (try (os/rm path) ([_] nil))
               (profiles/export name path)
               (gateway/response 200 (slurp path)
                                 @{"content-type" "application/gzip"
                                   "content-disposition" (string "attachment; filename=\"nodecode-profile-" name ".tar.gz\"")}))))))

(defn install!
  "Put this module's routes on the gateway, and take out what a backup or a
  restore stopped halfway left behind."
  []
  (each dir [(backups-dir) (paths/profiles-dir)]
    # Looked for by name first: the archive module is not unpacked for nothing.
    (when (some |(string/has-suffix? ".making" $) (util/list-dir dir)) ((util/archive 'sweep) dir)))
  (each [path f] routes (gateway/route path f)))
