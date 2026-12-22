# channel-kit/operator.janet -- the started hosts, pairing, and the word to
# the operator.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (operator.lisp, the pairing part).
# A stranger who writes to the bot directly is offered a pairing code; the
# operator lets them in with /channels pair CODE. Upstream keeps the paired
# list in a session's state; here it is a small JSON file per channel,
# <home>/channels/<id>.json, read back at every start.

(def hosts "Channel id -> its started host." @{})

(defn note-thread-spoken
  "Something the room can read reached the thread THREAD-ID: a line
  somebody typed or reacted with, a post on its board. Whatever lane the
  kit opened that thread for holds something now, and a silent answer never
  takes it away (lane-empty-thread): the alternative deletes what the room
  already read. Keyed on the thread, not a lane: a line typed in a thread
  opens a lane of its own, never the lane that owns the thread."
  [thread-id]
  (when thread-id
    (each host (values hosts)
      (each lane (values (or (host :lanes) {}))
        (def origin (lane :origin))
        (when (and (dictionary? origin) (not (origin :spoken)) (origin :thread-id)
                   (= (string thread-id) (string (origin :thread-id))))
          (put origin :spoken true)))))
  nil)

(def pairing-alphabet "ABCDEFGHJKLMNPQRSTUVWXYZ23456789")
(def pairing-code-ms "How long a pairing code stands." 3600000)
(def pairing-ask-ms "How often one person is offered a code." 600000)
(def pairing-pending-cap "Codes one channel lets stand at once." 3)

(def pairing-codes "Code -> {:host :user :name :target :at :id}." @{})
(def pairing-asked "\"host user\" -> when that person was last offered a code." @{})

(var home-teller
  "(fn [host text]): a post in HOST's home channel when one is set
  (home.janet's say-home)."
  nil)

(defn tell-operator
  "TEXT to the operator: a notice on every attached shell, and, given HOST,
  a post in its home channel when one is set."
  [text &named level key host]
  (organism/notice text :level (or level :info) :key key)
  (when (and host home-teller) (home-teller host text)))

(defn pairing-code
  "Eight characters of the pairing alphabet from the system's entropy."
  []
  (string/join (map |(string/slice pairing-alphabet (mod $ 32) (inc (mod $ 32))) (sys/random-bytes 8))))

(defn standing-codes
  "HOST-ID's codes still standing, as [code entry]; the expired ones go."
  [host-id]
  (def now (util/now-ms))
  (def out @[])
  (eachp [code entry] (table/clone pairing-codes)
    (cond (> (- now (entry :at)) pairing-code-ms) (put pairing-codes code nil)
          (= host-id (entry :host)) (array/push out [code entry])))
  out)

(defn pairing-candidate?
  "Whether CANDIDATE, rejected for REASON, is a person writing to HOST
  directly whom a pairing code could let in."
  [host candidate reason]
  (truthy? (and (host :pairing)
                (= reason (inbound-reason (host :policy) :user-not-allowed))
                (= "direct_message" (source-field candidate "chat_kind"))
                (not (candidate-bot? candidate))
                (source-field candidate "user_id"))))

(defn paired-file [host-id] (paths/home "channels" (string host-id ".json")))

(defn paired
  "The people the operator paired on HOST-ID: [{id name at}]."
  [host-id]
  (def record (try (json/decode (slurp (paired-file host-id))) ([_] nil)))
  (def people (and (dictionary? record) (record "paired")))
  (if (indexed? people) (filter dictionary? people) @[]))

(defn note-paired [host-id people]
  (put paired-users host-id (seq [p :in people :when (string? (p "id"))] (p "id"))))

(defn save-paired [host-id people]
  (util/mkdirp (paths/home "channels"))
  (util/write-atomic (paired-file host-id) (json/encode @{"paired" people}))
  (note-paired host-id people))

(defn offer-pairing
  "Answer CANDIDATE, a direct message from someone not let in, with a code,
  and tell the operator who asked -- at most once in ten minutes a person."
  [host candidate]
  (def user (source-field candidate "user_id"))
  (def name (or (source-field candidate "user_name") "someone"))
  (def id (host :id))
  (def key (string id " " user))
  (def now (util/now-ms))
  (def asked (pairing-asked key))
  (unless (and asked (< (- now asked) pairing-ask-ms))
    (put pairing-asked key now)
    (def target (channel-target candidate))
    (if (>= (length (standing-codes id)) pairing-pending-cap)
      ((host :post) target "The bot's operator has too many requests waiting; try again later." :what "pairing refusal")
      (let [code (pairing-code)]
        (put pairing-codes code @{:host id :user user :name name :target target :at now :id (util/random-id "ask-" 8)})
        ((host :post) target (string "I don't know you yet. Your pairing code is " code ": give it to the bot's operator, who can let you in with it. It lasts an hour.")
                      :what "pairing code")
        (tell-operator (string id ": " name " (" user ") wrote to the bot and asks to be let in; /channels pair <their code> does it")
                       :host host)))))

(defn- code-key "CODE as pairing-codes keys it." [code] (string/ascii-upper (string/replace-all " " "" (or code ""))))

(defn pair-refusal
  "Why CODE lets nobody in, or nil: none standing by it, or its channel
  not running."
  [code]
  (def entry (pairing-codes (code-key code)))
  (cond
    (or (nil? entry) (> (- (util/now-ms) (entry :at)) pairing-code-ms))
    "no such pairing code standing; the person can write to the bot again for a new one"
    (nil? (hosts (entry :host))) (string "the " (entry :host) " channel is not running")))

(defn pair
  "Let in the person CODE was given to: what happened, as a line."
  [code]
  (or (pair-refusal code)
      (let [key (code-key code)
            entry (pairing-codes key)
            host (hosts (entry :host))
            user (entry :user)
            id (host :id)]
        (put pairing-codes key nil)
        (save-paired id [;(filter |(not= user ($ "id")) (paired id))
                         @{"id" user "name" (entry :name) "at" (util/iso-time)}])
        ((host :enqueue) nil (fn [] ((host :post) (entry :target) "You're in: the operator let you in. Ask away." :what "pairing welcome")))
        (string id ": " (entry :name) " (" user ") is let in"))))

(defn- paired-on "The hosts USER is paired on." [user]
  (seq [id :in (sort (keys hosts)) :when (find |(= user ($ "id")) (paired id))] id))

(defn unpair-refusal "Why USER cannot be unpaired, or nil." [user]
  (when (empty? (paired-on user)) (string "nobody paired has the id " user)))

(defn unpair
  "Take back the pairing of USER on every host: a line."
  [user]
  (or (unpair-refusal user)
      (let [ids (paired-on user)]
        (each id ids (save-paired id (filter |(not= user ($ "id")) (paired id))))
        (string (string/join ids ", ") ": " user " is no longer let in"))))

(defn pairing-report
  "Who is paired on every host, and how many codes stand."
  []
  (def lines
    (seq [id :in (sort (keys hosts))
          :let [people (paired id) standing (length (standing-codes id))]
          :when (or (not (empty? people)) (pos? standing))]
      (string id ": paired "
              (if (empty? people) "nobody" (string/join (map |(string ($ "name") " (" ($ "id") ")") people) ", "))
              (if (pos? standing) (string "; " standing " code" (if (= 1 standing) "" "s") " waiting") ""))))
  (if (empty? lines) "nobody is paired and no code is waiting" (string/join lines "\n")))

(defn pairing-json
  "Pairing per started host, as the operator's page reads it."
  []
  (def now (util/now-ms))
  (seq [id :in (sort (keys hosts)) :let [host (hosts id)]]
    @{"id" id "on" (truthy? (host :pairing))
      "asks" (seq [[code e] :in (sort-by |(($ 1) :at) (standing-codes id))]
               @{"id" (e :id) "user" (e :user) "name" (e :name)
                 "age_seconds" (div (- now (e :at)) 1000)
                 "seconds_left" (div (- pairing-code-ms (- now (e :at))) 1000)})
      "paired" (paired id)}))
