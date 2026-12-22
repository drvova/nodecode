# test-cell-channels.janet -- the channel kit on its own: the admission
# decision table, the mention matchers, chunking, the retry schedule and
# redaction, delivery, declared sections, the status rows, the supervisor,
# the token lease, the gate, the digest card, speaker lines, pairing codes
# and the control routes. Ported from the cells hub's
# rooms/nodecode-channel-kit tests (admission, outbound, delivery, config,
# supervise, lease, digest, room, operator, cell).
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/settings)
(import /test/mock)
(import /nodecode/organism)

(def home (scratch-home "cell-channels"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(mock-config home (provider :url) "anthropic" {"channels" {"matrix" {"homeserver" "x"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(cells/install "channel-kit")
(def kit (get-in cells/state [:cells "channel-kit" :env]))
(defn k [sym] (or (get-in kit [sym :value]) (get-in kit [sym :ref 0]) (error (string "no " sym))))

(defn candidate [&named text kind channel user is-bot thread parent addressed workspace roles]
  (def source @{"platform" "test" "chat_kind" (or kind "channel") "channel_id" (or channel "100")
                "user_id" (or user "42") "is_bot" (truthy? is-bot)})
  (when thread (put source "thread_id" thread) (put source "chat_kind" "thread"))
  (when parent (put source "parent_channel_id" parent))
  (when addressed (put source "addressed" true))
  (when workspace (put source "workspace_id" workspace))
  (when roles (put source "role_ids" roles))
  @{"text" (or text "hello") "source" source})

(defn policy [& args]
  (def t (table ;args))
  ((k 'make-inbound-policy)
    :allowed-scopes (t :allowed-scopes) :allowed-channels (t :allowed-channels)
    :allowed-thread-ids (t :allowed-thread-ids) :allowed-users (t :allowed-users)
    :allowed-roles (t :allowed-roles) :dm-policy (t :dm-policy) :group-policy (t :group-policy)
    :thread-policy (t :thread-policy) :require-mention (truthy? (t :require-mention))
    :ignored-channels (t :ignored-channels) :mention-target (t :mention-target)
    :mention-test (t :mention-test) :allow-bots (t :allow-bots) :self-id (t :self-id)
    :channel-match (t :channel-match)
    :reasons {:thread-not-supported "forum_topics_disabled"}))

(defn inbound [p c] ((k 'decide-inbound) p c))

(deftest "admission: allowlists, * and the empty list"
  (def p (policy :allowed-channels ["100"] :allowed-users ["42"]))
  (check (deep= [:answer nil] (inbound p (candidate))))
  (check (deep= [:reject "channel_not_allowed"] (inbound p (candidate :channel "999"))))
  (check (deep= [:reject "user_not_allowed"] (inbound p (candidate :user "7"))))
  (check (= :answer ((inbound (policy) (candidate :channel "any" :user "any")) 0)) "empty lists restrict nothing")
  (check (= :answer ((inbound (policy :allowed-channels ["*"]) (candidate :channel "whatever")) 0)) "* allows all"))

(deftest "admission: a thread under an allowed parent, by the platform's match"
  (check (= :answer ((inbound (policy :allowed-channels ["parent-1"] :channel-match :discord)
                              (candidate :thread "t9" :channel "t9" :parent "parent-1")) 0)))
  (check (deep= [:reject "channel_not_allowed"]
                (inbound (policy :allowed-channels ["parent-1"] :channel-match :exact)
                         (candidate :thread "t9" :channel "t9" :parent "parent-1")))))

(deftest "admission: bots and the bot itself"
  (def p (policy :self-id "999"))
  (check (deep= [:reject "bot_author"] (inbound p (candidate :is-bot true))) "bots reject by default")
  (check (deep= [:reject "self_author"] (inbound p (candidate :user "999"))))
  (check (= :answer ((inbound (policy :allow-bots :all :self-id "999") (candidate :is-bot true)) 0)))
  (check (deep= [:reject "self_author"] (inbound (policy :allow-bots :all :self-id "999") (candidate :user "999" :is-bot true))))
  (def m (policy :allow-bots :mentions :self-id "999" :mention-target "999" :mention-test (k 'discord-mention?)))
  (check (= :answer ((inbound m (candidate :is-bot true :text "<@999> status?")) 0)))
  (check (deep= [:reject "bot_not_mentioned"] (inbound m (candidate :is-bot true :text "status?")))))

(deftest "admission: roles, pairing, kinds, scopes"
  (def p (policy :allowed-users ["42"] :allowed-roles ["dev"]))
  (check (= :answer ((inbound p (candidate :user "7" :roles ["ops" "dev"])) 0)) "one listed role")
  (check (deep= [:reject "user_not_allowed"] (inbound p (candidate :user "7" :roles ["ops"]))))
  (put (k 'paired-users) "test" @["7"])
  (check (= :answer ((inbound p (candidate :user "7" :kind "direct_message")) 0)) "paired")
  (put (k 'paired-users) "test" nil)
  (check (deep= [:reject "dm_disabled"] (inbound (policy :dm-policy :disabled) (candidate :kind "direct_message"))))
  (check (deep= [:reject "group_disabled"] (inbound (policy :group-policy :disabled) (candidate :kind "group"))))
  (check (deep= [:reject "forum_topics_disabled"] (inbound (policy :thread-policy :disabled) (candidate :thread "t1"))))
  (check (deep= [:reject "thread_not_allowed"] (inbound (policy :allowed-thread-ids ["t1"]) (candidate :thread "t2"))))
  (check (deep= [:reject "scope_not_allowed"] (inbound (policy :allowed-scopes ["T1"]) (candidate :workspace "T9"))))
  (check (deep= [:reject "channel_ignored"] (inbound (policy :ignored-channels ["100"]) (candidate)))))

(deftest "admission: the mention requirement and addressing someone else"
  (def p (policy :require-mention true :mention-target "42" :mention-test (k 'discord-mention?)))
  (check (= :answer ((inbound p (candidate :text "yo <@42> hello")) 0)))
  (check (deep= [:observe "mention_required"] (inbound p (candidate :text "no mention"))) "context, not a prompt")
  (check (= :answer ((inbound p (candidate :kind "direct_message" :text "no mention")) 0)) "a DM always answers")
  (check (= :answer ((inbound p (candidate :text "no mention" :addressed true)) 0)) "a reply to the bot")
  (check (deep= [:reject "mention_required_without_user"]
                (inbound (policy :require-mention true :mention-test (k 'discord-mention?)) (candidate :text "anything"))))
  ((k 'set-other-addressees) "test" ["ada"])
  (check (deep= [:observe "addressed_elsewhere"] (inbound (policy) (candidate :text "Ada, you need to do something"))))
  (check (= :answer ((inbound (policy) (candidate :text "ada needs a look, can you restart it?")) 0)))
  ((k 'set-other-addressees) "test" []))

(deftest "mention matchers, and a mention in code asks nobody"
  (check ((k 'discord-mention?) "hey <@123> hi" "123"))
  (check ((k 'discord-mention?) "hey <@!123> hi" "123"))
  (check (not ((k 'discord-mention?) "hey <@1234> hi" "123")))
  (check (not ((k 'discord-mention?) "see `<@123>` and ``<@!123>``" "123")) "an inline span is code")
  (check (not ((k 'discord-mention?) "```\n| `<@123>` |\n```" "123")) "a fence is code")
  (check ((k 'discord-mention?) "it`s <@123>" "123") "a backtick nothing closes is text")
  (check ((k 'telegram-mention?) "ping @MyBot please" "mybot"))
  (check ((k 'telegram-mention?) "ping @mybot" "@MyBot"))
  (check (not ((k 'telegram-mention?) "no ping" "mybot"))))

(deftest "chunking: counts, lines before words, fences carried"
  (def chunks ((k 'split-text-chunks) "abcdefgh" 3))
  (check (deep= @["abc" "def" "gh"] (map |($ :text) chunks)))
  (check (deep= @[1 2 3] (map |($ :index) chunks)))
  (check (deep= @[3 3 3] (map |($ :total) chunks)))
  (check (deep= @["trimmed"] (map |($ :text) ((k 'split-text-chunks) "  trimmed  " 100))))
  (def text (string (string/repeat "x" 150) "\n" (string/repeat "y" 120)))
  (check (deep= @[151 120] (map |(length ($ :text)) ((k 'split-text-chunks) text 200))) "the last line break wins")
  (def words (string (string/join (seq [_ :range [0 79]] "word") " ") " → <#1549180480505516105>"))
  (def parts (map |($ :text) ((k 'split-text-chunks) words 200)))
  (check (< 1 (length parts)))
  (check (find |(string/find "<#1549180480505516105>" $) parts) "the link is never cut")
  (def code (string/join (seq [n :range [1 61]] (string "line " n " of the loop")) "\n"))
  (def document (string "Here it is:\n\n```lisp\n" code "\n```\n\nThat is all."))
  (def texts (map |($ :text) ((k 'split-text-chunks) document 400)))
  (check (< 2 (length texts)))
  (check (all |(<= (length $) 400) texts))
  (check (all |(even? (length (string/find-all "```" $))) texts) "every chunk's fences pair")
  (check (string/has-prefix? "```lisp\n" (texts 1)) "the next chunk opens the fence again under its language")
  (check (all (fn [n] (= 1 (count |(string/find (string "line " n " of the loop\n") (string $ "\n")) texts))) (range 1 61))
         "no line lost or doubled"))

(deftest "the retry schedule, redaction, and delivery that stops at the first failure"
  (def plan ((k 'rest-plan) "POST" "/x" "x" true 10 @{}))
  (def r ((k 'execute-plan) ((k 'make-recording-executor) :responses [[429] [500] [200 @{"ok" true}]]) plan))
  (check (and (r :ok) (= 3 (r :attempts)) (deep= @[250 500] (r :retry-delays))) "linear backoff, three attempts")
  (def r2 ((k 'execute-plan) ((k 'make-recording-executor) :responses [[429 nil {"retry-after" "2"}] [200]]) plan))
  (check (deep= @[2000] (r2 :retry-delays)) "retry-after wins")
  (def r3 ((k 'execute-plan) ((k 'make-recording-executor) :responses [[429] [200]] :retry-after-fn (fn [&] 1234)) plan))
  (check (deep= @[1234] (r3 :retry-delays)) "a protocol hook outranks both")
  (def r4 ((k 'execute-plan) ((k 'make-recording-executor) :responses [[429]]) ((k 'rest-plan) "POST" "/x" "x" false 10)))
  (check (and (not (r4 :ok)) (= 1 (r4 :attempts)) (= 429 (r4 :status))) "no opt-in, no retry")
  (check (= "token [redacted] leaked [redacted]!" ((k 'redact-text) "token sk-123 leaked sk-123!" ["sk-123"])))
  (check (= "x" ((k 'redact-text) "x" [nil ""])))
  (def ex ((k 'make-recording-executor) :responses [[200] [403 @{"message" "forbidden"}]]))
  (def [delivered outcomes err] ((k 'execute-delivery) (seq [p :in ["/1" "/2" "/3"]] ((k 'rest-plan) "POST" p p false 10)) ex))
  (check (not delivered))
  (check (= 2 (length outcomes)) "the third plan never executes")
  (check (string? err))
  (check (= 2 (length (ex :plans)))))

(deftest "a declared section: what it needs, in the operator's words"
  ((k 'define-section) ["channels" "testchat"]
    {:one-of [["token_env" "token_file"]] :any-of [["allowed_rooms" "allowed_users"]]
     :fields [["token_env" :env] ["token_file" :path] ["allowed_rooms" :list] ["allowed_users" :list]
              ["mode" :choice :options ["a" "b"] :default "a"]]})
  (def decl ((k 'find-section) ["channels" "testchat"]))
  (check (= "channels.testchat: still needed: token · allowed_rooms or allowed_users" ((k 'section-summary) decl nil)))
  (check (= "channels.testchat: still needed: allowed_rooms or allowed_users"
            ((k 'section-summary) decl {"token_env" "X"})))
  (check (= "channels.testchat: complete" ((k 'section-summary) decl {"token_env" "X" "allowed_users" ["1"]})))
  (check (string/find "exactly one of token_env / token_file may be set, 2 are"
                      (string/join ((k 'section-problems) decl {"token_env" "X" "token_file" "/y" "allowed_users" ["1"]}) "\n")))
  (put (k 'sections) "channels.testchat" nil))

(deftest "a section with two secrets names each by its noun, as /status does"
  ((k 'define-section) ["channels" "twokey"]
    {:one-of [["bot_token_env" "bot_token_file"] ["app_token_env" "app_token_file"]]
     :any-of [["allowed_channels" "allowed_users"]]
     :fields [["bot_token_env" :env] ["bot_token_file" :path] ["app_token_env" :env] ["app_token_file" :path]
              ["allowed_channels" :list] ["allowed_users" :list]]})
  (def decl ((k 'find-section) ["channels" "twokey"]))
  (check (= "channels.twokey: still needed: bot token · app token · allowed_channels or allowed_users"
            ((k 'section-summary) decl nil)))
  (check (= (settings/section-needs decl nil) (string/slice ((k 'section-summary) decl nil) (length "channels.twokey: "))))
  (put (k 'sections) "channels.twokey" nil))

(deftest "the status rows, and a configured channel with no adapter"
  ((k 'set-channel-status) "demo" :state :running :connected true :delivered-count 2)
  (check (= "demo: running, connected, 2 delivered" ((k 'channel-status-line) "demo" ((k 'adapter-status) "demo"))))
  (check (string/find "matrix: no adapter — channels.matrix is configured but no channel-matrix cell is installed: nodecode add channel-matrix"
                      (cells/run-command "channels" "" "s")))
  (def answer (cells/api "GET" "/api/channels"))
  (check (find |(and (= "demo" ($ "id")) (= "running" ($ "state")) ($ "connected")) (answer "channels")) "the JSON rows")
  ((k 'clear-channel-status) "demo")
  (check (not (string/find "demo" (cells/run-command "channels" "" "s")))))

(deftest "a started bot asks the organism to keep running"
  (def notices @[])
  (def off (organism/on-live (fn [p &opt _] (when (= "organism.notice" (p "type")) (array/push notices (p "text"))))))
  (put organism/state :fronted true)
  (config/set-in! ["channels" "demo"] {"token_env" "NC_TEST_DEMO_TOKEN"})
  (os/setenv "NC_TEST_DEMO_TOKEN" "demo-token-1")
  (def stop ((k 'start-channel-cell) "demo" (fn [section] (fn [] nil)) (fn [section] "demo")))
  (check (some |(string/find "the Demo bot stops when this home's last shell closes" $) notices)
         "a scratch home is told how to keep it running")
  (stop)
  (off)
  (put organism/state :keep-running-told nil)
  (put organism/state :fronted nil)
  (config/set-in! ["channels" "demo"] nil))

(deftest "the supervisor: laps, a raised lap backs off, stop"
  (def laps @[])
  (def degraded @[])
  (def stop ((k 'start-supervised) "test-lap"
              (fn [stop?] (array/push laps 1)
                (case (length laps) 1 0.01 2 (error "boom") 3 :stop))
              :on-degraded (fn [e] (array/push degraded e))))
  (check (wait-until |(= 3 (length laps)) 5) "three laps, :stop ends them")
  (check (deep= @["boom"] degraded) "the raised lap was told")
  (check (stop))
  (check (deep= [0.25 0.5 1 5] (tuple ;(map (k 'lap-backoff-seconds) [1 2 3 10]))) "a quarter second doubling, capped"))

(deftest "the token lease: one organism per token"
  (def section {"token_env" "NC_TEST_LEASE_TOKEN"})
  (os/setenv "NC_TEST_LEASE_TOKEN" "lease-token-1")
  (def lease ((k 'take-channel-lease) "one" section))
  (check lease "taken")
  (def [ok err] (try [true ((k 'take-channel-lease) "two" section)] ([e] [false ((k 'refusal-text) e)])))
  (check (not ok))
  (check (string/find "channels.two: this bot token is held by profile" err) "the holder is named")
  ((k 'release-channel-lease) lease)
  (def again ((k 'take-channel-lease) "two" section))
  (check again "free once released")
  ((k 'release-channel-lease) again))

(deftest "the gate: concurrent turns, round robin by owner"
  (def book ((k 'make-room-book)))
  (check (deep= [true 0] ((k 'claim-slot) book @{:owner-id "a" :n 1} 2)))
  (check (deep= [true 0] ((k 'claim-slot) book @{:owner-id "a" :n 2} 2)))
  (check (deep= [false 0] ((k 'claim-slot) book @{:owner-id "a" :n 3} 2)) "a third waits")
  (check (deep= [false 1] ((k 'claim-slot) book @{:owner-id "b" :n 4} 2)))
  (def [next _] ((k 'release-slot) book "a"))
  (check (= 4 (next :n)) "the owner running fewest goes next"))

(deftest "the digest card: steps, the headline, the settled card"
  (def d ((k 'make-turn-digest) :started-at-ms 1000 :session-id "s" :turn-id "t"))
  ((k 'digest-note-call-start) d "c1" "read_file" "{\"path\": \"src/main.lisp\"}" 2000)
  (def card ((k 'digest-card) d 3000))
  (check (= :working (card :state)))
  (check (= "Read file src/main.lisp" (card :headline)) "the open call is the headline")
  ((k 'digest-note-call-result) d "c1" 4000 :output "ok")
  (put d :phase :completed)
  (def text ((k 'card-text) ((k 'digest-card) d 5000)))
  (check (string/has-prefix? "Done in " text))
  (check (string/find "✓ Read file src/main.lisp" text) "the step settled"))

(deftest "a retried answer is written on the card from its start, not after the words of the attempt cut off"
  (def d ((k 'make-turn-digest) :started-at-ms 1000 :session-id "s" :turn-id "t"))
  (defn live [delta] ((k 'fold-live) {:stream true} @{:digest d} {"turn_id" "t" "delta" delta}))
  (live {"type" "reasoning" "text" "Let me see"})
  (live {"type" "text" "text" "The answer is for"})
  (live {"type" "stream_reset" "retry" {"attempt" 1}})
  (live {"type" "reasoning" "text" "Let me see."})
  (live {"type" "text" "text" "The answer is forty-two."})
  (check (= "The answer is forty-two." (d :writing)) (string/format "%q" (d :writing)))
  (check (= "Let me see\nLet me see." (d :thinking)) (string/format "%q" (d :thinking))))

(deftest "the digest card keeps the pictures its turn looked at, the newest four"
  (def d ((k 'make-turn-digest) :started-at-ms 1000 :session-id "s" :turn-id "t"))
  (for i 1 7
    ((k 'digest-note-call-start) d (string "c" i) "eval" "{}" (+ 1000 i))
    ((k 'digest-note-call-result) d (string "c" i) (+ 1100 i) :output "[image: ...]"
      :metadata (if (= i 3) @{"calls" @[]}
                  @{"image" @{"source" "look" "path" (string "/tmp/shots/p" i ".png") "media_type" "image/png"}})))
  (def card ((k 'digest-card) d 3000))
  (check (deep= @[["step-4.png" "/tmp/shots/p4.png" "p4.png"] ["step-5.png" "/tmp/shots/p5.png" "p5.png"]
                  ["step-6.png" "/tmp/shots/p6.png" "p6.png"]
                  ]
                (array/slice (card :images) 1)) "oldest first, named by the step that looked")
  (check (= 4 (length (card :images))) "the newest four")
  (check (nil? ((k 'step-image) @{"image" @{"source" "answer" "path" "/x.png" "media_type" "image/png"}} 1))
         "only what LOOK showed")
  (check (nil? ((k 'step-image) @{"image" @{"source" "look" "path" "/x.pdf" "media_type" "application/pdf"}} 1)))
  (check (not (string/find "p6" ((k 'card-text) card))) "a card's words never name its pictures")
  ((k 'digest-status-delivered) d card "M1" @[["step-6.png" "A6"]])
  (check (deep= @[["step-6.png" "A6"]] (d :posted-media)) "the media a message keeps")
  ((k 'digest-status-delivered) d card)
  (check (deep= @[["step-6.png" "A6"]] (d :posted-media)) "a platform that names none leaves it be"))

(deftest "speaker lines and the handle tag"
  (def c (candidate :text "what is\nthis?" :user "42"))
  (put (c "source") "user_name" "ada")
  (put (c "source") "message_id" "11")
  (put (c "source") "sent_at" 1700000000)
  (def line ((k 'speaker-line) c :operator true :ask true))
  (check (string/has-prefix? "ada (operator) [m11 u42 " line) "label, operator mark, handles")
  (check (string/find "]: what is\n  this?" line) "further lines indented under it")
  (put (c "source") "late_minutes" 5)
  (check (string/find "(sent 5 minutes ago, while you were offline) what is" ((k 'speaker-line) c :ask true))))

(deftest "pairing codes and the paired list"
  (def code ((k 'pairing-code)))
  (check (= 8 (length code)))
  (check (all |(index-of $ (string/bytes "ABCDEFGHJKLMNPQRSTUVWXYZ23456789")) code) "no look-alike characters")
  (check (= "no such pairing code standing; the person can write to the bot again for a new one" ((k 'pair) "NOPE1234")))
  (check (= "nobody paired has the id 99" ((k 'unpair) "99"))))

(deftest "the config routes: sections listed, a secret kept by reference"
  ((k 'define-section) ["channels" "testchat"]
    {:one-of [["token_env" "token_file"]] :any-of [["allowed_users"]]
     :fields [["token_env" :env] ["token_file" :path] ["allowed_users" :list]]})
  (def listing (cells/api "GET" "/api/gateway/config"))
  (def s (find |(= "channels.testchat" ($ "key")) (listing "sections")))
  (check s "the section is listed")
  (check (= "token" (get-in s ["secret" "noun"])) "its secret pair")
  (def r (cells/api "POST" "/api/gateway/config" @{"path" ["channels" "testchat"] "secret" "  s3cret  "}))
  (check (string/find "the token is in" (r "said")))
  (def file (config/get-in ["channels" "testchat" "token_file"]))
  (check (= "s3cret\n" (string (slurp file))) "trimmed, in its file")
  (check-mode file 8r600 "mode 0600")
  (check (not (string/find "s3cret" (json/encode (cells/api "GET" "/api/gateway/config")))) "never shown")
  (cells/api "POST" "/api/gateway/config" @{"path" ["channels" "testchat" "allowed_users"] "value" ["1"]})
  (check (= "complete" ((find |(= "channels.testchat" ($ "key")) ((cells/api "GET" "/api/gateway/config") "sections")) "needs")))
  (def [ok err] (try [true (cells/api "POST" "/api/gateway/config" @{"path" ["channels" "nope"] "secret" "x"})] ([e] [false e])))
  (check (and (not ok) (string/find "no section channels.nope is declared" err)))
  (put (k 'sections) "channels.testchat" nil)
  (config/set-in! ["channels" "testchat"] nil))

((provider :close))
(deftest "/sethome with no adapter points at /gateway setup, and a word it does not take is refused"
  (check (= "no channel adapter is running: /gateway setup sets one up" ((k 'sethome-command) "" "s-shell")))
  (def [ok why] (try [true ((k 'sethome-command) "zz" "s-shell")] ([e] [false (string e)])))
  (check (and (not ok) (string/has-prefix? "the home channel is set in a chat room" why)) (string/format "%j" why))
  (def [ok why] (try [true ((k 'sethome-command) "HERE" "s-shell")] ([e] [false (string e)])))
  (check (and (not ok) (string/has-prefix? "the home channel is set in a chat room" why)) (string/format "%j" why)))

(deftest "outside a chat room /voice and /sethome refuse a slip as the room's, not with choices refused here too"
  (each args ["onn" "zz" "on" "replies"]
    (def [ok why] (try [true ((k 'voice-command) args "s-shell")] ([e] [false (string e)])))
    (check (and (not ok) (= "voice messages are set in a chat room (Telegram, Slack, Discord): type /voice there; /gateway sets a channel up" why))
           (string/format "/voice %s: %j" args why)))
  (each args ["x" "here"]
    (def [ok why] (try [true ((k 'sethome-command) args "s-shell")] ([e] [false (string e)])))
    (check (and (not ok) (string/has-prefix? "the home channel is set in a chat room" why))
           (string/format "/sethome %s: %j" args why))))

(deftest "a stopped adapter's section is no longer asked for"
  ((k 'define-section) ["channels" "offchat"]
    {:one-of [["token_env"]] :fields [["token_env" :env]]})
  (def stop ((k 'start-channel-cell) "offchat" (fn [section] nil) (fn [section] "ok")))
  (defn listed [] (find |(= "channels.offchat" ($ "key")) ((cells/api "GET" "/api/gateway/config") "sections")))
  (check (listed) "declared while its adapter runs")
  (stop)
  (check (nil? (listed)) "gone once its adapter stops")
  (check (nil? ((k 'find-section) ["channels" "offchat"]))))

(deftest "after a snapshot's quiesce and revive, an adapter's section is still there to set up"
  (cells/install "channel-telegram")
  (defn listed [] (find |(= "channels.telegram" ($ "key")) ((cells/api "GET" "/api/gateway/config") "sections")))
  (check (listed) "declared once the cell loads")
  (cells/revive! (cells/quiesce!))
  (check (listed) "declared again when the cell starts again")
  (check ((k 'find-section) ["channels" "telegram"])))

(deftest "/channels: a quoted word is one word, and a quote never closed is refused"
  (defn said [args] (string (try (cells/run-command "channels" args "s") ([e] e))))
  (check (= "pair does not take “ef”: /channels pair takes one code" (said "pair \"ab cd\" ef")) (said "pair \"ab cd\" ef"))
  (check (not (string/find "does not take" (said "pair \"ab cd\""))) (said "pair \"ab cd\""))
  (check (= "the quote before “ab” is never closed: close it after the word" (said "pair \"ab")) (said "pair \"ab")))

(finish)
