# test-tui-setup.janet -- the full-screen TUI's setup walk, models picker,
# connect wizard, sign-in panel and channel walk: when a first launch needs
# the walk, the walk's steps (an agent home offered for import first, then
# provider, model, effort and the last page) over a stubbed control
# surface, the key check's request per dialect, and /gateway setup driven
# on its panel against the organism and a loopback Bot API.  Cases follow
# upstream test/tui/setup-test.lisp, account-login-test.lisp and
# channel-setup-test.lisp where the Janet port carries the same claim.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/mailbox)
(import /nodecode/account)
(import /nodecode/secrets)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/boot)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/themes)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/commands)
(import /nodecode/tui/models)
(import /nodecode/tui/setup)
(import /nodecode/tui/mouse)
(import /nodecode/tui/account-login)
(import /nodecode/tui/channel-setup)
(import /nodecode/tui/sheet)
(import /nodecode/tui/editor)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/ingest :as ig)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "tui-setup"))
(def account (util/path-join home "account"))
(util/mkdirp account)
(os/setenv "HOME" account)
(each v ["ANTHROPIC_API_KEY" "OPENAI_API_KEY" "GOOGLE_API_KEY" "GEMINI_API_KEY" "ANTHROPIC_AUTH_TOKEN"
         "NODECODE_API_KEY" "NODECODE_PROVIDER" "NODECODE_MODEL"]
  (os/setenv v nil))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-setup"))
  (frame/update model (msg/window-size (or w 100) (or h 30)))
  model)
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn type-string [model text] (each c text (press model (string/from-bytes c))))
(defn rows-carry? [rows text] (some |(string/find text $) rows))
(defn frame-carries? [model text] (rows-carry? (frame/compose-frame model) text))
(defn configure [cfg] (write-config home cfg) (config/invalidate))
(defn context [model] (get (dialog/current model) :context ""))
(defn choose [model text]
  (def d (dialog/current model))
  (def at (find-index |(= text ($ :label)) (dialog/picker-visible-rows d)))
  (put d :selection at)
  (press model :enter))

# A control surface that answers what the walk asks, and remembers it.
(def calls @[])
(defn surface [model method path body then]
  (array/push calls [method path body])
  (then model (cond
                (= path "/api/gateway/models")
                @{"models" @[@{"provider" "loop" "model" "small"} @{"provider" "loop" "model" "large"}]}
                (string/has-prefix? "/api/gateway/target" path)
                @{"provider" "loop" "model" "large" "effort" "medium" "efforts" @["low" "medium" "high"]}
                (= path "/api/gateway/model")
                (do (config/set-in! ["general" "default_model"] @{"provider" (body "provider") "model" (body "model")})
                  @{"provider" (body "provider") "model" (body "model")})
                @{})))
(set models/api-call surface)
(def admin-ops @[])
(set setup/admin-call (fn [model op args then]
                        (array/push admin-ops [op args])
                        (then model (cond (= true (get args 1)) "imported 1 provider"
                                          (get-in args [0 "only"]) (string "import: Codex (dry run)\n  [providers] would import auth.json\n"
                                                                           "summary: would import 1 provider")
                                          (string "import: Codex (dry run)\n  [providers] would import auth.json\n"
                                                  "  [memory] would import style\n  [memory] would import tone\n"
                                                  "summary: would import 1 provider")) false)))

# ------------------------------------------------------------ the need

(deftest "setup: a first launch needs the walk without a provider or a default model"
  (configure {})
  (check (setup/setup-required?) "nothing configured")
  (check (not (setup/provider-connected?)) "a built-in provider on this machine (ollama) is no connection")
  (os/setenv "OPENROUTER_API_KEY" "sk-or-env")
  (check (setup/provider-connected?) "a built-in one whose key the environment holds is, as Step 1 lists it")
  (os/setenv "OPENROUTER_API_KEY" nil)
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (check (setup/provider-connected?) "a provider on this machine needs no key")
  (check (setup/setup-required?) "but no default model yet")
  (mock-config home "http://127.0.0.1:9") (config/invalidate)
  (check (not (setup/setup-required?)) "a keyed provider and a default model need nothing"))

(deftest "connect: the key check asks each dialect where it reads the key"
  (def a (models/key-check-request "anthropic" {"sdk" "anthropic" "base_url" "https://a.test/v1"} "K"))
  (check (= "https://a.test/v1/models" (a :url)))
  (check (= "K" (get-in a [:headers "x-api-key"])) "anthropic reads x-api-key")
  (def o (models/key-check-request "x" {"sdk" "openai" "base_url" "https://o.test/v1/"} "K"))
  (check (= "https://o.test/v1/models" (o :url)) "a trailing slash goes")
  (check (= "Bearer K" (get-in o [:headers "authorization"])))
  (check (string/has-suffix? "?key=K" ((models/key-check-request "g" {"sdk" "google" "base_url" "https://g.test"} "K") :url))))

(deftest "connect: a key the provider takes is saved; one it refuses says so"
  (def srv (channel-mock/start (fn [req] [(if (= "Bearer sk-good" (get-in req [:headers "authorization"])) 200 401) @{"data" @[]}])))
  (def spec {"sdk" "openai" "base_url" (string (srv :url) "/v1")})
  (check (deep= [:ok] (models/check-key "keyed" spec "sk-good")) "a 200 takes the key")
  (check (= :refused ((models/check-key "keyed" spec "sk-bad") 0)) "a 401 refuses it")
  ((srv :close))
  (def checked @[])
  (set models/key-check (fn [name spec key] (array/push checked key) (if (= key "sk-good") [:ok] [:refused "(HTTP 401): bad key"])))
  (configure {"providers" {"keyed" {"sdk" "openai" "base_url" "https://keyed.invalid/v1"}}})
  (def model (frame-model))
  (var connected nil)
  (models/open-connect-dialog model (fn [model p] (set connected p)))
  (check (frame-carries? model "Type to search providers…") "the providers, searchable")
  (choose model "keyed")
  (check (= "API key" ((dialog/current model) :input-label)) "a provider without a key asks for one")
  (type-string model "sk-good")
  (check (not (frame-carries? model "sk-good")) "the key is never shown")
  (press model :enter)
  (check (deep= @["sk-good"] checked) "the provider is asked")
  (check (= "keyed" connected) "the provider took it")
  (check (= "sk-good" (get-in (config/auth) ["api_keys" "keyed" "key"])) "kept in auth.json")
  (models/open-connect-dialog model (fn [model p] (set connected p)))
  (check (= "connected" (get-in (find |(= "keyed" ($ :value)) ((dialog/current model) :rows)) [:badge 0])) "now listed connected")
  (check (= "local" (get (models/provider-badge "loop" {"base_url" "http://127.0.0.1:9/v1"}) 0)) "a local one is local, not connected")
  (os/setenv "KEYED_ENV_API_KEY" "sk-from-env")
  (check (= "connected (env)" (get (models/provider-badge "keyed-env" {"sdk" "openai"}) 0)) "a key from the environment says so")
  (os/setenv "KEYED_ENV_API_KEY" nil)
  (account/save-provider-api-key "keyed" nil)
  (set connected nil)
  (models/open-connect-dialog model (fn [model p] (set connected p)))
  (choose model "keyed")
  (type-string model "sk-bad")
  (press model :enter)
  (check (nil? connected) "a refused key connects nothing")
  (check (frame-carries? model "keyed refused the key (HTTP 401): bad key") "the refusal is said")
  (check (= "Key refused" ((dialog/current model) :context)) "the step named for what happened")
  (choose model "Back to providers")
  (check (frame-carries? model "Type to search providers…") "and the way back")
  # An empty Enter says so; the next edit puts the field's own line back;
  # Esc is back on the list where it was left.
  (models/open-connect-dialog model (fn [model p] (set connected p)))
  (def providers (dialog/current model))
  (choose model "keyed")
  (press model :enter)
  (check (frame-carries? model "Paste the key first") "an empty key is refused, as an empty channel token is")
  (type-string model "s")
  (check (not (frame-carries? model "Paste the key first")) "an edit clears the refusal")
  (check (frame-carries? model "Connect keyed · API key") "the title says whose key")
  (check (frame-carries? model "Kept in a 0600 file, never shown.") "and the field's line is back")
  (press model :escape)
  (check (= providers (dialog/current model)) "Esc is back on the same list")
  (check (= "keyed" (dialog/picker-highlighted-value providers)) "on the provider it left")
  (press model :escape)
  (set models/key-check models/check-key))

# ------------------------------------------------------------ the walk

(deftest "setup: the walk offers an agent home, then provider, model and effort"
  (array/clear calls) (array/clear admin-ops)
  (util/rm-rf (util/path-join home "import"))
  (util/mkdirp (util/path-join account ".codex"))
  (spit (util/path-join account ".codex" "config.toml") "model = \"gpt\"\n")
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (def model (frame-model 100 30))
  (frame/run-slash model "/setup")
  (check (string/has-prefix? "Import" (context model)) "the walk opens on the import offer")
  (check (frame-carries? model "Another coding agent lives here"))
  (check (frame-carries? model "nothing read; /import brings it later") "Not now says what it means")
  (def offer (find |(string/has-prefix? "Bring over" ($ :label)) ((dialog/current model) :rows)))
  (check offer "the home found is offered")
  (choose model (offer :label))
  (check (= "import" (get-in admin-ops [0 0])) "a preview first")
  (check (= false (get-in admin-ops [0 1 1])) "that lands nothing")
  (check (frame-carries? model "would import 1 provider") "the preview is shown")
  (check (frame-carries? model "Only some of it") "more than one kind offers a choice of them")
  (choose model "Only some of it…")
  (check (frame-carries? model "Tick the kinds to bring over"))
  (check (frame-carries? model "2 items") "each kind says how many items it brings")
  (press model :down)
  (press model " ")
  (press model :enter)
  (check (= "providers" (get-in admin-ops [1 1 0 "only"])) "planned again over the kinds left ticked")
  (check (not (frame-carries? model "Only some of it")) "a narrowed plan asks no more")
  (choose model "Import 1 item")
  (check (= true (get-in admin-ops [2 1 1])) "then the import itself")
  (check (= "providers" (get-in admin-ops [2 1 0 "only"])) "of those kinds alone")
  (check (string/find "Choose provider · step 1" (context model)) "step one")
  (check (string/find "step 1/3" (context model)))
  (choose model "loop")
  (check (string/find "Choose model · step 2" (context model)) "a local provider goes straight on")
  (check (frame-carries? model "small"))
  (check (nil? ((dialog/current model) :tabs)) "the model step has no tabs")
  (check (not (frame-carries? model "Connect a provider")) "nor the Connect row: step 1 chose")
  (check (not (find |($ :heading) ((dialog/current model) :rows))) "nor the provider's heading")
  (check (= (get (first (dialog/picker-visible-rows (dialog/current model))) :value)
            (dialog/picker-highlighted-value (dialog/current model)))
         "it opens on the first model, the newest")
  (choose model "large")
  (check (deep= ["POST" "/api/gateway/model" {"provider" "loop" "model" "large"}]
                (find |(= "/api/gateway/model" ($ 1)) calls)) "the default model lands")
  (check (string/find "Choose reasoning effort · step 3" (context model)))
  (check (not (frame-carries? model "Model: loop/large")) "no status over the step's hints: the step names the model")
  (choose model "high")
  (check (find |(and (string/has-suffix? "/effort" ($ 1)) (= "high" (get ($ 2) "effort"))) calls) "the effort lands")
  (def d (dialog/current model))
  (check (= "Setup" (d :title)) "the last page")
  (check (= "Ready" (d :context)) "nothing holds it")
  (check (frame-carries? model "loop/large") "it names the model")
  (def starts (seq [r :in (d :summary-rows)] (lay/segs-display-width (array/slice r 0 2))))
  (check (= 1 (length (distinct starts))) (string "its texts start in one column: " (string/format "%q" starts)))
  (check (frame-carries? model "imported Codex") "and the import")
  (check (string/find "← back" (string ((dialog/current model) :hint))) "the last page names the way back")
  (frame/update model (msg/key :left))
  (check (string/find "Choose reasoning effort · step 3" (context model)) "Left goes back to the effort")
  (choose model "low")
  (check (= "Setup" ((dialog/current model) :title)) "and on to the last page again")
  (def efforts (filter |(string/has-prefix? "reasoning effort:" $) (map |(string (get $ 2 "")) (setup/ready-lines ((dialog/current model) :setup-run) []))))
  (check (deep= @["reasoning effort: low"] efforts) (string/format "one effort note, the new one: %q" efforts))
  (choose model "Start")
  (check (nil? (dialog/current model)) "Start closes the walk")
  (frame/run-slash model "/setup")
  (check (string/find "step 1/" (context model)) "an imported home is not offered again"))

(deftest "setup: the walk leaves conversations where they are, and says so"
  (util/rm-rf (util/path-join home "import"))
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (def ops @[])
  (def saved setup/admin-call)
  (set setup/admin-call
       (fn [model op args then]
         (array/push ops args)
         (def report (if (args 1) "import: Codex\n  [providers] imported auth.json\nsummary: 1 imported · 0 skipped · 0 conflicts · 0 errors\n"
                       "import: Codex (dry run)\n  [providers] would import auth.json\nsummary: would import 1 provider"))
         (then model (json/encode {"report" report "sessions_left" true}) false)))
  (def model (frame-model 100 30))
  (frame/run-slash model "/setup")
  (choose model ((find |(string/has-prefix? "Bring over" ($ :label)) ((dialog/current model) :rows)) :label))
  (check (= "sessions" (get-in ops [0 0 "without"])) "the plan leaves conversations out")
  (check (= true (get-in ops [0 0 "json"])) "and asks for the plan's JSON")
  (check (frame-carries? model "would import 1 provider") "the report is read out of it")
  (check (not (frame-carries? model "sessions_left")) "the JSON itself is never shown")
  (choose model "Import 1 item")
  (check (= "sessions" (get-in ops [1 0 "without"])) "the import leaves them out too")
  (press model :escape)
  (check (= :setup-ready ((dialog/current model) :kind)) "the last page")
  (check (frame-carries? model "conversations stay where they are for now") "it says where the conversations are")
  (check (frame-carries? model "/import --only sessions") "and what brings them over")
  (check (deep= ["plain" false] (setup/import-answer "plain")) "a plain report is taken as it is")
  (set setup/admin-call saved))

(deftest "setup: Import lands the keys while the walk waits and the rest behind it"
  (check (= "3 imported · 1 skipped · 2 conflicts" (setup/import-summary-line "summary: 1 imported · 1 skipped · 0 conflicts · 0 errors"
                                                                            "x\nsummary: 2 imported · 0 skipped · 2 conflicts · 0 errors\n")))
  (check (= "0 imported" (setup/import-summary-line nil)) "the first count stays at zero")
  (util/rm-rf (util/path-join home "import"))
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (def ops @[])
  (var held nil)
  (def saved setup/admin-call)
  (set setup/admin-call (fn [model op args then]
                          (array/push ops args)
                          (def only (get-in args [0 "only"]))
                          (cond
                            (not (args 1)) (saved model op args then)
                            (= only "providers") (then model "import: Codex\n  [providers] imported auth.json\nsummary: 1 imported · 0 skipped · 0 conflicts · 0 errors\n" false)
                            (set held [model then]))))
  (def model (frame-model 100 30))
  (frame/run-slash model "/setup")
  (choose model ((find |(string/has-prefix? "Bring over" ($ :label)) ((dialog/current model) :rows)) :label))
  (choose model "Import 3 items")
  (check (= "providers" (get-in ops [1 0 "only"])) "the keys land first, alone")
  (check (= "memory" (get-in ops [2 0 "only"])) "then every other kind the plan brings, behind the walk")
  (check (string/find "Choose provider · step 1" (context model)) "the walk goes on without waiting for the rest")
  (press model :escape)
  (check (= :setup-ready ((dialog/current model) :kind)) "the last page")
  (check (frame-carries? model "imported Codex"))
  (def [_ then] held)
  (then model "import: Codex\n  [memory] imported style\n  [memory] imported tone\nsummary: 2 imported · 0 skipped · 0 conflicts · 0 errors\n" false)
  (check (= :setup-ready ((dialog/current model) :kind)) "the last page is drawn again")
  (check (frame-carries? model "import: 3 imported") "with the whole import's count")
  # Once the walk is over, the rest's answer is a toast.
  (util/rm-rf (util/path-join home "import"))
  (array/clear ops)
  (def model2 (frame-model 100 30))
  (frame/run-slash model2 "/setup")
  (choose model2 ((find |(string/has-prefix? "Bring over" ($ :label)) ((dialog/current model2) :rows)) :label))
  (choose model2 "Import 3 items")
  (press model2 :escape)
  (choose model2 "Start anyway")
  (check (nil? (dialog/current model2)) "the walk closed")
  ((held 1) model2 "the home moved away" true)
  (check (find |(and (string/find "import: the home moved away" ($ :text)) ($ :error-p)) (model2 :toasts))
         "a failure behind the walk is a toast that stays")
  (set setup/admin-call saved))

(deftest "setup: Not now remembers the home; arrows walk the steps; Esc ends on the caveats"
  (util/rm-rf (util/path-join home "import"))
  (configure {})
  (def model (frame-model 100 30))
  (frame/run-slash model "/setup")
  (choose model "Not now")
  (check (index-of "codex" (setup/declined-worlds)) "the skip is remembered")
  (check (string/find "step 1/" (context model)))
  (press model :right)
  (check (string/find "step 1/" (context model)) "Right needs a provider picked")
  (check (string/has-prefix? "Pick a provider first" (get-in model [:composer-status :text] "")) "and says why")
  (press model :enter)
  (check (string/find "step 2/" (context model)) "Enter picks one and goes a step on")
  (check (not (find |(and ($ :heading) (not ($ :tone))) ((dialog/current model) :rows))) "one provider's models, no heading row")
  (check (all |(= "" ($ :key)) ((dialog/current model) :rows)) "and no provider column")
  (press model :right)
  (check (string/find "step 2/" (context model)) "but not past the models with none picked")
  (check (string/has-prefix? "Pick a model first" (get-in model [:composer-status :text] "")) "and says why")
  (press model :left)
  (check (string/find "step 1/" (context model)) "Left a step back")
  (press model :escape)
  (def d (dialog/current model))
  (check (= "Setup" (d :title)) "Esc skips to the last page")
  (check (string/find "issue" (d :context)) "which counts what holds it")
  (check (frame-carries? model "import skipped; /import brings it later") "the last page says the import was skipped")
  (check (frame-carries? model "no provider has a key yet"))
  (check (find |(= "Change provider or key" ($ :label)) (d :rows)))
  (frame/run-slash model "/setup")
  (check (string/find "step 1/" (context model)) "a declined home is not offered again"))

# ------------------------------------------------------------ /login

(deftest "login: the panel shows the page and code, then the sign-in"
  (def answers @[@{"login" @{"state" "waiting" "url" "https://nodecode.ai/link" "code" "WXYZ-1234" "opened" false}}
                 @{"signed_in" true}])
  (set account-login/admin-call (fn [model op args then] (then model "sign-in started" false)))
  (set account-login/api-call (fn [model method path body then]
                                (def a (answers 0)) (when (> (length answers) 1) (array/remove answers 0))
                                (then model a)))
  (set account-login/poll-seconds 0)
  (def model (frame-model))
  (frame/run-slash model "/login")
  (check (frame-carries? model "WXYZ-1234") "the code")
  (check (frame-carries? model "https://nodecode.ai/link") "the page")
  (def d (dialog/current model))
  ((d :on-tick) model d)
  (check (nil? (dialog/current model)) "signed in, the panel closes")
  (check (= "Signed in to nodecode.ai" (get-in model [:composer-status :text]))))

(deftest "logout: asks first"
  (def ops @[])
  (set account-login/admin-call (fn [model op args then] (array/push ops op) (then model "signed out" false)))
  (set account-login/api-call (fn [model method path body then] (then model @{"signed_in" true "machine_linked" false})))
  (def model (frame-model))
  (frame/run-slash model "/logout")
  (press model :enter)
  (check (empty? ops) "Stay signed in leads")
  (frame/run-slash model "/logout")
  (press model :down) (press model :enter)
  (check (deep= @["account-logout"] ops)))

# ------------------------------------------------------------ /gateway setup

(def provider (mock/start @[]))
(def token "424242:SETUP-token")
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (not (string/has-prefix? (string "/bot" token "/") path)) [401 @{"ok" false "description" "Unauthorized"}]
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot"}}]
        (string/has-suffix? "/getUpdates" path)
        (if (get-in req [:json "limit"])
          [200 @{"ok" true "result" @[@{"update_id" 1 "message" @{"message_id" 5 "text" "hi"
                                                               "chat" @{"id" 42 "type" "private" "first_name" "Ada"}
                                                               "from" @{"id" 42 "username" "ada"}}}]}]
          (do (ev/sleep 0.05) [200 @{"ok" true "result" @[]}]))
        [200 @{"ok" true "result" true}]))))

(deftest "gateway setup: Telegram set up on its panel"
  (mock-config home (provider :url) "anthropic"
               {"channels" {"telegram" {"api_base" (tg :url) "get_updates_timeout_seconds" 0 "poll_interval_ms" 25}}})
  (config/invalidate)
  (def store-path (util/path-join home "history.jsonl"))
  (store/try-own store-path)
  (boot/start store-path)
  (set channel-setup/make-call
       (fn [model] (fn [method path body] (json/decode (json/encode (cells/api method path (and body (json/decode (json/encode body)))))))))
  (def model (frame-model 100 30))
  (frame/run-slash model "/gateway")
  (choose model "Set up Telegram")
  (def d (dialog/current model))
  (check (= "Set up Telegram" (d :title)))
  (check (d :input-secret) "the token is a secret field")
  # A token the check refuses: the refusal in full, and only another paste.
  (type-string model "1:bad")
  (press model :enter)
  (check (= "The check refused the token" (context model)) (context model))
  (check (deep= @["Paste another token"] (map |($ :label) ((dialog/current model) :rows))) "no Go on past a refusal")
  (check (frame-carries? model "save it") "the remedy wraps, never cut off")
  (press model :enter)
  (check ((dialog/current model) :input-secret) "Enter goes back to the paste")
  # The refused token was taken back: the field asks afresh, nothing kept.
  (check (= "kept in a 0600 file, never shown" ((dialog/current model) :input-context))
         (string "the refused token is not offered as kept: " ((dialog/current model) :input-context)))
  (check (nil? (config/get-in ["channels" "telegram" "token_file"])) "the refused token is not kept")
  (press model :enter)
  (def painted (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Paste the" painted) (string "Enter on nothing asks for a paste, on screen: " painted))
  (check ((dialog/current model) :input-secret) "and stays on the field")
  (type-string model "x")
  (check (not (string/find "Paste the" (or ((dialog/current model) :subtitle) ""))) "a keystroke takes the line back")
  (press model :ctrl+u)
  # The mask hides the caret: it stays at the end, and ctrl+u clears it all.
  (type-string model "abc")
  (press model :left)
  (press model :left)
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (check (= "" ((dialog/current model) :input)) (string/format "%j" ((dialog/current model) :input)))
  (type-string model token)
  (press model :enter)
  (check (= "What the token sees" (context model)) "the check")
  (check (frame-carries? model "bot @nodecode_bot") "what the token sees")
  (check (not (frame-carries? model token)) "the token is never shown")
  (choose model "Go on")
  # The checklists: Space ticks a row, Enter saves; then the rest as they are.
  (var guard 0)
  (while (and (= :channel-setup ((dialog/current model) :kind)) (not= "Done" (context model)) (< (++ guard) 12))
    (def d (dialog/current model))
    (cond
      (find |(= "Keep it as it is" ($ :label)) (d :rows))
      (if-let [at (and (string/find "chats" (context model))
                       (find-index |(string/find "Ada" ($ :label)) (dialog/picker-visible-rows d)))]
        (do (put d :selection at) (press model " ") (put d :selection 0)
          (check (string/has-prefix? "[x]" ((dialog/picker-highlighted-row d) :label)) "Space ticks Ada; every row is ticked")
          (press model :enter))
        (choose model "Keep it as it is"))
      (d :input-label) (press model :enter)
      (empty? (d :rows)) (ev/sleep 0.1)
      (press model :enter)))
  (check (= "Done" (context model)) "the walk ends")
  (check (get-in cells/state [:cells "channel-telegram"]) "the channel's cell is on")
  (check (= token (string/trim (slurp (config/get-in ["channels" "telegram" "token_file"])))) "the token kept in its file"))

(deftest "gateway setup: Esc anywhere in a walk Settings opened comes back to Settings"
  (def model (frame-model 100 30))
  (frame/run-slash model "/settings")
  (def st (dialog/current model))
  (put st :sel (find-index |(= "Telegram" ($ :label)) (st :items)))
  (press model :enter)
  (var guard 0)
  (while (and (empty? ((dialog/current model) :rows)) (not ((dialog/current model) :input-label)) (< (++ guard) 40))
    (ev/sleep 0.05))
  (check (= "Set up Telegram" ((dialog/current model) :title)) "the walk opened")
  (check ((dialog/current model) :input-label) "on its token step")
  (press model :escape)
  (def back (dialog/current model))
  (check (and back (dialog/sheet? back) (= "Settings" (back :title))) "Esc in the walk comes back to Settings")
  (check (= "Telegram" ((sheet/list-sheet-chosen back) :label)) "on the row it opened from")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc in Settings closes it")
  (frame/run-slash model "/settings")
  (def st2 (dialog/current model))
  (put st2 :sel (find-index |(= "Theme" ($ :label)) (st2 :items)))
  (press model :enter)
  # (Another theme: Enter on the one in use keeps the list and says so.)
  (def was (or themes/engaged-name (themes/configured-theme-name)))
  (press model :down)
  (press model :enter)
  (def picked (dialog/current model))
  (check (and picked (dialog/sheet? picked) (= "Theme" ((sheet/list-sheet-chosen picked) :label)))
         "a theme chosen with Enter comes back to Settings, on its row")
  (themes/engage-theme :name was :user-document false)
  (press model :escape)
  (check (nil? (dialog/current model)) "and Esc there closes Settings")
  (frame/run-slash model "/details")
  (press model :escape)
  (check (nil? (dialog/current model)) "a later picker of its own does not come back to Settings"))

((tg :close))
((provider :close))
(deftest "setup: Left comes back to the provider chosen; one no model came from is not ticked"
  (util/rm-rf (util/path-join home "import"))
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (def model (frame-model 100 30))
  (frame/run-slash model "/setup")
  (when (string/has-prefix? "Import" (context model)) (choose model "Not now"))
  (check (string/find "step 1/" (context model)))
  (choose model "loop")
  (check (string/find "step 2/" (context model)))
  (check (string/find "esc back" (or ((dialog/current model) :hint) "")) "Esc on the model step says it goes back")
  (press model :left)
  (check (= "loop" (dialog/picker-highlighted-value (dialog/current model))) "Left opens on the provider chosen")
  (press model :right)
  (check (string/find "step 2/" (context model)) "Right goes on to its models")
  (check (not (find |($ :heading) ((dialog/current model) :rows))) "its models alone, no headings")
  (press model :escape)
  (check (string/find "step 1/" (context model)) "Esc on the model step is back on the providers")
  (press model :escape)
  (def d (dialog/current model))
  (check (= "Setup" (d :title)) "the last page")
  (check (not (frame-carries? model "provider  loop")) "no tick for a provider no model came from")
  (choose model "Choose a model")
  (check (string/find "step 1/" (context model)) "Choose a model starts at the providers, not the one that gave none"))

(deftest "a refused key says the provider's words, never its raw answer"
  (check (= "(HTTP 400): API key not valid"
            (models/refusal-words 400 "{\n  \"error\": {\n    \"code\": 400,\n    \"message\": \"API key not valid. Please pass a valid API key.\"\n  }\n}")))
  (check (= "(HTTP 401): invalid x-api-key" (models/refusal-words 401 "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"invalid x-api-key\"}}")))
  (check (= "(HTTP 403)" (models/refusal-words 403 "<html>Forbidden</html>")) "no words, the status alone"))

(deftest "setup: at 80x24 the landing keeps its version and tip above the Connect panel"
  (commands/put-handlers)
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 80 24))
  (setup/open-setup model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def top (find-index (fn [r] (string/find "Connect" r)) rows))
  (check (and top (> ((model :band) :height) 2)) "the band has room to paint")
  (check (some (fn [r] (string/find "Tip" r)) (array/slice rows 0 (or top 0))) "the tip sits above the panel"))

# A Slack section whose two tokens are pasted and checked, and a lane that
# refuses: the walk's end is a channel that did not connect.
(defn slack-organism []
  (def kept @{})
  (defn field [name words] @{"name" name "type" (if (string/has-suffix? "_env" name) "env" "path") "doc" words
                             "set" (truthy? (kept name)) "essential" (truthy? (kept name))})
  (fn [method path body]
    (cond
      (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-slack" "on" true}]}
      (and (= method "GET") (= path "/api/gateway/config"))
      @{"sections" @[@{"key" "channels.slack" "path" @["channels" "slack"] "guide" "" "check" true "enabled" true
                       "needs" (if (and (kept "bot_token_file") (kept "app_token_file")) "complete" "still needed: bot token · app token")
                       "secret" @{"noun" "bot token" "env" "bot_token_env" "file" "bot_token_file"}
                       "secrets" @[@{"noun" "bot token" "env" "bot_token_env" "file" "bot_token_file"}
                                   @{"noun" "app token" "env" "app_token_env" "file" "app_token_file"}]
                       "fields" @[(field "bot_token_env" "environment variable holding the bot token (xoxb-)")
                                  (field "bot_token_file" "file holding the bot token (xoxb-)")
                                  (field "app_token_env" "environment variable holding the app-level token (xapp-)")
                                  (field "app_token_file" "file holding the app-level token (xapp-)")]}]}
      (and (= method "POST") (= path "/api/gateway/config") (body "secret"))
      (do (put kept (or (body "field") "bot_token_file") true) "kept")
      (= path "/api/gateway/config/probe") @{"text" "bot token: ok -- <@UBOT>\napp token: ok -- Socket Mode answers"}
      (string/has-prefix? "/api/channels?op=restart" path) @{}
      (= path "/api/channels")
      @{"channels" @[@{"id" "slack" "state" "refused" "detail" "app_token_env names SLACK_APP_TOKEN, which is unset or empty"}]}
      (error (string "no stub for " method " " path)))))

(defn settle [model ok?]
  (var guard 0)
  (while (and (not (ok? (dialog/current model))) (< (++ guard) 60)) (ev/sleep 0.05)))

(deftest "gateway setup: Slack's app token is a masked secret, and a launch that does not connect offers Fix it"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (slack-organism)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (channel-setup/open-channel-setup model "slack")
    (settle model |(and $ ($ :input-label)))
    (check (= "Bot token" ((dialog/current model) :input-label)))
    (check (= "xoxb-…, kept in a 0600 file, never shown" ((dialog/current model) :input-context)) ((dialog/current model) :input-context))
    (type-string model "xoxb-1")
    (press model :enter)
    (settle model |(and $ (= "App token" ($ :input-label))))
    (def d (dialog/current model))
    (check (= "App token" (d :input-label)) (string/format "the app token asked by its name: %j" (d :input-label)))
    (check (d :input-secret) "masked")
    (check (= "xapp-…, kept in a 0600 file, never shown" (d :input-context)) (d :input-context))
    (type-string model "xapp-1")
    (check (not (frame-carries? model "xapp-1")) "never shown")
    (press model :enter)
    (settle model |(and $ (= "What the token sees" ($ :context))))
    (choose model "Go on")
    (settle model |(and $ (string/find "did not connect" ($ :title))))
    (def f (dialog/current model))
    (check (= "Slack did not connect" (f :title)) (string/format "no Done: %j %j" (f :title) (f :context)))
    (check (not= "Done" (f :context)))
    (check (deep= @["Fix it" "Close"] (map |($ :label) (f :rows))) "Fix it, then Close")
    (check (find |(and (= :danger (get-in $ [1 :tone] (get-in $ [0 :tone]))) (string/find "refused" (string (get-in $ [0 :text]))))
                 (f :summary-rows))
           "the reason in red")
    (check (frame-carries? model "SLACK_APP_TOKEN") "the reason shown")
    (choose model "Fix it")
    (settle model |(and $ ($ :input-label)))
    (check (= "Bot token" ((dialog/current model) :input-label)) "Fix it goes back to the tokens")
    (check (= "kept: Enter keeps it" ((dialog/current model) :input-placeholder)) "each as it stands")
    (check (= "or paste a new one: xoxb-…, kept in a 0600 file, never shown" ((dialog/current model) :input-context))
           (string "the field's row says it is kept, once: " ((dialog/current model) :input-context)))
    (press model :escape)))

# A Discord section behind a cell that is off: the walk switches it on
# (a summary line), then asks the token, the guide's steps over it.
(defn discord-organism [&opt guide]
  (default guide "the developer portal: New Application, and give it a name; on its Bot page: Reset Token, then Copy")
  (def on @{})
  (fn [method path body]
    (cond
      (and (= method "GET") (= path "/api/gateway/cells"))
      @{"cells" @[@{"name" "channel-discord" "on" (truthy? (on "channel-discord"))}]}
      (and (= method "POST") (= path "/api/gateway/cells")) (do (put on (body "name") (body "on")) @{})
      (and (= method "GET") (= path "/api/gateway/config"))
      @{"sections" @[@{"key" "channels.discord" "path" @["channels" "discord"] "check" true "enabled" true
                       "guide" guide
                       "secret" @{"noun" "bot token" "env" "token_env" "file" "token_file"} "fields" @[]}]}
      (error (string "no stub for " method " " path)))))

(deftest "gateway setup: the token step shows where the token comes from, numbered over the field"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def at (fn [text] (find-index |(string/find text $) rows)))
    (check (at "On Discord's side first:") (string/join rows "\n"))
    (check (at "1. the developer portal: New Application, and give it a name") "the first step, numbered")
    (check (at "2. on its Bot page: Reset Token, then Copy") "the second step")
    (check (< (at "2. on its Bot page") (at "Bot token")) "the steps sit over the field")
    (press model :escape)))

(deftest "gateway setup: quitting in the middle of it turns its cell off again, as Esc does"
  (def saved channel-setup/make-call)
  (def organism (discord-organism))
  (set channel-setup/make-call (fn [model] organism))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (check (nil? (channel-setup/leave-at-quit model)) "no setup open, nothing said")
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (check (= "Discord is off again: nothing saved" (channel-setup/leave-at-quit model)))
    (check (not (get-in (organism "GET" "/api/gateway/cells" nil) ["cells" 0 "on"])) "the cell is off")))

(deftest "gateway setup: at 30x10 the token field stays on screen under the walk's summary"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 30 10))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (type-string model "abc")
    (check (frame-carries? model "Bot token  ***") (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    # The summary gives way, saying so.
    (check (frame-carries? model "more lines") (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (press model :escape)))

(deftest "gateway setup: on a short window the line saying the channel is on stays, the field's note giving way first"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism)))
  (defer (set channel-setup/make-call saved)
    (each [w h whole] [[30 10 false] [30 14 false] [30 16 true] [40 14 true]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def text (string/join rows "\n"))
      (check (rows-carry? rows "✓ channel-discord is") (string/format "%dx%d: the channel is said to be on\n%s" w h text))
      (check (rows-carry? rows "Bot token  (empty)") (string/format "%dx%d: the field stays\n%s" w h text))
      (check (rows-carry? rows "more lines") (string/format "%dx%d: the cut is marked\n%s" w h text))
      (when whole (check (rows-carry? rows "off") (string/format "%dx%d: the line whole\n%s" w h text)))
      (press model :escape))))

(def long-guide
  (string "api.slack.com/apps: Create New App, From a manifest, pick the workspace and paste manifest.json from the cell's folder — it turns on Socket Mode, the bot user and its scopes;"
          "Install to Workspace, then copy the Bot User OAuth Token (xoxb-) from OAuth & Permissions;"
          "Basic Information, App-Level Tokens: Generate one with connections:write (xapp-);"
          "both are kept in files or environment variables, never in the config file itself;"
          "/invite the bot into a channel you want it to answer in;"
          "send it a message there once the channel is running"))

(defn guide-text [model]
  (string/join (map |(string/join (map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)) "\n"))

(deftest "gateway setup: a guide too tall for the panel says how many lines went, and what shows them"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 80 21))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "4 more lines: pgdn shows them") (string/join rows "\n"))
    (check (not (rows-carry? rows "6. send it a message")) "the last step is one of them")
    (check (rows-carry? rows "Bot token") "the field keeps its row")
    # Full screen has no more rows to give here: said, and not that every
    # row already shows; PgDn pages the guide.
    (frame/update model (msg/key "f" :mod msg/mod-ctrl))
    (check (= "The panel is at full height: pgdn shows the rest" (get-in model [:composer-status :text]))
           (string/format "%j" (model :composer-status)))
    (press model :escape)
    (def tall (frame-model 80 40))
    (channel-setup/open-channel-setup tall "discord")
    (settle tall |(and $ ($ :input-label)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame tall)))
    (check (rows-carry? rows "6. send it a message") (string/join rows "\n"))
    (check (not (rows-carry? rows "more lines")) "nothing left out")
    (press tall :escape)))

(deftest "a summary cut short in a docked panel shows what full screen would, and names a taller window"
  (def model (frame-model 80 24))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 80 24))
  (def d (dialog/picker-dialog :title "T" :input "" :input-label "Name" :input-context "what it is"
                               :summary-rows (seq [i :range [0 30]] [(lay/seg :text (string "line " i) :tone :muted)])))
  (dialog/set-dialog model d)
  (defn shown [] (length (filter |(peg/match '(* "    line ") $) (map mouse/plain-frame-row (frame/compose-frame model)))))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "more lines: a taller window shows them") (string/join rows "\n"))
  (check (rows-carry? rows "Name") "the field still shows")
  (def docked (shown))
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (= docked (shown)) (string/format "full screen shows no more: %d, %d" docked (shown)))
  (dialog/set-dialog model nil))

(def long-guide-tails
  ["bot user and its scopes" "OAuth & Permissions" "connections:write (xapp-)"
   "never in the config file itself" "want it to answer in" "once the channel is running"])

(deftest "gateway setup: a guide cut for a short panel stops between steps, never inside one"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[80 21] [80 20] [80 22] [56 18] [56 26] [40 16] [40 22] [30 10] [30 14]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def text (string/join rows "\n"))
      (check (rows-carry? rows "more lines") (string/format "%dx%d cut: %s" w h text))
      # The one cut inside a step: a first window that would hold only the
      # line saying the channel is on shows the first step's start under
      # it, PgDn opening on that step whole.
      (def state-only (rows-carry? rows "✓ channel-discord"))
      (eachp [i tail] long-guide-tails
        (when (and (rows-carry? rows (string (inc i) ". ")) (not (and state-only (zero? i) (not (rows-carry? rows "2. ")))))
          (check (string/find (last (string/split " " tail)) text) (string/format "%dx%d step %d whole: %s" w h (inc i) text))))
      (when (rows-carry? rows "side first:")
        (check (rows-carry? rows "1. ") (string/format "%dx%d no heading over no step: %s" w h text)))
      (press model :escape))))

(deftest "gateway setup: on a narrow panel the cut's marker keeps its count whole"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[40 16] [30 10]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def marker (find |(string/find "more lines" $) rows))
      (check (and marker (peg/match ~(* (any " ") "… " :d+ " more lines" (? (+ ": pgdn shows them" " · pgdn")) (any " ") -1) marker))
             (string/format "%dx%d: %j" w h marker))
      (press model :escape))))

(deftest "gateway setup: the line saying the channel is on while set up wraps whole on an 80-col panel"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[80 30] [56 30]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def at (find-index |(string/find "✓ channel-discord is on" $) rows))
      (check at (string/join rows "\n"))
      (check (string/find "turns it off" (string/join (array/slice rows at (min (length rows) (+ at 3))) " "))
             (string/format "%dx%d: %s" w h (string/join rows "\n")))
      (check (not (rows-carry? rows "you save…")) "not clipped")
      # The rest hangs under the text, past the mark.
      (check (string/has-prefix? (string/repeat " " (+ 2 (- (length (rows at)) (length (string/triml (rows at)))))) (rows (inc at)))
             (string/format "hung: %j" (rows (inc at))))
      (press model :escape))))

(deftest "gateway setup: a resize wraps the guide again at the new width"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (def fresh (frame-model 56 40))
    (channel-setup/open-channel-setup fresh "discord")
    (settle fresh |(and $ ($ :input-label)))
    (frame/compose-frame fresh)
    (def model (frame-model 120 40))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (frame/compose-frame model)
    (check (not= (guide-text fresh) (guide-text model)) "wrapped wider at 120")
    (frame/update model (msg/window-size 56 40))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (= (guide-text fresh) (guide-text model)) (guide-text model))
    (check (not (rows-carry? rows "Create New App …")) (string/join rows "\n"))
    (press model :escape)
    (press fresh :escape)))

(def discord-guide
  "discord.com/developers/applications: New Application, and give it a name; on its Bot page: Reset Token, then Copy — nothing else on Discord's side: the check below switches on Message Content and makes the invite link")

(defn session-model
  "A W x H frame over a session with a title and a prompt: not the landing screen."
  [w h]
  (def model (m/make-model :session-id "s-setup"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (put model :session-title "Tea")
  (frame/update model (msg/window-size w h))
  model)

(deftest "gateway setup: a short window's panel takes the rows up to the header for its guide, the field's note giving way"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism discord-guide)))
  (defer (set channel-setup/make-call saved)
    (def model (session-model 56 18))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def text (string/join rows "\n"))
    (check (rows-carry? rows "the invite link") (string "the whole guide shows:\n" text))
    (check (not (rows-carry? rows "more lines")) (string "nothing folded:\n" text))
    (check (rows-carry? rows "Bot token  (empty)") (string "the field stays:\n" text))
    (check (= "Tea" (string/trim (rows 0))) (string "the header stays over it:\n" text))
    (press model :escape)))

(deftest "gateway setup: under 14 rows the panel keeps no blank row past the line under the field"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism discord-guide)))
  (defer (set channel-setup/make-call saved)
    (def model (session-model 30 10))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def text (string/join rows "\n"))
    (def field (find-index |(string/find "Bot token" $) rows))
    # The key row: Esc, the way out, holds its room first.
    (def keys (find-index |(string/find "esc  close" $) rows))
    (check (and field keys (= 2 (- keys field))) (string "one row, where a refusal is said, between the field and the keys:\n" text))
    (check (rows-carry? rows "on while you set it") (string "the summary has the row:\n" text))
    (press model :escape)))

(deftest "connect: a narrow key step still says where to get the key"
  (configure {})
  (each [w h] [[40 16] [30 10]]
    (def model (frame-model w h))
    (models/open-connect-dialog model (fn [model p] nil))
    (choose model "openai")
    (check (= "API key" ((dialog/current model) :input-label)) (string w "x" h ": the key step"))
    (def frame (string/join (frame/compose-frame model) " "))
    (check (string/find "platform.openai.com" (string/replace-all "  " " " frame))
           (string w "x" h ": the key page is shown"))
    (press model :escape)
    (press model :escape)))

(deftest "gateway setup: a guide cut for the panel never shows less of itself on a taller window, on the landing or in a session"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (each [w session] [[80 false] [80 true] [56 false] [56 true]]
      (def counts
        (seq [h :range [18 31]]
          (def model (frame-model w h))
          (when session
            (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
            (put model :transcript-dirty true)
            (frame/update model (msg/window-size w h)))
          (channel-setup/open-channel-setup model "discord")
          (settle model |(and $ ($ :input-label)))
          (def guide (map |(string/trim (string/join (map (fn [s] (s :text)) $))) ((dialog/current model) :summary-rows)))
          (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
          (check (rows-carry? rows "Bot token") (string/format "%dx%d: the field shows" w h))
          (def n (length (filter |(and (not (empty? $)) (index-of $ guide)) rows)))
          (press model :escape)
          n))
      (check (deep= counts (sorted counts))
             (string/format "%d columns%s: guide rows shown from 18 rows up %j" w (if session ", a session" "") counts)))))

(deftest "gateway setup: a guide cut on a short window pages with PgDn, PgUp and the wheel while the field keeps the keys"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[40 16] [30 10] [56 18]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
      (def first-screen (string/join (rows) "\n"))
      (check (not (string/find "6. send it" first-screen)) (string/format "%dx%d: the last step is cut\n%s" w h first-screen))
      (check (rows-carry? (rows) "pgdn") (string/format "%dx%d: the marker says how to see the rest\n%s" w h first-screen))
      (var seen first-screen)
      (for _ 0 20 (press model :page-down) (set seen (string seen "\n" (string/join (rows) "\n"))))
      (check (string/find "6. send it" seen) (string/format "%dx%d: PgDn reaches the last step\n%s" w h seen))
      (check (rows-carry? (rows) "Bot token") (string/format "%dx%d: the field stays" w h))
      (type-string model "ab")
      (check (= "ab" ((dialog/current model) :input)) "typing still goes to the field")
      (frame/update model (msg/key "u" :mod msg/mod-ctrl))
      (for _ 0 20 (press model :page-up))
      (check (= first-screen (string/join (rows) "\n")) (string/format "%dx%d: PgUp goes back to the top" w h))
      # The wheel over the panel moves the guide too.
      (def y (+ 2 (model :panel-top)))
      (for _ 0 60 (frame/update model (msg/mouse :wheel 5 y :direction :down)))
      # A narrow window's last step is taller than the guide's window: the
      # wheel's end shows how that step ends.
      (check (rows-carry? (rows) "running") (string/format "%dx%d: the wheel reaches the last step\n%s" w h (string/join (rows) "\n")))
      (press model :escape))))

(deftest "gateway setup: a narrow guide scrolled by PgDn still counts the lines below and names its key"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[30 10] [40 16]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (frame/compose-frame model)
      (press model :page-down)
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def marker (find |(string/has-prefix? "… " (string/trim $)) rows))
      # Where both counts and the key do not fit (30 columns), the key stays.
      (check (and marker (peg/match ~(* (any " ") "… " :d+ " more" (? " lines") (? (* ", " :d+ " above")) " · pgdn" (any " ") -1) marker))
             (string/format "%dx%d: %j\n%s" w h marker (string/join rows "\n")))
      (press model :escape))))

(deftest "a cut summary's marker says line for one line"
  (def d (dialog/picker-dialog :title "T" :summary-scrolls true :summary-cap 4 :summary-offset 6
                               :summary-rows (seq [i :range [0 10]] [(lay/seg :text (string "line " i))])))
  (put d :summary-form [nil true])
  (check (= "… 1 more line, 6 above" (get-in (last (dialog/summary-shown d)) [0 :text]))
         (string/format "%j" (last (dialog/summary-shown d))))
  (put d :summary-offset 0)
  (check (= "… 7 more lines" (get-in (last (dialog/summary-shown d)) [0 :text])) "more than one says lines"))

(deftest "gateway setup: paging a guide keeps the panel's height and the field's note as they were, never a part's tail alone"
  (def tg (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                  "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                  "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  # The channel's cell already on: the guide is the whole summary.
  (defn organism [method path body]
    (cond
      (= path "/api/gateway/cells") (if (= method "GET") @{"cells" @[@{"name" "channel-discord" "on" true}]} @{})
      (= path "/api/gateway/config")
      @{"sections" @[@{"key" "channels.discord" "path" @["channels" "discord"] "check" true "enabled" true "guide" tg
                       "secret" @{"noun" "token" "env" "token_env" "file" "token_file"} "fields" @[]}]}
      (error (string "no stub for " method " " path))))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] organism))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[40 16] [30 10]]
      (def model (session-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (defn at [rs text] (find-index |(string/find text $) rs))
      # The guide's rows: between the title and the field, the marker not one.
      (defn guide [rs] (count |(not (or (empty? $) (string/has-prefix? "… " $)))
                              (array/slice rs (inc (at rs "Set up Discord")) (at rs "Token  ("))))
      (def first-rows (rows))
      (def top (at first-rows "Set up Discord"))
      (def note (truthy? (at first-rows "0600 file")))
      (def fits (dec ((dialog/current model) :summary-cap)))
      (for page 1 20
        (press model :page-down)
        (def rs (rows))
        (def text (string/join rs "\n"))
        (check (= top (at rs "Set up Discord")) (string/format "%dx%d page %d: the panel keeps its height\n%s" w h page text))
        (check (= note (truthy? (at rs "0600 file"))) (string/format "%dx%d page %d: the field's note as it was\n%s" w h page text))
        # A part split over windows is split evenly where its last window
        # would hold less: each holds half a window or more.
        (check (>= (* 2 (guide rs)) fits) (string/format "%dx%d page %d: a window of the guide, not a row of it\n%s" w h page text)))
      (check (find |(string/has-suffix? "it." $) (rows)) (string/format "%dx%d: PgDn reaches the end\n%s" w h (string/join (rows) "\n")))
      (press model :escape))))

(deftest "a scrolled summary's marker is measured on itself: at the end, over the rows, it is whole"
  (def tg (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                  "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                  "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism tg)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[40 16] [30 10]]
      (def model (session-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (for _ 0 20 (frame/compose-frame model) (press model :page-down))
      (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (def marker (find |(string/has-prefix? "… " $) rows))
      (check (and marker (peg/match ~(* "… " :d+ (? " lines") " above" (? (+ ": pgup shows them" " · pgup")) -1) marker))
             (string/format "%dx%d: %j\n%s" w h marker (string/join rows "\n")))
      (press model :escape))))

(deftest "connect: the key step at 30x10 in a session says whose key and reads to its end, with no count of hidden rows"
  (configure {})
  (def model (session-model 30 10))
  (models/open-connect-dialog model (fn [model p] nil))
  (choose model "google")
  (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (def text (string/join rows "\n"))
  (check (rows-carry? rows "Connect google") text)
  (check (rows-carry? rows "never shown.") (string "how the key is kept is read to its end:\n" text))
  (check (not (rows-carry? rows "more line")) text)
  (check (rows-carry? rows "aistudio.google.com") (string "where to get a key still shows:\n" text))
  (press model :escape)
  (press model :escape))

(deftest "gateway setup: a narrow panel wraps every word of the guide inside the panel, none cut off"
  (def guides
    [(string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
             "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
             "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it.")
     (string "api.slack.com/apps: Create New App, From a manifest, pick the workspace and paste manifest.json from ~/.nodecode/cells/channel-slack — it turns on Socket Mode;"
             "Install to Workspace, then copy the Bot User OAuth Token (xoxb-) from OAuth & Permissions;"
             "both are kept in files or environment variables, never in the config")])
  (def saved channel-setup/make-call)
  (defer (set channel-setup/make-call saved)
    (each guide guides
      (set channel-setup/make-call (fn [model] (discord-organism guide)))
      (each w [24 30 32 33 40]
        (def model (session-model w 60))
        (channel-setup/open-channel-setup model "discord")
        (settle model |(and $ ($ :input-label)))
        (def room (dialog/docked-panel-room w))
        (def rows (map |(string/join (map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)))
        (each r rows (check (<= (theme/text-display-width r) room) (string/format "%d columns: %j is wider than the panel's %d" w r room)))
        # The text, read back across the rows, is the guide's, the
        # heading's and the steps' numbers aside: no word dropped.
        (def at (find-index |(string/has-prefix? "On Discord's" $) rows))
        (def read (string/join (filter |(not (peg/match '(* :d+ "." -1) $))
                                       (string/split " " (string/join (map string/trim (array/slice rows at)) " "))) " "))
        (def want (string "On Discord's side first: "
                          (string/join (map string/trim (string/split ";" guide)) " ")))
        (defn bare [t] (string/replace-all " " "" t))
        (check (= (bare want) (bare read)) (string/format "%d columns:\n%s\n%s" w want read))
        (press model :escape)))))

(deftest "gateway setup: leaving a setup says what went off first, the channel by its name, the sentence whole on a narrow panel"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism)))
  (defer (set channel-setup/make-call saved)
    # The sentence shows whole: over the composer, run on over the blank
    # under a roomy panel's key row, or on the row a tight panel gives a
    # note said with :wrap while it shows.
    (each [w h back whole] [[40 16 true true] [40 30 true true] [40 16 false true] [33 14 true true]]
      (def model (session-model w h))
      (if back
        (do (commands/open-gateway-dialog model) (choose model "Set up Discord"))
        (channel-setup/open-channel-setup model "discord"))
      (settle model |(and $ ($ :input-label)))
      (press model :escape)
      (var guard 0)
      (while (and (nil? (model :composer-status)) (< (++ guard) 60)) (ev/sleep 0.05))
      (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (def text (string/join rows "\n"))
      (when back (check (= "Gateway" (get (dialog/current model) :title)) (string/format "%dx%d: back on the Gateway list" w h)))
      (check (rows-carry? rows "Discord is off again:") (string/format "%dx%d: what went off\n%s" w h text))
      (when whole (check (string/find "Discord is off again: nothing saved" (string/join rows " ")) (string/format "%dx%d: the sentence whole\n%s" w h text)))
      (press model :escape))))

(deftest "gateway setup: a paged guide opens every window on a step's start, the first one on the guide, with no blank rows a step would fill"
  (def discord (string "discord.com/developers/applications: New Application, and give it a name;"
                       "on its Bot page: Reset Token, then Copy — nothing else on Discord's side: the check below switches on Message Content and makes the invite link"))
  (def tg (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                  "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                  "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (defer (set channel-setup/make-call saved)
    # [guide w h the last step's start and end, the most windows]
    (each [guide w h start end most] [[discord 40 16 "2. on its Bot page" "the invite link" 3]
                                      [tg 56 18 "3. send the bot" "reading it." 2]]
      (set channel-setup/make-call (fn [model] (discord-organism guide)))
      (def model (session-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (def first-rows (rows))
      (check (rows-carry? first-rows "1. ") (string/format "%dx%d: the first window shows the guide\n%s" w h (string/join first-rows "\n")))
      (var windows 1)
      (while (and (not (rows-carry? (rows) end)) (< windows 10))
        (press model :page-down)
        (++ windows))
      (def text (string/join (rows) "\n"))
      (check (rows-carry? (rows) start) (string/format "%dx%d: the last step shows from its start\n%s" w h text))
      (check (<= windows most) (string/format "%dx%d: %d windows, %d would do\n%s" w h windows most text))
      (press model :escape))))

(deftest "gateway setup: PgUp shows a paged guide's windows PgDn showed, in turn back, and PgDn moves half a window or more, not a row"
  # A first step that wraps one row taller than two 40x16 windows.
  (def guide (string "api.slack.com/apps: Create New App, From a manifest, pick the workspace and paste manifest.json from the cell folder named channel-slack in your own nodecode home folder on this machine — it turns on Socket Mode, the bot user, the Messages tab, the scopes, the events and the /nodecode command;"
                     "Install to Workspace, then copy the Bot User OAuth Token (xoxb-) from OAuth & Permissions;"
                     "under Basic Information, App-Level Tokens, generate one with the connections:write scope and copy it (xapp-);"
                     "both are kept in files or environment variables, never in the config;"
                     "/invite the bot into a channel, or open a DM with it;"
                     "with the tokens saved, channels and people are picked by name."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism guide)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[40 16] [56 18]]
      (def model (session-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (defn offset [] (frame/compose-frame model) (or ((dialog/current model) :summary-offset) 0))
      (def fits (do (frame/compose-frame model) (dec ((dialog/current model) :summary-cap))))
      (def down @[(offset)])
      (for _ 0 12 (press model :page-down) (unless (= (offset) (last down)) (array/push down (offset))))
      (def up @[(offset)])
      (for _ 0 12 (press model :page-up) (unless (= (offset) (last up)) (array/push up (offset))))
      (check (>= (length down) 3) (string/format "%dx%d: the guide pages %j" w h down))
      (check (deep= up (reverse down)) (string/format "%dx%d: PgDn %j, PgUp %j" w h down up))
      # The last window ends where the guide does: it may move less.
      (each i (range 1 (dec (length down)))
        (check (>= (* 2 (- (down i) (down (dec i)))) fits)
               (string/format "%dx%d: PgDn %j moves under half of a %d-row window" w h down fits)))
      (press model :escape))))

(deftest "logout with no account signed in says so, and asks nothing"
  (def ops @[])
  (set account-login/admin-call (fn [model op args then] (array/push ops op) (then model "signed out" false)))
  (set account-login/api-call (fn [model method path body then] (then model @{"signed_in" false "machine_linked" false})))
  (def model (frame-model))
  (frame/run-slash model "/logout")
  (check (nil? (dialog/current model)) "no Sign out confirm")
  (check (= "Not signed in to nodecode.ai: nothing to sign out of; /login signs in" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text]))
  (set account-login/api-call (fn [model method path body then] (then model @{"signed_in" false "machine_linked" true})))
  (frame/run-slash model "/logout")
  (check (dialog/current model) "a machine link alone is still something to sign out of")
  (press model :escape)
  (check (empty? ops)))

(deftest "gateway setup lists each channel as /settings does, Not set for a cell on with no token, not a bare on"
  (configure {})
  (def saved channel-setup/make-call)
  (set channel-setup/make-call
       (fn [model] (fn [method path body]
                     (if (= path "/api/gateway/cells")
                       @{"cells" @[@{"name" "channel-telegram" "on" true} @{"name" "channel-slack" "on" true}
                                   @{"name" "channel-discord" "on" false}]}
                       (error (string "no stub for " method " " path))))))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (channel-setup/open-channel-setup model nil)
    (settle model |(and $ (not (empty? ($ :rows)))))
    (def rows ((dialog/current model) :rows))
    (check (deep= @["Not set" "Not set" "Not set"] (map |(get-in $ [:badge 0]) rows))
           (string/format "%j" (map |[($ :label) ($ :badge)] rows)))
    (press model :escape)))

(deftest "gateway setup: the wheel pages the guide as PgDn and PgUp do, never opening inside a step"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (defn open [] (def model (frame-model 56 18))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      model)
    (defn screen [model] (map mouse/plain-frame-row (frame/compose-frame model)))
    (defn wheel [model direction]
      (screen model)
      (def m (msg/mouse :wheel 20 (+ 2 (model :panel-top)) :direction direction))
      (put m :count 3)
      (frame/update model m))
    (def keyed (open))
    (def wheeled (open))
    (screen keyed)
    (press keyed :page-down)
    (wheel wheeled :down)
    (check (deep= (screen keyed) (screen wheeled))
           (string/format "one wheel gesture down shows PgDn's window:\n%s\n---\n%s"
                          (string/join (screen keyed) "\n") (string/join (screen wheeled) "\n")))
    (def marker (find |(string/find "above" $) (screen wheeled)))
    (check (and marker (string/find "more" marker) (string/find "pgup and pgdn show them" marker))
           (string/format "rows both ways, both keys: %j" marker))
    (screen keyed)
    (press keyed :page-up)
    (wheel wheeled :up)
    (check (deep= (screen keyed) (screen wheeled)) "and up, PgUp's")
    (press keyed :escape) (press wheeled :escape)))

(deftest "login: the page and its code show whole on a narrow or short window, and Esc says back in a chain"
  (def url "https://nodecode.ai/cli?code=T942-4MWN&mode=api")
  (def login @{"state" "waiting" "url" url "code" "T942-4MWN" "opened" true})
  (def parts (account-login/login-summary login 26))
  (defn plain [rows] (map (fn [r] (string/join (map |($ :text) r))) rows))
  (check (= url (string/join (map string/trim (plain (parts 0))))) (string/format "the address whole across its rows: %j" (plain (parts 0))))
  (check (not (find |(string/find "…" $) (plain (array/concat @[] ;parts)))) "nothing cut with an ellipsis")
  (set account-login/admin-call (fn [model op args then] (then model "sign-in started" false)))
  (set account-login/api-call (fn [model method path body then] (then model @{"login" login})))
  (set account-login/poll-seconds 1000)
  (each [w h] [[56 18] [40 16] [30 10]]
    (def model (frame-model w h))
    (frame/run-slash model "/login")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string/join (map string/trim rows)))
    (check (string/find url shown) (string/format "%dx%d: the address whole: %j" w h rows))
    (check (rows-carry? rows "Code: T942-4MWN") (string/format "%dx%d: the code: %j" w h rows))
    (press model :escape))
  (def model (frame-model 80 24))
  (frame/run-slash model "/settings")
  (def st (dialog/current model))
  (put st :sel (find-index |(= "Sign in" ($ :label)) (st :items)))
  (press model :enter)
  (check (= "Sign in" ((dialog/current model) :title)) "Settings' Sign in opens the panel")
  (check (frame-carries? model "esc  back  (the sign-in still waits in the browser)") "Esc goes back to Settings, and says so")
  (press model :escape)
  (check (= "Settings" ((dialog/current model) :title)) "back to Settings")
  (press model :escape))

(deftest "connect: Esc back from the key step keeps the way back to what opened Connect"
  (configure {"providers" {"keyed" {"sdk" "openai" "base_url" "https://keyed.invalid/v1"}}})
  (def model (frame-model))
  (def outer (fn [model] (dialog/open-picker-dialog model "Opener" [(dialog/picker-row :label "x" :value 1)] (fn [&] nil))))
  (outer model)
  (put model :return-to outer)
  (put model :in-dialog-key true)
  (models/open-connect-dialog model (fn [model p] nil) :hint "enter select  esc back  ↑↓ navigate  type search")
  (put model :in-dialog-key nil)
  (def providers (dialog/current model))
  (choose model "keyed")
  (check (= "API key" ((dialog/current model) :input-label)) "the key step")
  (press model :escape)
  (check (= providers (dialog/current model)) "Esc is back on the providers")
  (check (= outer (model :return-to)) "the way back to what opened Connect still stands")
  (press model :escape)
  (check (= "Opener" (get (dialog/current model) :title)) "so Esc on the providers goes back to it, not out"))

(deftest "login: at 30x10 in a session the panel's hidden lines page with pgdn, the code among them, and its marker says so"
  (def login @{"state" "waiting" "url" "https://nodecode.ai/cli?code=9EZG-QT6L&mode=api" "code" "9EZG-QT6L" "opened" true})
  (set account-login/admin-call (fn [model op args then] (then model "sign-in started" false)))
  (set account-login/api-call (fn [model method path body then] (then model @{"login" login})))
  (set account-login/poll-seconds 1000)
  (def model (frame-model 30 10))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (frame/run-slash model "/settings")
  (def st (dialog/current model))
  (put st :sel (find-index |(= "Sign in" ($ :label)) (st :items)))
  (press model :enter)
  (check (= "Sign in" ((dialog/current model) :title)) "the panel opens")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "say hi") (string/format "in a session: %j" rows))
  (def marker (find |(string/find "… " $) rows))
  (check (and marker (string/find "pgdn" marker)) (string/format "the marker names the key that shows the rest: %j" rows))
  (var seen false)
  (repeat 4
    (press model :page-down)
    (when (rows-carry? (map mouse/plain-frame-row (frame/compose-frame model)) "Code: 9EZG-QT6L") (set seen true)))
  (check seen "pgdn reaches the code")
  (press model :escape)
  (press model :escape))

(deftest "gateway setup: Ctrl+F on a paging guide names the keys that move it from where it shows"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 80 16))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (defn said []
      (frame/compose-frame model)
      (frame/update model (msg/key "f" :mod msg/mod-ctrl))
      (get-in model [:composer-status :text]))
    (check (= "The panel is at full height: pgdn shows the rest" (said)) "at the top: pgdn")
    (var seen @[])
    (for _ 0 20
      (frame/compose-frame model)
      (press model :page-down)
      (array/push seen (said)))
    (check (find |(= "The panel is at full height: pgup and pgdn show the rest" $) seen)
           (string/format "in the middle: both keys %j" seen))
    (check (= "The panel is at full height: pgup shows the rest" (last seen))
           (string/format "at the end: pgup alone %j" seen))
    (press model :escape)))

(deftest "gateway setup: a guide cut to one row by a refusal marks a row cut only where rows follow, and names the key where it has room"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism long-guide)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 30 9))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    # Enter with the token empty: the refusal takes two rows, the guide keeps one.
    (press model :enter)
    (defn guide-row [] (mouse/plain-frame-row ((frame/compose-frame model) 1)))
    (guide-row)
    (check (= 1 ((dialog/current model) :summary-cap)) "the guide is cut to one row")
    (def seen @[])
    (for _ 0 60
      (array/push seen (string/trimr (guide-row)))
      (press model :page-down))
    (def n (length ((dialog/current model) :summary-rows)))
    (check (= (dec n) ((dialog/current model) :summary-offset)) "PgDn reaches the guide's last row")
    (def end (last seen))
    (check (not (string/has-suffix? "…" end)) (string/format "the last row is not marked cut: %q" end))
    (each row (distinct (slice seen 0 (index-of end seen)))
      (check (or (string/has-suffix? "…" row) (string/has-suffix? "· pgdn" row))
             (string/format "a row with more after it says so: %q" row)))
    (check (find |(string/has-suffix? "· pgdn" $) seen) (string/format "a row with room names pgdn: %j" (distinct seen)))
    (press model :escape)))

(deftest "gateway setup: a channel typed that is none on offer is refused on the line, which stays to fix"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call
       (fn [model] (fn [method path body]
                     (if (= path "/api/gateway/cells")
                       @{"cells" @[@{"name" "channel-telegram" "on" false} @{"name" "channel-slack" "on" false}
                                   @{"name" "channel-discord" "on" false}]}
                       (error (string "no stub for " method " " path))))))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (each [line said] [["/gateway setup nope" "No channel named “nope”: /gateway setup takes telegram, slack or discord"]
                       ["/gateway setup slak" "No channel named “slak”: did you mean “slack”? /gateway setup takes telegram, slack or discord"]]
      (put model :composer-status nil)
      (frame/run-slash model line)
      (var guard 0)
      (while (and (dialog/current model) (< (++ guard) 60)) (ev/sleep 0.05))
      (check (nil? (dialog/current model)) (string line ": no picker asks which"))
      (check (= said (get-in model [:composer-status :text])) (string line ": " (get-in model [:composer-status :text])))
      (check (= line (editor/value (model :editor))) (string line ": the line stays to fix"))
      (history/replace-composer-text model ""))))

(deftest "gateway setup: PgDn through a guide whose step is a row taller than the window shows no row twice, and moves half a window or more"
  (def tg (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                  "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                  "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism tg)))
  (defer (set channel-setup/make-call saved)
    # REFUSED: Enter on the empty field first, its refusal under the field
    # taking a row from the guide's window.
    (each [w h refused] [[40 16 true] [40 16 false] [56 18 true]]
      (def model (session-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (when refused (press model :enter))
      (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (defn at [rs text] (find-index |(string/find text $) rs))
      # The guide's rows this window shows: between the title and the field.
      (defn window [] (def rs (rows))
        (filter |(not (or (empty? $) (string/has-prefix? "… " $)))
                (array/slice rs (inc (at rs "Set up Discord")) (at rs "token  ("))))
      (defn offset [] (frame/compose-frame model) (or ((dialog/current model) :summary-offset) 0))
      (def fits (do (frame/compose-frame model) (dec ((dialog/current model) :summary-cap))))
      (def seen @{})
      (def down @[(offset)])
      (each r (window) (put seen r true))
      (for _ 0 12
        (press model :page-down)
        (unless (= (offset) (last down))
          (array/push down (offset))
          (def shown (window))
          (each r shown
            (check (not (seen r)) (string/format "%dx%d: %j shown again at offset %d (PgDn %j)" w h r (offset) down))
            (put seen r true))))
      (def up @[(offset)])
      (for _ 0 12 (press model :page-up) (unless (= (offset) (last up)) (array/push up (offset))))
      (check (deep= up (reverse down)) (string/format "%dx%d: PgDn %j, PgUp %j" w h down up))
      (each i (range 1 (length down))
        (check (>= (* 2 (- (down i) (down (dec i)))) fits)
               (string/format "%dx%d: PgDn %j moves under half of a %d-row window" w h down fits)))
      (press model :escape))))

(deftest "gateway setup: PgDn through Discord's guide at 56x18, its field refused, opens each window on rows not shown yet"
  (def guide (string "discord.com/developers/applications: New Application, and give it a name; on its Bot page: Reset Token, then Copy"
                     " — nothing else on Discord's side: the check below switches on Message Content and makes the invite link"))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism guide)))
  (defer (set channel-setup/make-call saved)
    (def model (session-model 56 18))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (press model :enter)
    (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
    (defn at [rs text] (find-index |(string/find text $) rs))
    # The guide's rows this window shows: between the title and the field.
    (defn window [] (def rs (rows))
      (filter |(not (or (empty? $) (string/has-prefix? "… " $)))
              (array/slice rs (inc (at rs "Set up Discord")) (at rs "token  ("))))
    (defn offset [] (frame/compose-frame model) (or ((dialog/current model) :summary-offset) 0))
    (def seen @{})
    (def down @[(offset)])
    (each r (window) (put seen r true))
    (for _ 0 6
      (press model :page-down)
      (unless (= (offset) (last down))
        (array/push down (offset))
        (each r (window)
          (check (not (seen r)) (string/format "%j shown again at offset %d (PgDn %j)" r (offset) down))
          (put seen r true))))
    (check (> (length down) 1) "PgDn moves")
    (check (seen "the invite link") "the last window reaches the guide's end")
    (def up @[(offset)])
    (for _ 0 6 (press model :page-up) (unless (= (offset) (last up)) (array/push up (offset))))
    (check (deep= up (reverse down)) (string/format "PgDn %j, PgUp %j" down up))
    (press model :escape)))

(deftest "gateway setup: a paged guide's window that ends inside a step is full, no blank rows under it"
  (def tg (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                  "for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                  "send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (discord-organism tg)))
  (defer (set channel-setup/make-call saved)
    # 40x16 with the empty field refused: a 5-row window over steps of 7, 6 and 6 rows.
    (def model (session-model 40 16))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (press model :enter)
    (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
    (defn at [rs text] (find-index |(string/find text $) rs))
    # The guide's window, blank rows kept: between the title and its marker line.
    (defn window [] (def rs (rows))
      (filter |(not (string/has-prefix? "… " $))
              (array/slice rs (inc (at rs "Set up Discord")) (at rs "token  ("))))
    (defn offset [] (frame/compose-frame model) (or ((dialog/current model) :summary-offset) 0))
    (def windows @[(window)])
    (def down @[(offset)])
    (for _ 0 12
      (press model :page-down)
      (unless (= (offset) (last down))
        (array/push down (offset))
        (array/push windows (window))))
    (each i (range 0 (dec (length windows)))
      (def w (windows i))
      (def next-first (first (filter |(not (empty? $)) (windows (inc i)))))
      # Blank rows only where the next window opens on a step.
      (when (some empty? w)
        (check (peg/match '(+ (* :d+ ". ") "On ") next-first)
               (string/format "window %d (%j) ends inside a step over blank rows:\n%s" i down (string/join w "\n")))))
    (check (<= (length down) 5) (string/format "the guide pages in whole windows: %j" down))
    (press model :escape)))

(deftest "connect: the API key field says under it how the key is kept, and its key row names only keys"
  (configure {"providers" {"keyed" {"sdk" "openai" "base_url" "https://keyed.invalid/v1"}}})
  (def model (frame-model 80 24))
  (models/open-connect-dialog model (fn [model p] nil))
  (choose model "keyed")
  (def d (dialog/current model))
  (check (= "API key" (d :input-label)) "the key step")
  (check (string/find "Kept in a 0600 file, never shown." (d :input-context)) (d :input-context))
  (check (not (frame-carries? model "secret")) "no `type secret' chip in the key row")
  (press model :escape) (press model :escape))

(deftest "gateway setup: Which channel? and a launch that did not connect say enter select, as /gateway's own picker does"
  (def model (frame-model 100 30))
  (each setup [@{:step :channel :done @[] :cells @[["telegram" @{}] ["slack" @{}]]}
               @{:step :launch-failed :done @[] :channel "slack" :failure "refused" :cells @[]}]
    (def d (channel-setup/step-dialog model setup))
    (check (string/has-prefix? "enter select  esc close" (d :hint)) (string/format "%j: %j" (setup :step) (d :hint)))))

(deftest "gateway setup: Slack refuses a bot token without xoxb-, and Esc after the bot token says it is kept"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (slack-organism)))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 100 30))
    (channel-setup/open-channel-setup model "slack")
    (settle model |(and $ ($ :input-label)))
    (type-string model "abc")
    (press model :enter)
    (settle model |(and $ (not ($ :busy)) (frame-carries? model "starts with xoxb-")))
    (check (= "Bot token" ((dialog/current model) :input-label)) "still the bot token")
    (check (frame-carries? model "That is not a bot token: a bot token starts with xoxb-.")
           (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (type-string model "xoxb-1")
    (press model :enter)
    (settle model |(and $ (= "App token" ($ :input-label))))
    (press model :escape)
    (var guard 0)
    (while (and (empty? (get-in model [:composer-status :text] "")) (< (++ guard) 60)) (ev/sleep 0.05))
    (check (= "Slack is not finished: what you entered is kept; /gateway setup slack finishes it"
              (get-in model [:composer-status :text]))
           (string/format "%j" (model :composer-status)))))

(deftest "gateway setup: a token already kept reads kept on the field's own row at every panel height"
  (def organism
    (fn [method path body]
      (cond
        (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-discord" "on" true}]}
        (and (= method "GET") (= path "/api/gateway/config"))
        @{"sections" @[@{"key" "channels.discord" "path" @["channels" "discord"] "check" true "enabled" true
                         "needs" "complete"
                         "guide" "the developer portal: New Application, and give it a name; on its Bot page: Reset Token, then Copy; then paste it below and press Enter to go on"
                         "secret" @{"noun" "bot token" "env" "token_env" "file" "token_file"}
                         "fields" @[@{"name" "token_file" "type" "path" "doc" "file holding the bot token" "set" true}]}]}
        (error (string "no stub for " method " " path)))))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] organism))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[80 24] [56 18] [40 16] [30 10]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "discord")
      (settle model |(and $ ($ :input-label)))
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def text (string/join rows "\n"))
      (check (rows-carry? rows "Bot token  kept") (string/format "%dx%d: the field says it is kept\n%s" w h text))
      (check (not (rows-carry? rows "(empty)")) (string/format "%dx%d: never (empty)\n%s" w h text))
      (press model :escape))))

(deftest "gateway setup: PgDn through Telegram's own guide at 40x16 moves half a window or more each time"
  (def guide (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                     " for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                     " send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call
       (fn [model] (fn [method path body]
                     (cond
                       (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-telegram" "on" true}]}
                       (and (= method "GET") (= path "/api/gateway/config"))
                       @{"sections" @[@{"key" "channels.telegram" "path" @["channels" "telegram"] "check" true "enabled" true
                                        "guide" guide
                                        "secret" @{"noun" "token" "env" "token_env" "file" "token_file"} "fields" @[]}]}
                       (error (string "no stub for " method " " path))))))
  (defer (set channel-setup/make-call saved)
    (def model (session-model 40 16))
    (channel-setup/open-channel-setup model "telegram")
    (settle model |(and $ ($ :input-label)))
    (defn offset [] (frame/compose-frame model) (or ((dialog/current model) :summary-offset) 0))
    (def fits (do (frame/compose-frame model) (dec ((dialog/current model) :summary-cap))))
    (def down @[(offset)])
    (for _ 0 12 (press model :page-down) (unless (= (offset) (last down)) (array/push down (offset))))
    (check (>= (length down) 3) (string/format "the guide pages %j" down))
    (each i (range 1 (length down))
      (check (>= (* 2 (- (down i) (down (dec i)))) fits)
             (string/format "PgDn %j moves under half of a %d-row window" down fits)))
    (def up @[(offset)])
    (for _ 0 12 (press model :page-up) (unless (= (offset) (last up)) (array/push up (offset))))
    (check (deep= up (reverse down)) (string/format "PgDn %j, PgUp %j" down up))
    (press model :escape)))

(deftest "gateway setup: Telegram's own guide at 56x18 ends its first window between whole steps, and PgDn shows no row twice"
  (def guide (string "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config;"
                     " for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group;"
                     " send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."))
  (def saved channel-setup/make-call)
  (set channel-setup/make-call
       (fn [model] (fn [method path body]
                     (cond
                       (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-telegram" "on" true}]}
                       (and (= method "GET") (= path "/api/gateway/config"))
                       @{"sections" @[@{"key" "channels.telegram" "path" @["channels" "telegram"] "check" true "enabled" true
                                        "guide" guide
                                        "secret" @{"noun" "token" "env" "token_env" "file" "token_file"} "fields" @[]}]}
                       (error (string "no stub for " method " " path))))))
  (defer (set channel-setup/make-call saved)
    (def model (session-model 56 18))
    (channel-setup/open-channel-setup model "telegram")
    (settle model |(and $ ($ :input-label)))
    (defn shown [] (frame/compose-frame model)
      (seq [r :in (dialog/summary-shown (dialog/current model))
            :let [t (string/trim (string/join (map |(get $ :text "") r)))]
            :unless (or (empty? t) (string/has-prefix? "…" t))] t))
    (def one (shown))
    (press model :page-down)
    (def two (shown))
    (def text (string/format "page 1 %j\npage 2 %j" one two))
    (check (not (find |(string/find "group" $) one)) (string/format "page 1 stops before step 2\n%s" text))
    (check (find |(string/has-prefix? "2. " $) two) (string/format "page 2 opens on step 2\n%s" text))
    (check (not (find |(index-of $ one) two)) (string/format "no row on both pages\n%s" text))
    (press model :escape)))

(deftest "gateway setup: at 30x10 Discord's refused token shows why first, over the line saying the channel is on"
  (def saved channel-setup/make-call)
  (def organism (discord-organism))
  (set channel-setup/make-call
       (fn [model]
         (fn [method path body]
           (cond
             (= path "/api/gateway/config/probe")
             @{"text" (string "bot token: unauthorized (401): the token is wrong or revoked; reset it on the Bot page"
                              " of the developer portal and save the new one")}
             (and (= method "POST") (= path "/api/gateway/config")) @{}
             (organism method path body)))))
  (defer (set channel-setup/make-call saved)
    (def model (frame-model 30 10))
    (channel-setup/open-channel-setup model "discord")
    (settle model |(and $ ($ :input-label)))
    (type-string model "abc")
    (press model :enter)
    (settle model |(and $ (find |(= "Paste another token" ($ :label)) (or ($ :rows) []))))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def text (string/join rows "\n"))
    (check (rows-carry? rows "unauthorized") (string "the refusal shows without pgdn:\n" text))
    (check (rows-carry? rows "Paste another token") (string "the row stays:\n" text))
    (press model :escape)))

(deftest "logout with no account signed in, at 60 columns, says the whole line and its way to /login on two rows"
  (set account-login/api-call (fn [model method path body then] (then model @{"signed_in" false "machine_linked" false})))
  (def model (frame-model 60 24))
  (frame/run-slash model "/logout")
  (def shown (string/join (map |(string/trimr (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
  (check (string/find "nothing to sign out of; /login signs in" (string/join (filter |(not (empty? $)) (string/split " " shown)) " "))
         (string "not cut:\n" shown))
  (check (not (string/find "sign…" shown)) (string "no cut word:\n" shown)))

(deftest "connect: on a narrow panel the API key step reads to its end, how the key is kept included"
  (configure {})
  (each [w h] [[30 10] [30 12] [36 10]]
    (each p ["google" "openai" "anthropic" "openrouter"]
      (def model (frame-model w h))
      (models/open-connect-dialog model (fn [model p] nil))
      (choose model p)
      (def shown (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
      (check (string/find ((dialog/current model) :input-context) shown) (string/format "%s %dx%d: %s" p w h shown))
      (press model :escape)
      (press model :escape))))

(deftest "gateway setup: Enter on the empty field after a refused token says that alone, the older refusal gone"
  (def saved channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (slack-organism)))
  (defer (set channel-setup/make-call saved)
    (each [w h] [[80 24] [30 10]]
      (def model (frame-model w h))
      (channel-setup/open-channel-setup model "slack")
      (settle model |(and $ ($ :input-label)))
      (type-string model "abc")
      (press model :enter)
      (settle model |(and $ ($ :input-label) (frame-carries? model "That is not a bot")))
      (check (frame-carries? model "That is not a bot") (string w "x" h ": the token is refused"))
      (press model :enter)
      (check (frame-carries? model "Paste the bot token") (string w "x" h ": the empty Enter is refused"))
      (check (not (frame-carries? model "That is not a bot"))
             (string w "x" h ": one refusal at a time\n" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")))
      # The next keystroke takes it back.
      (type-string model "x")
      (check (not (frame-carries? model "Paste the bot token")) (string w "x" h ": an edit clears it"))
      (check (frame-carries? model "Bot token  *") "the field takes the typing")
      (press model :escape))))

(deftest "connect: the key step's title names the provider on a narrow panel, a refusal under the field included"
  (configure {})
  (each [w h] [[28 10] [30 12] [32 12] [34 12]]
    (each name ["openai" "openrouter"]
      (def model (session-model w h))
      (models/open-connect-dialog model (fn [model p] nil))
      (choose model name)
      (press model :enter)
      (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (check (rows-carry? rows (string "Connect " name)) (string w "x" h ":\n" (string/join rows "\n")))
      (press model :escape)
      (press model :escape))))

(deftest "setup: a step stays while its pick is saved, taken once, and a walk left meanwhile is not pulled on"
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (def held @[])
  (set models/api-call (fn [model method path body then]
                         (if (and (= method "POST") (or (string/has-suffix? "/model" path) (string/has-suffix? "/effort" path)))
                           (array/push held |(surface model method path body then))
                           (surface model method path body then))))
  (defer (set models/api-call surface)
    (def model (frame-model 100 30))
    (defn release [] (def out (array/slice held)) (array/clear held) (each f out (f)))
    (defn at [step] (string/find (string "step " step "/") (context model)))
    (frame/run-slash model "/setup")
    (unless (string/find "Choose provider" (context model)) (press model :escape))
    (choose model "loop")
    (choose model "large")
    (check (string/find "Choose model" (context model)) (string "the step stays: " (context model)))
    (press model :enter)
    (check (= 1 (length held)) "Enter again saves nothing more")
    (release)
    (check (string/find "Choose reasoning effort" (context model)) (context model))
    (choose model "high")
    (check (string/find "Choose reasoning effort" (context model)) "and so does the effort's")
    (press model :left)
    (check (string/find "Choose model" (context model)) (context model))
    (release)
    (check (string/find "Choose model" (context model)) (string "left, its answer opens nothing: " (context model)))
    (choose model "large")
    (press model :escape)
    (def there (context model))
    (release)
    (check (= there (context model)) (string there " -> " (context model)))))

(deftest "channel setup: a token of blanks is refused as an empty one is"
  (def model (frame-model 100 30))
  (def setup @{:step :token :channel "telegram" :cells @[] :done @[] :check @[]})
  (def replies @[])
  (def was channel-setup/make-call)
  (set channel-setup/make-call (fn [model] (fn [& args] (array/push replies args) @{})))
  (dialog/set-dialog model (channel-setup/step-dialog model setup))
  (type-string model "   ")
  (press model :enter)
  (check (frame-carries? model "Paste the token first") (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (empty? replies) "nothing is sent")
  (set channel-setup/make-call was))

(defn panel-text [model]
  "The frame's words, a wrapped line's joined."
  (string/join (util/words (string/join (map mouse/plain-frame-row (frame/compose-frame model)) " ")) " "))
(defn panel-says? [model text] (string/find text (panel-text model)))
(defn connect-row [model name] (find |(= name ($ :value)) ((dialog/current model) :rows)))
(defn highlight [model name]
  (put (dialog/current model) :selection (find-index |(= name ($ :value)) (dialog/picker-visible-rows (dialog/current model)))))

(deftest "connect: F2 replaces a saved key, the old one kept until the new one is taken"
  (configure {"providers" {"swap" {"sdk" "openai" "base_url" "https://swap.invalid/v1"}}})
  (account/save-provider-api-key "swap" "made-up-old")
  (set models/key-check (fn [name spec key] (case key "made-up-new" [:ok] "made-up-any" [:unchecked] [:refused "(HTTP 401)"])))
  (defer (do (set models/key-check models/check-key) (account/save-provider-api-key "swap" nil))
    (def model (frame-model))
    (models/open-connect-dialog model nil)
    (highlight model "swap")
    (check (panel-says? model "f2 replace key") "the row says how")
    (check (panel-says? model "del remove key"))
    (press model :f2)
    (check (= "API key" ((dialog/current model) :input-label)) "the key is asked for")
    (type-string model "made-up-bad")
    (press model :enter)
    (check (panel-says? model "swap refused the key (HTTP 401)"))
    (check (= "made-up-old" (secrets/saved-key "swap")) "a refused key leaves the old one")
    (choose model "Try another key")
    (type-string model "made-up-new")
    (press model :enter)
    (check (= "made-up-new" (secrets/saved-key "swap")))
    (check (panel-says? model "swap: key saved"))
    (models/open-connect-dialog model nil)
    (highlight model "swap")
    (press model :f2)
    (type-string model "made-up-any")
    (press model :enter)
    (check (panel-says? model "swap: key saved; swap lists its models whatever the key, so the key was not checked")
           (panel-text model))))

(deftest "connect: Delete takes a saved key out, asked first"
  (configure {"providers" {"gone" {"sdk" "openai" "base_url" "https://gone.invalid/v1"}}})
  (account/save-provider-api-key "gone" "made-up-key")
  (def model (frame-model))
  (models/open-connect-dialog model (fn [model p] nil))
  (def list-dialog (dialog/current model))
  (highlight model "gone")
  (press model :delete)
  (check (panel-says? model "Remove gone's key?"))
  (check (= false (dialog/picker-highlighted-value (dialog/current model))) "Keep it is first")
  (press model :enter)
  (check (= "made-up-key" (secrets/saved-key "gone")) "kept")
  (check (= list-dialog (dialog/current model)) "back on the list")
  (press model :delete)
  (press model :escape)
  (check (= "made-up-key" (secrets/saved-key "gone")) "Esc keeps it")
  (check (= list-dialog (dialog/current model)))
  (press model :delete)
  (choose model "Remove the key")
  (check (nil? (secrets/saved-key "gone")) "gone")
  (check (panel-says? model "gone: key removed"))
  (check (= list-dialog (dialog/current model)))
  (check (= "gone" (dialog/picker-highlighted-value list-dialog)) "still on its row")
  (check (nil? ((connect-row model "gone") :badge)) "no longer connected")
  (press model :delete)
  (check (panel-says? model "gone has no key saved")))

(deftest "connect: a key kept elsewhere says where, and is neither replaced nor removed here"
  (configure {"providers" {"inline" {"sdk" "openai" "base_url" "https://i.invalid/v1" "api_key" "made-up-inline"}
                           "here" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (when (util/exists? (util/path-join home "auth.json")) (os/rm (util/path-join home "auth.json")))
  (os/setenv "OPENROUTER_API_KEY" "made-up-env")
  (account/save-provider-api-key "nodecode" "made-up-account")
  (defer (do (os/setenv "OPENROUTER_API_KEY" nil) (account/save-provider-api-key "nodecode" nil))
    (def model (frame-model))
    (models/open-connect-dialog model nil)
    (each [name words] [["openrouter" "openrouter's key is in OPENROUTER_API_KEY: change it where that is set"]
                        ["inline" "inline's key is api_key in config.jsonc: change it there"]
                        ["here" "here runs on this machine: it needs no key"]
                        ["nodecode" "nodecode's key is your nodecode.ai account's: /logout takes it out"]]
      (highlight model name)
      (check (not (panel-says? model "f2 replace key")) name)
      (each key [:f2 :delete]
        (press model key)
        (check (nil? ((dialog/current model) :input-label)) name)
        (check (panel-says? model words) (panel-text model))))
    (check (= "made-up-account" (secrets/saved-key "nodecode")))))

(deftest "connect: a key that cannot be saved ends the check, says why, and is saved by Try again"
  (configure {"providers" {"full" {"sdk" "openai" "base_url" "https://full.invalid/v1"}}})
  (def auth-file (util/path-join home "auth.json"))
  (util/rm-rf auth-file)
  (set models/key-check (fn [name spec key] [:ok]))
  (defer (do (set models/key-check models/check-key) (util/rm-rf auth-file))
    (each break-it [|(util/mkdirp auth-file)
                    |(spit auth-file "{ \"api_keys\": { \"openai\": { \"key\": \"made-up-keepme\" }, } }")]
      (util/rm-rf auth-file)
      (def model (frame-model))
      (var connected nil)
      (models/open-connect-dialog model (fn [model p] (set connected p)))
      (choose model "full")
      (break-it)
      (def before (unless (util/dir? auth-file) (string (slurp auth-file))))
      (type-string model "made-up-full")
      (press model :enter)
      (check (= "Key not saved" (context model)) "the check is over")
      (check (nil? ((dialog/current model) :on-tick)) "no clock runs on")
      (check (panel-says? model "full took the key, but it could not be saved"))
      (check (panel-says? model (if before "auth.json does not parse (malformed JSON at byte 55): mend it first" "auth.json cannot be read")) (panel-text model))
      (check (nil? connected))
      (when before (check (= before (string (slurp auth-file))) "the other keys are still there"))
      (util/rm-rf auth-file)
      (choose model "Try again")
      (check (= "full" connected) "saved without typing it again")
      (check (= "made-up-full" (secrets/saved-key "full"))))))

(deftest "connect: Esc while a key is checked goes back to the providers, in /models and in /setup, and says the key was not saved"
  (configure {"providers" {"slow" {"sdk" "openai" "base_url" "https://slow.invalid/v1"}}})
  (account/save-provider-api-key "slow" "made-up-old")
  (set models/key-check (fn [name spec key] [:ok]))
  (defer (do (set models/key-check models/check-key) (account/save-provider-api-key "slow" nil))
    (each walk [false true]
      (def model (frame-model))
      (if walk (setup/open-setup model) (models/open-connect-dialog model nil))
      (when (and walk (not= :connect ((dialog/current model) :kind))) (press model :escape))
      (def providers (dialog/current model))
      (check (= :connect (providers :kind)) (string "the providers: " (context model)))
      # The shell's loop: the provider's answer waits in it.
      (def box (mailbox/new))
      (put model :program @{:running true :mailbox box})
      (highlight model "slow")
      (press model :f2)
      (type-string model "made-up-new")
      (press model :enter)
      (check (panel-says? model "Asking slow whether it takes this key") (panel-text model))
      (press model :escape)
      (check (= providers (dialog/current model)) "back on the providers")
      (check (panel-says? model "slow: key not saved") (panel-text model))
      (frame/update model (mailbox/take! box))
      (check (= providers (dialog/current model)) "the answer that comes late moves nothing")
      (check (= "made-up-old" (secrets/saved-key "slow")) "the key before stands"))))

(deftest "setup: an effort whose default could not be saved holds the last page, with why"
  (configure {"providers" {"loop" {"sdk" "openai" "base_url" "http://127.0.0.1:9/v1"}}})
  (setup/decline-worlds (map |(($ :world) :name) (setup/offered-worlds)))
  (def was models/api-call)
  (set models/api-call (fn [model method path body then]
                         (if (string/has-suffix? "/effort" path)
                           (then model @{"provider" "loop" "model" "large" "shared_config" "failed" "shared_config_error" "nothing was saved, since the disk is full"})
                           (surface model method path body then))))
  (defer (set models/api-call was)
    (def model (frame-model 100 30))
    (setup/open-setup model)
    (choose model "loop")
    (choose model "large")
    (choose model "high")
    (check (= "Setup" ((dialog/current model) :title)) (context model))
    (check (panel-says? model "reasoning effort was not saved: nothing was saved, since the disk is full") (panel-text model))
    (check (not (panel-says? model "reasoning effort: high")) "not said as landed")))

(deftest "connect: an auth.json that does not parse heads the list, and is what Del, F2 and Enter say, no key asked for"
  (configure {"providers" {"held" {"sdk" "openai" "base_url" "https://held.invalid/v1"}}})
  (def auth-file (util/path-join home "auth.json"))
  (util/rm-rf auth-file)
  (def broken "{\"api_keys\": {\"held\":{\"key\":\"made-up-cut")
  (spit auth-file broken)
  (defer (util/rm-rf auth-file)
    (each width [100 60]
      (def model (frame-model width 30))
      (models/open-connect-dialog model nil)
      (def providers (dialog/current model))
      (def why "auth.json does not parse (malformed JSON at byte ")
      (def rest "), so no key saved in it is used")
      (check (and (panel-says? model why) (panel-says? model rest)) (panel-text model))
      (check (dialog/picker-highlighted-value providers) "the list opens on a provider")
      (each key [:delete :f2 :enter]
        (highlight model "held")
        (press model key)
        (check (= providers (dialog/current model)) (string key " leaves the list"))
        (check (string/find why (get-in model [:composer-status :text] "")) (string/format "%v: %j" key (get-in model [:composer-status :text])))
        (check (not (panel-says? model "has no key saved")) (panel-text model))
        (put model :composer-status nil))
      (check (not (panel-says? model "made-up")) "no part of a key is shown"))
    (check (= broken (string (slurp auth-file))) "left as it is")
    # Mended, a key is asked for again.
    (util/rm-rf auth-file)
    (def model (frame-model))
    (models/open-connect-dialog model nil)
    (check (not (panel-says? model "auth.json")) (panel-text model))
    (choose model "held")
    (check (= "API key" ((dialog/current model) :input-label)))))

(deftest "connect: removing the key of a provider in use names what runs on it, in the question and once it is gone"
  (def prov {"sdk" "openai" "base_url" "https://busy.invalid/v1" "models" [{"id" "b1" "name" "Busy One"} "b2" "b3" "b4"]})
  (defn cfg [general & more] (merge {"providers" {"busy" prov "other" (merge prov {"api_key" "made-up-other"})} "general" general} (table ;more)))
  (defn on [p mdl] {"provider" p "model" mdl})
  (defer (try (account/save-provider-api-key "busy" nil) ([_] nil))
    (each [session config used]
      [[(on "busy" "b1") (cfg {"default_model" (on "busy" "b1")}) "this session and new sessions run on Busy One"]
       [(on "busy" "b2") (cfg {"default_model" (on "other" "b1")}) "this session runs on b2"]
       [(on "other" "b2") (cfg {"default_model" (on "busy" "b2") "auxiliary_model" (on "busy" "b3")})
        "new sessions start on b2; side work runs on b3"]
       [(on "other" "b2") (cfg {"default_model" (on "other" "b1")} "failover" {"chain" [(on "busy" "b3") (on "other" "b3")]})
        "b3 is a backup"]
       [(on "other" "b2") (cfg {"default_model" (on "other" "b1")} "backup" [(on "busy" "b3") (on "busy" "b4")])
        "b3 and b4 are backups"]
       [(on "other" "b2") (cfg {"default_model" (on "other" "b1")}) nil]]
      (configure config)
      (account/save-provider-api-key "busy" "made-up-key")
      (def model (frame-model))
      (put model :target session)
      (models/open-connect-dialog model nil)
      (highlight model "busy")
      (press model :delete)
      (check (panel-says? model (string (if used (string (util/capitalized used) ". ") "Remove busy's key? ") "It is deleted from this machine")) (panel-text model))
      (choose model "Remove the key")
      (check (= (string "busy: key removed" (if used (string "; " used ": pick another model in /models") ""))
                (get-in model [:composer-status :text]))
             (string/format "%j" (get-in model [:composer-status :text])))
      (check (not (panel-says? model "made-up")) "no part of a key"))
    # A key of the environment's takes over: nothing stops, so nothing to pick.
    (configure (cfg {"default_model" (on "busy" "b1")}))
    (account/save-provider-api-key "busy" "made-up-key")
    (os/setenv "BUSY_API_KEY" "made-up-env")
    (defer (os/setenv "BUSY_API_KEY" nil)
      (def model (frame-model))
      (models/open-connect-dialog model nil)
      (highlight model "busy")
      (press model :delete)
      (choose model "Remove the key")
      (check (= "busy: key removed; busy's key is in BUSY_API_KEY: change it where that is set" (get-in model [:composer-status :text]))
             (string/format "%j" (get-in model [:composer-status :text]))))))

(deftest "logout: an account that could not be read, or a draft typed meanwhile, opens no confirm"
  (var asked nil)
  (def was account-login/api-call)
  (set account-login/api-call (fn [model method path body then] (set asked then)))
  (defer (set account-login/api-call was)
    (def model (frame-model))
    (defn said [] (get-in model [:composer-status :text]))
    (frame/run-slash model "/logout")
    (type-string model "my new draft")
    (asked model @{:error "the connection was lost before it answered"})
    (check (nil? (dialog/current model)) "nothing is asked of an account not known")
    (check (= "Could not read the account: the connection was lost before it answered" (said)) (said))
    (type-string model " goes on")
    (check (= "my new draft goes on" (editor/value (model :editor))) (editor/value (model :editor)))
    (asked model @{"signed_in" true "machine_linked" true})
    (check (nil? (dialog/current model)) "nor does a late one cover the draft")
    (check (= "The account is read: /logout opens the sign-out" (said)) (said))
    (check (= "my new draft goes on" (editor/value (model :editor))) (editor/value (model :editor)))
    (editor/reset (model :editor))
    (frame/run-slash model "/logout")
    (asked model @{"signed_in" true "machine_linked" true})
    (check (= :sign-out (get (dialog/current model) :kind)) "over a free shell it asks")))

(deftest "/themes: a themes.json that does not parse, or one bad entry in it, leaves every other theme to pick"
  (def file (util/path-join home "themes.json"))
  (def was (or themes/engaged-name (themes/configured-theme-name)))
  (defer (do (os/rm file) (themes/engage-theme :name was :user-document false) (themes/save-theme-selection nil))
    (def model (frame-model))
    (defn said [] (get-in model [:composer-status :text]))
    (spit file `{"themes": [{`)
    (frame/run-slash model "/themes")
    (check (= 4 (count |($ :value) (get (dialog/current model) :rows []))) "the built-in four")
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "themes.json cannot be read (malformed JSON at byte 13" screen) screen)
    (check (string/find "the built-in themes" screen) screen)
    (choose model "Komorebi")
    (check (= "Theme: Komorebi" (said)) (said))
    (check (= "Komorebi" themes/engaged-name))
    (frame/run-slash model "/themes Mine")
    (check (string/find "themes.json cannot be read" (said)) (said))
    (editor/reset (model :editor))
    (spit file `{"themes": [{"name": 5}, 7, {"name": "Mine"}]}`)
    (frame/run-slash model "/themes")
    (check (= 5 (length ((dialog/current model) :rows))) "nothing heads a list that reads")
    (choose model "Mine")
    (check (= "Theme: Mine" (said)) (said))
    (frame/run-slash model "/themes")
    (choose model "Hello Kitty Lo-Fi")
    (check (= "Theme: Hello Kitty Lo-Fi" (said)) (said))))

(finish)
