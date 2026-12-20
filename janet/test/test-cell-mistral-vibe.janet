# test-cell-mistral-vibe.janet -- the mistral-vibe cell end to end: the
# console's sign-in (open, poll, exchange, whoami), the key it saves, the
# key a round sends and the relay's effort vocabulary, against a local
# server standing in for the console and the relay.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/sys)
(import /nodecode/account)

(def home (scratch-home "cell-mistral-vibe"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "MISTRAL_VIBE_API_KEY" nil)
(os/setenv "MISTRAL_API_KEY" "mistral-key-never-sent")
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(def sse (string "data: " (json/encode {"choices" [{"delta" {"content" "hi from vibe"}}]}) "\n\n"
                 "data: " (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]
                                        "usage" {"prompt_tokens" 3 "completion_tokens" 2}}) "\n\n"
                 "data: [DONE]\n\n"))

# what the console answers: :polls pops a status per poll (pending first);
# :elsewhere sends the sign-in off the console's origin
(def console @{:polls @[] :elsewhere false})
(var url nil)
(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (= p "/api/vibe/sign-in")
        {:status 200 :body (json/encode {"sign_in_url" (if (console :elsewhere) "https://elsewhere.example/x" (string url "/vibe?process=p1"))
                                         "poll_url" (string url "/api/vibe/poll/p1")
                                         "process_id" "p1" "expires_at" "2030-01-01T00:00:00Z"})}
        (= p "/api/vibe/poll/p1")
        (let [s (or (array/pop (console :polls)) "completed")]
          {:status 200 :body (json/encode (if (= s "completed") {"status" "completed" "exchange_token" "tok"} {"status" s}))})
        (= p "/api/vibe/sign-in/p1/exchange") {:status 200 :body (json/encode {"api_key" "sk-minted"})}
        (= p "/api/vibe/whoami") {:status 200 :body (json/encode {"name" "vibe-user"})}
        (= p "/v1/chat/completions") {:status 200 :headers {"content-type" "text/event-stream"} :body sse}
        {:status 404 :body "no"}))))
(set url (server :url))

(defn requests-to [path] (filter |(= path ($ :path)) (server :requests)))

(def cell (cells/install "mistral-vibe"))
(defn env [] (get-in cells/state [:cells "mistral-vibe" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["mistral-vibe"] nil)
  (config/set-in! ["mistral-vibe"] {"base_url" (string url "/v1")})
  (cells/reload-cell "mistral-vibe")
  (def ep (cell-fn "endpoints"))
  (put ep :console url)
  (put ep :poll-seconds 0.05)
  (get-in cells/state [:cells "mistral-vibe" :status]))

(defn run [line] (cells/command-answer "mistral-vibe" line nil))
(defn saved [] (get-in (config/auth) ["api_keys" "mistral-vibe"]))

(defn round [model effort]
  (def t (provider/target {"provider" "mistral-vibe" "model" model "effort" effort}))
  (put t "key" (provider/credential "mistral-vibe" (t "spec")))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (def req (last (requests-to "/v1/chat/completions")))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers mistral-vibe with its rows"
  (check (= :loaded (start)) (get-in cells/state [:cells "mistral-vibe" :error]))
  (def spec (get (provider/providers) "mistral-vibe"))
  (check (= "openai-completions" (spec "sdk")))
  (check (= (string url "/v1") (spec "base_url")))
  (check (find |(= "mistral-vibe-cli-latest" ($ "id")) (spec "models")) "the fallback model is offered")
  (check (find |(= "zai-glm-5-2" ($ "id")) (spec "models")))
  (check (not (index-of "mistral-vibe" (provider/connected-provider-ids))) "not connected with no key"))

(deftest "the key: its own variable, never MISTRAL_API_KEY, a saved key first"
  (def spec (get (provider/providers) "mistral-vibe"))
  (check (= "public" (provider/credential "mistral-vibe" spec)) "no other vendor's key")
  (os/setenv "MISTRAL_VIBE_API_KEY" "sk-vibe")
  (check (= "sk-vibe" (provider/credential "mistral-vibe" spec)))
  (check (index-of "mistral-vibe" (provider/connected-provider-ids)))
  (account/save-provider-api-key "mistral-vibe" "sk-saved")
  (check (= "sk-saved" (provider/credential "mistral-vibe" spec)) "a key /connect saved answers first")
  (account/save-provider-api-key "mistral-vibe" nil)
  (os/setenv "MISTRAL_VIBE_API_KEY" nil)
  (check (string/find "no key yet" ((run "status") :text))))

(deftest "the PKCE challenge is RFC 7636's"
  (check (= "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
            (signin/base64url (sys/sha256 "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")))))

(deftest "/mistral-vibe login: open, poll until completed, exchange, keep the key"
  (account/save-provider-api-key "other" "k")
  (array/push (console :polls) "completed" "pending")
  (def a ((run "login") :text))
  (check (string/find (string url "/vibe?process=p1") a) a)
  (check (wait-until saved 5) "the key is saved")
  (check (= "sk-minted" ((saved) "key")))
  (check (= "k" (get-in (config/auth) ["api_keys" "other" "key"])) "every other key is kept")
  (def open (json/decode ((first (requests-to "/api/vibe/sign-in")) :body)))
  (check (= "S256" (open "code_challenge_method")))
  (def ex (json/decode ((last (requests-to "/api/vibe/sign-in/p1/exchange")) :body)))
  (check (= "tok" (ex "exchange_token")))
  (check (= 64 (length (ex "code_verifier"))) "48 random bytes, base64url")
  (check (= (open "code_challenge") (signin/base64url (sys/sha256 (ex "code_verifier")))) "the verifier behind the challenge")
  (check (= 2 (length (requests-to "/api/vibe/poll/p1"))) "polled until completed")
  (check (= "Bearer sk-minted" (get-in (last (requests-to "/api/vibe/whoami")) [:headers "authorization"])))
  (check (wait-until |(nil? (signin/waiting "mistral-vibe")) 5))
  (check (string/find "a key is set (sk-m...)" ((run "status") :text))))

(deftest "a round sends the key and clamps a GLM effort down to the relay's set"
  (def [r req body] (round "zai-glm-5-3" "medium"))
  (check (string/find "hi from vibe" (string/format "%j" r)))
  (check (= "Bearer sk-minted" (get-in req [:headers "authorization"])))
  (check (= "low" (body "reasoning_effort")) (req :body)))

(deftest "medium is kept where the relay takes it; an unverified model is sent none"
  (def [_ _ body] (round "zai-glm-5-2" "medium"))
  (check (= "medium" (body "reasoning_effort")))
  (def [_ req body] (round "mistral-vibe-cli-latest" "medium"))
  (check (nil? (body "reasoning_effort")) (req :body))
  (def [_ _ body] (round "zai-glm-5" "xhigh"))
  (check (= "max" (body "reasoning_effort")) "the vendor top tier reads max"))

(deftest "the clamp never escalates"
  (def clamp (cell-fn "clamp-relay-effort"))
  (check (= "max" (clamp "xhigh" ["low" "high" "max"])))
  (check (= "high" (clamp "high" ["low" "high" "max"])))
  (check (= "low" (clamp "minimal" ["low" "high"])))
  (check (= "low" (clamp "medium" ["low" "high" "max"])))
  (check (= "medium" (clamp "medium" ["low" "medium" "high" "max"]))))

(deftest "/mistral-vibe logout forgets the key; typed alone it answers its panel"
  (check (string/find "the saved key is gone" ((run "logout") :text)))
  (check (nil? (saved)))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "no key yet" (p :text)))
  (check (string/find "/mistral-vibe login" (string/format "%j" (p :dialog))))
  (check (string/has-prefix? "/mistral-vibe has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a denied sign-in keeps nothing"
  (array/push (console :polls) "denied")
  (run "login")
  (check (wait-until |(nil? (signin/waiting "mistral-vibe")) 5))
  (check (nil? (saved))))

(deftest "a sign-in that leaves the console is refused before anything opens"
  (put console :elsewhere true)
  (check (string/find "not its own" ((run "login") :text)))
  (put console :elsewhere false)
  (def ok? (cell-fn "console-url?"))
  (check (not (ok? "https://elsewhere.example/x")))
  (check (ok? (string url "/api/vibe/sign-in")))
  (check (not (ok? (string url "/x#frag"))))
  (check (not ((cell-fn "process-id?") "../etc")))
  (check (nil? (saved))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "mistral-vibe")
  (check (nil? (get (provider/providers) "mistral-vibe"))))

((server :stop))
(finish)
