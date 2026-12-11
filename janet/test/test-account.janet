# test-account.janet -- the nodecode.ai account against a local stand-in:
# the claim and its checks, the wait, the grant saved (key, free key,
# providers, default model, machine link), the meter's words, sign-out (the
# account told, the key and link gone), the transport's reasons, and the
# login / logout / machine verbs of the built program.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/account)
(import /test/http-mock)

(def home (scratch-home "account"))
(each v ["NODECODE_API_KEY" "NODECODE_FREE_API_KEY" "DISPLAY" "WAYLAND_DISPLAY"] (os/setenv v nil))
(def auth-file (util/path-join home "auth.json"))
(defn read-auth [] (json/decode (slurp auth-file)))

(def request-id "0123abcd-0000-4000-8000-00000000beef")
# What the stand-in answers: each poll pops a state, the last one stays.
(def world @{:polls @["waiting" "linked"] :usage nil :deleted 0 :delete-status 200 :claim nil})
(var url nil)
(defn- grant []
  @{"state" "linked" "provider" "nodecode" "api_key" "nk-account" "base_url" (string url "/v1")
    "free_api_key" "fk-free" "name" "test-box"})
(def server
  (http-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (and (= "POST" (req :method)) (= "/api/link" path))
        (do (put world :claim (req :json))
          [200 (or (world :claim-reply)
                   {"request" request-id "poll" "poll-secret" "code" "ABCD-EFGH"
                    "confirm" "https://nodecode.ai/link/ABCD" "expires_in" 600 "every" 1})])
        (and (= "GET" (req :method)) (= path (string "/api/link/" request-id)))
        (if (not= "Bearer poll-secret" (get-in req [:headers "authorization"]))
          [401 {"error" "bad poll"}]
          (let [polls (world :polls)
                st (first polls)]
            (when (> (length polls) 1) (array/remove polls 0))
            (if (= st "linked") [200 (grant)] [200 {"state" st}])))
        (and (= "DELETE" (req :method)) (= path (string "/api/link/" request-id)))
        (do (++ (world :deleted)) [(world :delete-status) {}])
        (= path "/v1/models") [200 {"data" [{"id" "embed-1" "kind" "embedding"} {"id" "nc-lead" "kind" "chat"}]}]
        (= path "/v1/usage")
        (if (= (get-in req [:headers "authorization"]) "Bearer nk-account")
          [200 (or (world :usage) {"object" "usage" "pays" "balance" "balance" [{"currency" "usd" "micros" 12400000}]})]
          [200 {"object" "usage" "pays" "free"}])
        [404 {"error" "no route"}]))))
(set url (server :url))
(os/setenv "NODECODE_ACCOUNT_URL" url)

(defn reset []
  (when (util/exists? auth-file) (os/rm auth-file))
  (write-config home {})
  (config/invalidate)
  (put world :polls @["waiting" "linked"])
  (put world :claim-reply nil)
  (put world :deleted 0)
  (put world :delete-status 200)
  (put account/state :usage nil) (put account/state :free nil) (put account/state :login nil))

(def no-wait (fn [_] nil))

(deftest "a mode word names an offered mode"
  (check (= "api" (account/mode-word "2")))
  (check (= "api" (account/mode-word " credits ")))
  (check (nil? (account/mode-word "subscription")) "no plan is sold: subscription is not offered")
  (check (account/own-provider? "NodeCode-Free")))

(deftest "a claim carries the machine's facts and is checked"
  (reset)
  (def c (account/claim nil "api" account/login-request))
  (def sent (world :claim))
  (check (= :null (get sent "code" :null)) "no code: null")
  (check (= "api" (sent "login")))
  (check (= 2 (sent "keys")))
  (check (every? (map |(string? (sent $)) ["host" "os" "arch" "release"])))
  (check (= request-id (c :id)))
  (check (= "ABCD-EFGH" (c :code)))
  (put world :claim-reply {"request" "short" "poll" "p" "code" "c" "confirm" "https://x" "expires_in" 60 "every" 1})
  (def e (try (do (account/claim nil "api" account/login-request) nil) ([e] e)))
  (check (= "nodecode.ai answered with an invalid account claim; nothing was saved." (account/error-text e)))
  (put world :claim-reply {"request" request-id "poll" "p" "code" "c" "confirm" "http://plain" "expires_in" 60 "every" 1})
  (check (try (do (account/claim nil "api" account/login-request) false) ([_] true)) "a confirm page must be https"))

(deftest "the wait answers the linked reply, and says a refusal"
  (reset)
  (def c (account/claim nil "api" account/login-request))
  (def r (account/await c :wait no-wait))
  (check (= "nk-account" (r "api_key")))
  (put world :polls @["refused"])
  (def e (try (do (account/await c :wait no-wait) nil) ([e] e)))
  (check (= "Account login was refused on nodecode.ai; nothing was saved." e))
  (put world :polls @["expired"])
  (def e2 (try (do (account/await c :wait no-wait :again "/login") nil) ([e] e)))
  (check (= "Account login code expired; run /login again." e2))
  (put world :polls @["gone"])
  (check (string/find "already collected" (try (do (account/await c :wait no-wait) "") ([e] e)))))

(deftest "a sign-in saves the keys, wires the providers, picks the lead model"
  (reset)
  (def said @"")
  (def name (account/login nil :mode "api" :wait no-wait :output |(buffer/push said $) :open (fn [_] nil)))
  (check (= "test-box" name))
  (def auth (read-auth))
  (check (= "nk-account" (get-in auth ["api_keys" "nodecode" "key"])))
  (check (= "nodecode" (get-in auth ["api_keys" "nodecode" "provider"])))
  (check (= "fk-free" (get-in auth ["api_keys" "nodecode-free" "key"])))
  (check (= request-id (get-in auth ["machine_link" "request"])))
  (check (= "poll-secret" (get-in auth ["machine_link" "poll"])))
  (config/invalidate)
  (check (= "openai-completions" (config/get-in ["providers" "nodecode" "sdk"])))
  (check (= (string url "/v1") (config/get-in ["providers" "nodecode-free" "base_url"])))
  (check (deep= ["nodecode" "nc-lead"] (account/model-pin)) "the lead chat model became the default")
  (def text (string said))
  (check (string/find "Open this page in a browser" text))
  (check (string/find "Code: ABCD-EFGH" text))
  (check (string/find "Signed in on test-box. Account key and free key saved to" text))
  (check (string/find "API credit: $12.40" text))
  (check (string/find "Paying with: API credit" text))
  (check (string/find "Free key: Cyber v1" text))
  (check (string/find "Default model: nodecode nc-lead. Run nodecode to start." text))
  (check (= ["nk-account" (string url "/v1")] (account/credential)))
  (check (unless util/windows? (= "rw-------" (os/stat auth-file :permissions))) "auth.json is 0600"))

(deftest "a grant off https is refused, nothing saved"
  (reset)
  (def e (try (do (account/login-save {"provider" "nodecode" "api_key" "k" "base_url" "http://example.com/v1"}) nil)
           ([e] e)))
  (check (= "nodecode.ai answered with an invalid account grant; nothing was saved." e))
  (check (not (util/exists? auth-file))))

(deftest "the meter reads each kind of account"
  (check (deep= ["Credit" "$12.40" "success"]
                (account/meter {"pays" "balance" "balance" [{"currency" "usd" "micros" 12400000}]})))
  (check (deep= ["Unlimited" "∞" "success"] (account/meter {"pays" "house"})))
  (check (deep= ["Pro" "41.2k" "success"]
                (account/meter {"pays" "plan" "plan" {"name" "pro" "left" 41234 "requests" 50000}})))
  (check (deep= ["Pro" "100" "tool"]
                (account/meter {"pays" "plan" "plan" {"name" "pro" "left" 100 "requests" 50000}})))
  (check (deep= ["nodecode.ai" "no credit" "danger"] (account/meter {})))
  (check (= "€3.50" (account/money ["EUR" 3500000])))
  (check (= "Pro plan: 41,234 of 50,000 requests left, ends Nov 3"
            ((account/usage-lines {"plan" {"name" "pro" "left" 41234 "requests" 50000 "ends_at" "2026-11-03T00:00:00Z"}}) 0))))

(deftest "the read model and its text"
  (reset)
  (check (= "Not signed in to nodecode.ai: /login signs in" (account/account-text (account/account-json))))
  (account/login nil :mode "api" :wait no-wait :output (fn [_] nil) :open (fn [_] nil))
  (def j (account/account-json :fresh true))
  (check (j "signed_in"))
  (check (= "Credit" (get-in j ["meter" "label"])))
  (check (= "Free key" (get-in j ["free" "label"])))
  (check (string/find "API credit: $12.40" (account/account-text j))))

(deftest "sign-out tells the account, takes the keys and the link"
  (reset)
  (account/login nil :mode "api" :wait no-wait :output (fn [_] nil) :open (fn [_] nil))
  (def [text out] (account/logout))
  (check out)
  (check (= 1 (world :deleted)) "the account was told (DELETE /api/link/<id>)")
  (check (string/has-prefix? "Signed out of nodecode.ai: this machine's key is ended on the account" text))
  (check (string/find "the default model needs /login or /models" text))
  (def auth (read-auth))
  (check (nil? (get-in auth ["api_keys" "nodecode"])))
  (check (nil? (get-in auth ["api_keys" "nodecode-free"])))
  (check (nil? (auth "machine_link")))
  (check (nil? (account/credential)))
  (check (deep= ["Not signed in to nodecode.ai: nothing to sign out of" false] (account/logout)))
  (account/login nil :mode "api" :wait no-wait :output (fn [_] nil) :open (fn [_] nil))
  (put world :delete-status 410)
  (check (string/has-prefix? "Signed out of nodecode.ai: the account had signed this machine out already" ((account/logout) 0)))
  (account/login nil :mode "api" :wait no-wait :output (fn [_] nil) :open (fn [_] nil))
  (put world :delete-status 500)
  (check (string/has-prefix? "Signed out here, but nodecode.ai was not told (" ((account/logout) 0))))

(deftest "a host nothing listens at is named"
  (def e (try (do (account/exchange "GET" "http://127.0.0.1:1/x" nil 5 100) nil) ([e] e)))
  (check (account/upstream-error? e))
  (check (e :unsent) "a refused connection never left this machine")
  (check (string/find "127.0.0.1:1" (account/error-text e))))

(defn nc [& args]
  (util/run [;(bin) ;args] :env (merge (os/environ) {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""
                                                    "NODECODE_ACCOUNT_URL" url})))

(deftest "the verbs: machine link, logout, and their refusals"
  (reset)
  (put world :polls @["linked"])
  # The stand-in runs in this process: util/run waits on the loop, so it answers.
  (def r (nc "machine" "link" "ABCD"))
  (check (= 0 (r :code)) (string "machine link exits 0: " (r :err)))
  (check (= "ABCD" (get-in world [:claim "code"])) "the code was claimed")
  (check (nil? (get-in world [:claim "login"])) "a link names no login mode")
  (check (string/find "Linked as test-box. Account key saved to" (r :out)))
  (def r2 (nc "logout"))
  (check (string/has-prefix? "Signed out of nodecode.ai: this machine's key is ended on the account" (r2 :out)))
  (def r1 (nc "login" "CODE1"))
  (check (and (= 2 (r1 :code)) (string/find "a code from the Machines page is nodecode machine link CODE1" (r1 :err))))
  (check (string/find "there is no --subscription" ((nc "login" "--subscription") :err)))
  (check (string/find "logout takes no argument" ((nc "logout" "now") :err)))
  (check (string/find "machine takes one verb" ((nc "machine" "unlink") :err)))
  (check (string/find "at most one CODE" ((nc "machine" "link" "a" "b") :err)))
  (check (string/find "Takes the account's key out" ((nc "logout" "--help") :out))))

((server :close))
(finish)
