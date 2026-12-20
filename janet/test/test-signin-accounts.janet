# test-signin-accounts.janet -- several accounts of one provider
# (signin.janet's accounts): the one in use is oauth_tokens.<id> as every
# reader expects, the rest wait under oauth_accounts.<id>; add, switch,
# rename, sign out of and delete them, and /<cell> accounts over it all.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/signin)

(def home (scratch-home "signin-accounts"))
(def path (paths/auth-path))

(defn store [] (json/decode (slurp path)))
(defn token [e] (when e (e "access_token")))
(defn names [] (map |($ :name) (signin/accounts "acme")))
(defn refused [f] (try (do (f) nil) ([e] (signin/failure-text e))))

(deftest "one account, kept as ever"
  (check (empty? (signin/accounts "acme")))
  (check (nil? (signin/account-in-use "acme")))
  (signin/save "acme" @{"access_token" "tok-1"})
  (check (= "tok-1" (get-in (store) ["oauth_tokens" "acme" "access_token"])))
  (check (nil? (get-in (store) ["oauth_tokens" "acme" "account_name"])) "an unnamed account writes no name")
  (check (nil? ((store) "oauth_accounts")) "no other account, no oauth_accounts")
  (check (= "default" (signin/account-in-use "acme")))
  (check (deep= @["default"] (names))))

(deftest "a second account: added signed out, signed in, switched between"
  (check (= :new (signin/use-account "acme" "work")))
  (check (nil? (signin/entry "acme")) "the new account in use holds no token yet")
  (check (= "tok-1" (get-in (store) ["oauth_accounts" "acme" "default" "access_token"])) "the first one waits")
  # the provider's own sign-in fills the account in use, not knowing its name
  (signin/save "acme" @{"access_token" "tok-work" "refresh_token" "r"})
  (check (= "work" (get-in (store) ["oauth_tokens" "acme" "account_name"])) "the sign-in keeps the name")
  (check (= "tok-work" (token (signin/entry "acme"))))
  (check (deep= @["work" "default"] (names)) "the one in use first")
  (check (= :switched (signin/use-account "acme" "default")))
  (check (= "tok-1" (token (signin/entry "acme"))))
  (check (= "default" (get-in (store) ["oauth_tokens" "acme" "account_name"])))
  (check (= :already (signin/use-account "acme" "default")))
  (check (= :switched (signin/use-account "acme" "work")))
  (check (= "tok-work" (token (signin/entry "acme")))))

(deftest "a refresh that lands after a switch goes back to its own account"
  (def held (signin/entry "acme"))
  (signin/use-account "acme" "default")
  (signin/save "acme" (merge held {"access_token" "tok-work-2"}))
  (check (= "tok-1" (token (signin/entry "acme"))) "the account in use is untouched")
  (check (= "tok-work-2" (get-in (store) ["oauth_accounts" "acme" "work" "access_token"])))
  (signin/use-account "acme" "work"))

(deftest "rename, sign out, delete"
  (signin/rename-account "acme" "default" "personal")
  (check (deep= @["work" "personal"] (names)))
  (signin/rename-account "acme" "work" "job")
  (check (= "job" (signin/account-in-use "acme")))
  (check (refused |(signin/rename-account "acme" "job" "personal")) "a name taken is refused")
  (check (refused |(signin/rename-account "acme" "nobody" "x")) "an unknown account is refused")
  (check (refused |(signin/use-account "acme" "two words")) "a name with a space is refused")
  (check (= :waiting (signin/sign-out-account "acme" "personal")))
  (def personal (find |(= "personal" ($ :name)) (signin/accounts "acme")))
  (check (not (personal :signed-in)) "signed out, its name kept")
  (check (= :in-use (signin/sign-out-account "acme" "job")))
  (check (nil? (signin/entry "acme")))
  (check (= "job" (signin/account-in-use "acme")) "the name stays in use")
  # a cell's own logout is a sign-out of the account in use
  (signin/save "acme" @{"access_token" "tok-job"})
  (signin/save "acme" nil)
  (check (= "job" (signin/account-in-use "acme")))
  (check (deep= [:waiting nil] (signin/delete-account "acme" "personal")))
  (check (deep= @["job"] (names)))
  (signin/use-account "acme" "spare")
  (signin/save "acme" @{"access_token" "tok-spare"})
  (check (deep= [:in-use "job"] (signin/delete-account "acme" "spare")) "the next one is put in use")
  (check (= "job" (signin/account-in-use "acme")))
  (check (deep= [:in-use nil] (signin/delete-account "acme" "job")))
  (check (empty? (signin/accounts "acme")) "the last one deleted, nothing is kept")
  (check (nil? (get-in (store) ["oauth_tokens" "acme"]))))

(deftest "every other field of auth.json is kept"
  (def auth (store))
  (put auth "api_keys" @{"openai" "sk-kept"})
  (spit path (json/encode auth))
  (signin/save "acme" @{"access_token" "a"})
  (signin/use-account "acme" "b")
  (signin/delete-account "acme" "b")
  (check (= "sk-kept" (get-in (store) ["api_keys" "openai"])))
  (check (= "a" (token (signin/entry "acme"))))
  (check (deep= @["acme"] (signin/account-ids))))

(deftest "/<cell> accounts"
  (defn run [line] (signin/accounts-command "acme" line "acme"))
  (def [text panel] (run ""))
  (check (string/find "default (in use)" text) text)
  (check (find |(= "Add an account" ($ :label)) (panel :rows)))
  (check (string/find "added and in use" (run "add work")))
  (check (string/find "already" (refused |(run "add work"))))
  (def [text2 panel2] (run "list"))
  (check (string/find "work (in use, signed out)" text2) text2)
  (check (find |(= "/acme accounts use default" ($ :line)) (panel2 :rows)))
  (check (find |(= "/acme login" ($ :line)) (panel2 :rows)) "the account in use signs in from here")
  (check (not (find |(= "Accounts" ($ :label)) (panel2 :rows))) "no Accounts row on the accounts panel")
  (check (string/find "now using default" (run "use default")))
  (check (string/find "is now home" (run "rename default home")))
  (check (string/find "signed out of home" (run "signout home")))
  (check (string/find "work deleted" (run "delete work")))
  (check (string/find "takes one account name" (refused |(run "use"))))
  (def [text3] (run "frobnicate"))
  (check (string/find " accounts has no choice named “frobnicate”: it takes list, use NAME, add NAME, rename OLD NEW, signout NAME or delete NAME." text3) text3))

(deftest "/<cell>: one dispatch for every sign-in cell"
  (defn panel [t] {:panel t})
  (defn run [line &named bare]
    (signin/command "acme" line
                    [["login" (fn [rest] (string "login:" rest))]
                     ["code" (fn [rest] (string "code:" rest))]
                     ["logout" (fn [_] (signin/fail "acme: gone already"))]]
                    (fn [] "acme: signed out") panel :command "ac" :dedupe-prefix bare :bare-fallback bare))
  (check (deep= ["acme: signed out" {:panel "acme: signed out"}] (run "")))
  (check (= "acme: signed out" (run "status")))
  (check (= "login:x y" (run "Login  x y")) "the verb in any case, the rest trimmed")
  (check (= "code:abc" (run "code abc")))
  (check (string/find "ac accounts: " (first (run "accounts list"))) "accounts goes to accounts-command")
  (def [text p] (run "frob"))
  (check (= "/ac has no choice named “frob”: it takes login, code, logout, accounts or status." text) text)
  (check (deep= {:panel "acme: signed out"} p) "beside the panel")
  (check (string? (run "frob" :bare true)) "bare: the text alone")
  (check (= "ac: acme: gone already" (run "logout")) "a failure says the command")
  (check (= "acme: gone already" (signin/command "acme" "logout" [["logout" (fn [_] (signin/fail "acme: gone already"))]]
                                                (fn [] "") panel :dedupe-prefix true))
         "with dedupe-prefix, not twice")
  (check (= "own" (signin/command "acme" "status" [["status" (fn [_] "own")]] (fn [] "") panel))
         "a declared status replaces the shared one"))

(deftest "a sign-in panel gains an Accounts row"
  (def p (signin/panel "Acme" "acme: signed in" [["Sign in" "/acme login" "at Acme"]
                                                 ["Sign out" "/acme logout" ""]]))
  (check (deep= @["Sign in" "Sign out" "Accounts"] (map |($ :label) (p :rows))))
  (check (= "/acme accounts" ((last (p :rows)) :line)))
  (def q (signin/panel "Other" "" [["Do it" "/other go" ""]]))
  (check (= 1 (length (q :rows))) "no login row, no Accounts row"))

(finish)
