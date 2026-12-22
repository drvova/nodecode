# account-login.janet -- /login and /logout in the full-screen TUI: the
# browser sign-in's waiting panel and the sign-out's confirm.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/account-login.lisp's panels over nodecode/account.janet:
# /login starts the organism's sign-in (the admin "account-login" op --
# the claim, the page opened where there is a display), then a panel says
# where to allow this machine -- the page and its code -- and asks the
# organism after the sign-in every two seconds (/api/gateway/account's
# "login" state) until it lands or fails; PgUp/PgDn page what a short
# panel cuts of the page, code and words; Esc closes the panel, the
# sign-in still waiting in the browser and a notice saying how it ended.
# /logout asks first, then signs this home out (account-logout).
#
# Narrowed, said here: no plan is sold, so /login signs in for API credit
# alone (upstream's choice of a subscription or API credit is one row).

(import ./dialog)
(import ./composer)
(import ./account-meter)
(import ./waiting)
(import ../ui/text)
(import ./transcript/layout :as lay)

(def seg lay/seg)
(def row dialog/picker-row)

(var poll-seconds "How often the panel asks after the sign-in." 2)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)
(var admin-call "(fn [model op args then]): tui/commands' admin call." nil)

(defn- show [model text &named error-p wrap] (composer/show-status model text :error-p error-p :wrap wrap))

(defn login-summary
  "What the waiting panel says, as parts of rows wrapped to ROOM columns:
  the page, whole however narrow (its address broken where it must), its
  code, then what to do there.  First the two a sign-in cannot do without:
  a short panel cuts the words after them.  The page and code stand in by
  two columns where the address fits so on one row."
  [login room]
  (def url (or (get login "url") ""))
  (def code (or (get login "code") ""))
  (def room (max 8 room))
  (def lead (if (<= (+ 2 (text/display-width url)) room) "  " ""))
  (def what (string (if (get login "opened") "Your browser is open at this page, which shows the same code."
                      "Open this page in a browser, on this machine or any other: it shows the same code.")
                    " Sign in with your nodecode.ai account and allow this machine."))
  [(seq [l :in (text/wrap url (- room (length lead)) :soft true)] [(seg :text (string lead l) :tone :link)])
   (text/wrap-segs [(seg :text (string lead "Code: ") :tone :muted) (seg :text code :tone :foreground :bold true)] room)
   (seq [l :in (text/wrap what room)] [(seg :text l :tone :muted)])])

(defn open-login-wait
  "The panel that waits for the browser: LOGIN (account-json's \"login\")
  shown, the organism asked after it every POLL-SECONDS.  THEN gets (model
  signed-in) once it ends."
  [model login &opt then]
  (var asked (os/clock :monotonic))
  (var busy false)
  (def d (dialog/open-picker-dialog
           model "Sign in" @[] nil :kind :sign-in :context "nodecode.ai" :summary-scrolls true
           :empty-label "Waiting for the browser…" :hint "esc close  (the sign-in still waits in the browser)"
           # Wrapped to the panel, again after a resize: a cut address
           # cannot be opened.
           :on-width (fn [d panel]
                       (def room (dialog/docked-panel-room panel))
                       (unless (= room (d :summary-room))
                         (put d :summary-room room)
                         (def parts (login-summary login room))
                         (put d :summary-breaks (reduce |(array/push $0 (+ (last $0) (length $1))) @[0] parts))
                         (put d :summary-rows (array/concat @[] ;parts))))))
  ((d :on-width) d (max 8 (model :term-width)))
  (put d :on-tick
       (fn [model d]
         (when (and (not busy) (>= (- (os/clock :monotonic) asked) poll-seconds))
           (set busy true)
           (api-call model "GET" "/api/gateway/account" nil
                     (fn [model v]
                       (set busy false)
                       (set asked (os/clock :monotonic))
                       # The meter lands in the footer the moment the machine is allowed.
                       (account-meter/note-answer model v)
                       (when (= d (dialog/current model))
                         (def state (get-in v ["login" "state"]))
                         (cond
                           (v :error) (put d :empty-label (v :error))
                           (v "signed_in")
                           (do (dialog/set-dialog model nil) (show model "Signed in to nodecode.ai") (when then (then model true)))
                           (index-of state ["failed" "expired" "refused"])
                           (do (dialog/set-dialog model nil)
                             (show model (or (get-in v ["login" "text"]) (string "sign-in " state)) :error-p true)
                             (when then (then model false))))))))
         nil))
  d)

(defn open-login
  "/login: start the sign-in, then wait for it on the panel."
  [model &opt then]
  (def d (dialog/open-picker-dialog model "Sign in" @[] nil :kind :sign-in :empty-label "Starting the sign-in…" :hint "esc close"))
  (admin-call model "account-login" ["api"]
              (fn [model text error-p]
                (when (= d (dialog/current model))
                  (if error-p
                    (do (dialog/set-dialog model nil) (show model text :error-p true))
                    (api-call model "GET" "/api/gateway/account" nil
                              (fn [model v]
                                (when (= d (dialog/current model))
                                  (if (and (not (v :error)) (dictionary? (v "login")))
                                    (open-login-wait model (v "login") then)
                                    (do (dialog/set-dialog model nil) (show model text))))))))))
  nil)

(defn- open-logout-confirm
  "The sign-out's confirm: ask, then sign this home out of nodecode.ai."
  [model]
  (dialog/open-picker-dialog
    model "Sign out"
    [(row :label "Stay signed in" :value false)
     (row :label "Sign out of nodecode.ai on this machine" :value true :tone :danger)]
    (fn [model yes]
      (when yes
        (waiting/saving model "Signing out…" |(admin-call model "account-logout" [] $)
                        (fn [model text error-p]
                          (def said (if error-p (waiting/not-done "Not signed out" "Signing out…" text) text))
                          (composer/say-late model said :error-p error-p))
                        :key :sign-out))
      nil)
    :kind :sign-out
    :subtitle "Takes the account's key out of this home's auth.json and forgets the machine link.")
  nil)

(defn open-logout
  "/logout: with nothing signed in (no key, no machine link, as /account
  reads it) say so; else ask, then sign this home out of nodecode.ai.  Not
  known, nothing is asked; over another dialog, or a draft typed since, no
  confirm opens."
  [model]
  (api-call model "GET" "/api/gateway/account" nil
            (fn [model v]
              (cond
                (v :error) (composer/say-late model (string "Could not read the account: " (v :error)) :error-p true)
                (and (= false (v "signed_in")) (not (v "machine_linked")))
                (composer/say-late model "Not signed in to nodecode.ai: nothing to sign out of; /login signs in")
                (composer/unoccupied? model) (open-logout-confirm model)
                (composer/say-late model "The account is read: /logout opens the sign-out"))))
  nil)
