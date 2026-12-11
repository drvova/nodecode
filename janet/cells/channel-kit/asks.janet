# channel-kit/asks.janet -- a press on a row that asks for its text: the
# platform's own form where it has one (Slack's modal, Discord's), else a
# message the person replies to (Telegram's force reply, or a plain one).
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (host.lisp: +ask-reply-ms+,
# *asked*, ask-of, candidate-ask, asked-line, asking-prompt, ask-for-text,
# ask-by-reply, asked-reply) and the core's ask-line
# (src/tui/commands/bare.lisp). A row of a command's dialog may ask for one
# line of text (cells/ask-row: a name, a code, a sentence), as a shell's
# composer asks for it under the row's label. Either way the line then runs
# as the press would have run it, under the commands' own rule, and nobody
# is asked to spell it.
#
# A platform's :plan-ask (fn [candidate ask &named prompt]) -> [PLAN FORM]:
# FORM true, PLAN opens the platform's own form whose submit comes back as a
# candidate saying the line with the text after it (asked-line); FORM
# false, PLAN posts PROMPT as a message whose reply is the text; nil, the
# kit posts PROMPT itself.

(def ask-reply-ms "How long a message asking for a row's text waits for its reply." 900000)

(def asked
  "[host id, address of a message asking for a row's text] -> {:line :user
  :at}: what a reply to it by USER runs. Live-only: a restart drops them,
  and the person presses again."
  @{})

(defn ask-line
  "The line an ask for LINE runs once TEXT is given: LINE, a blank, TEXT."
  [line text]
  (string line " " (string/trim (string/replace-all "\n" " " (or text "")))))

(defn ask-of
  "The ask the press action PRESS carries, or nil."
  [press]
  (def a (and (dictionary? press) (press "ask")))
  (when (dictionary? a) a))

(defn candidate-ask
  "The ask CANDIDATE's press carries, when it is a press on a row that asks
  for its text rather than the text's answer (source.asked); nil else."
  [host candidate]
  (and (get-in host [:platform :choices])
       (not (get (candidate-source candidate) "asked"))
       (ask-of (candidate-press candidate))))

(defn asked-line
  "The line the row whose press carries DATA runs once TEXT, what the
  person typed for it, is given, or nil for DATA no asking row's press
  carries, or TEXT that is nothing."
  [data text]
  (def ask (ask-of (press-action data)))
  (def line (and ask (ask "line")))
  (when (and (string? line) (not (empty? line)) (not (util/blank? text)))
    (ask-line line text)))

(defn asking-prompt
  "The words a message asking for ASK's text says: its label, that a reply
  gives it, and the placeholder that says what it is."
  [ask]
  (def label (string/trim (or (ask "label") "")))
  (def placeholder (string/trim (or (ask "placeholder") "")))
  (string "**" (if (empty? label) "Text" label) "**: reply to this message with it"
          (if (empty? placeholder) "" (string "\n_" placeholder "_"))))

(defn ask-by-reply
  "Worker: post PROMPT -- through PLAN, the platform's own way to ask for a
  reply, else as a reply to the card pressed -- and keep it as an ask the
  reply of the person CANDIDATE is runs ASK's line with. ANSWERED says the
  press was answered already. The ids of the messages that ask."
  [host candidate ask prompt plan &named answered]
  (def platform (host :platform))
  (def target (channel-target candidate))
  (def now (util/now-ms))
  (when (and (get (candidate-source candidate) "pressed") (not answered) (platform :plan-respond))
    (when-let [hold ((platform :plan-respond) candidate nil)]
      (execute-plan (host :executor) hold)))
  (def ids
    (if plan
      (let [r (execute-plan (host :executor) plan)
            id (and (r :ok) ((platform :message-id-of) (r :body)))]
        (if id @[id] @[]))
      (let [[_ ids] ((host :post) target prompt :reply-to (source-field candidate "reply_to_message_id") :what "ask")]
        (or ids @[]))))
  (eachp [k entry] (table/clone asked)
    (when (> (- now (entry :at)) ask-reply-ms) (put asked k nil)))
  (each id ids
    (put asked [(host :id) ((platform :address-of) target id)]
         @{:line (ask "line") :user (source-field candidate "user_id") :at now}))
  ids)

(defn ask-for-text
  "Worker: ask the person CANDIDATE is, who pressed a row that asks, for
  ASK's text -- in the platform's own form, else by a message they reply
  to, as well when the form would not open."
  [host candidate ask]
  (def prompt (asking-prompt ask))
  (def plan-ask (get-in host [:platform :plan-ask]))
  (def [plan form] (or (and plan-ask (plan-ask candidate ask :prompt prompt)) []))
  (if (and plan form)
    (unless ((execute-plan (host :executor) plan) :ok)
      # The form's window passed, or the platform refused it: the press is
      # spent, and a message asks instead.
      (tasks/log (host :id) ": the form asking for " (string/format "%j" (ask "label")) " did not open; a message asks")
      (ask-by-reply host candidate ask prompt nil :answered true))
    (ask-by-reply host candidate ask prompt plan)))

(defn asked-reply
  "The line TEXT, what CANDIDATE said, runs as the reply to a message
  asking for a row's text by the person it asked, or nil for any other
  line; a slash line runs as itself. An ask is answered once."
  [host candidate text]
  (def reply-to (source-field candidate "reply_to_message_id"))
  (when (and reply-to (not (util/blank? text)) (not (string/has-prefix? "/" text)))
    (def key [(host :id) ((get-in host [:platform :address-of]) (channel-target candidate) reply-to)])
    (def entry (asked key))
    (when (and entry (= (entry :user) (source-field candidate "user_id"))
               (<= (- (util/now-ms) (entry :at)) ask-reply-ms))
      (put asked key nil)
      (ask-line (entry :line) text))))
