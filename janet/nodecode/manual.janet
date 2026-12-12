# manual.janet -- the manual the organism reads about itself: the core's
# help topics, in the order (help) and the prompt's help section list them.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/turn.lisp's *HELP-TOPICS*.  The manual stays out of the
# prompt: every request carries one line per topic (context.janet's `help'
# section), and a topic's text is read when a round needs it: the texts ride
# manual-text.janet, a slot (slot.janet) the image carries packed until
# (help :topic) first asks one.  The texts are upstream's, said of this
# organism: Janet forms, `#' comments, this port's verbs.  A cell's topics
# join behind these (organism/set-help-topic).

(import ./slot)

(def topics
  "The core's topics, each [TOPIC SUMMARY] or [TOPIC SUMMARY TEXT]: the
  one-line summary the help section lists and, when given, the text (help
  TOPIC) answers; without one it is manual-text.janet's. Mutable material."
  @[[:eval "evals, sh, strings, files"]
    [:layer "defining is keeping"]
    [:persist "layer to shipped source"]
    [:cells "a cell by talking: when someone asks for a cell, a /command, a tool or a job of its own"]
    [:context "context edits, recall"]
    [:operator "shell, models, config"]
    [:models "which model, where from: this session's, your own, and nodecode.ai's API - Cyber v1 for security, Image v1 for an image, Decide v1 for a decision"]
    [:docs "user reference, https://nodecode.ai/docs - what to tell a person asking how to install, sign in, connect a channel, change a setting or fix Nodecode; pages as /docs/SLUG.md, the map at /docs/llms.txt"]
    [:fork "splitting an ask: whenever it splits into independent investigations, each several reads, run them at once with (fork \"task 1\" \"task 2\" ...); never for a linear task"]
    [:isolation "eval in a separate, capability-dropped process"]])

(def- text-slot (slot/declare "./manual-text" ['texts]))

(defn topic
  "TOPIC's entry among the core's, [TOPIC SUMMARY TEXT], or nil."
  [topic]
  (when-let [e (find |(= topic ($ 0)) topics)]
    [(e 0) (e 1) (or (get e 2) (get (slot/resolve text-slot 'texts) topic))]))
