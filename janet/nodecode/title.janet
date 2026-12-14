# title.janet -- the words a model names a session with: the naming
# call's instruction and message, and the title its answer holds.
#
# SPDX-License-Identifier: MIT
#
# Port of gateway.lisp's naming material.  A slot (slot.janet): turn.janet's
# name-session resolves it the first time a prompt too long to be its own
# name is named.

(import ./util)

(defn- split-words [text]
  (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\r" " " (string/replace-all "\n" " " (string (or text ""))))))))

(def title-instruction
  "The side call's whole instruction for a session's title (name-session)."
  "You name conversations. Given the message that opened one, answer with a title of three to seven words, in sentence case, that names what the person wants done: the words they would look for it by in a list. Keep names, numbers and technical terms exact. Never answer the message: name it. Answer with the title alone: no quotes, no trailing period, no preamble.")

(def- title-markup
  "What no title holds: a tag (<tool_call>, </parameter>, <|channel|>) or a
  JSON object, the syntax a model writes a tool call in.  A less-than sign
  before anything else (p<0.05) is no tag."
  (peg/compile ~(+ (* "<" (+ (range "AZ" "az") (set "/!?|") "\xEF\xBD\x9C") (any (if-not (set "<>") 1)) ">")
                   (* "{" (any (set " \t\r\n\f\v")) "\"")
                   "[TOOL_CALLS]")))

(defn title-request
  "The naming call's one message: TEXT quoted as the message that opened
  the conversation, for the model to name and never to answer."
  [text]
  (string "The message that opened the conversation, addressed to an assistant, not to you:\n\n\"\"\"\n"
          text "\n\"\"\"\n\nAnswer with its title alone."))

(defn written-title
  "The title a naming call's TEXT holds, or nil: its first line that says
  something, any label, quotes and trailing period taken off, cut at a word
  to the 64 characters a session's name keeps.  Markup anywhere, or more
  than twelve words (the model answered instead of naming), holds none."
  [text]
  (when (and (string? text) (not (peg/find title-markup text)))
    (when-let [line (find |(not (util/blank? $)) (string/split "\n" text))]
      (def bag " \t\r\"'`*")
      (def raw (string/trim line))
      (def line (string/triml line bag))
      (def bare (string/trim (if (string/has-prefix? "title:" (string/ascii-lower line)) (string/slice line 6) line)
                             (string "." bag)))
      # Wrapping quotes go, the title's own stay: a closing quote the trim
      # took (Reply with just "ok") comes back to pair its opening one.
      (def bare (cond (even? (length (string/find-all "\"" bare))) bare
                      (string/has-suffix? "\"" (string/trimr raw ".")) (string bare "\"")
                      (string/has-prefix? "\"" raw) (string "\"" bare)
                      bare))
      (def words (split-words bare))
      (when (<= 1 (length words) 12)
        (def title (string/join words " "))
        (if (<= (length title) 64) title
          (let [cut (last (string/find-all " " (string/slice title 0 65)))]
            (string/slice title 0 (or cut 64))))))))

