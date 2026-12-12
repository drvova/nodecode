# reminder.janet -- what the model is told when its standing context
# changed: the <system-reminder> a turn.context.prompt fact carries.
#
# SPDX-License-Identifier: MIT
#
# Port of context.lisp's prompt-reminder and its line diff.  A block of a
# changed section replaces the one of its key the model was shown before,
# or, when shorter, lists only the lines added (+) and removed (-).  A slot
# (slot.janet): context.janet resolves it the first time something changed.

(import ./util)
(import ./context)

(defn- non-blank-lines [text]
  (filter |(not (util/blank? $)) (string/split "\n" text)))

(defn- unmatched-lines
  "LINES that AGAINST does not hold, in order, a repeated line matched once
  per occurrence."
  [lines against]
  (def counts @{})
  (each l against (put counts l (inc (get counts l 0))))
  (seq [l :in lines :when (if (pos? (get counts l 0)) (do (put counts l (dec (counts l))) false) true)] l))

(defn text-change
  "NEW as a reminder says it after OLD: [TEXT LINES?], the lines added (+)
  and removed (-), a removed line clipped, or NEW whole when that is shorter."
  [old new]
  (def added (unmatched-lines (non-blank-lines new) (non-blank-lines old)))
  (def removed (unmatched-lines (non-blank-lines old) (non-blank-lines new)))
  (def diff (string (string/join (map |(string "+ " $) added) "\n")
                    (if (and (not (empty? added)) (not (empty? removed))) "\n" "")
                    (string/join (map |(string "- " (if (> (length $) context/reminder-removed-line-limit)
                                                      (string (string/slice $ 0 context/reminder-removed-line-limit) "...")
                                                      $))
                                      removed) "\n")))
  # A change of order alone has no line to name: the text goes whole.
  (if (< 0 (length diff) (length new)) [diff true] [new false]))

(defn prompt-reminder
  "The <system-reminder> telling the model BASE, the new base or nil, and
  the section CHANGES, [NAME TEXT] with TEXT nil for a withdrawn one, and
  the pinned tools GONE and BACK since CP, the conversation prompt, last
  told it."
  [cp base changes &opt gone back]
  (def out @"<system-reminder>")
  (when (or base (not (empty? changes)))
    (buffer/push out "\nYour standing context changed. Each block below replaces the one of its key you were shown before; one marked changed=\"lines\" lists only the lines added (+) and removed (-)."))
  (when base
    (def [text lines] (text-change (cp :told-base) base))
    (buffer/push out "\n\n<system-prompt" (if lines " changed=\"lines\"" "") ">\n" text "\n</system-prompt>"))
  (each [name text] changes
    (def old (get (find |(= name ($ 0)) (cp :told-sections)) 1))
    (cond
      (nil? text) (buffer/push out "\n\n<harness key=\"" name "\">(withdrawn)</harness>")
      (nil? old) (buffer/push out "\n\n" (context/harness-block name text))
      (let [[change lines] (text-change old text)]
        (buffer/push out "\n\n<harness key=\"" name "\"" (if lines " changed=\"lines\"" "") ">\n" change "\n</harness>"))))
  (unless (empty? (or gone []))
    (buffer/push out "\n\nNo longer available: " (string/join gone ", ") " — a call to one is refused."))
  (unless (empty? (or back []))
    (buffer/push out "\n\nAvailable again: " (string/join back ", ") "."))
  (buffer/push out "\n</system-reminder>")
  (string out))

