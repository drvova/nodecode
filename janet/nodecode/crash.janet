# crash.janet -- the organism's crash log: a process-ending error, kept.
#
# SPDX-License-Identifier: MIT
#
# Upstream keeps the disabled debugger's last report in <store>.stdio.log,
# one `Unhandled <TYPE> in thread ...' line ahead of the backtrace, and the
# qa cell counts those lines per class.  This port's organism (`nodecode
# serve`) writes the same marker line, then the message and the stack, to
# the same file when an error ends it; the class is what the error is:
# a provider failure's `provider-error', a keyword's name, else the value's
# type (`string', `table', ...).

(import ./util)

(defn log-path "The crash log beside STORE-PATH." [store-path] (string store-path ".stdio.log"))

(defn error-class
  "The class a crash of E is counted under."
  [e]
  (cond (and (dictionary? e) (e :provider-error)) "provider-error"
        (keyword? e) (string e)
        (string (type e))))

(defn note
  "Append E, raised in FIB, to STORE-PATH's crash log: the marker line, the
  message, the stack."
  [store-path e &opt fib]
  (try
    (with [f (file/open (log-path store-path) :ab)]
      (file/write f "Unhandled " (error-class e) " in fiber main: "
                  (string/join (string/split "\n" (string (if (dictionary? e) (or (e :provider-error) (string/format "%j" e)) e))) " ")
                  "\n" (util/iso-time) "\n")
      (when fib
        (def trace @"")
        (with-dyns [:err trace] (debug/stacktrace fib e ""))
        (file/write f trace))
      (file/write f "\n"))
    ([_] nil)))

(defn guarding
  "Run F; an error that would end the process is kept in STORE-PATH's crash
  log first, then raised on."
  [store-path f]
  (try (f) ([e fib] (note store-path e fib) (propagate e fib))))
