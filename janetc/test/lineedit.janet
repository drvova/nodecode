# The CLI's line editor (cli/lineedit.janet, after shell.c), driven by key sequences with no
# terminal; then the REPL's plain line reading when stdin is not a terminal.
(import ../cli/lineedit :as le)

(defn key-bytes [& parts]
  (def b @"")
  (each p parts (if (number? p) (buffer/push-byte b p) (buffer/push b p)))
  b)
(defn edit [history & parts]
  (def st (le/new-state history))
  (def r (le/feed-all st (key-bytes ;parts)))
  (printf "%j %j %j" r (st :buf) (st :pos))
  (if (= r :done) (le/finish st) (le/abandon st))
  st)
(def h (le/new-history))
(def ESC 27)
# Insert, move, delete
(edit h "hello" 13)
(edit h "hllo" 1 6 "e" 13)                     # ctrl-a, ctrl-f
(edit h "abc" 2 2 8 13)                        # ctrl-b twice, backspace
(edit h "abc" 2 127 5 13)                      # backspace, ctrl-e
(edit h "abc" 1 4 13)                          # ctrl-d deletes under the cursor
(edit h "hello world" 1 6 6 11 13)             # ctrl-k
(edit h "hello world" 2 2 2 2 2 21 13)         # ctrl-u
(edit h "foo bar  " 23 13)                     # ctrl-w
(edit h "x" 1 ESC "[C" "y" ESC "[D" 13)        # arrows
(edit h "one two" ESC "[H" "<" ESC "[F" ">" 13) # home, end
(edit h "one two" ESC "OH" ESC "[4~" ESC "[1~" ESC "[3~" 13)
(edit h "one two three" ESC "[1;5D" ESC "[1;5D" ESC "[1;5C" "!" 13)
(edit h "one two" ESC "b" ESC "d" 13)          # alt-b, alt-d
(edit h "one two" ESC 127 13)                  # alt-backspace
(edit h "a" 3 0)                               # ctrl-c
(edit h "a" 17)                                # ctrl-q
(edit h 4)                                     # ctrl-d on an empty line
(edit h "a" 12 9 7 26 13)                      # ctrl-l stops the feed
(edit h "a" 1 2 "\x01")                        # control bytes are not inserted
# History: up/down and ctrl-p/ctrl-n; an empty line and a repeat are not kept.
(def h2 (le/new-history))
(each line ["first" "second" "second" ""]
  (edit h2 line 13))
(pp h2)
(edit h2 ESC "[A" 13)
(edit h2 ESC "[A" ESC "[A" 13)
(edit h2 ESC "[A" ESC "[A" ESC "[A" ESC "[B" 13)
(edit h2 "draft" 16 16 14 14 13)
(pp h2)
(edit h2 "x" 16 4)
(pp h2)
(edit h2 "x" ESC "," 13)
(edit (le/new-history) ESC "[A" 13)
# Line length is capped as shell.c's JANET_LINE_MAX.
(print (length ((le/new-state @[]) :buf)))
(let [st (le/new-state @[])]
  (le/feed-all st (string/repeat "a" 2000))
  (print (length (st :buf))))
# Completion over an environment, its prototypes, extra names and the specials.
(def env (make-env))
(put env 'print-all @{:value 1})
(put env 'printer @{:value 1})
(put (table/getproto env) 'proto-sym @{:value 1})
(defn comp [text &opt pos showing]
  (def st (le/new-state @[]))
  (le/feed-all st text)
  (when pos (put st :pos pos))
  (def ms (le/complete st env showing ['print 'prin 'printf]))
  (printf "%j %j %j" (st :buf) (st :pos) ms))
(comp "(pri")
(comp "(print")
(comp "(print" nil true)
(comp "(proto")
(comp "(qu")
(comp "(zz")
(comp "(")
(comp "(proto) x" 3)
(comp "(de")
(let [st (le/new-state @[])]
  (le/complete st nil)
  (printf "%j" (st :buf)))
(print (le/symprefix @{:buf "(+ a/b-c" :pos 8}))
(pp (le/format-matches ["print" "prin" "printf"] 20))
(pp (le/format-matches ["a" "bb"] 80))
# Redraw: prompt, line, erase to the right, cursor column; scrolled on a narrow terminal.
(pp (le/render "> " @{:buf "abc" :pos 1} 80))
(pp (le/render "> " @{:buf "" :pos 0} 80))
(pp (le/render "repl:1:> " @{:buf "0123456789abcdefghij" :pos 20} 20))
(pp (le/render "> " @{:buf "0123456789abcdefghij0123456789" :pos 3} 20))
(print (le/editing-supported? nil) (le/editing-supported? "xterm-256color")
       (le/editing-supported? "dumb") (le/editing-supported? "emacs") (le/editing-supported? "cons25"))
# Not a terminal: the REPL reads plain lines and shows no prompt, as shell.c; with -s it shows
# the prompt on stdout, as boot.janet's getstdin. TERM=dumb changes nothing here.
(defn run [input & args]
  # :e (an environment) is unsupported on Windows here; TERM matters only on POSIX.
  (def p (if (= :windows (os/which))
           (os/spawn [(dyn :executable) ;args] :p {:in :pipe :out :pipe :err :out})
           (os/spawn [(dyn :executable) ;args] :pe {:in :pipe :out :pipe :err :out "TERM" "dumb"})))
  (ev/write (p :in) input)
  (ev/close (p :in))
  (def out (ev/read (p :out) :all))
  (def code (os/proc-wait p))
  (os/proc-close p)
  (printf "%j -> %d %j" args code (string (or out ""))))
(run "(+ 1 2)\n(def a 3)\n(* a\n 2)\n" "-q")
(run "(+ 1 2)\n(* 2\n 3)\n" "-q" "-s")
