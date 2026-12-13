# test-sandbox.janet -- isolated evaluation: each policy's capability drops
# are enforced by the runtime in a separate worker process, which also has
# a deadline, a memory limit and a scrubbed environment.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/sandbox)

(def home (scratch-home "sandbox"))
(def self (bin))
(spit (util/path-join home "secret.txt") "s3cret")
(os/setenv "NODECODE_TEST_SECRET" "should-not-leak")

(defn iso [form &opt policy &named seconds memory-mb strings]
  (sandbox/run self form :policy (or policy "pure") :seconds (or seconds 20) :memory-mb memory-mb
               :cwd home :strings strings))

(deftest "pure evaluation computes"
  (def [t e] (iso "(def xs (range 5))\n(sum xs)"))
  (check (not e) t)
  (check (string/find "=> 10" t))
  (check (string/find "[isolated: policy pure" t) "the answer says it was isolated"))

(deftest "pure refuses files, processes and the network"
  (each [form what] [["(slurp \"secret.txt\")" "read a file"]
                     ["(spit \"x.txt\" \"x\")" "write a file"]
                     ["(os/execute [\"true\"] :p)" "spawn a process"]
                     ["(net/connect \"127.0.0.1\" 9)" "open a socket"]
                     ["(os/getenv \"HOME\")" "read the environment"]
                     ["(ffi/native)" "load native code"]]
    (def [t e] (iso form))
    (check (and e (string/find "forbidden" t)) (string "pure may not " what ": " t))))

(deftest "readonly reads but may not write"
  (def [t e] (iso "(read-file \"secret.txt\")" "readonly"))
  (check (and (not e) (string/find "s3cret" t)) t)
  (def [t2 e2] (iso "(spit \"y.txt\" \"y\")" "readonly"))
  (check e2 "a write is refused")
  (check (not (util/file? (util/path-join home "y.txt")))))

(deftest "offline writes files but has no network"
  (def [t e] (iso "(spit \"z.txt\" \"z\")\n:ok" "offline"))
  (check (not e) t)
  (check (util/file? (util/path-join home "z.txt")))
  (def [t2 e2] (iso "(net/connect \"127.0.0.1\" 9)" "offline"))
  (check (and e2 (string/find "forbidden" t2))))

(deftest "the worker's environment is scrubbed"
  (def [t e] (iso "(os/getenv \"NODECODE_TEST_SECRET\")" "none"))
  (check (not e) t)
  (check (string/has-prefix? "nil" t) "no secret crosses into the worker"))

(deftest "the worker holds no organism state"
  (def [t e] (iso "(dyn :nc/ctx)" "none"))
  (check (string/has-prefix? "nil" t) t)
  (def [t2 e2] (iso "(sh \"true\")" "none"))
  (check e2 "organism helpers do not exist there"))

(deftest "a runaway form is killed at its deadline"
  (def t0 (os/clock :monotonic))
  (def [t e] (iso "(while true)" "pure" :seconds 1))
  (check e)
  (check (string/find "deadline" t))
  (check (< (- (os/clock :monotonic) t0) 5) "promptly"))

# POSIX bounds the worker by sh's ulimit -v; Windows by the job object the
# worker puts itself in (sys/job-confine), which wine does not enforce.
(if (and util/windows? (os/getenv "NODECODE_UNDER_WINE"))
  (eprint "  (skipped: " (os/getenv "NODECODE_UNDER_WINE") " does not enforce a job object's memory limit) the memory limit holds")
  (deftest "the memory limit holds"
    (def [t e] (iso "(def b (buffer/new 0))\n(repeat 64 (buffer/push b (string/repeat \"x\" (* 4 1024 1024))))\n(length b)" "pure" :memory-mb 128))
    (check e (string "a 256 MiB buffer under a 128 MiB limit: " t))))

(deftest "strings carry text into the worker"
  (def [t e] (iso "(length ($ \"s\"))" "pure" :strings {"s" "a\"b\nc"}))
  (check (string/has-prefix? "5\n" t) t))

(deftest "an unknown policy is refused"
  (check (string/find "no sandbox policy" (try (iso "1" "lax") ([e] e)))))

(finish)
