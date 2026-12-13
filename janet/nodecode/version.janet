# version.janet -- this build's version, worked out when it is built and
# written down nowhere: the executable's image freezes what was worked out
# (run from source, it is worked out at each start).
#
#   NODECODE_VERSION set       that, as given (the release workflow sets
#                              it from the release's tag: 0.9.1-janet)
#   a janet-vX.Y.Z tag here    X.Y.Z-janet on the tagged commit;
#                              X.Y.Z-janet.N.gLABEL N commits past it
#   no such tag                0.0.0-janet.N.gLABEL
#   no git                     0.0.0-janet
#
# LABEL is the commit's first nine hex digits, as a release's label is.
# The number grows with every commit: 0.9.0-janet.5 sorts after
# 0.9.0-janet.4, and every one before the next release, 0.9.1-janet.
#
# SPDX-License-Identifier: MIT

(def suffix "What every version of this port carries after its number." "janet")

(defn- git
  "What `git -C DIR ARGS` prints, trimmed, or nil when it fails or there is
  no git."
  [dir & args]
  (try
    (let [p (os/spawn ["git" "-C" dir ;args] :p {:out :pipe :err :pipe})
          out (ev/read (p :out) :all)
          _ (ev/read (p :err) :all)
          code (os/proc-wait p)]
      (os/proc-close p)
      (when (and (zero? code) out) (string/trim (string out))))
    ([_] nil)))

(defn from-describe
  "The version `git describe --tags --long --abbrev=9 --match janet-v*`
  printed as DESCRIBED (janet-v0.9.0-5-gabc123456) means, or nil."
  [described]
  (when-let [m (peg/match ~(* "janet-v" (<- (* :d+ "." :d+ "." :d+)) "-" (<- :d+) "-g" (<- :w+) -1)
                          (or described ""))]
    (def [number past lbl] m)
    (if (= "0" past)
      (string number "-" suffix)
      (string number "-" suffix "." past ".g" lbl))))

(defn- source-folder
  "The folder this file lies in, or the working directory's."
  []
  (def f (dyn :current-file))
  (def cuts (when f (sort (array/concat (string/find-all "/" f) (string/find-all "\\" f)))))
  (if (and cuts (not (empty? cuts))) (string/slice f 0 (last cuts)) "."))

(defn work-out
  "This build's version: NODECODE_VERSION, else what git says of DIR (this
  source's folder), else 0.0.0-janet."
  [&opt dir]
  (def given (os/getenv "NODECODE_VERSION"))
  (if (and given (not= "" (string/trim given)))
    (string/trim given)
    (let [dir (or dir (source-folder))]
      (or (from-describe (git dir "describe" "--tags" "--long" "--abbrev=9" "--match" "janet-v*"))
          (when-let [lbl (git dir "rev-parse" "--short=9" "HEAD")]
            (def n (or (git dir "rev-list" "--count" "HEAD") "0"))
            (string "0.0.0-" suffix "." n ".g" lbl))
          (string "0.0.0-" suffix)))))

(def version "This build's version (work-out), fixed when the build was made." (work-out))
