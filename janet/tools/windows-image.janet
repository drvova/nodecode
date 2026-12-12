# windows-image.janet -- the marshalled image of nodecode for Windows.
#
# SPDX-License-Identifier: MIT
#
# Run by the Windows janet.exe (under wine on Linux) from a staging folder
# that holds nodecode/, cells/ and build/ncsys.dll, by tools/build-windows.sh:
#
#   janet.exe windows-image.janet ENTRY OUT
#
# It does what jpm's create-executable does before it writes C: load ENTRY
# into a fresh environment with :build-dir set (util/building? packs what the
# image carries packed), then marshal its main against the core's reverse
# lookup and the native module's functions, each under ncsys/NAME. The image
# must be made by a Windows janet: every top-level form is evaluated as it
# loads, so `(os/which)`, util/windows? and the path separator are this
# platform's in the image, as a jpm build on Windows would make them.
# tools/windows-main.janet writes the C around the bytes. (Not named main
# here: janet.exe would call it once this script ends.)

(def [_ entry out] (dyn :args))
(put root-env :build-dir "build/")
(def env (make-env))
(def entry-env (dofile entry :env env))
(def entry-main (get-in entry-env ['main :value]))
(assert (function? entry-main) (string "no main function in " entry))
(def mdict (invert (env-lookup root-env)))
(def natives @[])
(loop [[name m] :pairs module/cache
       :let [n (m :native)]
       :when n]
  (array/push natives n)
  (def proto (table/getproto m))
  (table/setproto m nil)
  (loop [[sym value] :pairs (env-lookup m)]
    (put mdict value (symbol "ncsys/" sym)))
  (table/setproto m proto))
(assert (= 1 (length natives)) (string/format "expected the one native module ncsys, found %j" natives))
(spit out (marshal entry-main mdict))
(print "image: " out " (" (length (slurp out)) " bytes, native " (first natives) ")")
