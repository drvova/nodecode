(declare-project
  :name "nodecode"
  :description "A living agent that rewrites itself, in Janet."
  :license "MIT"
  :url "https://github.com/nodecode-ai/nodecode")

# TLS comes from OpenSSL 3, linked statically by default so the executable
# depends on the C library alone.
#   NODECODE_SSL=shared        link the system's libssl and libcrypto instead
#   NODECODE_SSL_PREFIX=DIR    take DIR/include and DIR/lib/libssl.a (macOS:
#                              $(brew --prefix openssl@3); Windows: the
#                              OpenSSL install root)
(def os-name (os/which))
(def prefix (os/getenv "NODECODE_SSL_PREFIX"))
(def shared-ssl (= "shared" (os/getenv "NODECODE_SSL" "static")))

(def ssl-cflags (if prefix [(string "-I" prefix "/include")] []))
(def ssl-libs
  (cond
    (= os-name :windows)
    (if prefix
      [(string prefix "/lib/libssl.lib") (string prefix "/lib/libcrypto.lib")
       "ws2_32.lib" "crypt32.lib" "advapi32.lib" "user32.lib" "gdi32.lib" "shell32.lib"]
      ["libssl.lib" "libcrypto.lib" "ws2_32.lib" "crypt32.lib" "advapi32.lib" "user32.lib" "gdi32.lib" "shell32.lib"])
    shared-ssl
    [;(if prefix [(string "-L" prefix "/lib")] []) "-lssl" "-lcrypto"]
    prefix
    [(string prefix "/lib/libssl.a") (string prefix "/lib/libcrypto.a")]
    # GNU ld: prefer the static archives the system ships.
    ["-l:libssl.a" "-l:libcrypto.a"]))

(def sys-libs
  (case os-name
    :windows []
    :macos ["-lpthread" "-lm"]
    ["-lpthread" "-ldl" "-lm"]))

(defn- sources
  "Every file under DIR: the executable is rebuilt when any of them changes."
  [dir]
  (def out @[])
  (defn walk [d]
    (each name (sort (os/dir d))
      (def p (string d "/" name))
      (if (= :directory (os/stat p :mode)) (walk p) (array/push out p))))
  (walk dir)
  out)

(declare-native
  :name "ncsys"
  :source ["native/ncsys.c"]
  :cflags [;default-cflags ;ssl-cflags]
  :lflags ssl-libs)

(declare-executable
  :name "nodecode"
  :entry "nodecode/main.janet"
  :install true
  :lflags [;ssl-libs ;sys-libs]
  :deps ["build/ncsys.so" "build/ncsys.a" "build/ncsys.meta.janet"
         ;(sources "nodecode") ;(sources "cells")])
