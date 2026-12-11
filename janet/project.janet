(declare-project
  :name "nodecode"
  :description "A living agent that rewrites itself, in Janet."
  :license "MIT"
  :url "https://github.com/nodecode-ai/nodecode")

# NODECODE_SSL=shared links the system libssl instead of the static archives.
(def static-ssl (not= "shared" (os/getenv "NODECODE_SSL" "static")))
(def ssl-libs (if static-ssl ["-l:libssl.a" "-l:libcrypto.a"] ["-lssl" "-lcrypto"]))

(declare-native
  :name "ncsys"
  :source ["native/ncsys.c"]
  :lflags ssl-libs)

(declare-executable
  :name "nodecode"
  :entry "nodecode/main.janet"
  :install true
  :lflags [;ssl-libs "-lpthread" "-ldl" "-lm"]
  :deps ["build/ncsys.so" "build/ncsys.a" "build/ncsys.meta.janet"])
