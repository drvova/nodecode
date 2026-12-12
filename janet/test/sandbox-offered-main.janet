# sandbox-offered-main.janet -- nodecode from source with `offer-sandbox`
# turned on, as a build that ships the jail would have it: what the tests
# run `--sandbox` and `secrets` through.  Its name ends in main.janet, so
# the organism a shell starts from it is started from it too.
#
# SPDX-License-Identifier: MIT

(import /nodecode/main :as nodecode)
(set nodecode/offer-sandbox true)

(defn main [& argv] (nodecode/main ;argv))
