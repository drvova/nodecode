# entry.janet -- the import walk's entry points, in one module: what the
# command line (main.janet) and the organism's /api/import route
# (route.janet) call.  Reached through a slot (slot.janet), so the built
# executable carries the walk -- its readers of every other agent's home,
# its plan and its YAML, TOML and SQLite readers -- packed, unpacked the
# first time an import runs.
#
# SPDX-License-Identifier: MIT

(import ./api)
(import ./sources)
(import ./plan)
(import ./slash)

(def help "nodecode import's help." api/help)
(def settings "api.janet's settings." api/settings)
(def run-import "api.janet's run-import." api/run-import)
(def request-of "api.janet's request-of." api/request-of)
(def admin-op "api.janet's admin-op." api/admin-op)
(def command "api.janet's command." api/command)
(def sources "sources.janet's sources." sources/sources)
(def remove-source "sources.janet's remove-source." sources/remove-source)
(def plan-json "plan.janet's plan-json." plan/plan-json)
(def item-json "plan.janet's item-json." plan/item-json)
(def run-slash "slash.janet's run-slash: /import without a shell." slash/run-slash)
(def import-dialog "slash.janet's import-dialog: bare /import's offer." slash/import-dialog)
