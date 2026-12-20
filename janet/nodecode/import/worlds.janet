# worlds.janet -- where the other coding agents keep their homes.
#
# SPDX-License-Identifier: MIT
#
# A table of the harnesses an operator may be arriving from, and a
# stat-only probe over it.  Nothing here reads a file, opens a socket or
# writes anything: `detect` is one stat per evidence path and one per world
# found.  A row is DATA; adding a world is adding a row.
#
# A row: :name what `nodecode import NAME` says; :label what a report calls
# it; :roots the paths under the agent home it keeps (directories end in
# `/`), the first the one a report names; :evidence the paths whose
# presence says the world is on the box; :last-used the path whose write
# time dates it (the first evidence path unless named); :skip directory
# names not worth entering beyond the ones every world skips; :enter hidden
# ones worth entering; :retire the standing sections its retired carriers
# pinned (upstream's own retired memory); :tally where it records which
# models it ran; :takeover-unit the systemd user unit of its gateway.

(import ../util)
(import ../paths)
(import ../registry)

(defn- world [& kvs]
  (def w (table ;kvs))
  (unless (w :last-used) (put w :last-used (first (w :evidence))))
  (each k [:skip :enter :retire :tally] (unless (w k) (put w k [])))
  (table/to-struct w))

(registry/defl agent-worlds
  "Every world this build knows where to look for. Data only."
  :value
  [(world :name "hermes" :label "Hermes Agent"
          :roots [".hermes/"]
          :evidence [".hermes/config.yaml" ".hermes/state.db"]
          :last-used ".hermes/state.db"
          :skip ["hermes-agent" "audio_cache" "image_cache" "hooks"]
          :tally [".hermes/state.db"]
          :takeover-unit "hermes-gateway.service")
   (world :name "codex" :label "Codex"
          :roots [".codex/"]
          :evidence [".codex/config.toml" ".codex/auth.json"]
          :last-used ".codex/history.jsonl"
          :skip ["attachments" "handoffs" "archive" "decisions"]
          :tally [".codex/state_*.sqlite"])
   (world :name "claude" :label "Claude Code"
          :roots [".claude/" ".claude.json"]
          :evidence [".claude.json" ".claude/settings.json"]
          # subagents/: a session's subagent transcripts, never a conversation
          :skip ["shell-snapshots" "statsig" "ide" "file-history" "todos" "subagents"]
          :tally [".claude/stats-cache.json"])
   (world :name "opencode" :label "OpenCode"
          :roots [".config/opencode/" ".local/share/opencode/"]
          :evidence [".config/opencode/opencode.json" ".config/opencode/opencode.jsonc"
                     ".local/share/opencode/auth.json"]
          :last-used ".local/share/opencode/opencode.db"
          :skip ["repos" "node_modules"]
          :tally [".local/share/opencode/opencode.db"])
   (world :name "cursor" :label "Cursor CLI"
          :roots [".cursor/"]
          :evidence [".cursor/cli-config.json" ".cursor/mcp.json"]
          :skip ["ai-tracking" "interpreter-notebooks"])
   (world :name "gemini" :label "Gemini CLI"
          :roots [".gemini/"]
          :evidence [".gemini/settings.json"]
          :last-used ".gemini/state.json"
          :skip ["antigravity"])
   (world :name "qwen" :label "Qwen Code"
          :roots [".qwen/"]
          :evidence [".qwen/settings.json"])
   (world :name "pi" :label "pi"
          :roots [".pi/agent/"]
          :evidence [".pi/agent/settings.json" ".pi/agent/auth.json"])
   (world :name "crush" :label "Crush"
          :roots [".crush/" ".config/crush/"]
          :evidence [".crush/crush.db" ".config/crush/crush.json"])
   (world :name "cline" :label "Cline"
          :roots [".cline/"]
          :evidence [".cline/data/" ".cline/cron/"]
          :skip ["locks"])
   (world :name "windsurf" :label "Windsurf"
          :roots [".codeium/windsurf/"]
          :evidence [".codeium/windsurf/memories/"]
          :skip ["brain" "cascade" "code_tracker" "codemaps" "context_state"
                 "database" "implicit" "windsurf" "windsurf.bak"])
   (world :name "kiro" :label "Kiro"
          :roots [".kiro/"]
          :evidence [".kiro/settings/" ".kiro/agents/"]
          :skip ["powers"])
   (world :name "dotagents" :label "dotagents"
          :roots [".agents/"]
          :evidence [".agents/agents.md" ".agents/models.json"]
          :last-used ".agents/models.json"
          :skip [".backups" "layouts"])
   (world :name "openclaw" :label "Openclaw"
          :roots [".openclaw/"]
          :evidence [".openclaw/openclaw.json" ".openclaw/workspace/"]
          :takeover-unit "openclaw-gateway.service")
   (world :name "commandcode" :label "Command Code"
          :roots [".commandcode/"]
          :evidence [".commandcode/auth.json" ".commandcode/config.json"])
   # Upstream's own retired carriers: the memory folders and the SKILL.md
   # library from before knowledge cells.
   (world :name "nodecode" :label "Nodecode (retired memory/ and skills/)"
          :roots [".nodecode/memory/" ".nodecode/skills/"]
          :evidence [".nodecode/memory/MEMORY.md" ".nodecode/skills/.skills/usage.jsonl"]
          :skip ["proposals" "proposed"]
          :enter [".skills" ".experience"]
          :retire ["memory-index" "skills-index"])])

(var *agent-home*
  "Where the other harnesses' homes are looked for: the account's home, not
  this profile's; a test points it at a fixture home."
  nil)

(defn agent-home
  "The directory the worlds are found in."
  []
  (or *agent-home* (util/home-dir)))

(defn agent-home-path
  "RELATIVE under the agent home; a directory when it ends in `/`."
  [relative]
  (string (string/trimr (agent-home) "/") "/" relative))

(defn- present? [relative] (util/exists? (agent-home-path relative)))

(defn find-world
  "The world NAME names, or nil: its name or its label (`Claude Code', the
  one the /import list shows, or `claude-code'), matched without case."
  [name]
  (when (bytes? name)
    (def n (string/ascii-lower (string/trim (string name) " ")))
    (find |(let [label (string/ascii-lower ($ :label))]
             (or (= n ($ :name)) (= n label) (= n (string/replace-all " " "-" label))))
          agent-worlds)))

(defn world-names [] (map |($ :name) agent-worlds))

(defn world-label
  "What a report calls the world named NAME: its label, or the name itself.
  OWNER: as the owner of what follows (`Claude Code's'), a home named by
  its path being `this home's', not a possessive on a path."
  [name &named owner]
  (def w (find-world name))
  (cond (not owner) (if w (w :label) name)
        w (string (w :label) "'s")
        "this home's"))

(defn detect
  "Every world whose evidence is on this box, most recently used first:
  [{:world :root :last-used}], :last-used in seconds since 1970 or nil."
  [&opt worlds]
  (def found
    (seq [w :in (or worlds agent-worlds)
          :let [root (and (some present? (w :evidence)) (find present? (w :roots)))]
          :when root]
      {:world w :root (agent-home-path root)
       :last-used (when (w :last-used) (os/stat (agent-home-path (w :last-used)) :modified))}))
  # stable: a world never used keeps its table order, after every dated one
  (def ranked (seq [[i f] :in (pairs found)] [(- (or (f :last-used) -1)) i f]))
  (map last (sort ranked)))
