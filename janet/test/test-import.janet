# test-import.janet -- `nodecode import': the readers, the plan over a box of
# fixture homes, dry and applied, and the command line.
#
# SPDX-License-Identifier: MIT
#
# Every test runs over a scratch BOX -- a $HOME of its own (worlds/*agent-home*)
# carrying one or more foreign homes -- and a scratch organism home.  The
# fixtures are written from each harness's documentation, as upstream's are;
# every secret in them is the literal string FAKE-not-a-key-<something>.  A
# pinned models.dev catalog keeps the network out; no foreign gateway runs
# unless a test says so.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/config)
(import /nodecode/secrets)
(import /nodecode/store)
(import /nodecode/layer)
(import /nodecode/launch)
(import /nodecode/cells)
(import /nodecode/import/text)
(import /nodecode/import/toml)
(import /nodecode/import/yaml)
(import /nodecode/import/worlds)
(import /nodecode/import/catalog)
(import /nodecode/import/shape)
(import /nodecode/import/home)
(import /nodecode/import/source)
(import /nodecode/import/transcripts)
(import /nodecode/import/takeover)
(import /nodecode/cells)
(import /nodecode/import/plan)
(import /nodecode/import/api)

(def root (scratch-home "import"))

(def fixture-key "FAKE-not-a-key-0123456789abcdef")
(def fixture-key-2 "FAKE-not-a-key-fedcba9876543210")
(def fixture-token "FAKE-not-a-token-123456-abcdefgh")
(def fixture-refresh "FAKE-not-a-refresh-token-abcdefgh")
(def fixture-t0 1782252303)

(def catalog-text
  ``{"anthropic": {"id": "anthropic", "env": ["ANTHROPIC_API_KEY"], "npm": "@ai-sdk/anthropic", "api": null,
     "models": {"claude-opus-5": {"id": "claude-opus-5", "tool_call": true, "release_date": "2026-07-24"},
                "claude-opus-5-5": {"id": "claude-opus-5-5", "tool_call": true, "release_date": "2026-09-22"},
                "claude-sonnet-5": {"id": "claude-sonnet-5", "tool_call": true, "release_date": "2026-06-29"}}},
   "openai": {"id": "openai", "env": ["OPENAI_API_KEY"], "npm": "@ai-sdk/openai", "api": null,
              "models": {"gpt-5.5": {"id": "gpt-5.5"}, "gpt-5.6": {"id": "gpt-5.6"}}},
   "openrouter": {"id": "openrouter", "env": ["OPENROUTER_API_KEY"], "npm": "@ai-sdk/openai-compatible",
                  "api": "https://openrouter.ai/api/v1",
                  "models": {"anthropic/claude-opus-5-5": {"id": "anthropic/claude-opus-5-5", "tool_call": true, "release_date": "2026-09-22"}}}}``)

(defn write-file
  "TEXT into ROOT/RELATIVE, directories made. Answers the path."
  [dir relative text]
  (def p (util/path-join dir relative))
  (util/mkdirp (util/dirname p))
  (spit p text)
  p)

# The channel cells an import starts, by name; no adapter runs here (the
# channel cells have tests of their own), and no gateway is ever stopped.
(var ensured @[])
(set takeover/*ensure-cell* (fn [name] (array/push ensured name) @{:name name :status :loaded}))
(var stopped @[])
(set takeover/*gateway-stop* (fn [unit] (array/push stopped unit) (string unit " stopped and disabled")))
(set takeover/*start-watch* (fn [&] nil))

(var case-n 0)
(var running @[])

(defn fresh
  "A fresh box and organism home: [home box]."
  []
  (++ case-n)
  (def home (util/path-join root (string "home-" case-n)))
  (def box (util/path-join root (string "box-" case-n)))
  (util/mkdirp home)
  (util/mkdirp box)
  (paths/set-home! home)
  (config/invalidate)
  (set worlds/*agent-home* box)
  # profiles land under the account home: the box, never the real one
  (os/setenv "HOME" box)
  (set running @[])
  (set ensured @[])
  (set stopped @[])
  (os/setenv "NODECODE_MODELS_CATALOG" (write-file root "models.dev.json" catalog-text))
  [home box])

(set takeover/*running-probe* (fn [units] running))


# --- the fixtures -------------------------------------------------------------------

(defn sqlite-db
  "A SQLite database at PATH from SQL statements, through python3."
  [path statements]
  (def script "import sqlite3,sys,json\nc=sqlite3.connect(sys.argv[1])\nfor s,a in json.load(sys.stdin): c.execute(s,a)\nc.commit()\n")
  (def p (os/spawn ["python3" "-I" "-c" script path] :p {:in :pipe}))
  (:write (p :in) (json/encode statements))
  (:close (p :in))
  (os/proc-wait p))

(defn make-hermes [box]
  (def r (util/path-join box ".hermes"))
  (write-file r "config.yaml" (string ``model:
  default: gpt-5.5
  provider: custom:subrouter-1
providers: {}
toolsets:
- hermes-cli
telegram:
  reactions: true
discord:
  require_mention: true
  reactions: false
custom_providers:
- name: subrouter-1
  base_url: https://ai.example.test/v1
  api_key: `` fixture-key "\n" ``  api_mode: chat_completions
  models:
    gpt-5.5:
      name: gpt-5.5
mcp_servers:
  github:
    command: npx
    args: ["-y", "@modelcontextprotocol/server-github"]
    env:
      GITHUB_PERSONAL_ACCESS_TOKEN: FAKE-not-a-token-github
      LOG_LEVEL: info
    cwd: /tmp
  docs:
    url: https://docs.example.test/mcp
    headers:
      Authorization: Bearer FAKE-not-a-token-docs
      X-Client: hermes
``))
  (write-file r ".env" (string "# keys\nOPENROUTER_API_KEY=" fixture-key-2 "\nTELEGRAM_BOT_TOKEN=" fixture-token
                               "\nTELEGRAM_ALLOWED_USERS=8071918233,@someone\nTELEGRAM_HOME_CHANNEL=-100123:77\nexport DISCORD_BOT_TOKEN=\""
                               fixture-token "\"\nDISCORD_ALLOWED_USERS=42\n"))
  (write-file r "SOUL.md" "Speak plainly. Never flatter.")
  (write-file r "memories/MEMORY.md" "Holographic is the memory provider; built-in memory remains active.\n§\nThe repo builds with `just build`; tests take a minute.\n")
  (write-file r "memories/USER.md" "Prefers short answers.\n")
  (write-file r "skills/productivity/notes/SKILL.md" "---\nname: notes\ndescription: Keeps notes.\n---\n\n# Notes\n")
  (write-file r "skills/productivity/notes/scripts/run.py" "print('hi')")
  (write-file r "skills/.archive/old/SKILL.md" "---\nname: old\n---\n")
  (write-file r "profiles/coder/config.yaml" "model:\n  default: gpt-5.5\n")
  (write-file r "profiles/.deleted/gone/config.yaml" "model: {}\n")
  (write-file r "cron/jobs.json"
              ``{"jobs": [
 {"id": "morning", "name": "morning", "prompt": "Summarize overnight mail", "schedule": {"kind": "cron", "expr": "0 9 * * 1-5"}, "enabled": true, "model": "gpt-5.5"},
 {"id": "tick", "name": "tick", "prompt": "Check the queue", "schedule": {"kind": "interval", "minutes": 30}, "enabled": false},
 {"id": "script-only", "name": "script-only", "script": "echo hi", "schedule": {"kind": "cron", "expr": "* * * * *"}}
]}``)
  (def statements
    @[["create table sessions (id text primary key, source text not null, title text, model text, started_at real not null, ended_at real, cwd text)" []]
      ["create table messages (id integer primary key autoincrement, session_id text not null, role text not null, content text, tool_calls text, timestamp real not null)" []]])
  (defn session [id src title model started & messages]
    (array/push statements ["insert into sessions (id, source, title, model, started_at, cwd) values (?, ?, ?, ?, ?, ?)"
                            [id src title model (+ fixture-t0 started 0.0) "/home/op/project"]])
    (each [role content at tool-calls] messages
      (array/push statements ["insert into messages (session_id, role, content, tool_calls, timestamp) values (?, ?, ?, ?, ?)"
                              [id role content tool-calls (+ fixture-t0 at)]])))
  (session "20260623_150503_55c2a9" "cli" "Casual Greeting" "gpt-5.5" 0
           ["user" "[Note: model was just switched from  to gpt-5.5 via /model]" 0.5]
           ["user" "yo" 1] ["assistant" "Hey! What's up?" 3]
           ["user" "what memory options" 7] ["assistant" :null 8 "[{\"id\": \"c1\"}]"]
           ["tool" "{\"success\": true}" 9] ["assistant" "You have two options." 12])
  (session "20260623_151443_bacfba" "cli" :null "gpt-5.5" 600 ["user" "hello?" 601])
  (session "20260623_151650_574118" "telegram" "One and the other" "claude-opus-5" 700
           ["user" "a" 701] ["assistant" "b" 702])
  (sqlite-db (util/path-join r "state.db") statements)
  r)

(defn make-openclaw [box &named token discord]
  (def r (util/path-join box ".openclaw"))
  (def channels @{"telegram" @{"enabled" true "botToken" (or token fixture-token) "dmPolicy" "allowlist"
                               "allowFrom" ["tg:9001"]}})
  (when discord
    (put channels "discord" @{"enabled" true "token" discord "dmPolicy" "allowlist" "allowFrom" ["discord:9002"]}))
  (write-file r "openclaw.json"
              (json/encode
                {"agents" {"main" {"model" "anthropic/claude-opus-5"
                                   "auth" {"profiles" {"anthropic:default" {"type" "api" "key" fixture-key}
                                                       "anthropic:max" {"type" "oauth" "refresh" fixture-refresh}}}}}
                 "providers" {"acmerouter" {"baseUrl" "https://router.example.test/v1" "apiKey" fixture-key-2
                                            "npm" "@ai-sdk/openai-compatible"}}
                 "channels" channels
                 "mcpServers" {"weather" {"command" "uvx" "args" ["weather-mcp"]}}}))
  (write-file r "workspace/AGENTS.md" "# House rules\n\nAnswer in one paragraph.\n")
  (write-file r "workspace/SOUL.md" "Dry, exact, no filler.\n")
  (write-file r "workspace/IDENTITY.md" "You are the operator's second pair of hands.\n")
  (write-file r "workspace/memory/2026-09-01.md" "The staging box reboots on Sundays.\n")
  (write-file r "workspace/skills/weather-brief/SKILL.md" "---\nname: weather-brief\ndescription: A morning weather line.\n---\n\n# Weather brief\n")
  r)

(defn make-qwen [box &opt key-name]
  (def key-name (or key-name "DASHSCOPE_API_KEY"))
  (def r (util/path-join box ".qwen"))
  (write-file r "settings.json"
              (string ``{
  "modelProviders": {"openai": [
    {"id": "qwen3-coder-plus", "name": "Qwen", "baseUrl": "https://dashscope.aliyuncs.com/compatible-mode/v1", "envKey": "`` key-name ``"},
    {"id": "llama3", "name": "Local", "baseUrl": "http://localhost:11434/v1", "envKey": "OLLAMA_KEY"}]},
  "env": {"`` key-name ``": "`` fixture-key ``", "OLLAMA_KEY": "ollama-local-1"},
  "security": {"auth": {"selectedType": "openai"}},
  "model": {"name": "qwen3-coder-plus"}
}
``))
  r)

(defn make-commandcode [box]
  (def r (util/path-join box ".commandcode"))
  (write-file r "auth.json" (string "{\"commandcode\": {\"type\": \"api\", \"key\": \"" fixture-key "\"}}\n"))
  r)

(defn make-windsurf [box]
  (def r (util/path-join box ".codeium/windsurf"))
  (write-file r "memories/global_rules.md" "Always run the linter before committing.\n")
  (write-file r "memories/2026-08-30-deploys.md" "Deploys go out at 16:00 UTC.\n")
  r)

(defn make-codex [box]
  (def r (util/path-join box ".codex"))
  (write-file r "config.toml"
              "model = \"gpt-5.6\"\nmodel_provider = \"acmeprivate\"\n\n[model_providers.acmeprivate]\nname = \"Acme Private\"\nbase_url = \"https://private.example.test/v1\"\nenv_key = \"ACMEPRIVATE_API_KEY\"\nwire_api = \"chat\"\n\n[mcp_servers.docs]\ncommand = \"uvx\"\nargs = [\"docs-mcp\"]\n")
  (write-file r "auth.json" (string "{\"ACMEPRIVATE_API_KEY\": \"" fixture-key "\", \"auth_mode\": \"apikey\"}\n"))
  (write-file r "AGENTS.md" "# Codex rules\n\nSmall diffs.\n")
  r)

# --- reading a plan back --------------------------------------------------------------

(defn hermes-plan [&named overwrite only without]
  (plan/make-plan (api/settings) :src "hermes" :overwrite overwrite :only only :without without))

(defn items [p kind] (filter |(= kind ($ :kind)) (p :items)))
(defn statuses [p kind] (map |($ :status) (items p kind)))
(defn sorted [xs] (sort (array ;xs)))
(defn item [p kind needle]
  (find |(or (string/find needle (or ($ :destination) "")) (string/find needle (or ($ :source) ""))) (items p kind)))
(defn reason [p kind needle] (or (get (item p kind needle) :reason) ""))
(defn has? [hay needle] (truthy? (string/find needle (string hay))))

(defn home-facts [src]
  (def h (home/open-home src (api/settings)))
  (home/read-homes [h] :sessions false :read-text true :tally true :budget 200)
  (h :facts))

(defn fact-ids [facts kind]
  (sorted (map |($ :id) (filter |(= kind ($ :kind)) facts))))

(defn cfg [& path] (config/invalidate) (config/get-in path))
(defn auth-key [id] (get-in (config/auth) ["api_keys" id "key"]))

# --- the readers ------------------------------------------------------------------------

(deftest "toml: a codex config reads into the JSON shape"
  (def c (toml/read-toml "model = \"gpt-5.6\"\n[model_providers.acme]\nname = \"Acme\"\nbase_url = \"https://a.test/v1\"\n\n[[profiles]]\nname = \"one\"\n[[profiles]]\nname = \"two\"\n"))
  (check (= "gpt-5.6" (c "model")))
  (check (= "https://a.test/v1" (get-in c ["model_providers" "acme" "base_url"])))
  (check (= 2 (length (c "profiles"))) "an array of tables")
  (check (= "two" (get-in c ["profiles" 1 "name"]))))

(deftest "toml: every scalar form"
  (def c (toml/read-toml "int = 42\nneg = -7\nunder = 1_000\nhex = 0xff\nflt = 3.5\nexp = 1e3\nyes = true\nno = false\nbasic = \"a\\tb\\u00e9\"\nlit = 'C:\\path'\nml = \"\"\"\nline one\nline two\"\"\"\narr = [1, 2,\n  3]\ninline = { a = 1, b = \"x\" }\ndotted.key = \"v\"\n\"quoted key\" = 1\n"))
  (check (= 42 (c "int")))
  (check (= -7 (c "neg")))
  (check (= 1000 (c "under")))
  (check (= 255 (c "hex")))
  (check (= 3.5 (c "flt")))
  (check (= 1000 (c "exp")))
  (check (= true (c "yes")))
  (check (= false (c "no")) "false is a value, not absent")
  (check (= "a\tb\xc3\xa9" (c "basic")))
  (check (= "C:\\path" (c "lit")))
  (check (= "line one\nline two" (c "ml")))
  (check (deep= @[1 2 3] (c "arr")))
  (check (= "x" (get-in c ["inline" "b"])))
  (check (= "v" (get-in c ["dotted" "key"])))
  (check (= 1 (c "quoted key"))))

(deftest "toml: a refusal names its line"
  (check (= "line 2: a key with no =" (try (toml/read-toml "a = 1\nb\n") ([e] (text/error-text e)))))
  (check (= "line 2: a is set twice" (try (toml/read-toml "a = 1\na = 2\n") ([e] (text/error-text e)))))
  (check (deep= @{} (toml/read-toml ""))))

(deftest "yaml: the block dialect"
  (def [c refusals] (yaml/read-yaml "# top\nmodel:\n  default: gpt-5.5  # trailing\n  provider: \"custom:x\"\nlist:\n- a\n- b: 1\n  c: two\nflow: [1, \"x y\", true]\nmap: {a: 1, b: null}\nempty: {}\nn: ~\nblock: |\n  one\n  two\nfolded: >\n  one\n  two\nquoted: 'it''s'\n"))
  (check (empty? refusals))
  (check (= "gpt-5.5" (get-in c ["model" "default"])))
  (check (= "custom:x" (get-in c ["model" "provider"])))
  (check (= "a" (get-in c ["list" 0])))
  (check (= "two" (get-in c ["list" 1 "c"])))
  (check (deep= @[1 "x y" true] (c "flow")))
  (check (= 1 (get-in c ["map" "a"])))
  (check (= :null (c "n")))
  (check (= "one\ntwo\n" (c "block")))
  (check (= "one two\n" (c "folded")))
  (check (= "it's" (c "quoted")))
  (check (deep= [@{} @[]] (yaml/read-yaml ""))))

(deftest "yaml: a section it cannot read costs that section alone"
  (def [c refusals] (yaml/read-yaml "providers:\n  openai:\n    api_key: kept\ndisplay:\n  personalities:\n    a line that is no key and no item\nmodel:\n  default: gpt-5.5\n"))
  (check (= "kept" (get-in c ["providers" "openai" "api_key"])) "the sections around it read")
  (check (= "gpt-5.5" (get-in c ["model" "default"])))
  (check (nil? (c "display")) "the broken one does not")
  (check (deep= @["display"] (map first refusals)))
  (check (has? (get-in refusals [0 1]) "no key") "and the refusal says why")
  (check (has? (text/error-text (try (yaml/read-yaml "good: 1\nbad: *ref\nafter: 2") ([e] e))) "anchors")
         "an alias costs the document"))

(deftest "yaml: a wrapped plain scalar folds"
  (def [c] (yaml/read-yaml "description: a long\n  line wrapped\n  twice\nnext: 1\n"))
  (check (= "a long line wrapped twice" (c "description")))
  (check (= 1 (c "next"))))

(deftest "env file: names and values, the later line winning"
  (def env (yaml/read-env-file "# keys\nOPENROUTER_API_KEY=or-1\nexport DISCORD_BOT_TOKEN=\"disc-1\"\nTELEGRAM_ALLOWED_USERS='1,2'\nEMPTY=\nBROKEN LINE\nOPENROUTER_API_KEY=or-2\n"))
  (check (deep= [["DISCORD_BOT_TOKEN" "disc-1"] ["TELEGRAM_ALLOWED_USERS" "1,2"] ["EMPTY" ""] ["OPENROUTER_API_KEY" "or-2"]]
                (tuple ;(map |(tuple ;$) env)))
         (string/format "%j" env)))

(deftest "the clock reads seconds as UTC"
  (check (= "1970-01-01T00:00:00.000Z" (text/iso-time 0)))
  (check (= "2026-06-23T22:05:07.000Z" (text/iso-time 1782252307)))
  (check (= "2026-06-23T22:05:07.250Z" (text/iso-time 1782252307.25)))
  (check (= "2026-06-23T22:05:07.000Z" (transcripts/iso-from-any "2026-06-23T22:05:07")))
  (check (= "2026-06-23T22:05:07.000Z" (transcripts/iso-from-any 1782252307000)))
  (check (nil? (transcripts/iso-from-any "soon"))))

(deftest "worlds: the manifest is data, detection a stat over the box"
  (fresh)
  (check (every? (map |(and (string? ($ :name)) (indexed? ($ :roots)) (indexed? ($ :evidence))) worlds/agent-worlds)))
  (check (empty? (worlds/detect)) "an empty box holds no world")
  (make-codex worlds/*agent-home*)
  (make-commandcode worlds/*agent-home*)
  (def found (map |(get-in $ [:world :name]) (worlds/detect)))
  (check (deep= @["codex" "commandcode"] (sorted found)))
  (os/touch (util/path-join worlds/*agent-home* ".commandcode/auth.json") 100 100)
  (write-file worlds/*agent-home* ".codex/history.jsonl" "{}\n")
  (check (= "codex" (get-in (first (worlds/detect)) [:world :name])) "the most recently used first"))

(deftest "a gateway is known by its command, not a word in it"
  (def code (string "import os, sys, runpy; os.environ.pop('PYTHONHOME', None); "
                    "sys.path.insert(0, '/home/op/.hermes/hermes-agent'); import hermes_bootstrap; "
                    "runpy.run_module('hermes_cli.main', run_name='__main__', alter_sys=True)"))
  (def store-argv ["/home/op/.hermes/store/bin/python3" "-I" "-c" code "gateway" "run" "--replace"])
  (def chat ["/home/op/.hermes/store/bin/python3" "-I" "-c" code "chat" "-q" "is the gateway up"])
  (defn gateway? [argv unit &opt comm] (truthy? (takeover/gateway-command? argv (string unit "-gateway.service") comm)))
  (each argv ["openclaw gateway --port 18789" "openclaw --profile work gateway run"
              "node /usr/local/bin/openclaw gateway --port 18789"
              "/usr/bin/node --max-old-space-size=4096 /usr/lib/node_modules/openclaw/dist/index.js gateway"
              "openclaw-gateway"]
    (check (gateway? argv "openclaw") argv))
  (check (gateway? ["openclaw"] "openclaw" "openclaw-gatewa") "the title, as the kernel keeps 15 characters of it")
  (each argv ["/home/op/.hermes/hermes-agent/venv/bin/python -m hermes_cli.main gateway run"
              "python -X dev -m hermes_cli.main gateway run"
              "python3 /home/op/.local/bin/hermes gateway run --replace"
              "hermes -p work gateway" "python3 /opt/hermes-agent/gateway/run.py" "hermes-gateway"
              store-argv (string/join store-argv " ")]
    (check (gateway? argv "hermes") (string/format "%j" argv)))
  (check (gateway? ["/usr/bin/python3" "-I" "-c" "exec(a_launcher_this_reader_does_not_know)" "gateway" "run"] "hermes" "hermes"))
  (each argv ["journalctl --user -fu openclaw-gateway" "journalctl --user -fu hermes-gateway.service"
              "tail -f /home/op/.openclaw/logs/gateway.log" "vim /home/op/.hermes/gateway.json"
              "bash drive.sh openclaw gateway" "openclaw logs --follow" "openclaw gateway status"
              "hermes chat -q restart the gateway please"
              "/home/op/.hermes/hermes-agent/venv/bin/python -m hermes_cli.main chat"
              chat (string/join chat " ")]
    (check (not (some |(gateway? argv $ "hermes") ["openclaw" "hermes"])) (string/format "%j" argv))))

(deftest "an MCP server's line masks what may be a secret"
  (each [command args line]
        [["npx" ["-y" "mcp-remote" "https://mcp.example/sse" "--header" "Authorization: Bearer sk-live-SECRET123"]
          "npx -y mcp-remote and 3 more arguments (fetched from npm)"]
         ["docker" ["run" "-i" "--rm" "-e" "GITHUB_PERSONAL_ACCESS_TOKEN=ghp_SECRET0123456789" "ghcr.io/github/github-mcp-server"]
          "docker run and 5 more arguments (fetched from a container registry)"]
         ["mcp-server-postgres" ["postgresql://admin:SECRETPW@db.internal/prod"] "mcp-server-postgres with 1 argument"]
         ["uvx" ["--from" "git+https://bot:SECRETPW@git.example/mcp.git" "mcp-git"]
          "uvx --from git+https://[set]@git.example/mcp.git and 1 more argument (fetched from PyPI)"]
         ["uvx" ["--api-key" "SECRET-sk-proj-0123456789" "--token=SECRET" "pkg"]
          "uvx --api-key [set] and 2 more arguments (fetched from PyPI)"]
         ["uvx" ["--token=SECRET" "-y" "pkg" "sk-proj-SECRET0123456789"]
          "uvx --token=[set] -y pkg and 1 more argument (fetched from PyPI)"]
         ["cmd" ["/c" "npx" "-y" "@upstash/context7-mcp"] "cmd /c npx -y @upstash/context7-mcp (fetched from npm)"]]
    (check (= line (plan/server-line @{"command" command "args" args})) line))
  (check (= "https://[set]@mcp.example/sse?token=[set]"
            (plan/server-line @{"url" "https://bot:SECRETPW@mcp.example/sse?token=SECRET"}))))

(deftest "frontmatter: the block alone"
  (each [txt fields body]
        [["---\nname: a\n---\nbody\n\n" [["name" "a"]] "body"]
         ["---\r\nname: a\r\n---\r\nx\r\ny\r\n" [["name" "a"]] "x\ny"]
         ["---\nname: a\n---" [["name" "a"]] ""]
         ["---\nmetadata:\n  type: user\n---\n\nhi" [["metadata.type" "user"]] "\nhi"]
         ["---\nname: a\n" nil "---\nname: a\n"]
         ["no block" nil "no block"]]
    (def [got-fields got-body] (home/frontmatter txt))
    (check (deep= (map |(tuple ;$) (or fields [])) (map |(tuple ;$) (or got-fields []))) (string/format "fields of %j: %j" txt got-fields))
    (check (= body (string got-body)) (string/format "body of %j: %j" txt got-body)))
  (check (= "hello world" (text/one-line-of "\n  \n-- \n  hello   world \nnext" 80)))
  (check (= "" (text/one-line-of nil 80))))

# --- the shape readers ------------------------------------------------------------------

(import /nodecode/import/tally)

(defn classify [txt &opt src]
  (shape/classify-tree (json/decode txt) (or src "settings.json") "test"))

(deftest "shape: a credential under any spelling and any depth"
  (fresh)
  (check (deep= @["anthropic" "openai"]
                (fact-ids (classify (string "{\"agents\": {\"main\": {\"auth\": {\"profiles\": {\"anthropic:default\": {\"type\": \"api\", \"key\": \""
                                            fixture-key "\"}, \"openai\": {\"apiKey\": \"" fixture-key-2 "\"}}}}}}")) :provider))))

(deftest "shape: a grant is kept out and named"
  (def facts (classify (string "{\"claudeAiOauth\": {\"accessToken\": \"" fixture-key "\", \"refreshToken\": \"" fixture-refresh "\", \"expiresAt\": 1}}")))
  (check (empty? (fact-ids facts :provider)) "a grant is never a key")
  (check (deep= @["claudeaioauth"] (fact-ids facts :oauth)) (string/format "%j" (fact-ids facts :oauth)))
  (check (deep= @["anthropic"] (fact-ids (classify (string "{\"profiles\": {\"anthropic:max\": {\"type\": \"oauth\", \"refresh\": \"" fixture-refresh "\"}}}")) :oauth))
         "an explicit type says so too"))

(deftest "shape: a settings value that only looks like a key is no key"
  (check (empty? (fact-ids (classify "{\"cachedUsageUtilization\": {\"utilization\": {\"seven_day_breakdown\": {\"rows\": [{\"key\": \"seven_day\", \"value\": 12}]}}}}") :provider)))
  (check (empty? (fact-ids (classify (string "{\"settings\": {\"key\": \"" fixture-key "\"}}")) :provider)))
  (check (deep= @["anthropic"] (fact-ids (classify (string "{\"anthropic\": {\"type\": \"api\", \"key\": \"" fixture-key "\"}}") "auth.json") :provider)))
  (def perms (classify "{\"permissions\": {\"contents\": \"read\", \"id-token\": \"write\"}}"))
  (check (empty? (fact-ids perms :oauth)) "`write' is not a token")
  (check (empty? (fact-ids perms :provider))))

(deftest "shape: an environment name map"
  (check (deep= @["acmerouter"] (fact-ids (classify (string "{\"ACMEROUTER_API_KEY\": \"" fixture-key "\", \"auth_mode\": \"apikey\"}") "auth.json") :provider)))
  (check (empty? (fact-ids (classify (string "{\"TELEGRAM_BOT_TOKEN\": \"" fixture-token "\"}") ".env") :provider))))

(deftest "shape: an MCP map is strict about what a server is"
  (check (deep= @["weather"] (fact-ids (classify "{\"mcpServers\": {\"weather\": {\"command\": \"uvx\", \"args\": [\"weather-mcp\"]}}}") :mcp)))
  (def facts (classify "{\"mcp\": {\"docs\": {\"type\": \"local\", \"command\": [\"opencode\", \"x\", \"mcp\"], \"enabled\": true}}}"))
  (check (deep= @["docs"] (fact-ids facts :mcp)) "a command written as a list is a command")
  (def object (get-in (find |(= :mcp ($ :kind)) facts) [:value :object]))
  (check (= "opencode" (get object "command")) "its head is the program")
  (check (deep= @["x" "mcp"] (get object "args")) "and the rest are the arguments")
  (check (empty? (fact-ids (classify "{\"validation_lanes\": {\"one\": {\"command\": \"just test\", \"owner\": \"me\"}, \"two\": {\"command\": \"just lint\", \"owner\": \"me\"}}}") :mcp)))
  (check (empty? (fact-ids (classify "{\"connection\": {\"host\": \"db.example.test\", \"port\": 5432}}") :mcp))))

(deftest "shape: a model pick however it is written"
  (defn pick [txt]
    (when-let [f (find |(= :model ($ :kind)) (classify txt))]
      [(get-in f [:value :provider]) (get-in f [:value :model])]))
  (check (= ["anthropic" "claude-opus-5"] (pick "{\"model\": \"anthropic/claude-opus-5\"}")))
  (check (= ["acmeprivate" "gpt-5.6"] (pick "{\"model\": \"gpt-5.6\", \"model_provider\": \"acmeprivate\"}")))
  (check (= ["subrouter-1" "gpt-5.5"] (pick "{\"model\": {\"default\": \"gpt-5.5\", \"provider\": \"custom:subrouter-1\"}}")))
  (check (= [nil "gpt-5.5"] (pick "{\"defaultModel\": \"gpt-5.5\"}")))
  (check (= ["openrouter" "anthropic/claude-sonnet-4.5"] (pick "{\"model\": {\"default\": \"anthropic/claude-sonnet-4.5\", \"provider\": \"openrouter\"}}")))
  (check (= ["openrouter" "anthropic/claude-sonnet-4.5"] (pick "{\"model\": {\"default\": \"openrouter/anthropic/claude-sonnet-4.5\", \"provider\": \"openrouter\"}}")))
  (check (= ["ollama" "llama3:8b"] (pick "{\"model\": \"llama3:8b\", \"model_provider\": \"ollama\"}"))))

(deftest "shape: a cron job by its schedule and prompt"
  (def facts (classify ``{"jobs": [
  {"name": "morning", "prompt": "Summarize mail", "schedule": {"kind": "cron", "expr": "0 9 * * 1-5"}},
  {"name": "tick", "prompt": "Check the queue", "schedule": {"kind": "interval", "minutes": 30}},
  {"name": "script-only", "script": "echo hi", "schedule": {"kind": "cron", "expr": "* * * * *"}}]}``))
  (defn job [id] (find |(and (= :cron ($ :kind)) (= id ($ :id))) facts))
  (check (deep= @["morning" "script-only" "tick"] (fact-ids facts :cron)))
  (check (nil? (get-in (job "script-only") [:value :prompt])))
  (check (= "every 30m" (get-in (job "tick") [:value :schedule]))))

(deftest "tally: a day of work, halved every fortnight"
  (def now 1792000000)
  (def day 86400)
  (set tally/*now* now)
  (def scores (tally/tally-scores [[now "p" "a" 400 "high"] [now "p" "b" 100 "low"]
                                   [(- now (* 14 day)) "p" "b" 50 "xhigh"] [(- now day) "p" "a" 10 "xhigh"]
                                   [now "p" "c" 0 nil] [(- now (* 91 day)) "p" "d" 1000 nil]]))
  (set tally/*now* nil)
  (check (deep= @["a" "b"] (map |($ :model) scores)))
  (check (< (math/abs (- (+ 0.8 (math/pow 0.5 (/ 1 14))) ((first scores) :score))) 1e-9))
  (check (< (math/abs (- 0.7 ((scores 1) :score))) 1e-9))
  (check (= [2 150 "low"] [((scores 1) :days) ((scores 1) :tokens) ((scores 1) :effort)]))
  (check (= "high" ((first scores) :effort))))

# --- the plan over a box --------------------------------------------------------------

(deftest "a dry plan names every piece and writes nothing"
  (def [home box] (fresh))
  (make-hermes box)
  (def p (hermes-plan))
  (check (deep= @["auth.json api_keys.openrouter" "auth.json api_keys.subrouter-1" "general.default_model" "providers.subrouter-1"]
                (sorted (map |($ :destination) (items p "providers")))))
  (check (every? (map |(= "imported" $) (statuses p "providers"))))
  (check (has? (reason p "providers" "general.default_model") "gpt-5.5 on subrouter-1"))
  (check (deep= @["imported"] (statuses p "instructions")) "one persona")
  (check (deep= @["imported" "imported" "imported"] (statuses p "memory")))
  (check (deep= @["imported"] (statuses p "skills")) "one library")
  (check (nil? (item p "skills" ".archive")) "a hidden folder is not walked")
  (check (deep= @["imported"] (statuses p "profiles")))
  (check (has? (reason p "profiles" "profiles/coder") "nodecode -p coder import hermes --source"))
  (check (deep= @["imported" "imported" "skipped" "skipped"] (sorted (statuses p "mcp"))))
  (check (has? (reason p "mcp" "github") "cwd dropped"))
  (check (deep= @["imported" "imported"] (statuses p "channels")) "telegram and discord")
  (check (has? (reason p "channels" "channels.telegram") "token in a 0600 file"))
  (check (deep= @["imported" "imported" "skipped"] (sorted (statuses p "cron"))) "a cron expression and a paused job land; a script does not")
  (check (= "0 9 * * 1-5" (reason p "cron" "morning")))
  (check (= "every 30m, paused" (reason p "cron" "tick")))
  (check (= 2 (count |(= "imported" $) (statuses p "sessions"))))
  (def report (plan/report-text p))
  (check (has? report "dry run"))
  (each secret [fixture-key fixture-key-2 fixture-token "FAKE-not-a-token-github" "FAKE-not-a-token-docs"]
    (check (not (has? report secret)) "no key or token is ever printed"))
  (check (not (util/exists? (util/path-join home "auth.json"))) "nothing written")
  (check (not (util/exists? (util/path-join home "SOUL.md"))))
  (check (not (util/exists? (util/path-join home "config.jsonc"))))
  (check (not (util/exists? (util/path-join home "cells"))) "no knowledge cell either"))

(deftest "a plan without the conversations says they were left where they are"
  (def [home box] (fresh))
  (make-hermes box)
  (check (= false ((plan/plan-json (hermes-plan)) "sessions_left")) "a whole plan brings them")
  (def p (hermes-plan :without "providers,sessions"))
  (check (empty? (items p "sessions")) "the walk's rest leaves them out")
  (check (= true ((plan/plan-json p) "sessions_left")) "and its JSON says some are left")
  (check (= true ((plan/plan-json (hermes-plan :only "providers")) "sessions_left")) "the keys alone leave them too")
  (def answer (json/decode (api/run-request {"source" "hermes" "without" "sessions" "json" true} nil false)))
  (check (= true (answer "sessions_left")) "the admin op answers the plan's JSON when asked")
  (check (has? (answer "report") "dry run") "the report inside it")
  (check (not (has? (api/run-request {"source" "hermes" "without" "sessions"} nil false) "sessions_left")) "else the report alone"))

(deftest "applied, each piece lands where it belongs"
  (def [home box] (fresh))
  (make-hermes box)
  (def st (store/open (paths/store-path)))
  (def p (plan/make-plan (api/settings st) :src "hermes" :without "cron"))
  (plan/apply-plan p)
  (plan/write-report p plan/report-text)
  (check (zero? (count |(= "error" ($ :status)) (p :items)))
         (string/join (map |(string ($ :kind) " " ($ :reason)) (filter |(= "error" ($ :status)) (p :items))) "; "))
  (check (= "https://ai.example.test/v1" (cfg "providers" "subrouter-1" "base_url")))
  (check (= "openai-completions" (cfg "providers" "subrouter-1" "sdk")))
  (check (= "subrouter-1" (cfg "general" "default_model" "provider")))
  (check (= "gpt-5.5" (cfg "general" "default_model" "model")))
  (check (= "npx" (cfg "mcp" "servers" "github" "command")))
  (check (= "info" (cfg "mcp" "servers" "github" "env" "LOG_LEVEL")))
  (check (= false (cfg "mcp" "servers" "github" "enabled")) "a server lands off")
  (check (deep= @["8071918233" "someone"] (cfg "channels" "telegram" "allowed_users")))
  (check (= true (cfg "channels" "telegram" "reactions")))
  (check (= true (cfg "channels" "telegram" "enabled")) "a bot nobody else polls lands live")
  (check (deep= @["channel-discord" "channel-telegram"] (sorted ensured)) "and each channel cell starts afresh to read it")
  (check (= true (cfg "channels" "discord" "enabled")) "discord lands live as telegram does")
  (check (not (has? (reason p "channels" "channels.discord") "waits in config.jsonc")) "its section does not wait")
  (check (= fixture-key (auth-key "subrouter-1")))
  (check (= fixture-key-2 (auth-key "openrouter")))
  (check-mode (paths/auth-path) 8r600 "auth.json is the operator's alone")
  (check (= "## hermes — SOUL.md\n\nSpeak plainly. Never flatter.\n" (string (slurp (util/path-join home "SOUL.md")))) (string/format "%j" (slurp (util/path-join home "SOUL.md"))))
  (def secret (util/path-join home "secrets/channels.telegram.token_file"))
  (check (= fixture-token (string/trim (or (util/slurp-or secret) ""))) "the bot token is a file of its own")
  (check-mode secret 8r600)
  (def config-text (slurp (paths/config-path)))
  (each s [fixture-key fixture-token "FAKE-not-a-token-github" "FAKE-not-a-token-docs"]
    (check (not (has? config-text s)) "no secret in config.jsonc"))
  (def known (layer/knowledge))
  (check (= 3 (count |(string/has-prefix? "hermes-" (or ($ :name) "")) known)) "three memories, kept")
  (def notes (find |(= "notes" ($ :name)) known))
  (check notes "the skill is read where it is, through its link")
  (check (and notes (has? (notes :body) "# Notes")))
  (check (= :link (os/lstat (util/path-join home "cells/linked-skills/hermes-skills-productivity") :mode)) "a link, not a copy")
  (check (store/session st "hermes-20260623_150503_55c2a9") "the conversation is a session here")
  (def evs (store/session-events st "hermes-20260623_150503_55c2a9"))
  (check (= "2026-06-23T22:05:03.000Z" ((first evs) "occurred_at")) "on its own clock")
  (check (= 2 (count |(= "turn.completed" ($ "type")) evs)) "two exchanges, the aside and the tool round folded")
  (check (util/dir? (paths/profile-home "coder")) "the profile is a home")
  (check (util/file? (p :report-path)) "the report is on disk")
  (check (has? (slurp (p :report-path)) "imported"))
  (check (string/has-prefix? box (paths/profile-home "coder")))
  (store/close st))

(deftest "a dry plan applied twice: the second run finds it all here"
  (def [home box] (fresh))
  (make-hermes box)
  (def st (store/open (paths/store-path)))
  (plan/apply-plan (plan/make-plan (api/settings st) :src "hermes" :without "profiles"))
  (def again (plan/make-plan (api/settings st) :src "hermes" :without "profiles"))
  (check (= "skipped" (get (item again "sessions" "hermes-20260623_150503_55c2a9") :status)) "a session already here")
  (check (not= "imported" (get (item again "providers" "providers.subrouter-1") :status)))
  (check (not= "imported" (get (item again "instructions" "SOUL.md") :status)) "the persona is not added twice")
  (check (not= "imported" (get (item again "channels" "channels.telegram") :status)))
  (check (= 2 (count |(= "already here" ($ :reason)) (items again "cron"))) "a job is not added twice")
  (def cron-env (get-in cells/state [:cells "cron" :env]))
  (def jobs (get-in cron-env ['jobs :ref 0]))
  (def morning (find |(= "morning" ($ :name)) jobs))
  (def tick (find |(= "tick" ($ :name)) jobs))
  (check (and morning (= :active (morning :state))) "the cron expression is a job")
  (check (and tick (= :paused (tick :state))) "a job off in its home lands paused")
  (check (= "gpt-5.5" (get-in morning [:target "model"])) "its model is carried")
  (check (util/file? (util/path-join home "cron/jobs.json")) "the registry is on disk")
  (check (= :loaded (get-in cells/state [:cells "mcp" :status])) "applying an MCP server installs the mcp cell")
  (plan/apply-plan again)
  (check (= 1 (length (string/find-all "Speak plainly" (slurp (util/path-join home "SOUL.md"))))))
  (store/close st))

(deftest "an MCP server's secrets stay where they are"
  (def [home box] (fresh))
  (make-hermes box)
  (def p (hermes-plan :only "mcp"))
  (def left (filter |(= "skipped" ($ :status)) (items p "mcp")))
  (def github (find |(= "mcp.servers.github" ($ :destination)) left))
  (def docs (find |(= "mcp.servers.docs" ($ :destination)) left))
  (check (has? (github :reason) "env GITHUB_PERSONAL_ACCESS_TOKEN") "the variable, by name")
  (check (has? (docs :reason) "headers Authorization") "the header, by name")
  (check (not (has? (github :reason) "LOG_LEVEL")) "and only the secrets")
  (check (has? (github :reason) "config.jsonc") "and where to add it by hand")
  (check (has? (reason p "mcp" "mcp.servers.github") "npx -y @modelcontextprotocol/server-github (fetched from npm)"))
  (plan/apply-plan p)
  (plan/write-report p plan/report-text)
  (check (= "https://docs.example.test/mcp" (cfg "mcp" "servers" "docs" "url")))
  (check (= "hermes" (cfg "mcp" "servers" "docs" "headers" "X-Client")))
  (check (nil? (cfg "mcp" "servers" "docs" "headers" "Authorization")))
  (def report (slurp (p :report-path)))
  (each s ["FAKE-not-a-token-github" "FAKE-not-a-token-docs"]
    (check (not (has? (slurp (paths/config-path)) s)))
    (check (not (has? report s)))))

(deftest "a world nobody here has reads by shape (openclaw)"
  (def [home box] (fresh))
  (make-openclaw box)
  (def facts (home-facts "openclaw"))
  (check (deep= @["acmerouter" "anthropic"] (sorted (distinct (fact-ids facts :provider)))) (string/format "%j" (fact-ids facts :provider)))
  (check (deep= @["anthropic"] (fact-ids facts :oauth)) "the grant is named and left")
  (check (deep= @["weather"] (fact-ids facts :mcp)))
  (check (deep= @["weather-brief"] (fact-ids facts :skill)))
  (check (deep= @["AGENTS" "IDENTITY" "SOUL"] (fact-ids facts :instructions)))
  (check (= 1 (length (fact-ids facts :memory))) "and its memory day file")
  (check (deep= @["telegram"] (fact-ids facts :channel)))
  (def model (find |(= :model ($ :kind)) facts))
  (check (and model (= "anthropic" (get-in model [:value :provider])) (= "claude-opus-5" (get-in model [:value :model])))))

(deftest "command code and windsurf"
  (def [home box] (fresh))
  (make-commandcode box)
  (make-windsurf box)
  (check (deep= @["commandcode"] (fact-ids (home-facts "commandcode") :provider)))
  (def facts (home-facts "windsurf"))
  (check (= 1 (length (fact-ids facts :memory))) "the dated memory file")
  (check (deep= @["GLOBAL_RULES"] (fact-ids facts :instructions)) "the rules are instructions"))

(deftest "rules land in AGENTS.md, a persona in SOUL.md"
  (def [home box] (fresh))
  (write-file box ".claude/settings.json" "{}")
  (write-file box ".claude/CLAUDE.md" "# House rules\n\nUse just.\n")
  (make-codex box)
  (make-windsurf box)
  (make-openclaw box)
  (def rules (util/path-join home "AGENTS.md"))
  (def soul (util/path-join home "SOUL.md"))
  (def p (plan/make-plan (api/settings) :only "instructions"))
  (def its (items p "instructions"))
  (check (deep= @[rules soul] (text/distinct-list (map |($ :destination) its))))
  (check (every? (map |(= "imported" ($ :status)) its)))
  (check (has? (reason p "instructions" "SOUL") "a terminal session does not read SOUL.md"))
  (plan/apply-plan p)
  (def r (slurp rules))
  (each s ["Use just." "Small diffs." "Always run the linter" "Answer in one paragraph." "## claude — CLAUDE.md"]
    (check (has? r s) s))
  (check (not (has? r "Dry, exact")) "no persona among the rules")
  (def v (slurp soul))
  (check (has? v "Dry, exact"))
  (check (has? v "second pair of hands"))
  (check (not (has? v "Use just.")) "no rules in the voice")
  # An AGENTS.md already here is the operator's: it stays, first.
  (def [home2] (fresh))
  (write-file box ".claude/CLAUDE.md" "# House rules\n\nUse just.\n")
  (set worlds/*agent-home* box)
  (write-file home2 "AGENTS.md" "mine")
  (plan/apply-plan (plan/make-plan (api/settings) :only "instructions"))
  (def mine (slurp (util/path-join home2 "AGENTS.md")))
  (check (string/has-prefix? "mine" mine) "what was here stays, first")
  (check (has? mine "## codex — AGENTS.md")))

(deftest "a home written in TOML (codex)"
  (def [home box] (fresh))
  (make-codex box)
  (def facts (home-facts "codex"))
  (check (deep= @["acmeprivate"] (distinct (fact-ids facts :provider))))
  (check (deep= @["docs"] (fact-ids facts :mcp)))
  (check (deep= @["AGENTS"] (fact-ids facts :instructions)))
  (plan/apply-plan (plan/make-plan (api/settings) :src "codex"))
  (check (= "https://private.example.test/v1" (cfg "providers" "acmeprivate" "base_url")))
  (check (= "acmeprivate" (cfg "general" "default_model" "provider")))
  (check (= fixture-key (auth-key "acmeprivate"))))

(deftest "naming no world merges every home, newest first"
  (def [home box] (fresh))
  (make-commandcode box)
  (make-openclaw box)
  (def p (plan/make-plan (api/settings)))
  (check (< 1 (length (p :homes))) "both homes are read")
  (def ks (filter |(has? (or ($ :destination) "") "auth.json api_keys.") (items p "providers")))
  (check (= 3 (length ks)) (string/format "%j" (map |($ :destination) ks)))
  (each id ["acmerouter" "anthropic" "commandcode"]
    (check (find |(has? ($ :destination) id) ks) (string id "'s key lands")))
  (check (has? (plan/plan-source-line p) "Openclaw")))

(deftest "a fact already here is never clobbered"
  (def [home box] (fresh))
  (make-hermes box)
  (spit (paths/config-path) ``{"providers": {"subrouter-1": {"sdk": "anthropic"}},
    "general": {"default_model": {"provider": "x", "model": "y"}},
    "mcp": {"servers": {"github": {"command": "mine"}}},
    "channels": {"telegram": {"enabled": true}}}``)
  (config/invalidate)
  (spit (util/path-join home "SOUL.md") "mine")
  (def p (hermes-plan))
  (each [kind needle] [["providers" "providers.subrouter-1"] ["providers" "general.default_model"]
                       ["mcp" "mcp.servers.github"] ["channels" "channels.telegram"]]
    (check (= "conflict" (get (item p kind needle) :status)) needle))
  (check (= "conflict" ((first (items p "instructions")) :status)))
  (check (has? ((first (items p "instructions")) :reason) "--overwrite puts this one in its place"))
  (check (has? (reason p "mcp" "mcp.servers.github") "--overwrite"))
  (def over (hermes-plan :overwrite true))
  (check (= "imported" (get (item over "mcp" "mcp.servers.github") :status)))
  (check (has? ((first (items over "instructions")) :reason) "in place of your own"))
  (plan/apply-plan over)
  (check (= "npx" (cfg "mcp" "servers" "github" "command")) "--overwrite replaces it"))

(deftest "a bot a gateway outside its unit polls lands off, held"
  (def [home box] (fresh))
  (make-openclaw box)
  (set takeover/*running-probe*
       (fn [units] (if (index-of "openclaw-gateway.service" units) @["pid 4242: openclaw gateway --port 18789"] @[])))
  (def p (plan/make-plan (api/settings) :src "openclaw"))
  (plan/apply-plan p)
  (set takeover/*running-probe* (fn [units] running))
  (check (= false (cfg "channels" "telegram" "enabled")) "off while the other gateway polls its token")
  (check (has? (reason p "channels" "channels.telegram") "it comes on by itself once that gateway stops"))
  (def skip (find |(= "pid 4242: openclaw gateway --port 18789" ($ :source)) (p :items)))
  (check (and skip (= "skipped" (skip :status))) "a process outside its unit is not stopped")
  (check (and skip (has? (skip :reason) "is not stopped from here")))
  (check (empty? stopped))
  (check (deep= @["telegram"] (takeover/held-platforms)) "the bot is on the held record")
  (check (deep= @["channel-telegram"] ensured) "its cell reads the section, off")
  (check (has? (plan/report-text p) "another gateway: running — pid 4242: openclaw gateway --port 18789"))
  (check (= fixture-token (string/trim (slurp (util/path-join home "secrets/channels.telegram.token_file"))))))

(deftest "a gateway in its systemd unit is stopped first, and its bots land live"
  (def [home box] (fresh))
  (make-openclaw box)
  (var up true)
  (set takeover/*running-probe*
       (fn [units] (if (and up (index-of "openclaw-gateway.service" units))
                     @["systemd user unit openclaw-gateway.service is active"] @[])))
  (set takeover/*gateway-stop* (fn [unit] (array/push stopped unit) (set up false) (string unit " stopped and disabled")))
  (def p (plan/make-plan (api/settings) :src "openclaw"))
  (def bot (item p "channels" "channels.telegram"))
  (check (has? (bot :reason) "live once openclaw-gateway.service is stopped") (bot :reason))
  (def stop (find |(= "openclaw-gateway.service" ($ :source)) (p :items)))
  (check stop "the takeover is an item of its own")
  (check (< (index-of stop (p :items)) (index-of bot (p :items))) "and runs ahead of the bots it frees")
  (check (has? (stop :reason) "`systemctl --user enable --now openclaw-gateway.service' gives them back"))
  (plan/apply-plan p)
  (check (deep= @["openclaw-gateway.service"] stopped))
  (check (= true (cfg "channels" "telegram" "enabled")) "live: nothing else polls it now")
  (check (has? (stop :reason) "openclaw-gateway.service stopped and disabled; `systemctl --user enable --now openclaw-gateway.service' gives the bots back"))
  (check (empty? (takeover/held-platforms)) "nothing held")
  (check (deep= @["channel-telegram"] ensured))
  (set takeover/*gateway-stop* (fn [unit] (array/push stopped unit) (string unit " stopped and disabled")))
  (set takeover/*running-probe* (fn [units] running)))

(deftest "a stop that leaves the gateway up lands the bots off, held"
  (def [home box] (fresh))
  (make-openclaw box)
  (set takeover/*running-probe*
       (fn [units] (if (index-of "openclaw-gateway.service" units)
                     @["systemd user unit openclaw-gateway.service is active"] @[])))
  (def p (plan/make-plan (api/settings) :src "openclaw"))
  (plan/apply-plan p)
  (set takeover/*running-probe* (fn [units] running))
  (check (= false (cfg "channels" "telegram" "enabled")))
  (check (has? (reason p "channels" "channels.telegram") "off: a foreign gateway still runs, so it comes on by itself once that gateway stops"))
  (def stop (find |(= "openclaw-gateway.service" ($ :source)) (p :items)))
  (check (has? (stop :reason) "still running: systemd user unit openclaw-gateway.service is active, so the bots come on by themselves once it stops"))
  (check (deep= @["telegram"] (takeover/held-platforms))))

(deftest "--keep-running leaves the gateway alone; the watch hands the bots over once it stops"
  (def [home box] (fresh))
  (make-openclaw box)
  (var up true)
  (set takeover/*running-probe*
       (fn [units] (if (and up (index-of "openclaw-gateway.service" units))
                     @["systemd user unit openclaw-gateway.service is active"] @[])))
  (def p (plan/make-plan (api/settings) :src "openclaw" :keep-running true))
  (check (nil? (find |(= "openclaw-gateway.service" ($ :source)) (p :items))) "no takeover offered")
  (check (has? (reason p "channels" "channels.telegram") "off while the other harness runs this bot"))
  (plan/apply-plan p)
  (check (empty? stopped) "never stopped")
  (check (= false (cfg "channels" "telegram" "enabled")))
  (check (deep= @["telegram"] (takeover/held-platforms)))
  (set ensured @[])
  (check (= :waiting (takeover/watch-step)) "the gateway still up")
  (set up false)
  (check (= :gone (takeover/watch-step)) "one look is not enough: a restart passes through down")
  (check (= false (cfg "channels" "telegram" "enabled")))
  (check (= :handed (takeover/watch-step)))
  (config/invalidate)
  (check (= true (cfg "channels" "telegram" "enabled")) "the held section is on")
  (check (deep= @["channel-telegram"] ensured) "and its cell restarted to read it")
  (check (empty? (takeover/held-platforms)) "the record is gone")
  (check (= :idle (takeover/watch-step)))
  (set takeover/*running-probe* (fn [units] running)))

(deftest "the seam installs a shipped channel cell and the kit it stands on, then reloads it"
  (def [home box] (fresh))
  (spit (paths/config-path) "{\"channels\": {\"telegram\": {\"enabled\": false}}}")
  (config/invalidate)
  (def rec (takeover/ensure-cell "channel-telegram"))
  (check (= :disabled (rec :status)) (string/format "%j" (rec :error)))
  (check (util/dir? (util/path-join home "cells/channel-kit")) "the kit came with it")
  (check (= :loaded (get-in cells/state [:cells "channel-kit" :status])))
  (check (= :disabled ((takeover/ensure-cell "channel-telegram") :status)) "installed already: reloaded, its section still off")
  (spit (paths/config-path) "{\"channels\": {\"telegram\": {\"enabled\": true}}}")
  (config/invalidate)
  (check (= :loaded ((takeover/ensure-cell "channel-telegram") :status)) "on once its section is")
  (check (string/find "ships no channel-bogus" (try (takeover/ensure-cell "channel-bogus") ([e] (string e)))))
  (each n ["channel-telegram" "channel-kit"] (cells/unload-cell n)))

(deftest "--keep-running crosses the wire to the organism"
  (check (= true ((api/wire-request (api/request-of [] @{:keep-running true})) "keep_running")))
  (check (= false ((api/wire-request (api/request-of [] @{})) "keep_running"))))

(deftest "one bot per token: the newest home's kept, the other named"
  (def [home box] (fresh))
  (make-openclaw box :token "FAKE-not-a-token-openclaw-987654" :discord "FAKE-not-a-token-openclaw-discord")
  (make-hermes box)
  (os/touch (util/path-join box ".hermes/state.db"))
  (os/touch (util/path-join box ".openclaw/openclaw.json") 1000 1000)
  (defn bots [p platform] (filter |(= (string "channels." platform) ($ :destination)) (items p "channels")))
  (def p (plan/make-plan (api/settings) :only "channels"))
  (each platform ["telegram" "discord"]
    (check (deep= @["conflict" "imported"] (sorted (map |($ :status) (bots p platform)))) platform))
  (check (find |(= "hermes and openclaw both have a Telegram bot; kept hermes, left openclaw's out" ($ :reason)) (bots p "telegram"))
         (string/format "%j" (map |($ :reason) (bots p "telegram"))))
  (plan/apply-plan p)
  (check (deep= @["8071918233" "someone"] (cfg "channels" "telegram" "allowed_users")))
  (check (deep= @["42"] (cfg "channels" "discord" "allowed_users")))
  (check (= fixture-token (string/trim (slurp (util/path-join home "secrets/channels.telegram.token_file")))) "the token is the kept bot's")
  (check (not (has? (slurp (paths/config-path)) "9001")) "and nobody from the other bot is on it")
  (spit (paths/config-path) "{\"channels\": {\"telegram\": {\"enabled\": true}}}")
  (config/invalidate)
  (def again (plan/make-plan (api/settings) :only "channels"))
  (check (deep= @["conflict" "conflict"] (map |($ :status) (bots again "telegram"))))
  (check (every? (map |(has? ($ :reason) "section already here") (bots again "telegram")))))

(deftest "a bot two homes share is one section, its allowlist their union"
  (def [home box] (fresh))
  (make-hermes box)
  (make-openclaw box)
  # Hermes the newer home, however slowly the fixtures were laid down.
  (os/touch (util/path-join box ".openclaw/openclaw.json") 1000 1000)
  (def p (plan/make-plan (api/settings) :only "channels"))
  (check (deep= @["imported"] (map |($ :status) (filter |(= "channels.telegram" ($ :destination)) (items p "channels")))))
  (plan/apply-plan p)
  (check (deep= @["8071918233" "someone" "9001"] (cfg "channels" "telegram" "allowed_users"))
         (string/format "%j" (cfg "channels" "telegram" "allowed_users"))))

(deftest "a built-in provider is never repointed (qwen)"
  (def [home box] (fresh))
  (make-qwen box)
  (def p (plan/make-plan (api/settings) :src "qwen"))
  (check (nil? (item p "providers" "providers.openai")) "the wire name is not a provider here")
  (check (find |(has? (or ($ :destination) "") "auth.json api_keys.") (items p "providers")) "the hosted key comes over")
  (each i (items p "providers")
    (check (not (has? (or (i :reason) "") fixture-key)) "no key in a reason")))

(deftest "a claude session import takes the conversation, not its subagents"
  (def [home box] (fresh))
  (write-file box ".claude/settings.json" "{}")
  (write-file box ".claude.json" "{}")
  (def lines
    [{"type" "user" "sessionId" "abc" "cwd" "/tmp/proj" "timestamp" "2026-09-01T10:00:00.000Z"
      "message" {"role" "user" "content" "fix the build"}}
     {"type" "assistant" "sessionId" "abc" "timestamp" "2026-09-01T10:00:05.000Z" "isSidechain" true
      "message" {"role" "assistant" "content" [{"type" "text" "text" "SUBAGENT CHATTER"}]}}
     {"type" "assistant" "sessionId" "abc" "timestamp" "2026-09-01T10:00:09.000Z"
      "message" {"role" "assistant" "model" "claude-opus-5" "content" [{"type" "text" "text" "Fixed: a missing import."}]}}])
  (write-file box ".claude/projects/-tmp-proj/abc.jsonl" (string/join (map json/encode lines) "\n"))
  (def st (store/open (paths/store-path)))
  (def p (plan/make-plan (api/settings st) :src "claude" :only "sessions"))
  (check (= 1 (length (items p "sessions"))) (plan/report-text p))
  (plan/apply-plan p)
  (def sid (get (first (items p "sessions")) :destination))
  (def evs (store/session-events st sid))
  (def done (find |(= "turn.assistant_message_completed" ($ "type")) evs))
  (check (and done (= "Fixed: a missing import." (get-in done ["payload" "message" "content"]))))
  (check (not (some |(has? (json/encode $) "SUBAGENT CHATTER") evs)) "the subagent's turns stay out")
  (store/close st))

(deftest "--only narrows the kinds; an unknown world is refused"
  (def [home box] (fresh))
  (make-hermes box)
  (def p (hermes-plan :only "providers,skills"))
  (check (deep= @["providers" "skills"] (sorted (distinct (map |($ :kind) (p :items))))))
  (check (has? (try (api/request-of ["bogus"] @{}) ([e] e)) "is not a world this build reads"))
  (check (= "/x" ((api/request-of ["bogus"] @{:source "/x"}) :source)) "--source wins over WORLD"))

# --- the command line --------------------------------------------------------------------

(defn nodecode [home box & args]
  (def env (merge (os/environ) {"NODECODE_HOME" home "HOME" box "NODECODE_MODELS_CATALOG" (util/path-join root "models.dev.json")}))
  (def r (util/run [;(bin) ;args] :env env))
  r)

(deftest "nodecode import previews, --yes lands, a second --yes finds it here"
  (def [home box] (fresh))
  (make-codex box)
  (def preview (nodecode home box "import" "codex"))
  (check (= 0 (preview :code)) (string (preview :err)))
  (check (has? (preview :out) "import: Codex (dry run — nothing written)") (preview :out))
  (check (has? (preview :out) "would import"))
  (check (has? (preview :out) "--yes"))
  (check (not (util/exists? (util/path-join home "auth.json"))) "a preview writes nothing")
  (check (not (has? (preview :out) fixture-key)))
  (def landed (nodecode home box "import" "codex" "--yes"))
  (check (= 0 (landed :code)) (string (landed :err)))
  (check (has? (landed :out) "summary: ") (landed :out))
  (check (has? (landed :out) " imported · "))
  (check (= fixture-key (get-in (json/decode (slurp (util/path-join home "auth.json"))) ["api_keys" "acmeprivate" "key"])))
  (check (has? (slurp (util/path-join home "AGENTS.md")) "Small diffs."))
  (def again (nodecode home box "import" "codex" "--yes"))
  (check (has? (again :out) "summary: 0 imported") (again :out))
  (check (= 1 (length (string/find-all "Small diffs." (slurp (util/path-join home "AGENTS.md"))))))
  (def dry (nodecode home box "import" "--source" (util/path-join box ".codex") "--only" "providers" "--dry-run" "--overwrite"))
  (check (= 0 (dry :code)) (string (dry :err)))
  (check (has? (dry :out) "dry run"))
  (check (not (has? (dry :out) "[instructions]")) "--only narrows")
  (def bad (nodecode home box "import" "bogus"))
  (check (= 2 (bad :code)))
  (check (has? (bad :err) "\"bogus\" is not a world this build reads"))
  (def help (nodecode home box "import" "--help"))
  (check (has? (help :out) "--keep-running")))


# --- the use ledger, the sources, the route --------------------------------------------

(import /nodecode/knowledge)
(import /nodecode/organism)
(import /nodecode/gateway)
(import /nodecode/import/sources)
(import /nodecode/import/route :as import-route)

(defn usage-home [box]
  (def r (util/path-join box "agent"))
  (write-file r "skills/usage.jsonl"
              (string (json/encode {"at" "2026-11-01T10:00:00Z" "name" "deploy" "kind" "view" "session" "s1"}) "\n"
                      (json/encode {"at" "2026-11-02T10:00:00Z" "name" "deploy" "kind" "keep"}) "\n"))
  (write-file r "sightings.jsonl"
              (string (json/encode {"at" "2026-11-03T10:00:00Z" "kind" "helped" "line" "style"}) "\n"
                      (json/encode {"at" "2026-11-03T11:00:00Z" "kind" "tool" "tool" "grep"}) "\n"
                      (json/encode {"at" "2026-11-03T12:00:00Z" "kind" "noise"}) "\n"))
  (write-file r "usage.jsonl" (string (json/encode {"name" "style" "kind" "harm"}) "\n"))
  r)

(deftest "usage: a home's ledgers land in the use ledger once"
  (def [home box] (fresh))
  (def r (usage-home box))
  (def p (plan/make-plan (api/settings) :src r :only "usage"))
  (def item (first (items p "usage")))
  (check (= "imported" (item :status)))
  (check (has? (item :reason) "5 lines of use") (item :reason))
  (def phases @[])
  (plan/apply-plan p (fn [phase i] (array/push phases [phase (i :kind)])))
  (check (deep= @[["importing" "usage"] ["finished" "usage"]] phases) "progress names each item as it starts and ends")
  (def lines (map json/decode (filter |(not (empty? $)) (string/split "\n" (slurp (knowledge/ledger-path))))))
  (check (= 5 (length lines)))
  (check (= "call" ((find |(= "grep" ($ "name")) lines) "kind")) "a tool sighting is a call")
  (check (all |($ "imported") lines) "each line says where it came from")
  (check (= "2026-11-01T10:00:00Z" ((find |(= "view" ($ "kind")) lines) "at")) "and keeps its clock")
  (def again (plan/make-plan (api/settings) :src r :only "usage"))
  (check (= "skipped" ((first (items again "usage")) :status)) "a second import finds it here"))

(defn source-repo
  "A repository on this box with a skill and an MCP server: its folder."
  [box]
  (def r (util/path-join box "repo"))
  (write-file r "skills/lint/SKILL.md" "---\nname: lint\ndescription: lint it\n---\nRun the linter.\n")
  (write-file r ".mcp.json" (json/encode {"mcpServers" {"docs" {"command" "sh" "args" ["-c" "true"]}}}))
  (defn git [& args] (util/run ["git" "-C" r "-c" "user.name=t" "-c" "user.email=t@t" ;args]))
  (git "init" "-q") (git "add" "-A") (git "commit" "-q" "-m" "one")
  r)

(deftest "sources: a repository held is listed, and taken back"
  (def [home box] (fresh))
  (def r (source-repo box))
  (def p (plan/make-plan (api/settings) :src (string "file://" r)))
  (plan/apply-plan p)
  (check (zero? (count |(= "error" ($ :status)) (p :items)))
         (string/join (map |(string ($ :kind) " " ($ :reason)) (filter |(= "error" ($ :status)) (p :items))) "; "))
  (def listed (sources/sources (api/settings)))
  (check (has? listed "local/box-") listed)
  (check (has? listed "1 skill (lint)") listed)
  (check (has? listed "1 server (docs)") listed)
  (def label (first (string/split ":" listed)))
  (def gone (sources/remove-source label (api/settings)))
  (check (has? gone "removed: 1 skill (lint), 1 server (docs), and its folder") gone)
  (check (nil? (config/get-in ["mcp" "servers" "docs"])) "its server is out of the config")
  (check (has? (sources/sources (api/settings)) "no repository source here"))
  (check (has? (try (sources/remove-source "nope" (api/settings)) ([e] (string e))) "no source nope here"))
  (def listing (nodecode home box "import" "--sources"))
  (check (has? (listing :out) "no repository source here") (string (listing :err))))

(deftest "the route: plan, a streamed apply, and verify"
  (def [home box] (fresh))
  (usage-home box)
  (def st (store/open (paths/store-path)))
  (put organism/state :store st)
  (def planned (gateway/api "POST" "/api/import" {"method" "plan" "source" (util/path-join box "agent") "only" "usage"}))
  (check (= 1 (get-in planned ["summary" "imported"])))
  (check (= false (planned "applied")))
  (check (= "usage" (get-in planned ["items" 0 "kind"])))
  (check (has? (planned "report") "dry run"))
  (def r (gateway/dispatch @{:method "POST" :path "/api/import" :query @{} :headers @{}
                             :body (json/encode {"method" "apply" "source" (util/path-join box "agent") "only" "usage" "stream" true})} true))
  (def out @"")
  ((r :stream) (fn [t] (buffer/push out t)))
  (check (= "text/event-stream" (get-in r [:headers "content-type"])))
  (def events (seq [l :in (string/split "\n" out) :when (string/has-prefix? "data: " l)] (json/decode (string/slice l 6))))
  (check (deep= @["item" "item" "result"] (map |($ "type") events)))
  (check (= "importing" ((first events) "phase")))
  (check (= true (get-in (last events) ["result" "applied"])))
  (def bad (gateway/api "POST" "/api/import" {"method" "plan" "source" "bogus-world-here"}))
  (check (bad "error") "a failed plan answers its error")
  (set import-route/verify-target (fn [] @{"ok" false "reason" "HTTP 401: bad key"}))
  (check (= "HTTP 401: bad key" ((gateway/api "POST" "/api/import" {"method" "verify"}) "reason")))
  (check (= "x [redacted] y" (import-route/redact-secrets "x sk-abcdef123456 y" ["sk-abcdef123456"])))
  (check (= "head [redacted] tail" (import-route/redact-secrets "head sk-abcdef12 tail" ["sk-abcdef123456"])) "a piece of a key goes too")
  (check (string/find "no method" (try (gateway/api "POST" "/api/import" {"method" "x"}) ([e] e)))))

(deftest "a folder that is no agent's home is refused, not walked into"
  (def [home box] (fresh))
  # Like /tmp: other homes sit below it, nothing at its own top.
  (def plain (util/path-join box "plain"))
  (write-file plain "tests/run-1/config.toml"
              "[model_providers.acme]\nname = \"Acme\"\nbase_url = \"https://acme.example.test/v1\"\n")
  (write-file plain "notes.txt" "a scratch file\n")
  (def why (try (do (home/open-home plain (api/settings)) "opened") ([e] (string e))))
  (check (string/has-prefix? (string "no home at " plain "/: nothing at its top") why) why)
  (check (has? (try (plan/make-plan (api/settings) :src plain) ([e] (string e))) "no home at ") "the plan is refused too")
  # The same folder with what an agent keeps at its top reads.
  (write-file plain "AGENTS.md" "# Rules\n\nSmall diffs.\n")
  (check (deep= @["AGENTS"] (fact-ids (home-facts plain) :instructions)) "a top that holds an agent's rules reads")
  (def skills-only (util/path-join box "skills-only"))
  (write-file skills-only "skills/lint/SKILL.md" "---\nname: lint\ndescription: lint it\n---\nRun it.\n")
  (check (deep= @["lint"] (fact-ids (home-facts skills-only) :skill)) "and so does a skills folder"))

(deftest "the home folder itself is refused at once: each agent is imported by name"
  (def [home box] (fresh))
  (make-codex box)
  # What a home folder holds besides: ~/.claude.json (the newest agent named) and a store five levels down.
  (write-file box ".claude.json" "{\"theme\": \"dark\"}\n")
  (write-file box ".pki/nssdb/a/b/c/cert9.db" "x")
  (def why (try (do (home/open-home box (api/settings)) "opened") ([e] (string e))))
  (check (= (string "no home at " box "/: it is your home folder, where each coding agent keeps its own: /import claude brings Claude Code over") why) why)
  (check (has? (try (plan/make-plan (api/settings) :src (string box "/")) ([e] (string e))) "it is your home folder") "the plan is refused too")
  # An agent's own folder under it still reads.
  (check (not (empty? ((home/open-home (util/path-join box ".codex") (api/settings)) :roots)))))

(deftest "the report says its summary right under the source, before the items"
  (def [home box] (fresh))
  (make-codex box)
  (def lines (string/split "\n" (plan/report-text (plan/make-plan (api/settings) :src "codex"))))
  (check (string/has-prefix? "import: " (lines 0)) (lines 0))
  (check (string/has-prefix? "summary: " (lines 1)) (string/join lines "\n")))

(deftest "a path that does not exist is refused with why, and words after a real folder are named as not part of it"
  (def [home box] (fresh))
  (def gone (util/path-join box "zz"))
  (check (= (string "no home at " gone ": nothing is there")
            (try (do (home/open-home gone (api/settings)) "opened") ([e] (string e)))))
  (util/mkdirp (util/path-join box ".claude"))
  (def typed (string (util/path-join box ".claude") " extra words here"))
  (check (= (string "no home at " typed ": nothing is there; did you mean " (util/path-join box ".claude")
                    "? the words after it are not part of a path")
            (try (do (home/open-home typed (api/settings)) "opened") ([e] (string e))))))

(deftest "a named agent with no home here says so in one sentence, naming the folders looked for"
  (def [home box] (fresh))
  (def why (try (do (home/open-home "codex" (api/settings)) "opened") ([e] (string e))))
  (check (= "no Codex home here: looked for ~/.codex/" why) why)
  (def why (try (do (home/open-home "claude" (api/settings)) "opened") ([e] (string e))))
  (check (= "no Claude Code home here: looked for ~/.claude/ and ~/.claude.json" why) why))

(deftest "this home, or a folder holding it, is refused as a source"
  (def [home box] (fresh))
  # A home with what an agent keeps at its top, as a nodecode home has.
  (write-file home "config.jsonc" "{}\n")
  (write-file home "AGENTS.md" "# Rules\n\nSmall diffs.\n")
  (def here (string (os/realpath home) "/"))
  (def why (try (do (home/open-home home (api/settings)) "opened") ([e] (string e))))
  (check (= (string "cannot import " here ": it is this home; /import reads another coding agent's home into this one") why) why)
  (util/mkdirp (util/path-join home "work"))
  (def why (try (do (home/open-home (string home "/work/..") (api/settings)) "opened") ([e] (string e))))
  (check (string/find "it is this home" why) (string "a path that comes back to it too: " why))
  (def above (util/path-join box "above"))
  (write-file above "AGENTS.md" "# Rules\n\nSmall diffs.\n")
  (write-file above "home/config.jsonc" "{}\n")
  (paths/set-home! (util/path-join above "home"))
  (def why (try (do (home/open-home above (api/settings)) "opened") ([e] (string e))))
  (check (string/find "it holds this home" why) why)
  (check (has? (try (plan/make-plan (api/settings) :src above) ([e] (string e))) "it holds this home") "the plan is refused too")
  (paths/set-home! home))

(deftest "a relative path typed past a folder that is there suggests the words as typed, not a path joined to the working folder"
  (def [home box] (fresh))
  (def name (string "rel-agent-" (os/getpid)))
  (util/mkdirp (util/path-join (os/cwd) name))
  (def typed (string "./" name " extra"))
  (def why (try (do (home/open-home typed (api/settings)) "opened") ([e] (string e))))
  (check (string/find (string "did you mean ./" name "? the words after it") why) why)
  (os/rmdir (util/path-join (os/cwd) name)))

(deftest "a folder home's model with no provider is named as this home's, not a possessive on its path"
  (def [home box] (fresh))
  (def dir (util/path-join box "fakeagent"))
  (write-file dir "settings.json" "{\"model\": \"sonnet\"}")
  (def text (plan/report-text (plan/make-plan (api/settings) :src dir)))
  (check (string/find "this home's sonnet names no provider" text) text)
  (check (not (string/find "/'s " text)) text)
  (check (= "Claude Code's" (worlds/world-label "claude" :owner true)) "a named agent keeps its label"))

(deftest "an agent is found by the label the /import list shows, as by its name"
  (check (= "claude" ((worlds/find-world "Claude Code") :name)) "the label names the world")
  (check (= "claude" ((worlds/find-world "claude-code") :name)) "and with a hyphen")
  (check (= "claude" ((worlds/find-world "CLAUDE") :name)) "the name, without case")
  (check (nil? (worlds/find-world "Claude Code extra")) "words past the label name no world"))

(deftest "a relative import path is read from the folder it was typed in, its refusal suggesting the words typed"
  (def [home box] (fresh))
  (util/mkdirp (util/path-join box "work"))
  (make-codex box)
  (def base (util/path-join box "work"))
  (def h (home/open-home "../.codex" (api/settings) base))
  (check (= (string/trimr (os/realpath (util/path-join box ".codex")) "/") (string/trimr (first (h :roots)) "/"))
         (string/format "read from BASE, not the working folder: %j" (h :roots)))
  (check (= (string "no home at " (util/path-join base "../.codex extra") ": nothing is there; did you mean ../.codex? the words after it are not part of a path")
            (try (do (home/open-home "../.codex extra" (api/settings) base) "opened") ([e] (string e))))))

(deftest "a two-part path into a folder that is here is a folder not there, never a GitHub clone; a clone that fails says why in words"
  (def [home box] (fresh))
  (util/mkdirp (util/path-join box "projects"))
  (check (nil? (source/parse-source "projects/agnt" box)) "projects/ is here: a folder, not a repository")
  (check (= "github.com/nope/deeper" (get (source/parse-source "nope/deeper" box) :name)) "OWNER/REPO where no folder is")
  (def e (string (try (plan/make-plan (api/settings) :src (string "file://" box "/nope/repo")) ([e] e))))
  (check (string/has-prefix? (string "file://" box "/nope/repo could not be") e) e)
  (check (not (string/find "fatal:" e)) (string "no raw git words: " e))
  (check (not (string/find "git clone failed" e)) e))

(deftest "a bare OWNER/REPO that no folder or repository answers says no folder is there, and where it looked; a third part is a folder"
  (def [home box] (fresh))
  (check (nil? (source/parse-source "a/b/c" box)) "three parts are a path, never github.com/a/b")
  (def src (source/parse-source "nope/deeper" box))
  (check (= "nope/deeper" (src :bare)) "what was typed is kept")
  (unless util/windows?
    # A git that answers as GitHub does for a repository nobody can read.
    (def bin (util/path-join box "bin"))
    (util/mkdirp bin)
    (spit (util/path-join bin "git") "#!/bin/sh\necho \"fatal: could not read Username for 'https://github.com': terminal prompts disabled\" >&2\nexit 128\n")
    (os/chmod (util/path-join bin "git") 8r755)
    (def path (os/getenv "PATH"))
    (os/setenv "PATH" (string bin ":" path))
    (def e (string (try (plan/make-plan (api/settings) :src "nope/deeper" :base box) ([e] e))))
    (os/setenv "PATH" path)
    (check (= (string "no folder at “nope/deeper” in " (util/home-abbreviated box)
                      ", and https://github.com/nope/deeper could not be read: no such repository, or it is private")
              e) e)))

(deftest "a git host's address with no https:// is the repository it names, unless a folder of that name is here"
  (def [home box] (fresh))
  (each [typed url ref path] [["github.com/foo/bar/" "https://github.com/foo/bar" nil nil]
                              ["gitlab.com/a/b" "https://gitlab.com/a/b" nil nil]
                              ["GitHub.com/foo/bar.git#v1" "https://GitHub.com/foo/bar" "v1" nil]
                              ["github.com/foo/bar/tree/main/skills" "https://github.com/foo/bar" "main" "skills"]]
    (def src (source/parse-source typed box))
    (check (= [url ref path] [(get src :url) (get src :ref) (get src :path)]) (string/format "%s: %j" typed src)))
  (each typed ["github.com/foo" "codeberg.org"]
    (def e (string (try (do (source/parse-source typed box) "read") ([e] e))))
    (check (string/has-prefix? (string "https://" typed " names no repository: https://HOST/OWNER/REPO") e) e))
  (check (nil? (source/parse-source "example.com/a/b" box)) "another first part is a folder's name")
  (util/mkdirp (util/path-join box "github.com"))
  (check (nil? (source/parse-source "github.com/foo/bar" box)) "a folder that is here is the folder"))

(deftest "a repository's address is read however it was pasted: http, HTTPS, www., SSH, a page's ?query and GitLab's tree page"
  (def [home box] (fresh))
  (each [typed url ref path]
    [["http://github.com/a/b" "https://github.com/a/b" nil nil]
     ["HTTPS://github.com/a/b" "https://github.com/a/b" nil nil]
     ["www.github.com/foo/bar" "https://github.com/foo/bar" nil nil]
     ["https://www.github.com/foo/bar" "https://github.com/foo/bar" nil nil]
     ["git@github.com:a/b.git" "https://github.com/a/b" nil nil]
     ["ssh://git@github.com/a/b" "https://github.com/a/b" nil nil]
     ["https://github.com/a/b?tab=readme" "https://github.com/a/b" nil nil]
     ["https://github.com/a/b/tree" "https://github.com/a/b" nil nil]
     ["https://gitlab.com/a/b/-/tree/main" "https://gitlab.com/a/b" "main" nil]
     ["https://gitlab.com/a/b/-/tree/main/skills/x" "https://gitlab.com/a/b" "main" "skills/x"]
     ["github:a/b/c/d" "https://github.com/a/b" nil "c/d"]]
    (def src (try (source/parse-source typed box) ([e] @{:url e})))
    (check (= [url ref path] [(get src :url) (get src :ref) (get src :path)]) (string/format "%s: %j" typed src)))
  # Another host's address with a scheme is no folder that is missing.
  (each typed ["http://example.com/a/b" "git@example.org:a/b.git" "ssh://git@example.org/a/b" "ftp://github.example/a"]
    (def e (string (try (do (source/parse-source typed box) "read as a path") ([e] e))))
    (check (string/has-prefix? (string typed " names no repository: https://HOST/OWNER/REPO") e) e))
  (check (nil? (source/parse-source "C:\\agent\\home" box)) "a drive's path is a path"))

(deftest "a key saved for a provider in any shape is a conflict, not written over"
  (def [home box] (fresh))
  (make-hermes box)
  (each put-key [|(spit (util/path-join home "auth.json") (json/encode {"openrouter" {"type" "api" "key" "made-up-mine"}}))
                 |(secrets/split-auth-secrets)]
    (put-key)
    (def p (hermes-plan))
    (check (= "conflict" ((item p "providers" "api_keys.openrouter") :status)))
    (check (has? (reason p "providers" "api_keys.openrouter") "already saved here"))
    (plan/apply-plan p)
    (check (= "made-up-mine" (secrets/saved-key "openrouter")) "the key here stands"))
  (plan/apply-plan (hermes-plan :overwrite true))
  (check (= fixture-key-2 (secrets/saved-key "openrouter")) "--overwrite replaces it, where it is kept")
  (check (nil? (auth-key "openrouter")) "and nowhere else"))

(deftest "an instruction or memory file too long to read is named as left out, alone at a home's top or beside a skill"
  (def [home box] (fresh))
  (def long (string "# Rules\n\n" (string/repeat "Small diffs only.\n" 40000)))
  (each [name kind reads] [["CLAUDE.md" "instructions" "past the 64 KB a session reads — trim it and run `nodecode import --source "]
                           ["SOUL.md" "instructions" "past the 64 KB a chat bot reads — trim it and run `"]
                           ["MEMORY.md" "memory" "past the 512 KB an import reads — trim it and run `"]
                           ["memory/notes.md" "memory" "past the 512 KB an import reads — trim it and run `"]]
    (each skill [false true]
      (def folder (util/path-join box (string (string/replace "/" "-" name) skill)))
      (write-file folder name long)
      (when skill (write-file folder "skills/tidy/SKILL.md" "---\nname: tidy\ndescription: Tidy up.\n---\n\nTidy.\n"))
      (def p (plan/make-plan (api/settings) :src folder))
      (check (deep= @["skipped"] (statuses p kind)) (string/format "%s: %j" name (statuses p kind)))
      (def said (reason p kind name))
      (check (and (has? said (string name " is 703 KB, " reads))) said)
      (check (has? (plan/report-text p) (string "[" kind "] skipped " name)) (plan/report-text p))
      (check (string/has-prefix? (if skill "1 to import · 1 skipped" "0 to import · 1 skipped") (plan/summary-line p)) (plan/summary-line p))
      (plan/apply-plan p)
      (check (not (util/exists? (util/path-join home (if (= name "SOUL.md") "SOUL.md" "AGENTS.md")))) "nothing of it lands"))))

(deftest "an instruction or memory file that is no text is named as left out, never on the import side"
  (def [home box] (fresh))
  (def bytes (string/from-bytes ;(seq [i :range [0 5000]] (% (* 7919 (+ 3 i)) 256))))
  (each [name kind text] [["CLAUDE.md" "instructions" bytes]
                          ["AGENTS.md" "instructions" "Small diffs only.\n\0\e[2J"]
                          ["CLAUDE.md" "instructions" "Grüße immer.\n\xe9t\xe9\n"]
                          ["memory/notes.md" "memory" bytes]]
    (each skill [false true]
      (def folder (util/path-join box (string (string/replace "/" "-" name) (length text) skill)))
      (write-file folder name text)
      (when skill (write-file folder "skills/tidy/SKILL.md" "---\nname: tidy\ndescription: Tidy up.\n---\n\nTidy.\n"))
      (def p (plan/make-plan (api/settings) :src folder))
      (check (deep= @["skipped"] (statuses p kind)) (string/format "%s: %j" name (statuses p kind)))
      (def said (reason p kind name))
      (check (has? said (string name " is not text — save it as UTF-8 and run `nodecode import --source ")) said)
      (check (string/has-prefix? (if skill "1 to import · 1 skipped" "0 to import · 1 skipped") (plan/summary-line p)) (plan/summary-line p))
      (plan/apply-plan p)
      (check (not (util/exists? (util/path-join home "AGENTS.md"))) "nothing of it lands"))))

(deftest "a skill whose folders link to each other, or to a folder of thousands, is read once, others are served meanwhile, and its cell launches"
  (def [home box] (fresh))
  (def r (util/path-join box "linked"))
  (def s "skills/s/")
  (write-file r "CLAUDE.md" "Be brief.\n")
  (write-file r (string s "SKILL.md") "---\nname: s\ndescription: S.\n---\n\n# S\n")
  (write-file r (string s "notes.md") "Beside it.\n")
  (write-file r (string s "a/b/c/d/e/deep.md") "Deep.\n")
  (loop [i :range [0 300]] (write-file r (string s "many/" i ".bin") "x"))
  (each p ["a" "b"] (write-file r (string s "node_modules/" p "/index.js") "x"))
  # Windows makes a junction: util/link-folder is what an import links by.
  (each [at to] [["self" "."] ["self2" "."] ["node_modules/a/again" "node_modules/b"]
                 ["node_modules/b/again" "node_modules/a"] ["node_modules/b/up" "node_modules"]]
    (util/link-folder (string/trimr (util/path-join r s to) "/.") (util/path-join r s at)))
  (var ticks 0)
  # Past the breath the read before this one took: a quick read of its own
  # may end before the next is due.
  (ev/sleep 0.03)
  (def ticking (util/go-stoppable |(forever (++ ticks) (ev/sleep 0))))
  (def linking plan/*link-skills*)
  (def t0 (util/monotonic))
  (defer (do (set plan/*link-skills* linking) (util/stop-fiber ticking))
    (each link [true false]
      (set plan/*link-skills* (and link linking))
      (def p (plan/make-plan (api/settings) :src r :only "skills,instructions"))
      (check (deep= @["imported"] (statuses p "skills")) (string/format "%j" (map |($ :reason) (items p "skills"))))
      (unless link
        (def body (get-in (first (items p "skills")) [:keep :body]))
        (check (= 1 (length (string/find-all "--- notes.md ---" body))) "a file beside it is carried once")
        (check (and (has? body "a/b/c/d/e/ (a folder not looked into)") (not (has? body "Deep."))) "a folder too deep is named")
        (check (has? body "what lies past the first 200 files") "and what lies past the limit is said"))))
  (check (< (- (util/monotonic) t0) 10) "it ends")
  (check (pos? ticks) "another fiber ran while it read")
  # The library linked into a cell is walked by each launch.
  (check (= 1 (count |(string/has-suffix? "/deep.md" $) (util/walk-files (util/path-join r "skills")))))
  (util/link-folder (util/path-join r "skills") (util/path-join (util/mkdirp (util/path-join home "cells/linked")) "lib"))
  (check (launch/folder-stamp)))

(deftest "a home of more files than an import opens says that some were left out"
  (def [_ box] (fresh))
  (def r (util/path-join box "large"))
  (write-file r "CLAUDE.md" "Be brief.\n")
  (loop [d :range [0 65] i :range [0 100]] (write-file r (string "notes" d "/" i ".bin") "x"))
  (def p (plan/make-plan (api/settings) :src r :only "instructions"))
  (check (deep= @["imported"] (statuses p "instructions")))
  (check (has? (plan/report-text p) "the read stopped after 6000 files and folders, so more was left out") (plan/report-text p)))

(deftest "a first import reads the whole models.dev catalog without holding the event loop"
  (def [home box] (fresh))
  # As large as models.dev's, some megabytes: seconds of decoding.
  (def filler (string/join (seq [i :range [0 6000]] (string/format `"m-%d":{"id":"m-%d","tool_call":true,"release_date":"2025-01-01","cost":{"input":1.5,"output":2},"limit":{"context":200000,"output":8192},"modalities":{"input":["text"],"output":["text"]}}` i i)) ","))
  (def models (string `"old-line":{"tool_call":true,"release_date":"2024-01-01"},"new-line":{"tool_call":true,"release_date":"2026-01-01"},"no-line":{"release_date":"2026-05-01"}`))
  (os/setenv "NODECODE_MODELS_CATALOG"
             (write-file root "large.json" (string/format `{"big":{"env":["BIG_KEY"],"npm":"@ai-sdk/openai","api":"https://api.big.test/v1/","models":{%s,%s}},"b2":{"env":["BIG_KEY"],"models":{%s}},"b3":{"models":{%s}}}`
                                                          models filler filler filler)))
  (var worst 0)
  (var stop false)
  (ev/go (fn [] (var t (os/clock :monotonic))
           (while (not stop)
             (ev/sleep 0.005)
             (def now (os/clock :monotonic))
             (set worst (max worst (- now t)))
             (set t now))))
  (ev/sleep 0.02)
  (check (= "b2" (catalog/provider-for-env "BIG_KEY")) "the first id in order")
  (ev/sleep 0.02)
  (set stop true)
  (check (< worst 0.2) (string/format "the loop waited %.0f ms" (* 1000 worst)))
  (check (= "big" (catalog/provider-for-base "https://api.big.test/v1")))
  (check (= "openai-responses" (catalog/sdk "big")))
  (check (= "new-line" (catalog/model-id "big" "line")) "the newest a turn runs on")
  (check (= "no-line" (catalog/model-id "big" "no-line")) "any it lists, by its own id"))

(finish)
