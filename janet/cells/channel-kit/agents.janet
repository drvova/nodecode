# channel-kit/agents.janet -- what a room's asks run as: the agents a
# channel defines, the routes that send asks to one, and /agent.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (operator.lisp: +agent-keys+,
# +route-keys+, read-agents, agent-plist, read-routes, route-plist,
# route-matches-p, route-text, agent-of, agent-standing, agent-for,
# agent-choices, agent-dialog, agent-report, agent-command).
#
# An agent is what a room's asks run as, short of a whole other organism:
# the folder its lanes work in, its persona, its standing prompt, its model
# and the skills it reads first. A route sends asks to an agent by where
# they were said and who said them: a server (guild), a channel and its
# threads, one thread, a person (user), a role. Every key a route names
# must match, and the most specific route that does wins: person, then
# thread, channel, role, server, each outweighing every key below it
# together, a tie going to the route written first. An ask no route takes
# runs as the channel itself.
#
# channels.<id>.agents is a JSON object: upstream lists the agents in the
# order the config wrote them; this port's config reader keeps no key
# order, so /agent lists them by name.

(def agent-keys "What an agents entry may name." ["folder" "soul_file" "prompt" "provider" "model" "skills"])

(def route-keys
  "What a route may match on, as [KEY KEYWORD WEIGHT]: a route's
  specificity is the sum of the weights of the keys it names."
  [["user" :user 16] ["thread" :thread 8] ["channel" :channel 4] ["role" :role 2] ["guild" :guild 1]])

(def own-agent "The agent name that names none: the channel itself." "default")

(defn agent-entry
  "One agents ENTRY, under NAME, as a table {:folder :soul-path :prompt
  :provider :model :skills}; a malformed one is a config refusal naming it."
  [channel-id name entry]
  (defn refuse [& words] (config-error (string "channels." channel-id ".agents." name ": " ;words)))
  (when (or (= (string/ascii-lower name) own-agent) (not (peg/match '(* (some (+ :w (set "._-"))) -1) name)))
    (refuse "an agent's name is one word, and not " own-agent))
  (unless (dictionary? entry) (refuse "an object of " (string/join agent-keys ", ")))
  (each key (keys entry)
    (unless (index-of key agent-keys)
      (refuse "no setting " (string/format "%j" key) "; one of " (string/join agent-keys ", "))))
  (def provider (config-string entry "provider"))
  (def model (config-string entry "model"))
  (def folder (config-string entry "folder"))
  (when (and provider (not model)) (refuse "a provider needs its model"))
  (def resolved (when folder (util/resolve-path folder)))
  (when (and resolved (not (util/dir? resolved)))
    (refuse "folder: " folder " is no folder"))
  @{:folder resolved :soul-path (config-string entry "soul_file") :prompt (config-string entry "prompt")
    :provider provider :model model :skills (config-string-list entry "skills")})

(defn read-agents
  "channels.<CHANNEL-ID>.agents in SECTION as [[NAME AGENT] ...], by name."
  [channel-id section]
  (def table (and (dictionary? section) (section "agents")))
  (cond (nil? table) @[]
        (not (dictionary? table)) (config-error (string "channels." channel-id ".agents is an object keyed by agent name"))
        (seq [name :in (sort (keys table))] [name (agent-entry channel-id name (table name))])))

(defn route-entry
  "One routes entry, the INDEXth, as a table {:agent :weight :user ...}."
  [channel-id index route agents]
  (def names (map first route-keys))
  (defn refuse [& words] (config-error (string "channels." channel-id ".routes[" index "]: " ;words)))
  (unless (dictionary? route) (refuse "an object of an agent and one or more of " (string/join names ", ")))
  (each key (keys route)
    (unless (or (= key "agent") (index-of key names))
      (refuse "no key " (string/format "%j" key) "; agent, and one or more of " (string/join names ", "))))
  (def agent (config-string route "agent"))
  (unless (or (= agent own-agent) (find |(= agent ($ 0)) agents))
    (refuse (if agent (string "no agent " (string/format "%j" agent)) "names no agent")
            "; channels." channel-id ".agents defines "
            (if (empty? agents) "none" (string/join (map first agents) ", "))
            ", and " (string/format "%j" own-agent) " is the channel itself"))
  (def out @{:agent (unless (= agent own-agent) agent) :weight 0})
  (each [key keyword weight] route-keys
    (def value (route key))
    (when (not (nil? value))
      (unless (string? value) (refuse key " is an id, written as a string"))
      (put out keyword value)
      (put out :weight (+ (out :weight) weight))))
  (when (zero? (out :weight)) (refuse "matches nothing: name one or more of " (string/join names ", ")))
  out)

(defn read-routes
  "channels.<CHANNEL-ID>.routes in SECTION, the most specific first and
  ties in the order written."
  [channel-id section agents]
  (def routes (and (dictionary? section) (section "routes")))
  (cond (nil? routes) @[]
        (not (indexed? routes)) (config-error (string "channels." channel-id ".routes is a list of routes"))
        (let [entries (seq [[i r] :pairs routes] [i (route-entry channel-id i r agents)])]
          (map |($ 1) (sort entries (fn [[ia a] [ib b]] (if (= (a :weight) (b :weight)) (< ia ib) (> (a :weight) (b :weight)))))))))

(defn route-matches?
  "Whether every key ROUTE names matches an ask said at TARGET by the
  person SOURCE (a candidate's source, or nil) describes."
  [route source target]
  (defn said [key] (and (dictionary? source) (source key)))
  (all (fn [[key keyword]]
         (def value (route keyword))
         (or (nil? value)
             (case keyword
               :user (= value (said "user_id"))
               :thread (= value (target :thread-id))
               :channel (= value (target :channel-id))
               :role (let [roles (said "role_ids")] (and (indexed? roles) (truthy? (index-of value roles))))
               :guild (= value (said "workspace_id")))))
       route-keys))

(defn route-text
  "ROUTE in words: the keys it matches on."
  [route]
  (string/join (seq [[key keyword] :in route-keys :when (route keyword)] (string key " " (route keyword))) " and "))

(defn agent-of
  "HOST's agent NAME as its table, or nil: the channel itself."
  [host name]
  (when name (get (find |(= name ($ 0)) (or (host :agents) [])) 1)))

(defn agent-standing
  "What AGENT -- an agent's table, or nil for the channel itself -- sets
  for the lanes it runs as, the lane contract's last paragraph: its prompt,
  then the skills to read -- or nil when it sets neither."
  [agent noun]
  (def prompt (and agent (agent :prompt)))
  (def skills (and agent (agent :skills)))
  (def skills (when (and skills (not (empty? skills))) skills))
  (when (or prompt skills)
    (string
      (if prompt (string "The operator's standing instructions for this " noun ", which bind every ask in it:\n" prompt) "")
      (if (and prompt skills) "\n\n" "")
      (if skills (string "The operator bound these skills to this " noun ": " (string/join skills ", ")
                         ". Read each before you answer the first ask here, and follow it.") ""))))

(defn agent-for
  "[NAME WHY ROUTE]: the agent asks in ROOM at TARGET, said by the person
  SOURCE describes, run as -- the one /agent handed ROOM to (WHY :room),
  else the one it handed the channel room a thread hangs in (WHY :parent),
  else the most specific route that matches (WHY :route) -- or [nil], the
  channel itself. A room handed to an agent the config no longer defines
  goes back to the routes."
  [host room target source]
  (def handed (room-settings host room-agents-key))
  (label found
    (each [r why] [[room :room] [(room-parent-session-id host target) :parent]]
      (def name (and r (handed r)))
      (when (agent-of host name) (return found [name why nil])))
    (if-let [route (find |(route-matches? $ source target) (or (host :routes) []))]
      [(route :agent) :route route]
      [nil nil nil])))

(var retire-room-lanes
  "(fn [host room]): retire the settled lanes of ROOM and of the threads
  that hang in it, so the next ask forks afresh (host.janet sets it)."
  (fn [host room] nil))

(defn agent-dialog
  "The dialog bare /agent answers in ROOM, a HERE (a channel or a thread):
  a row an agent of its channel's that hands ROOM to it, CURRENT, the one
  answering now, marked, then the way back to the routes, marked unless
  ROOM was handed (WHY :room)."
  [host room here current why]
  (cells/list-dialog
    :title "Agent"
    :summary (string "Who answers in this " here)
    :rows [;(seq [[name agent] :in (host :agents)]
              (cells/run-row name (string "/agent " name) :detail (or (agent :folder) "")
                             :mark (if (and (= why :room) (= name current)) "●" "")))
           (cells/run-row "Back to the routes" (string "/agent " own-agent)
                          :detail "the agent a route picks, else the channel itself"
                          :mark (if (= why :room) "" "●"))]))

(defn- agent-in-room
  "agent-command in the room HELD names ([host target])."
  [held args room source]
  (def [host target] held)
  (def here (if (target :thread-id) "thread" "channel"))
  (def names (map first (host :agents)))
  (def words (string/trim (or args "")))
  (defn who [name] (if name (string "agent " name) "the channel itself"))
  (defn hand [name]
    (set-room-setting host room-agents-key room name)
    (retire-room-lanes host room))
  (defn now [] (agent-for host room target source))
  (cond
    (empty? words)
    (let [[name why route] (now)]
      [(string "this " here " is answered by " (who name)
               (case why :room ", handed to it here" :parent ", as its channel was handed to it"
                 :route (string ", by the route on " (route-text route)) "")
               "\n" (if (empty? names) (string "no agents: channels." (host :id) ".agents defines them")
                      (string "agents: " (string/join names ", "))))
       (unless (empty? names) (agent-dialog host room here name why))])
    (= (string/ascii-lower words) own-agent)
    (do (hand nil) (string "this " here " is answered by " (who ((now) 0)) " from its next ask"))
    (nil? (agent-of host words))
    (errorf "no agent %s; %s" words (if (empty? names) (string "channels." (host :id) ".agents defines none")
                                     (string "the agents are " (string/join names ", "))))
    (do (hand words) (string "this " here " is answered by " (who words) " from its next ask"))))

(defn agent-command
  "/agent ARGS typed in ROOM for the person SOURCE describes: which agent
  answers there and why; NAME hands ROOM to that agent, default gives it
  back to the routes. From a shell, where it is asked."
  [args room &opt source]
  (def held (room-host room))
  (cond held (agent-in-room held args room source)
        (empty? (string/trim (or args ""))) "agent: who answers is a channel room's — ask there, in /agent"
        # Refused, not answered: a shell keeps the line it typed.
        (error "who answers is a channel room's — ask there, in /agent")))
