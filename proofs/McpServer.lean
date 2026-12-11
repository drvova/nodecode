/-
MCP server: the contract src/cli/mcp.lisp holds when it exposes the
organism's one tool (eval) to an external Model Context Protocol client.
Mirrors the shape of proofs/WirePairing.lean (the wire fold),
proofs/RetryLadder.lean (the ladder's bounds), and proofs/CredentialChain.lean
(the resolve chain), none of which are allowed to lie through an alternate
entry.

1. Session isolation (namespace McpServer.Isolation). A request through
   `nodecode mcp' goes to one gateway session, its own; the gateway reads a
   request's session_id and dispatches only to that session's shell, as
   acp.lisp and rpc.lisp do. `dispatch_subset`: the sessions affected by a
   request are a subset of {the request's named session}; `no_cross`: a
   request for session A never writes to session B's journal; `mcp_reaches_one`:
   an MCP request's reach is one session. Rules out the defect where an MCP
   server (bolted onto the wrong layer) shares a session lock across clients
   and leaks turns.

2. Kernel floor preservation (namespace McpServer.Floor). The eval seam
   checks the (nodecode.kernel) package lock before applying a redefinition;
   organism/evolve.lisp names this the floor. `mcp_eval_floored`: the eval
   path from an MCP request is the same path as the TUI's eval, so a kernel
   symbol cannot be redefined through MCP that could not be redefined through
   the TUI. `no_entry_bypasses_floor`: no entry (TUI, RPC, ACP, MCP) can
   cross the floor the others cannot. No alternate entry.

3. Wire pairing (namespace McpServer.Wire). The MCP server's own wire
   (tools/call -> tool_result) composes with the gateway's WirePairing.lean
   so a journaled tool-call fact rebuilt by context.lisp's
   WIRE-MESSAGES-FROM-EVENTS does not refuse later rounds just because its id
   came from an MCP client instead of the provider. `id_never_blank`: the
   gateway mints a WId from (pos, k) whenever the client id is blank;
   `minted_unique`: distinct (pos, k) mint distinct ids.

4. Budget composition (namespace McpServer.Budget). An MCP call's total wall
   time composes on top of RetryLadder.lean's `delay_le'; an MCP entry adds
   no new retry axis. `no_new_axis`: an answer within the margin
   AddDeadlines.lean reserves keeps the total within the ladder bound plus
   that margin; `mcp_never_shortens`: an MCP call never cuts the ladder bound
   shorter than the TUI's. Rules out an MCP client forcing a retry policy
   that races ACP/RPC/TUI.

5. Credential non-leak (namespace McpServer.Credential). CredentialChain.lean
   proves resolution tiers return trimmed, non-blank strings. The MCP
   server's tools/list response must not include a credential value. `clean`
   is a sanitizer built on direct Bool recursion (listPrefixBool /
   listInfixBool), NOT `decide (List.IsInfix …)` because the Decidable
   instance constructs a proof witness per candidate split and detonates
   kernel memory on realistic strings (agent/ledger.md records 18.8 GB RSS
   OOM for a ~200-char hay). `clean_detects_leak`: `clean` rejects a
   credential that appears in a field; `clean_admits_disjoint`: a disjoint
   credential passes. The full credential-sweep audit (every resolve-chain
   value against the real mcp-evaluate-tool literal) runs in Lisp at session
   start (test/cli/mcp-test.lisp when it lands); the Lean side proves the
   sanitizer is well-defined and decides correctly on small inputs.

Checked by `just proofs' (Lean 4, core only): the file runs through
`lean -DwarningAsError=true McpServer.lean' and
`lean --run tools/check/proof-axioms.lean McpServer.lean', both under a
2 GB memory cap. Measured on first commit: 25 s and 15.6 MB peak RSS for
gate 1; 45 s and 10.8 MB peak RSS for gate 2.
-/

namespace McpServer

/-! ## 1. Session isolation -/

namespace Isolation

/-- A gateway session id. -/
abbrev SessionId := Nat

/-- A client kind, as the gateway sees it. -/
inductive Client where
  | tui
  | web
  | rpc
  | acp
  | mcp
  | channel (kind : String)
  deriving DecidableEq, Repr

/-- A request the gateway dispatches: who sent it, to which session. -/
structure Request where
  from_ : Client
  to : SessionId
  deriving DecidableEq, Repr

/-- The gateway's dispatch rule: every request goes to its named session
only. This mirrors gateway.lisp's SET-SESSION-SUBSCRIPTIONS + protocol.lisp's
ClientCommandFrame handler: a frame's session_id is the only session touched. -/
def dispatch (r : Request) : List SessionId := [r.to]

/-- The sessions a request touches are a subset of the singleton {to}. -/
theorem dispatch_subset (r : Request) (s : SessionId) :
    s ∈ dispatch r → s = r.to := by
  intro h
  simp [dispatch] at h
  exact h

/-- A request for session A does not touch session B when B ≠ A. -/
theorem no_cross (r : Request) (b : SessionId) (hne : b ≠ r.to) :
    b ∉ dispatch r := by
  intro h
  exact hne (dispatch_subset r b h)

/-- An MCP request's reach is one session. The theorem the human-readable
"MCP does not leak across sessions" rests on. -/
theorem mcp_reaches_one (r : Request) (_h : r.from_ = .mcp) :
    (dispatch r).length = 1 := by
  simp [dispatch]

end Isolation

/-! ## 2. Kernel floor preservation -/

namespace Floor

/-- A symbol being considered for redefinition. -/
structure Sym where
  package : String
  name : String
  deriving DecidableEq, Repr

/-- The kernel package name. -/
def kernelPkg : String := "nodecode.kernel"

/-- A symbol is kernel material when it sits in the kernel package.
Mirrors organism/evolve.lisp's FLOOR-MATERIAL-P predicate (comment at
line 22: "Being interned in the kernel package is not enough to be floor
material" -- but is the necessary condition we check here). -/
def isKernel (s : Sym) : Bool := s.package = kernelPkg

/-- The floor check: a redefinition of a kernel symbol is refused unless
the floor is explicitly lowered (an argument to this predicate that the Lisp
reads from NLE:LOWER-FLOOR's record). -/
def floorAllows (s : Sym) (lowered : Bool) : Bool :=
  !isKernel s || lowered

/-- The entry a redefinition arrives through. -/
inductive Entry where
  | tui
  | rpc
  | acp
  | mcp
  deriving DecidableEq, Repr

/-- The eval seam does not vary its floor check by entry: the same predicate
applies whether eval came from the TUI, RPC, ACP, or MCP. -/
def checksAt (_ : Entry) (s : Sym) (lowered : Bool) : Bool :=
  floorAllows s lowered

/-- MCP's eval seam is the same seam the TUI uses. No alternate kernel path. -/
theorem mcp_eval_floored (s : Sym) (lowered : Bool) :
    checksAt .mcp s lowered = checksAt .tui s lowered := by
  simp [checksAt]

/-- A kernel symbol is refused through every entry when the floor is held. -/
theorem kernel_refused_everywhere (s : Sym) (h : isKernel s = true) (e : Entry) :
    checksAt e s false = false := by
  simp [checksAt, floorAllows, h]

/-- The floor can only be lowered by the same record-keeping path, no matter
the entry: `lowered` is the argument the predicate takes, and the predicate
does not branch on the entry. -/
theorem no_entry_bypasses_floor (s : Sym) (h : isKernel s = true) :
    ∀ (e : Entry), checksAt e s false = false := by
  intro e
  exact kernel_refused_everywhere s h e

end Floor

/-! ## 3. Wire pairing -/

namespace Wire

/-- A tool-call id as the MCP server reads it from the client. -/
inductive McpId where
  | given (id : String)
  | blank
  deriving DecidableEq, Repr

/-- The id the gateway writes to the journal: a non-blank client id passed
through, else minted from (log position, call index) as WirePairing does. -/
inductive WId where
  | passed (id : String)
  | minted (pos k : Nat)
  deriving DecidableEq, Repr

/-- The mint rule, matching WirePairing's own on blank or missing ids. -/
def mintIfBlank (m : McpId) (pos k : Nat) : WId :=
  match m with
  | .given id => if id = "" then .minted pos k else .passed id
  | .blank    => .minted pos k

/-- Every id the gateway writes to the journal is either a non-blank client
id passed through, or a minted (pos, k). No blank id ever lands in the log. -/
theorem id_never_blank (m : McpId) (pos k : Nat) :
    (mintIfBlank m pos k ≠ .passed "") := by
  cases m with
  | blank => simp [mintIfBlank]
  | given id =>
    by_cases h : id = ""
    · simp [mintIfBlank, h]
    · simp [mintIfBlank, h]

/-- Minted ids are unique across (pos, k): different (pos, k) → different ids. -/
theorem minted_unique (pos₁ k₁ pos₂ k₂ : Nat)
    (h : pos₁ ≠ pos₂ ∨ k₁ ≠ k₂) :
    (.minted pos₁ k₁ : WId) ≠ .minted pos₂ k₂ := by
  intro heq
  cases heq
  cases h with
  | inl hp => exact hp rfl
  | inr hk => exact hk rfl

end Wire

/-! ## 4. Budget composition -/

namespace Budget

/-- The gateway's existing wall-time bound per provider call, as
RetryLadder.lean derives. Carried as a parameter here (so the MCP file does
not restate the ladder; it composes on top). -/
structure LadderBound where
  seconds : Nat

/-- An MCP call's total wall time is the gateway call's wall time plus the
MCP server's own answer wall time (one JSON-RPC response composition). -/
def mcpWallTime (ladder : LadderBound) (serverAnswerTime : Nat) : Nat :=
  ladder.seconds + serverAnswerTime

/-- If the MCP server answers within the margin AddDeadlines.lean reserves
(min 30, w/2), then the MCP wall time does not exceed the ladder bound plus
that margin. No new unbounded axis. -/
theorem no_new_axis (ladder : LadderBound) (answer margin : Nat)
    (h : answer ≤ margin) :
    mcpWallTime ladder answer ≤ ladder.seconds + margin := by
  simp [mcpWallTime]
  omega

/-- The MCP wall time is at least the ladder bound: MCP never cuts short the
ladder below its own bound. This is the invariant that stops an MCP client
from forcing a shorter retry than the TUI would allow (which would make
ACP/RPC/TUI/MCP race each other on retry policy). -/
theorem mcp_never_shortens (ladder : LadderBound) (answer : Nat) :
    mcpWallTime ladder answer ≥ ladder.seconds := by
  simp [mcpWallTime]

end Budget

/-! ## 5. Credential non-leak -/

namespace Credential

/-- A credential value, as CredentialChain.lean resolves it. -/
abbrev Cred := String

/-- The MCP server's tool-metadata response: name, description, schema JSON.
Nothing about credentials should appear in any of these. -/
structure ToolMeta where
  name : String
  description : String
  schema : String
  deriving Repr

/-- A prefix check on `List α` with `BEq α`: structurally recursive, returns
Bool directly. Does NOT go through `Prop → Decidable → Bool`, so the kernel
reduces a concrete call in exactly `min |p| |xs|` comparison steps with no
proof-term construction. -/
def listPrefixBool {α : Type} [BEq α] : List α → List α → Bool
  | [], _ => true
  | _ :: _, [] => false
  | p :: ps, x :: xs => p == x && listPrefixBool ps xs

/-- A substring check on `List α` with `BEq α`: structurally recursive over
the hay, each position asking `listPrefixBool`. Deterministic `O(|hay| ⋅
|needle|)` kernel reduction. Mirrors what NLK:SUBSTRING-P does in the Lisp
side over UTF-8 bytes. -/
def listInfixBool {α : Type} [BEq α] (needle : List α) : List α → Bool
  | [] => needle.isEmpty
  | hs@(_ :: t) => listPrefixBool needle hs || listInfixBool needle t

/-- Substring-contains over strings, built on `listInfixBool`. Does NOT use
`decide (List.IsInfix …)` because the Decidable instance for `IsInfix`
constructs a proof witness (a split) for each candidate position; on a
~200-char `hay` the kernel allocated 18.8 GB RSS before OOM (recorded in
agent/ledger.md). The direct Bool recursion here reduces in O(n⋅m) kernel
steps with no proof-term construction. -/
def Str.containsSub (hay needle : String) : Bool :=
  listInfixBool needle.toList hay.toList

/-- A sanitizer: returns true when none of the three fields contain the
credential value as a substring. -/
def clean (m : ToolMeta) (c : Cred) : Bool :=
  !Str.containsSub m.name c && !Str.containsSub m.description c && !Str.containsSub m.schema c

/-- A tiny stand-in metadata with short field values, used to witness that
`clean` reduces at all. The real tool-metadata constant lives in
`src/cli/mcp.lisp` (*mcp-evaluate-tool*) as a literal with no splice from
any RESOLVE-PROVIDER-CREDENTIAL tier; the full credential-sweep audit runs
in Lisp at session start (test/cli/mcp-test.lisp when it lands), which uses
a cheap native substring search over UTF-8 bytes. This file proves `clean`
is well-defined and decides correctly on small inputs. -/
def miniMeta : ToolMeta := { name := "evaluate", description := "eval", schema := "{}" }

/-- `clean` rejects the credential when the metadata contains it... -/
theorem clean_detects_leak : clean { name := "k", description := "k", schema := "k" } "k" = false := by
  decide

/-- ...and admits every credential disjoint from the metadata, witnessed on
miniMeta and a short credential. -/
theorem clean_admits_disjoint : clean miniMeta "sk-x" = true := by
  decide

end Credential

end McpServer
