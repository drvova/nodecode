// The page of one organism: its sessions, the conversation of one of them, and
// the composer. All it knows it asks over the link, in the gateway's protocol.

import { el, markdown } from "/web/markdown.js";
import { Link } from "/web/link.js";
import * as dialogs from "/web/dialogs.js";

const $ = (id) => document.getElementById(id);

// The link that opened the page may bring the token and the folder it was made
// in. Neither stays in the address, which is easily shown or shared.
const given = new URLSearchParams(location.hash.slice(1));
if (given.has("t")) localStorage.setItem("token", given.get("t"));
const token = location.protocol === "https:" ? "" : localStorage.getItem("token") ?? "";
const home = given.get("in") ?? "";
if (given.has("t")) history.replaceState(null, "", location.pathname);

const LOCAL = [
  { name: "help", description: "the commands" },
  { name: "model", description: "choose the model from a list" },
];

let link;
let sessions = [];
// One that was begun here and has no prompt yet, so the organism does not list it.
let fresh = null;
let commands = [];
let pictures = [];

// The session on the page, and what is known of it.
let session = "";
let cursor = 0;
let running = "";
let target = {};
let queued = [];
let calls = new Map();
let live = null;
let follows = true;
// Which visit to a session an answer belongs to.
let visit = 0;

// ---- the conversation

const log = $("log");

function put(node) {
  log.querySelector(".empty")?.remove();
  if (live && live.node.parentNode === log) log.insertBefore(node, live.node);
  else log.append(node);
  settle();
  return node;
}

function settle() {
  if (follows) log.scrollTop = log.scrollHeight;
  $("down").hidden = follows;
}

log.onscroll = () => {
  follows = log.scrollHeight - log.scrollTop - log.clientHeight < 40;
  $("down").hidden = follows;
};
$("down").onclick = () => {
  follows = true;
  settle();
};
new ResizeObserver(settle).observe(log);

function note(text, bad = false) {
  const lines = text.split("\n");
  put(el("div", { class: `note${bad ? " failure" : ""}` }, lines.length > 1 ? el("pre", { tabindex: "0" }, text) : text));
}

const complain = (error) => note(error.message, true);

function thought(text) {
  return el("details", { class: "thought" }, el("summary", {}, "Thinking"), el("div", {}, text));
}

const first = (text) => text.trim().split("\n")[0].slice(0, 200);

function call({ "call-id": id, "tool-name": name, arguments: said }) {
  let wanted = {};
  try {
    wanted = JSON.parse(said);
  } catch {
    // Cut off, or no JSON at all: it is shown as it came.
  }
  const code = [wanted.define, wanted.run].filter(Boolean).join("\n\n") || said;
  const node = el("details", { class: "call" }, el("summary", {}, `${name} `, el("code", {}, first(wanted.run ?? code))), el("pre", { tabindex: "0" }, code));
  calls.set(id, put(node));
}

// The files a turn changed by no edit that would tell of it.
function beside(steps) {
  const listed = steps.filter((step) => step.what);
  const more = steps.find((step) => step.kind === "more")?.count ?? 0;
  const count = listed.length + more;
  return el("details", { class: "call" }, el("summary", {}, `${count} file${count === 1 ? "" : "s"} changed during this turn, not by an edit`),
    ...listed.map((step) => el("pre", { tabindex: "0" }, `${step.kind} ${step.what}\n${step.diff}`)), ...(more ? [el("div", {}, `and ${more} more`)] : []));
}

function fact({ turn_id: turn, event: { type, payload } }) {
  switch (type) {
    case "turn.started":
      running = turn;
      break;
    case "turn.input_committed":
      if (payload.wake) note(payload.message.content);
      else {
        if (payload.typed) put(el("details", { class: "asked" }, el("summary", {}, payload.typed), payload.message.content));
        else put(el("div", { class: "asked" }, payload.message.content));
        if (payload.facts) put(el("details", { class: "call" }, el("summary", {}, "sent with what git has here"), el("pre", { tabindex: "0" }, payload.facts)));
      }
      break;
    case "turn.assistant_message_completed":
      drop();
      if (payload.message.reasoning_content) put(thought(payload.message.reasoning_content));
      if (payload.message.content) put(el("div", { class: "said" }, ...markdown(payload.message.content)));
      break;
    case "turn.tool_call_started":
      call(payload);
      break;
    case "turn.tool_result": {
      const node = calls.get(payload["call-id"]);
      node?.append(el("pre", { tabindex: "0" }, payload.result));
      if (payload.failed) node?.classList.add("failed");
      break;
    }
    case "turn.files_changed":
      put(beside(payload.steps));
      break;
    case "session.errand_ended": {
      const end = [`Errand ${payload.outcome} · ${payload.task}`, payload.reason].filter(Boolean).join(" · ");
      if (payload.answer) put(el("details", { class: "call", open: "" }, el("summary", {}, end), ...markdown(payload.answer)));
      else note(end, payload.outcome === "failed");
      break;
    }
    case "turn.completed":
    case "turn.failed":
    case "turn.cancelled":
      drop();
      running = "";
      if (type === "turn.failed") note(payload.detail || "the turn failed", true);
      if (type === "turn.cancelled") note("stopped");
      break;
  }
}

// What the model says before it is whole. It is laid out again at most once a frame.
function drop() {
  live?.node.remove();
  live = null;
}

function delta({ type, text }) {
  if (type === "stream_reset") return drop();
  if (!live) {
    live = { said: "", thought: "", node: el("div", { class: "said live" }) };
    log.querySelector(".empty")?.remove();
    log.append(live.node);
  }
  if (type === "reasoning") live.thought += text;
  else live.said += text;
  if (live.drawn) return;
  live.drawn = true;
  requestAnimationFrame(() => {
    if (!live) return;
    live.drawn = false;
    const open = live.node.querySelector("details")?.open;
    const above = live.thought ? thought(live.thought) : null;
    if (above) above.open = open ?? !live.said;
    live.node.replaceChildren(...(above ? [above] : []), ...markdown(live.said));
    settle();
  });
}

// ---- the session

function paint() {
  const known = sessions.find((s) => s.id === session);
  $("title").textContent = known?.title || (session ? "New session" : "nodecode");
  $("folder").textContent = known?.working_directory ?? "";
  document.title = known?.title ? `${known.title} · nodecode` : "nodecode";
  $("prompt").disabled = !session || !link?.up;
  $("send").disabled = $("prompt").disabled;
  $("send").textContent = running ? "Queue" : "Send";
  $("stop").hidden = !running;
  $("steer").hidden = !running;
  $("model").textContent = target.model ? `${target.provider}/${target.model}` : "no model";
  $("model").disabled = !session;
  $("effort").hidden = !target.efforts?.length;
  if (target.efforts?.length) {
    $("effort").replaceChildren(el("option", { value: "" }, "default effort"), ...target.efforts.map((value) => el("option", { value }, value)));
    $("effort").value = target.effort;
  }
  $("pending").replaceChildren(...queued.map((p) => el("li", {}, el("span", {}, `${p.disposition === "steer" ? "steers: " : "waits: "}${first(p.content)}`), el("button", { type: "button", onclick: () => withdraw(p.prompt_id) }, "Take back"))));
}

function list() {
  const wanted = $("look").value.toLowerCase();
  const found = sessions.filter((s) => `${s.title} ${s.working_directory}`.toLowerCase().includes(wanted));
  $("sessions").replaceChildren(...found.slice(0, 300).map((s) => el("li", { class: s.running ? "running" : undefined }, el("button", {
    type: "button",
    "aria-current": s.id === session ? "true" : undefined,
    onclick: () => show(s.id),
  }, el("span", {}, s.title || "New session"), el("small", {}, `${s.running ? "running · " : ""}${s.working_directory}`)))));
}

async function refresh() {
  sessions = (await link.ask("list_sessions")).sessions;
  if (sessions.some((s) => s.id === fresh?.id)) fresh = null;
  if (fresh) sessions.unshift(fresh);
  list();
  paint();
}

async function state() {
  if (!session) return;
  const at = visit;
  const now = await link.ask("get_state", { session_id: session });
  if (at !== visit) return;
  target = now.target;
  queued = now.pending_prompts;
  running = now.turn_id ?? "";
  const { tokens, window } = now.context;
  const parts = [];
  if (tokens) parts.push(window ? `${Math.round((tokens * 100) / window)}% of the window` : `${tokens.toLocaleString()} tokens`);
  if (now.usage.output) parts.push(`${(now.usage.input + now.usage.cache_read + now.usage.cache_write).toLocaleString()} in, ${now.usage.output.toLocaleString()} out`);
  $("meter").textContent = parts.join(" · ");
  paint();
}

function subscribe() {
  link.send({ type: "set_session_subscriptions", answers: true, subscriptions: session ? [{ session_id: session, cursor }] : [] });
}

function show(id) {
  // First, for a dialog that closes takes the focus back to what opened it.
  dialogs.close();
  $("side").classList.remove("open");
  $("menu").setAttribute("aria-expanded", "false");
  if (id === session) return;
  session = id;
  localStorage.setItem("session", id);
  visit += 1;
  cursor = 0;
  running = "";
  target = {};
  queued = [];
  $("meter").textContent = "";
  $("rows").textContent = "";
  $("questions").replaceChildren();
  clear();
  subscribe();
  list();
  paint();
  state().catch(complain);
  learn().catch(complain);
  if (id) $("prompt").focus();
}

function clear() {
  live = null;
  calls = new Map();
  follows = true;
  log.replaceChildren(el("p", { class: "empty" }, session ? "Nothing said yet." : "Begin a session, or pick one."));
}

async function begin(folder) {
  const made = await link.ask("create_session", { cwd: folder });
  fresh = { id: made.session_id, working_directory: folder, title: "" };
  await refresh();
  show(fresh.id);
}

const folders = () => [...new Set([home, sessions.find((s) => s.id === session)?.working_directory, ...sessions.map((s) => s.working_directory)].filter(Boolean))];

// ---- what the gateway tells

function hear(payload, about, at) {
  switch (payload.type) {
    case "session_stream_resumed":
      if (about !== session) return;
      if (!payload.resumed_after) clear();
      running = "";
      payload.accumulated_frames.forEach(fact);
      cursor = at ?? cursor;
      paint();
      state().catch(complain);
      return;
    case "session_stream_event":
      if (about !== session) return;
      cursor = at ?? cursor;
      fact(payload.frame);
      paint();
      if (/^turn\.(started|completed|failed|cancelled)$/.test(payload.frame.event.type)) {
        state().catch(complain);
        refresh().catch(complain);
      }
      return;
    case "item_delta":
      if (about === session) delta(payload.delta);
      return;
    case "session_resync_required":
      if (about !== session) return;
      cursor = 0;
      subscribe();
      return;
    case "session_titled": {
      const known = sessions.find((s) => s.id === about);
      if (known) known.title = payload.title;
      list();
      paint();
      return;
    }
    case "organism.note":
      if (about === session) note(payload.text);
      return;
    case "organism.notice":
      return notice(payload);
    case "organism.rows":
      $("rows").textContent = payload.rows.filter((r) => !r.session_id || r.session_id === session).map((r) => r.text).join(" · ");
      return;
    case "organism.questions":
      return questions(payload);
    case "commands_changed":
      return void learn().catch(complain);
    case "sync_protocol_error":
      return note(payload.message, true);
  }
}

function notice({ text, level, cell }) {
  const node = el("div", { class: level }, el("span", {}, `${cell ? `${cell}: ` : ""}${text}`));
  node.append(el("button", { type: "button", onclick: () => node.remove() }, "Dismiss"));
  $("notices").append(node);
  while ($("notices").children.length > 3) $("notices").firstChild.remove();
}

function questions({ questions: all }) {
  $("questions").replaceChildren(...all.filter((q) => !q.session_id || q.session_id === session).map((q) => el("div", { role: "group", "aria-label": q.title },
    el("strong", {}, q.title), q.detail ? `\n${q.detail}` : "",
    el("div", { class: "row" }, ...q.choices.map((choice) => el("button", { type: "button", onclick: () => link.ask("answer_question", { question_id: q.question_id, session_id: q.session_id, answer: choice }).catch(complain) }, choice))))));
  const elsewhere = all.find((q) => q.session_id && q.session_id !== session);
  if (elsewhere) {
    $("questions").append(el("div", {}, "Another session asks: ", elsewhere.title, el("div", { class: "row" }, el("button", { type: "button", onclick: () => show(elsewhere.session_id) }, "Go there"))));
  }
}

async function learn() {
  commands = [...LOCAL, ...(await link.ask("list_commands", session ? { session_id: session } : {})).commands.filter((c) => !c.hidden)].sort((a, b) => a.name.localeCompare(b.name));
}

// ---- the composer

const prompt = $("prompt");

function fit() {
  prompt.style.height = "auto";
  prompt.style.height = `${prompt.scrollHeight + 2}px`;
}

function set(text) {
  prompt.value = text;
  fit();
  offer();
}

async function slash(line) {
  const name = line.slice(1).split(/\s/)[0];
  if (name === "help") return note(commands.map((c) => `/${c.name.padEnd(14)} ${c.description}`).join("\n"));
  if (name === "model") return choose();
  const said = await link.ask("slash", { session_id: session, line });
  if (said.session_id !== session) {
    await refresh();
    show(said.session_id);
  }
  if (said.text) note(said.text);
  if (said.prompt && !prompt.value) set(said.prompt);
  await Promise.all([state(), refresh()]);
}

async function submit(steer = false) {
  const text = prompt.value;
  const shown = pictures;
  if ((!text.trim() && !shown.length) || prompt.disabled) return;
  set("");
  pictures = [];
  paintPictures();
  follows = true;
  try {
    if (/^\/\w/.test(text) && !text.includes("\n")) return await slash(text);
    const content = [...shown.map(({ kind, data }) => ({ type: "image", source: { type: "base64", media_type: kind, data } })), ...(text.trim() ? [{ type: "text", text }] : [])];
    const at = session;
    const start = () => link.ask("start_turn", { session_id: at, request: { content } });
    if (steer && running) {
      await link.ask("steer_turn", { session_id: at, request: { content, expected_turn_id: running } }).catch((error) => {
        // The turn it was to steer ended first.
        if (error.code === "turn_mismatch") return start();
        throw error;
      });
    } else await start();
    await state();
  } catch (error) {
    // What was typed is not lost to a refusal.
    if (!prompt.value) set(text);
    if (!pictures.length) pictures = shown;
    paintPictures();
    complain(error);
  }
}

async function withdraw(id) {
  try {
    const { content } = await link.ask("withdraw_prompt", { session_id: session, prompt_id: id });
    if (!prompt.value) set(content);
    await state();
  } catch (error) {
    complain(error);
  }
}

let offered = [];
let chosen = 0;

function offer() {
  const typed = prompt.value.match(/^\/([\w:-]*)$/);
  offered = typed ? commands.filter((c) => c.name.startsWith(typed[1])) : [];
  if (offered.length === 1 && offered[0].name === typed[1]) offered = [];
  chosen = 0;
  paintOffers();
}

function paintOffers() {
  $("offers").hidden = !offered.length;
  $("offers").replaceChildren(...offered.map((c, i) => el("li", { role: "option", "aria-selected": String(i === chosen), onclick: () => take(i) }, `/${c.name}`, el("small", {}, c.description))));
  $("offers").children[chosen]?.scrollIntoView({ block: "nearest" });
}

function take(i) {
  set(`/${offered[i].name} `);
  prompt.focus();
}

prompt.oninput = () => {
  fit();
  offer();
};

prompt.onkeydown = (event) => {
  if (event.isComposing) return;
  if (offered.length) {
    const step = { ArrowDown: 1, ArrowUp: -1 }[event.key];
    if (step) {
      event.preventDefault();
      chosen = (chosen + step + offered.length) % offered.length;
      return paintOffers();
    }
    if (event.key === "Tab" || (event.key === "Enter" && offered[chosen].name !== prompt.value.slice(1))) {
      event.preventDefault();
      return take(chosen);
    }
    if (event.key === "Escape") {
      event.preventDefault();
      offered = [];
      return paintOffers();
    }
  }
  if (event.key === "Enter" && !event.shiftKey) {
    event.preventDefault();
    submit(event.ctrlKey || event.metaKey);
  }
};

$("composer").onsubmit = (event) => {
  event.preventDefault();
  submit();
};
$("steer").onclick = () => submit(true);
$("stop").onclick = () => link.ask("cancel_turn", { session_id: session, turn_id: running }).catch(complain);

// ---- pictures

async function attach(files) {
  for (const file of files) {
    if (!file.type.startsWith("image/")) continue;
    const address = await new Promise((resolve, reject) => {
      const reader = new FileReader();
      reader.onload = () => resolve(reader.result);
      reader.onerror = () => reject(reader.error);
      reader.readAsDataURL(file);
    });
    pictures = [...pictures, { kind: file.type, address, data: address.slice(address.indexOf(",") + 1) }];
  }
  paintPictures();
}

function paintPictures() {
  $("pictures").replaceChildren(...pictures.map((p) => el("li", {}, el("img", { src: p.address, alt: "A picture to send" }), el("button", {
    type: "button",
    onclick: () => {
      pictures = pictures.filter((other) => other !== p);
      paintPictures();
    },
  }, "Remove"))));
}

$("attach").onclick = () => $("file").click();
$("file").onchange = () => {
  attach($("file").files).catch(complain);
  $("file").value = "";
};
prompt.onpaste = (event) => {
  if (!event.clipboardData.files.length) return;
  event.preventDefault();
  attach(event.clipboardData.files).catch(complain);
};
document.ondragover = (event) => event.preventDefault();
document.ondrop = (event) => {
  event.preventDefault();
  if (session) attach(event.dataTransfer.files).catch(complain);
};

// ---- around it

const choose = () => dialogs.models(link, target, async (m) => {
  target = (await link.ask("select_model", { session_id: session, provider: m.provider, model: m.model })).target;
  paint();
});

$("model").onclick = choose;
$("effort").onchange = async () => {
  try {
    target = (await link.ask("select_effort", { session_id: session, effort: $("effort").value })).target;
  } catch (error) {
    complain(error);
  }
  paint();
};
$("new").onclick = () => dialogs.newSession(folders(), begin);
$("cells").onclick = () => dialogs.cells(link);
$("remote").onclick = () => dialogs.remote(link);
$("look").oninput = list;
$("menu").onclick = () => $("menu").setAttribute("aria-expanded", String($("side").classList.toggle("open")));
document.querySelector("main").onclick = (event) => {
  if (!$("menu").contains(event.target)) $("side").classList.remove("open");
};

function standing(text) {
  $("state").hidden = !text;
  $("state").textContent = text;
}

const BY_LINK = "This page opens by its link. Run nodecode-odin web on this machine, or /web in its shell, to get one.";

if (!token && location.protocol !== "https:") {
  standing(BY_LINK);
  clear();
} else {
  clear();
  standing("Connecting…");
  link = new Link(token, {
    async onOpen(hello) {
      standing(hello.warning ?? "");
      try {
        await Promise.all([refresh(), learn()]);
        if (session) {
          // Another organism has not heard of one that nothing was said in.
          if (session === fresh?.id) await link.ask("create_session", { session_id: session, cwd: fresh.working_directory });
          subscribe();
          return;
        }
        // A link made in a folder begins there, as the shell does.
        if (home) return await begin(home);
        const last = localStorage.getItem("session");
        const open = sessions.find((s) => s.id === last) ?? sessions[0];
        if (open) show(open.id);
        else subscribe();
      } catch (error) {
        complain(error);
      }
    },
    onLost() {
      drop();
      running = "";
      standing("The organism is not there. Trying again…");
      paint();
    },
    onRefused() {
      localStorage.removeItem("token");
      standing(`This link is no longer good. ${BY_LINK}`);
      paint();
    },
    onPayload: hear,
  });
  setInterval(() => {
    if (link.up && !document.hidden) refresh().catch(() => {});
  }, 10000);
}
