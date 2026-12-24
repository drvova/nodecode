// The dialogs: a new session, the model, the cells and remote access.

import { el } from "/web/markdown.js";

const dialog = document.getElementById("dialog");
const body = document.getElementById("dialog-body");
let closed = null;

function open(title, ...content) {
  closed?.();
  closed = null;
  document.getElementById("dialog-title").textContent = title;
  body.replaceChildren(...content);
  if (!dialog.open) dialog.showModal();
}

export const close = () => dialog.close();
document.getElementById("dialog-close").onclick = close;
dialog.onclose = () => {
  closed?.();
  closed = null;
};

const button = (text, onclick, main = false) => el("button", { type: "button", class: main ? "main" : undefined, onclick }, text);
const complaint = () => el("p", { class: "failure", role: "alert" });

export function newSession(folders, begin) {
  const folder = el("input", { list: "folders", value: folders[0] ?? "", required: true, spellcheck: "false" });
  const said = complaint();
  const form = el("form", {},
    el("label", {}, "The folder it works in", folder),
    el("datalist", { id: "folders" }, ...folders.map((value) => el("option", { value }))),
    said,
    el("div", { class: "row" }, el("button", { class: "main" }, "Begin")));
  form.onsubmit = async (event) => {
    event.preventDefault();
    try {
      await begin(folder.value.trim());
      close();
    } catch (error) {
      said.textContent = error.message;
    }
  };
  open("New session", form);
  folder.select();
}

export async function models(link, now, choose) {
  const look = el("input", { type: "search", placeholder: "Find a model", "aria-label": "Find a model" });
  const list = el("ul", { class: "list" });
  const said = complaint();
  open("Model", look, list, said);
  look.focus();
  let all = [];
  const show = () => {
    const wanted = look.value.toLowerCase().split(/\s+/);
    const found = all.filter((m) => wanted.every((word) => `${m.provider}/${m.model} ${m.name}`.toLowerCase().includes(word)));
    list.replaceChildren(...found.slice(0, 200).map((m) => el("li", {}, el("button", {
      type: "button",
      "aria-current": m.provider === now.provider && m.model === now.model ? "true" : undefined,
      onclick: () => choose(m).then(close, (error) => (said.textContent = error.message)),
    }, `${m.provider}/${m.model}`))));
    said.textContent = found.length ? "" : all.length ? "No model has that in its name." : "No provider here has a key and a list of models.";
  };
  look.oninput = show;
  try {
    all = (await link.ask("list_models")).models;
    show();
  } catch (error) {
    said.textContent = error.message;
  }
}

export async function cells(link) {
  const list = el("ul");
  const said = el("p", { role: "status" });
  const name = el("input", { placeholder: "nc://NAME", "aria-label": "A cell of the hub", spellcheck: "false" });
  const about = el("div");
  const add = el("form", {}, el("div", { class: "row" }, name, el("button", {}, "Look it up")), about);
  open("Cells", list, said, add);
  const act = async (words) => {
    try {
      said.textContent = (await link.ask("organism", { line: `cells ${words}` })).text;
    } catch (error) {
      said.textContent = error.message;
    }
    await show();
  };
  const show = async () => {
    const all = (await link.ask("list_cells")).cells;
    list.replaceChildren(...all.map((c) => el("li", {},
      el("div", {}, c.name, el("small", {}, `${c.state}${c.changed ? ", changed since" : ""} · ${c.description}${c.problem ? ` · ${c.problem}` : ""}`)),
      button(c.state === "on" && !c.changed ? "Turn off" : "Turn on", () => act(`${c.name} ${c.state === "on" && !c.changed ? "off" : "on"}`)))));
    if (!all.length) list.replaceChildren(el("li", {}, "No cells yet. The agent can make one, and the hub has more."));
  };
  add.onsubmit = async (event) => {
    event.preventDefault();
    const wanted = name.value.trim().replace(/^nc:\/\//, "");
    try {
      const found = await link.ask("add_cell", { name: wanted });
      // Only the commit that was shown is installed.
      about.replaceChildren(el("pre", {}, found.text), button("Install", async () => {
        try {
          said.textContent = (await link.ask("add_cell", { name: wanted, commit: found.commit })).text;
          about.replaceChildren();
        } catch (error) {
          said.textContent = error.message;
        }
        await show();
      }, true));
    } catch (error) {
      about.replaceChildren(el("p", { class: "failure" }, error.message));
    }
  };
  await show().catch((error) => (said.textContent = error.message));
}

const SVG = "http://www.w3.org/2000/svg";

function code(rows) {
  const svg = document.createElementNS(SVG, "svg");
  svg.setAttribute("class", "qr");
  svg.setAttribute("viewBox", `0 0 ${rows.length} ${rows.length}`);
  svg.setAttribute("role", "img");
  svg.setAttribute("aria-label", "The address as a QR code");
  svg.setAttribute("shape-rendering", "crispEdges");
  const path = document.createElementNS(SVG, "path");
  path.setAttribute("d", rows.flatMap((row, y) => [...row].map((dark, x) => (dark === "1" ? `M${x} ${y}h1v1h-1z` : ""))).join(""));
  svg.append(path);
  return svg;
}

export function remote(link) {
  const said = el("p", { role: "status" });
  const view = el("div", { id: "remote-view" });
  open("Remote access", view, said);
  let shown = "";
  const act = async (line) => {
    said.textContent = "";
    try {
      const now = await link.ask("link", { line });
      // The rest of what it says is on the page already.
      if (line !== "on") said.textContent = now.text.split("\n")[0].replace(/^link: /, "");
      show(now);
    } catch (error) {
      said.textContent = error.message;
    }
  };
  const show = (now) => {
    const parts = [];
    if (now.state === "off") {
      parts.push(el("p", {}, "Off. Turned on, this machine's page has an address that any browser can open, once you allow it here. The connection goes through nodecode's relay, and the organism is kept running in the background."), button("Turn on", () => act("on"), true));
    } else {
      if (now.state === "on") parts.push(el("p", {}, el("a", { href: now.address, target: "_blank", rel: "noopener noreferrer" }, now.address)), code(now.qr));
      if (now.state === "connecting") parts.push(el("p", {}, "Connecting to the relay…"));
      if (now.state === "failing") parts.push(el("p", { class: "failure" }, `There is no line to the relay: ${now.failure}. The next try is in ${now.next_try_seconds} s.`), button("Try now", () => act("retry")));
      if (now.ask) {
        parts.push(el("div", {}, el("p", {}, `${now.ask.agent}${now.ask.place ? ` in ${now.ask.place}` : ""} asks to open this machine. Allow it only if its page shows this code:`), el("p", { class: "code" }, now.ask.code),
          el("div", { class: "row" }, button("Allow", () => act(`allow ${now.ask.code}`), true), button("Deny", () => act("deny")))));
      }
      parts.push(button("Turn off", () => act("off")));
    }
    if (now.browsers.length) {
      parts.push(el("h2", {}, "Allowed browsers"), el("ul", {}, ...now.browsers.map((b) => el("li", {},
        el("div", {}, b.agent, el("small", {}, `${b.place ? `${b.place} · ` : ""}since ${new Date(b.allowed).toLocaleString()} · ${b.id}`)),
        button("Remove", () => act(`remove ${b.id}`))))));
    }
    // Painted only when it changed, so that a button is not taken from under a finger.
    const same = JSON.stringify([now.state, now.address, now.failure, now.ask?.code, now.browsers]);
    if (same !== shown) view.replaceChildren(...parts);
    shown = same;
  };
  const look = () => link.ask("link").then(show, () => {});
  look();
  const timer = setInterval(look, 2000);
  closed = () => clearInterval(timer);
}
