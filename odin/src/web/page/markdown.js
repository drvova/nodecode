// Markdown as elements. Nothing a model writes is ever read as HTML, and only
// http, https and mailto links can be followed.

export function el(name, more = {}, ...children) {
  const node = document.createElement(name);
  for (const [key, value] of Object.entries(more)) {
    if (value === undefined || value === false) continue;
    if (key in node && typeof value !== "string") node[key] = value;
    else node.setAttribute(key, value === true ? "" : value);
  }
  node.append(...children.filter((child) => child !== undefined && child !== null));
  return node;
}

const INLINE = /(`+)([\s\S]*?[^`])\1(?!`)|\*\*([\s\S]+?)\*\*|\[([^\]\n]+)\]\(([^()\s]*(?:\([^()\s]*\))?[^()\s]*)\)|\bhttps?:\/\/[^\s<>"'`]*[^\s<>"'`.,;:!?)\]]|(?<![\w*])\*([^\s*](?:[^*\n]*[^\s*])?)\*(?![\w*])|(?<!\w)_([^\s_](?:[^_\n]*[^\s_])?)_(?!\w)/g;

function link(address, ...children) {
  if (!/^(https?:|mailto:)/i.test(address)) return el("span", {}, ...children, ` (${address})`);
  return el("a", { href: address, target: "_blank", rel: "noopener noreferrer" }, ...children);
}

function inline(text) {
  const out = [];
  let at = 0;
  for (const m of text.matchAll(INLINE)) {
    if (m.index > at) out.push(text.slice(at, m.index));
    at = m.index + m[0].length;
    if (m[1]) out.push(el("code", {}, m[2].replace(/^ (.*) $/s, "$1")));
    else if (m[3]) out.push(el("strong", {}, ...inline(m[3])));
    else if (m[4]) out.push(link(m[5], ...inline(m[4])));
    else if (m[6] ?? m[7]) out.push(el("em", {}, ...inline(m[6] ?? m[7])));
    else out.push(link(m[0], m[0]));
  }
  if (at < text.length) out.push(text.slice(at));
  return out;
}

const FENCE = /^( {0,3})(`{3,}|~{3,})(.*)$/;
const HEADING = /^#{1,6}\s+(.*?)\s*#*$/;
const RULE = /^ {0,3}([-*_])(?:\s*\1){2,}\s*$/;
const ITEM = /^(\s*)([-*+]|\d{1,9}[.)])\s+(.*)$/;
const DIVIDER = /^\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*$/;

const cells = (line) => line.trim().replace(/^\||\|$/g, "").split(/(?<!\\)\|/).map((cell) => cell.trim().replace(/\\\|/g, "|"));

function blocks(lines) {
  const out = [];
  let i = 0;
  const starts = (n) => {
    const line = lines[n];
    return !line.trim() || FENCE.test(line) || HEADING.test(line) || RULE.test(line) || ITEM.test(line) || /^ {0,3}>/.test(line);
  };
  while (i < lines.length) {
    const line = lines[i];
    let m;
    if (!line.trim()) {
      i += 1;
    } else if ((m = line.match(FENCE))) {
      const body = [];
      const end = new RegExp(`^ {0,3}${m[2][0]}{${m[2].length},}\\s*$`);
      for (i += 1; i < lines.length && !end.test(lines[i]); i += 1) body.push(lines[i].startsWith(m[1]) ? lines[i].slice(m[1].length) : lines[i]);
      i += 1;
      out.push(el("pre", { tabindex: "0" }, el("code", {}, body.join("\n"))));
    } else if ((m = line.match(HEADING))) {
      out.push(el(/^#{1,2}\s/.test(line) ? "h3" : "h4", {}, ...inline(m[1])));
      i += 1;
    } else if (RULE.test(line)) {
      out.push(el("hr"));
      i += 1;
    } else if (/^ {0,3}>/.test(line)) {
      const body = [];
      for (; i < lines.length && /^ {0,3}>/.test(lines[i]); i += 1) body.push(lines[i].replace(/^ {0,3}> ?/, ""));
      out.push(el("blockquote", {}, ...blocks(body)));
    } else if ((m = line.match(ITEM))) {
      const ordered = /\d/.test(m[2]);
      const list = el(ordered ? "ol" : "ul", ordered ? { start: String(parseInt(m[2], 10)) } : {});
      const indent = m[1].length;
      while (i < lines.length && (m = lines[i].match(ITEM)) && m[1].length === indent && /\d/.test(m[2]) === ordered) {
        const body = [m[3]];
        const inner = lines[i].length - m[3].length;
        for (i += 1; i < lines.length; i += 1) {
          const depth = lines[i].match(/^\s*/)[0].length;
          if (lines[i].trim() ? depth <= indent && starts(i) : !(lines[i + 1]?.trim() && lines[i + 1].match(/^\s*/)[0].length > indent)) break;
          body.push(lines[i].slice(Math.min(depth, inner)));
        }
        while (i < lines.length && !lines[i].trim() && lines[i + 1]?.match(ITEM)?.[1].length === indent) i += 1;
        const parts = blocks(body);
        list.append(el("li", {}, ...(parts[0]?.tagName === "P" ? [...parts[0].childNodes, ...parts.slice(1)] : parts)));
      }
      out.push(list);
    } else if (line.includes("|") && DIVIDER.test(lines[i + 1] ?? "") && cells(line).length === cells(lines[i + 1]).length) {
      const table = el("table", {}, el("tr", {}, ...cells(line).map((cell) => el("th", {}, ...inline(cell)))));
      for (i += 2; i < lines.length && lines[i].includes("|"); i += 1) table.append(el("tr", {}, ...cells(lines[i]).map((cell) => el("td", {}, ...inline(cell)))));
      out.push(el("div", { class: "table" }, table));
    } else {
      const body = [line];
      for (i += 1; i < lines.length && !starts(i); i += 1) body.push(lines[i]);
      out.push(el("p", {}, ...inline(body.join("\n"))));
    }
  }
  return out;
}

export const markdown = (text) => blocks(text.replace(/\r\n?/g, "\n").replace(/\t/g, "    ").split("\n"));
