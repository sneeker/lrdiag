"use strict";
const fs = require("fs");
const vm = require("vm");
const { execFileSync } = require("child_process");

const [exe, cmly, report] = process.argv.slice(2);
const html = fs.readFileSync(report, "utf8");
const data = html.match(/<script type="application\/json" id="data">([\s\S]*?)<\/script>/)[1];
const code = html.match(/<script>\n([\s\S]*?)<\/script>/)[1];

class Node {
  constructor(tag) { this.tagName = tag.toUpperCase(); this.children = []; this.parent = null; this.attrs = {}; this.id = ""; this.className = ""; this.text = null; this.style = {}; }
  get classList() {
    const self = this;
    const list = () => self.className.split(/\s+/).filter(Boolean);
    return {
      add: (...c) => { self.className = [...new Set([...list(), ...c])].join(" "); },
      remove: (...c) => { self.className = list().filter((x) => !c.includes(x)).join(" "); },
      contains: (c) => list().includes(c),
    };
  }
  appendChild(c) { if (c.parent) c.parent.removeChild(c); c.parent = this; this.children.push(c); return c; }
  removeChild(c) { this.children = this.children.filter((x) => x !== c); c.parent = null; return c; }
  setAttribute(k, v) { this.attrs[k] = v; if (k === "id") this.id = v; }
  get firstChild() { return this.children[0] || null; }
  get textContent() { return this.text != null ? this.text : this.children.map((c) => c.textContent).join(""); }
  set textContent(v) { this.children = []; if (v === "" || v == null) { this.text = null; return; } const t = new Node("#text"); t.text = String(v); t.parent = this; this.children = [t]; }
  set innerHTML(s) {
    this.children = [];
    const svg = this.appendChild(new Node("svg"));
    const re = /<g id="([^"]*)" class="((?:node|edge)(?: [^"]*)?)"/g;
    let m;
    while ((m = re.exec(s))) { const g = new Node("g"); g.id = m[1]; g.className = m[2]; svg.appendChild(g); }
  }
  scrollIntoView() {}
  get all() { return this.children.flatMap((c) => [c, ...c.all]); }
  matches(sel) {
    const m = sel.match(/^([a-z]*)((?:#[\w-]+)?)((?:\.[\w-]+)*)$/);
    if (!m) throw new Error("selector " + sel);
    if (m[1] && this.tagName !== m[1].toUpperCase()) return false;
    if (m[2] && this.id !== m[2].slice(1)) return false;
    const cls = m[3].split(".").filter(Boolean);
    return cls.every((c) => this.classList.contains(c));
  }
  querySelectorAll(sel) {
    const parts = sel.trim().split(/\s+/);
    let set = [this];
    for (let i = 0; i < parts.length; i++) {
      if (parts[i] === ">") { const p = parts[++i]; set = set.flatMap((n) => n.children.filter((c) => p === "*" || c.matches(p))); }
      else set = set.flatMap((n) => n.all.filter((c) => c.tagName !== "#TEXT" && c.matches(parts[i])));
    }
    return [...new Set(set)];
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}

function page() {
  const body = new Node("body");
  const ids = ["meta", "verdict", "cases", "title", "tags", "message", "strip", "cmds", "saved", "now", "prev", "next", "foldbtn", "count", "svg", "stephead", "detail", "stack", "steps", "data", "deriv", "derivcap", "derivfig"];
  for (const id of ids) { const n = new Node(id === "prev" || id === "next" || id === "foldbtn" ? "button" : "div"); n.id = id; body.appendChild(n); }
  const document = {
    body,
    getElementById: (id) => body.all.find((n) => n.id === id) || null,
    createElement: (t) => new Node(t),
    createTextNode: (v) => { const t = new Node("#text"); t.text = String(v); return t; },
    querySelector: (s) => body.querySelector(s),
    querySelectorAll: (s) => body.querySelectorAll(s),
    addEventListener: () => {},
    execCommand: () => true,
  };
  document.getElementById("data").textContent = data;
  const window = { location: { hash: "" }, navigator: {}, isSecureContext: false };
  const ctx = vm.createContext({ document, window, location: window.location, navigator: window.navigator, setTimeout, JSON, Math, Array, Object, String, TextDecoder, TextEncoder, console });
  vm.runInContext(code, ctx);
  return { api: window.lrdiag, document };
}

const { api, document } = page();
let failures = 0, steps = 0;
const fail = (msg) => { failures++; console.log("FAIL " + msg); };
const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);

api.data.cases.forEach((c, i) => {
  const tokens = c.reproducer === "" ? [] : c.reproducer.split(" ");
  const cli = JSON.parse(execFileSync(exe, ["explain", cmly, "--start", c.events.entry, "--json", "--tokens", ...tokens], { encoding: "utf8" })).replay;
  if (cli.steps.length !== c.events.steps.length) return fail(`${c.id}: ${cli.steps.length} cli steps, ${c.events.steps.length} in the report`);
  api.select(i);
  for (const folded of [false, true]) {
    if (folded && !c.folded) continue;
    api.fold(folded);
    cli.steps.forEach((s, k) => {
      steps++;
      api.go(k);
      const shown = api.state();
      const want = s.stack.map((x) => x.state);
      if (!same(shown.stack, want)) fail(`${c.id} step ${k}: page stack ${shown.stack}, cli ${want}`);
      if (!same(shown.stackShown, want)) fail(`${c.id} step ${k}: stack cards ${shown.stackShown}, cli ${want}`);
      if (shown.cursor !== s.cursor || shown.pending !== s.pending) fail(`${c.id} step ${k}: cursor ${shown.cursor}/${shown.pending}, cli ${s.cursor}/${s.pending}`);
      const strip = shown.strip.split(" ");
      if (strip.indexOf("|") !== s.cursor) fail(`${c.id} step ${k}: strip cursor at ${strip.indexOf("|")}, cli ${s.cursor}`);
      if (c.svg) {
        const cur = document.querySelectorAll("g.node").filter((g) => g.classList.contains("cur")).map((g) => g.id);
        const top = s.stack[s.stack.length - 1].visit;
        const node = { error: "err", exhausted: "out", accept: "acc" }[s.kind] || "v" + (folded && c.rep[top] != null ? c.rep[top] : top);
        if (!same(cur, [node])) fail(`${c.id} step ${k}${folded ? " folded" : ""}: highlighted ${cur}, expected ${node}`);
      }
    });
  }
});

console.log(`${api.data.cases.length} cases, ${steps} displayed steps compared with lrdiag explain`);
process.exit(failures ? 1 : 0);
