"use strict";
const fs = require("fs");
const { execFileSync } = require("child_process");

const [exe, bundle, ...grammars] = process.argv.slice(2);
const lrcompile = require(require("path").resolve(bundle)).lrcompile || globalThis.lrcompile;
let failures = 0, compared = 0;
const fail = (msg) => { failures++; console.log("FAIL " + msg); };

for (const file of grammars) {
  const text = fs.readFileSync(file, "utf8");
  const first = JSON.parse(lrcompile(text, null));
  if (first.error) {
    let code = 0;
    try { execFileSync(exe, ["init", file], { stdio: "pipe" }); } catch (e) { code = e.status; }
    if (code !== 3) fail(file + ": the browser rejects it (" + first.error + ") and the binary exits " + code);
    continue;
  }
  for (const entry of first.ok.entries) {
    const r = JSON.parse(lrcompile(text, entry));
    if (r.error) { fail(file + "/" + entry + ": " + r.error); continue; }
    const P = r.ok;
    const native = JSON.parse(execFileSync(exe, ["init", file, "--start", entry], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }));
    const ours = P.cases.map((c) => c.tokens.join(" "));
    const theirs = native.cases.map((c) => c.prefix.concat([c.lookahead]).join(" "));
    if (ours.join("|") !== theirs.join("|")) fail(file + "/" + entry + ": witnesses differ\n  js     " + ours.join(" | ") + "\n  native " + theirs.join(" | "));
    P.cases.forEach((c) => {
      if (c.problem) fail(file + "/" + entry + " state " + c.state + ": " + c.problem);
      if (!c.derivation || !c.derivation.graph) fail(file + "/" + entry + " state " + c.state + ": no derivation");
      const steps = c.events.steps, last = steps[steps.length - 1];
      if (last.kind !== "error" || last.state !== c.state) fail(file + "/" + entry + " state " + c.state + ": replay ends in " + last.kind);
      (c.derivation.steps || []).forEach((s) => { if (!P.stars[s.star]) fail(file + " missing star " + s.star); });
    });
    if (!P.automaton) fail(file + "/" + entry + ": no search tree");
    compared += P.cases.length;
  }
}
console.log(grammars.length + " grammars, " + compared + " witnesses agree between the browser build and the native binary");
process.exit(failures ? 1 : 0);
