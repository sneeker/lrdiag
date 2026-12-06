#!/bin/sh
set -eu
rev=4be0857b2e017869ed4c1e7e834a08bdada5caf8
lrdiag=${LRDIAG:-lrdiag}
work=${1:-_bench}
mkdir -p "$work"
cd "$work"
curl -sfL -o parser.mly "https://raw.githubusercontent.com/WebAssembly/spec/$rev/interpreter/text/parser.mly"
echo "grammar WebAssembly/spec@$rev interpreter/text/parser.mly"
sha256sum parser.mly
menhir --version
ocamlfind ocamlopt -version 2>/dev/null | sed 's/^/ocaml /' || true
menhir --table --cmly --base parser parser.mly
"$lrdiag" init parser.cmly --start module1 --stats --force -o module1.json
for entry in module1 script script1; do
  "$lrdiag" init parser.cmly --start "$entry" --force -o "$entry.json" 2>/dev/null
  "$lrdiag" check parser.cmly "$entry.json" --json > "$entry.check.json" || true
done
menhir --list-errors parser.mly > parser.messages
python3 - <<'PY'
import json, re
best = {}
for e in ("module1", "script", "script1"):
    for c in json.load(open(e + ".check.json"))["cases"]:
        best[c["state"]] = min(best.get(c["state"], 99), len(c["tokens"]))
theirs, n = {}, 0
for line in open("parser.messages"):
    m = re.match(r"^\w+: (.*)$", line)
    if m and not line.startswith("#"):
        n = len(m.group(1).split())
    m = re.match(r"## Ends in an error in state: (\d+)\.", line)
    if m:
        theirs[int(m.group(1))] = n
print("menhir --list-errors states", len(theirs), "lrdiag union over entries", len(best), "agree", theirs == best)
PY
