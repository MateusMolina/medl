// Tokenize medl texts with a TextMate grammar, for the conformance corpus's
// highlight cases (test/corpus/**/highlight.edn, @highlight/highlight-class).
// stdin: {"grammar": path, "texts": [text …]}
// stdout: for each text, [[start end [scope …]] …], start and end the UTF-16
// offsets into the whole text, scopes from outermost to innermost.
import fs from "node:fs";
import path from "node:path";
import { createRequire } from "node:module";
import vsctm from "vscode-textmate";
import oniguruma from "vscode-oniguruma";

const require = createRequire(import.meta.url);
const wasm = fs.readFileSync(path.join(path.dirname(require.resolve("vscode-oniguruma")), "onig.wasm"));
await oniguruma.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));

const { grammar: grammarPath, texts } = JSON.parse(fs.readFileSync(0, "utf8"));
const raw = JSON.parse(fs.readFileSync(grammarPath, "utf8"));
const registry = new vsctm.Registry({
  onigLib: Promise.resolve({
    createOnigScanner: (sources) => new oniguruma.OnigScanner(sources),
    createOnigString: (s) => new oniguruma.OnigString(s),
  }),
  loadGrammar: async (scope) => (scope === raw.scopeName ? vsctm.parseRawGrammar(JSON.stringify(raw), "g.json") : null),
});
const grammar = await registry.loadGrammar(raw.scopeName);

const out = texts.map((text) => {
  const tokens = [];
  let stack = vsctm.INITIAL, offset = 0;
  for (const line of text.split("\n")) {
    const r = grammar.tokenizeLine(line, stack);
    for (const t of r.tokens) {
      const end = Math.min(t.endIndex, line.length);
      if (end > t.startIndex) tokens.push([offset + t.startIndex, offset + end, t.scopes]);
    }
    stack = r.ruleStack;
    offset += line.length + 1;
  }
  return tokens;
});
process.stdout.write(JSON.stringify(out));
