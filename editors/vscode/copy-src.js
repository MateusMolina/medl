// Bundles the medl server source into the extension before packaging, so a
// published VSIX only needs `bb` on PATH (no separate repo clone). Run
// automatically by `vsce` via the `vscode:prepublish` script.

const fs = require("fs");
const path = require("path");

const from = path.join(__dirname, "..", "..", "src");
const to = path.join(__dirname, "src");

function copyDir(src, dst) {
  fs.mkdirSync(dst, { recursive: true });
  for (const entry of fs.readdirSync(src, { withFileTypes: true })) {
    const s = path.join(src, entry.name);
    const d = path.join(dst, entry.name);
    if (entry.isDirectory()) copyDir(s, d);
    else fs.copyFileSync(s, d);
  }
}

// Clean first so a source file deleted from the repo does not linger as a stale
// orphan in the bundle.
fs.rmSync(to, { recursive: true, force: true });
copyDir(from, to);
console.log(`bundled medl server source: ${from} -> ${to}`);
