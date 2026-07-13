// medl VS Code client: spawns the medl language server by running `bb`
// (babashka) directly over stdio — no shell wrapper, so it works the same on
// Windows, macOS, and Linux. Requires `bb` on PATH (see README); the server
// source is resolved from the bundled `src/` (in the VSIX) or, when running
// from the repo during development, from `../../src`.

const fs = require("fs");
const path = require("path");
const { workspace } = require("vscode");
const { LanguageClient, TransportKind } = require("vscode-languageclient/node");

let client;

function serverSrc(context, cfg) {
  const configured = cfg.get("server.classpath");
  if (configured) return configured;
  // Prefer the live repo `src/` when running from the repo (the Extension
  // Development Host, `extensionPath` = editors/vscode). The bundled `src/` is a
  // `copy-src.js` build artifact that goes stale, so it must NOT shadow the repo
  // source during development. In a real VSIX install `../../src` does not exist
  // (the extension lives under ~/.vscode/extensions), so we fall back to the
  // bundled copy there.
  const repoSrc = path.join(context.extensionPath, "..", "..", "src");
  if (fs.existsSync(repoSrc)) return repoSrc;
  return path.join(context.extensionPath, "src"); // packaged VSIX
}

function activate(context) {
  const cfg = workspace.getConfiguration("medl");
  // `bb` on PATH by default; `bb.exe` is what the babashka installer puts there
  // on Windows. Spawning the executable directly avoids the .bat/.ps1/shell
  // pitfalls that block the connection on Windows.
  const command = cfg.get("server.bb") || (process.platform === "win32" ? "bb.exe" : "bb");
  const args = ["--classpath", serverSrc(context, cfg), "-m", "medl.lsp"];

  const serverOptions = {
    run: { command, args, transport: TransportKind.stdio },
    debug: { command, args, transport: TransportKind.stdio },
  };

  const clientOptions = {
    // All open .medl files are indexed by the server, and the workspace root is
    // scanned at initialize, so cross-document references ([[:other-doc/id]])
    // resolve and navigate even before the target buffer is opened.
    documentSelector: [{ scheme: "file", language: "medl" }],
  };

  client = new LanguageClient(
    "medl",
    "medl language server",
    serverOptions,
    clientOptions
  );
  client.start();
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
