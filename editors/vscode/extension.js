// medl VS Code client: spawns the medl language server over stdio and wires
// it to .medl files. Plain JS — no build step; just `npm install` for the
// vscode-languageclient dependency.

const { workspace } = require("vscode");
const { LanguageClient, TransportKind } = require("vscode-languageclient/node");

let client;

function activate() {
  const cfg = workspace.getConfiguration("medl");
  const command = cfg.get("server.path") || "medl-lsp";
  const args = cfg.get("server.args") || [];

  const serverOptions = {
    run: { command, args, transport: TransportKind.stdio },
    debug: { command, args, transport: TransportKind.stdio },
  };

  const clientOptions = {
    // All open .medl files are indexed by the server, so cross-document
    // references ([[other-doc/id]]) resolve and navigate.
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
