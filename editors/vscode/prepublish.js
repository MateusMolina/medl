// Run by `vsce package` (the `vscode:prepublish` script). Copies the
// repository's LICENSE and NOTICE into the extension and writes the commit
// packaged to build.json, which the extension shows (medl: Show Version). The
// server is not copied: a platform's package bundles the native command in
// bin/ (see the Native workflow), and a package without one starts `medl` from
// PATH.

const fs = require("fs");
const path = require("path");
const { execFileSync } = require("child_process");

const repo = path.join(__dirname, "..", "..");
for (const f of ["LICENSE", "NOTICE"]) fs.copyFileSync(path.join(repo, f), path.join(__dirname, f));

// an earlier package bundled the server source here
fs.rmSync(path.join(__dirname, "src"), { recursive: true, force: true });

const git = (...args) => execFileSync("git", ["-C", __dirname, ...args], { encoding: "utf8" }).trim();
const dirty = git("status", "--porcelain", "--", __dirname, path.join(repo, "src")) !== "";
const commit = git("rev-parse", "--short", "HEAD") + (dirty ? "+dirty" : "");
fs.writeFileSync(path.join(__dirname, "build.json"), JSON.stringify({ commit }) + "\n");
console.log(`packaged commit: ${commit}, bundled server: ${fs.existsSync(path.join(__dirname, "bin")) ? "bin/" : "none (medl on PATH)"}`);
