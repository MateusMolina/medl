// medl VS Code client: starts the medl language server over stdio, spawning
// the executable directly (no shell wrapper), so it works the same on Windows,
// macOS and Linux. The server is `medl lsp`: the native command bundled in a
// platform's package (bin/medl), or `medl` on PATH; running from the repository
// during development, it is babashka on the live `../../src` (see
// `serverCommand`).
//
// The client also adds one purely-editor feature the bb server cannot: an
// equation preview on hover for `$...$` and `$$...$$` spans, rendered to SVG
// by MathJax in the extension host (no network, no webview).

const fs = require("fs");
const path = require("path");
const { execFileSync } = require("child_process");
const {
  workspace, languages, window, commands,
  Hover, MarkdownString, Range, ColorThemeKind, StatusBarAlignment,
} = require("vscode");
const { LanguageClient, TransportKind } = require("vscode-languageclient/node");

let client;

// ---------------------------------------------------------------------------
// equation hover preview
// ---------------------------------------------------------------------------

// MathJax is loaded lazily on the first hover (it is a heavyweight require)
// and initialized once. `tex-full` so the AMS macros the documents lean on
// (\overbrace, \triangleq, \pmb, aligned, …) all work.
let mathjaxPromise;
function getMathJax() {
  if (!mathjaxPromise) {
    mathjaxPromise = require("mathjax").init({
      loader: { load: ["input/tex-full", "output/svg"] },
      startup: { typeset: false },
    });
  }
  return mathjaxPromise;
}

// Find the math span covering `offset`: display `$$...$$` first (it may span
// lines, and its inner text must never re-match as inline), then single-line
// inline `$...$`. Returns { tex, display, start, end } or null.
// The math parts of a text as @parser reads them, which @highlight classes
// `:math` (@editor/editor-preview): a `$$` fence, a `$$` line to the next, and
// a `$…$` span of prose, which closes at its first `$` no escape holds
// (@parser/math-escape). Code spans and fences hold no math, and an escaped `$`
// opens none. Returns [{tex, display, start, end}].
const PUNCT = /[!-\/:-@\[-`{-~]/;
function mathParts(text) {
  const parts = [];
  const lines = text.split("\n");
  let offset = 0, fence = null; // fence: {kind: "```"|"$$", start, body}
  for (const line of lines) {
    const trimmed = line.trim();
    if (fence) {
      if (fence.kind === "$$" && /^\$\$(?:\[[^\]]*\])*$/.test(trimmed)) {
        parts.push({ tex: fence.body.join("\n").trim(), display: true, start: fence.start, end: offset + line.length });
        fence = null;
      } else if (fence.kind === "```" && /^```(?:\[[^\]]*\])*$/.test(trimmed)) {
        fence = null;
      } else {
        fence.body.push(line);
      }
    } else if (/^\$\$(?:\s*\[.*\])?$/.test(trimmed)) {
      fence = { kind: "$$", start: offset, body: [] };
    } else if (/^```[^\s`\[]*(?:\s*\[.*\])?$/.test(trimmed)) {
      fence = { kind: "```", body: [] };
    } else {
      inlineMath(line, offset, parts);
    }
    offset += line.length + 1;
  }
  return parts;
}

function inlineMath(line, offset, parts) {
  let i = 0;
  while (i < line.length) {
    const c = line[i];
    if (c === "\\" && PUNCT.test(line[i + 1] || "")) { i += 2; continue; }
    if (c === "`") {
      let n = 0; while (line[i + n] === "`") n++;
      const close = line.indexOf("`".repeat(n), i + n);
      i = close < 0 ? i + n : close + n;
      continue;
    }
    if (c === "$") {
      let j = i + 1;
      while (j < line.length && line[j] !== "$") {
        j += line[j] === "\\" && PUNCT.test(line[j + 1] || "") ? 2 : 1;
      }
      if (j < line.length) {
        parts.push({ tex: line.slice(i + 1, j).trim(), display: false, start: offset + i, end: offset + j + 1 });
        i = j + 1;
        continue;
      }
    }
    i++;
  }
}

function mathAt(text, offset) {
  return mathParts(text).find((m) => offset >= m.start && offset <= m.end) || null;
}

// TeX → an <svg> string sized in px and colored for the current theme.
// MathJax emits ex-based dimensions and `currentColor` fills; an <img> in a
// hover resolves neither the way an inline formula would, so both are fixed
// up here (1ex ≈ 7px against the ~14px hover font).
const EX_TO_PX = 7;
async function texToSvg(tex, display) {
  const MathJax = await getMathJax();
  const node = MathJax.tex2svg(tex, { display });
  const adaptor = MathJax.startup.adaptor;
  const html = adaptor.outerHTML(node);
  const svgMatch = html.match(/<svg[\s\S]*<\/svg>/);
  if (!svgMatch) return null;
  const kind = window.activeColorTheme.kind;
  const dark = kind === ColorThemeKind.Dark || kind === ColorThemeKind.HighContrast;
  return svgMatch[0]
    .replace(/(width|height)="([\d.]+)ex"/g, (_, attr, ex) =>
      `${attr}="${(parseFloat(ex) * EX_TO_PX).toFixed(1)}px"`)
    .replace(/currentColor/g, dark ? "#cccccc" : "#333333");
}

function mathHoverProvider() {
  return {
    async provideHover(document, position) {
      const text = document.getText();
      const math = mathAt(text, document.offsetAt(position));
      if (!math || !math.tex) return undefined;
      try {
        const svg = await texToSvg(math.tex, math.display);
        if (!svg) return undefined;
        const uri = `data:image/svg+xml;base64,${Buffer.from(svg).toString("base64")}`;
        const md = new MarkdownString(`![equation](${uri})`);
        return new Hover(md, new Range(
          document.positionAt(math.start),
          document.positionAt(math.end)
        ));
      } catch (_e) {
        return undefined; // malformed TeX mid-edit: just no preview
      }
    },
  };
}

// The server to start, {command, args, label}, the first of:
//  1. `medl.server.path`, a medl command: `<path> lsp`;
//  2. babashka on the server source, when `medl.server.bb` or
//     `medl.server.classpath` is set or the extension runs from the repository
//     (`../../src` exists), so development runs the live source;
//  3. the native command a platform's package bundles, `bin/medl lsp`;
//  4. `medl lsp`, `medl` on PATH.
// The client adds `--stdio` to the arguments, which `medl lsp` accepts.
function serverCommand(context, cfg) {
  const win = process.platform === "win32";
  const configured = cfg.get("server.path");
  if (configured) return { command: configured, args: ["lsp"], label: configured };
  const repoSrc = path.join(context.extensionPath, "..", "..", "src");
  const src = cfg.get("server.classpath") || (fs.existsSync(repoSrc) ? repoSrc : "");
  if (src || cfg.get("server.bb")) {
    // `bb.exe` is what the babashka installer puts on PATH on Windows
    const bb = cfg.get("server.bb") || (win ? "bb.exe" : "bb");
    return { command: bb, args: ["--classpath", src || repoSrc, "-m", "medl.lsp"], label: `${bb} on ${src || repoSrc}` };
  }
  const bundled = path.join(context.extensionPath, "bin", win ? "medl.exe" : "medl");
  if (fs.existsSync(bundled)) return { command: bundled, args: ["lsp"], label: "the bundled medl" };
  const onPath = win ? "medl.exe" : "medl";
  return { command: onPath, args: ["lsp"], label: `${onPath} on PATH` };
}

// The commit this extension runs: the one packaging wrote to build.json, or,
// running from the repository, its HEAD, "+dirty" when the extension or the
// server source has uncommitted changes. The manifest's version says less: only
// a release's packages take theirs from its tag.
function buildInfo(context, src) {
  try {
    const built = JSON.parse(fs.readFileSync(path.join(context.extensionPath, "build.json"), "utf8"));
    return { commit: built.commit, from: "packaged" };
  } catch (_e) { /* not packaged */ }
  try {
    const git = (...args) => execFileSync("git", ["-C", context.extensionPath, ...args], { encoding: "utf8" }).trim();
    const commit = git("rev-parse", "--short", "HEAD");
    const dirty = git("status", "--porcelain", "--", context.extensionPath, src) !== "";
    return { commit: commit + (dirty ? "+dirty" : ""), from: "the repository" };
  } catch (_e) {
    return { commit: "unknown", from: "an unknown build" };
  }
}

function showVersion(context, server) {
  const info = buildInfo(context, path.join(context.extensionPath, "..", "..", "src"));
  const item = window.createStatusBarItem(StatusBarAlignment.Right, 0);
  item.text = `medl ${info.commit}`;
  item.tooltip = `medl extension at ${info.commit}, from ${info.from}; server ${server.label}`;
  item.command = "medl.showVersion";
  item.show();
  context.subscriptions.push(item, commands.registerCommand("medl.showVersion", () =>
    window.showInformationMessage(item.tooltip)));
}

function activate(context) {
  const cfg = workspace.getConfiguration("medl");
  const server = serverCommand(context, cfg);
  const { command, args } = server;

  const serverOptions = {
    run: { command, args, transport: TransportKind.stdio },
    debug: { command, args, transport: TransportKind.stdio },
  };

  const clientOptions = {
    // All open .medl files are indexed by the server, and the workspace root is
    // scanned at initialize, so cross-document references ([[:other-doc/id]])
    // resolve and navigate even before the target buffer is opened.
    documentSelector: [{ scheme: "file", language: "medl" }],
    // files created, changed or deleted outside an open buffer reach the server
    // as workspace/didChangeWatchedFiles, so the scanned index never goes stale
    synchronize: { fileEvents: workspace.createFileSystemWatcher("**/*.{medl,md}") },
    // read once at server start; reload the window after changing it
    initializationOptions: {
      refStyle: cfg.get("completion.refStyle") || "shortest",
      hoverBlock: cfg.get("hover.block") === true,
    },
  };

  client = new LanguageClient(
    "medl",
    "medl language server",
    serverOptions,
    clientOptions
  );
  client.start();
  showVersion(context, server);

  // equation preview on hover — client-side, alongside the server's own hovers
  context.subscriptions.push(
    languages.registerHoverProvider(
      [{ scheme: "file", language: "medl" }],
      mathHoverProvider()
    )
  );
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
