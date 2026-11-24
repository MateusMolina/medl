// medl VS Code client: spawns the medl language server by running `bb`
// (babashka) directly over stdio — no shell wrapper, so it works the same on
// Windows, macOS, and Linux. Requires `bb` on PATH (see README); the server
// source is resolved from the bundled `src/` (in the VSIX) or, when running
// from the repo during development, from `../../src`.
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
      if (fence.kind === "$$" && trimmed === "$$") {
        parts.push({ tex: fence.body.join("\n").trim(), display: true, start: fence.start, end: offset + line.length });
        fence = null;
      } else if (fence.kind === "```" && trimmed.startsWith("```")) {
        fence = null;
      } else {
        fence.body.push(line);
      }
    } else if (trimmed === "$$") {
      fence = { kind: "$$", start: offset, body: [] };
    } else if (trimmed.startsWith("```")) {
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

// The commit this extension runs: the one packaging wrote to build.json, or,
// running from the repository, its HEAD, "+dirty" when the extension or the
// server source has uncommitted changes. The manifest's version stays a fixed
// semver, which VS Code requires.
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

function showVersion(context, src) {
  const info = buildInfo(context, src);
  const item = window.createStatusBarItem(StatusBarAlignment.Right, 0);
  item.text = `medl ${info.commit}`;
  item.tooltip = `medl extension at ${info.commit}, from ${info.from}; server source ${src}`;
  item.command = "medl.showVersion";
  item.show();
  context.subscriptions.push(item, commands.registerCommand("medl.showVersion", () =>
    window.showInformationMessage(item.tooltip)));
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
    // files created, changed or deleted outside an open buffer reach the server
    // as workspace/didChangeWatchedFiles, so the scanned index never goes stale
    synchronize: { fileEvents: workspace.createFileSystemWatcher("**/*.{medl,md}") },
    // read once at server start; reload the window after changing it
    initializationOptions: { refStyle: cfg.get("completion.refStyle") || "shortest" },
  };

  client = new LanguageClient(
    "medl",
    "medl language server",
    serverOptions,
    clientOptions
  );
  client.start();
  showVersion(context, serverSrc(context, cfg));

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
