/* ── highlighters ──────────────────────────────────────────
   Two modes. `edn` colours a pure EDN/Clojure line (keywords,
   strings, comments, numbers, symbols). `medl` is markdown-aware:
   headings, **bold**, `code`, [[:refs]], [links](url), plus EDN
   keywords/strings for the parts that drop to EDN.               */
function esc(s) {
  return s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
}

function hiEdn(line) {
  let out = "", i = 0, n = line.length;
  const isSym = (c) => /[A-Za-z0-9.*+!?\/_-]/.test(c);
  while (i < n) {
    const c = line[i];
    if (c === ";") { out += `<span class="c">${esc(line.slice(i))}</span>`; break; }
    if (c === '"') {
      let j = i + 1;
      while (j < n && !(line[j] === '"' && line[j - 1] !== "\\")) j++;
      out += `<span class="s">${esc(line.slice(i, Math.min(j + 1, n)))}</span>`;
      i = j + 1; continue;
    }
    if (c === ":" && i + 1 < n && /[A-Za-z]/.test(line[i + 1])) {
      let j = i + 1; while (j < n && isSym(line[j])) j++;
      out += `<span class="k">${esc(line.slice(i, j))}</span>`; i = j; continue;
    }
    if (/[0-9]/.test(c) && !isSym(line[i - 1] || "")) {
      let j = i; while (j < n && /[0-9.]/.test(line[j])) j++;
      out += `<span class="n">${esc(line.slice(i, j))}</span>`; i = j; continue;
    }
    if (/[A-Za-z]/.test(c)) {
      let j = i; while (j < n && isSym(line[j])) j++;
      out += `<span class="t">${esc(line.slice(i, j))}</span>`; i = j; continue;
    }
    out += esc(c); i++;
  }
  return out;
}

function hiMedl(line) {
  if (/^\s*#{1,6}\s/.test(line)) return `<span class="md-h">${esc(line)}</span>`;
  let out = "", i = 0, n = line.length;
  const rules = [
    [/^;;.*/,               "c"],       // medl line comment
    [/^`[^`]+`/,            "md-code"],
    [/^\*\*[^*]+\*\*/,      "md-b"],
    [/^\[\[[^\]]+\]\]/,     "md-ref"],
    [/^\[[^\]]+\]\([^)]+\)/, "md-link"],
    [/^"[^"]*"/,            "s"],
    [/^:[A-Za-z][\w./*+!?-]*/, "k"],
  ];
  outer: while (i < n) {
    const rest = line.slice(i);
    for (const [re, cls] of rules) {
      const m = re.exec(rest);
      if (m) {
        if (cls === "c") { out += `<span class="c">${esc(m[0])}</span>`; break outer; }
        out += `<span class="${cls}">${esc(m[0])}</span>`; i += m[0].length; continue outer;
      }
    }
    out += esc(line[i]); i++;
  }
  return out;
}

const hi = (line, lang) => (lang === "medl" ? hiMedl(line) : hiEdn(line));

/* ── hero: type a markdown-first medl snippet ─────────────── */
const heroSrc = [
  "# Session tokens",
  "{:id :token-ttl}",
  "",
  "A session token expires after **30 minutes**,",
  "and is referenced from [[:token-ttl]] anywhere.",
  "",
  ";; drop to EDN when Markdown runs out:",
  '[:req {:id :lockout} "Lock after 5 failed tries."]',
].join("\n");

function renderTyped(el, text, cursor) {
  el.innerHTML = text.split("\n").map((l) => hiMedl(l)).join("\n") +
    (cursor ? '<span class="cursor">▌</span>' : "");
}

(function typeHero() {
  const el = document.getElementById("heroCode");
  if (!el) return;
  if (matchMedia("(prefers-reduced-motion: reduce)").matches) { renderTyped(el, heroSrc, false); return; }
  let i = 0;
  (function tick() {
    i++;
    renderTyped(el, heroSrc.slice(0, i), true);
    if (i < heroSrc.length) setTimeout(tick, heroSrc[i] === "\n" ? 85 : 20);
  })();
})();

/* ── the story: vertical steps, built from data ───────────── */
const steps = [
  {
    file: "spec.medl", lang: "medl", kick: "plain markdown",
    title: "It's the Markdown you already know",
    note: "A medl document starts as ordinary CommonMark — headings, prose, lists, bold. This is already a valid medl file. There's nothing new to learn to write the first draft.",
    lines: [
      "# Auth Service",
      "",
      "## Session tokens",
      "",
      "A session token expires after **30 minutes**.",
      "",
      "- Tokens are signed, not encrypted.",
      "- Refresh is out of scope for v1.",
    ],
  },
  {
    file: "spec.medl", lang: "medl", kick: "referentiability",
    title: "Name a block the moment you must point at it",
    note: "A spec has to reference its own requirements. Give any block an :id with an EDN map right under it — still Markdown — and link it with [[:id]]. Reference concepts instead of re-inventing them: [[:lockuot]] doesn't resolve, so it's a lint error, not a confident-sounding invention. That's how an agent stops hallucinating new terms.",
    lines: [
      "## Session tokens",
      "{:id :token-ttl}",  // added
      "",
      "A session token expires after **30 minutes**.",
      "",
      "## Rate limiting",  // added
      "",                  // added
      "Failures share the same window as [[:token-ttl]].",  // added
    ],
    added: new Set([1, 5, 6, 7]),
  },
  {
    file: "spec.medl", lang: "medl", kick: "the escape hatch",
    title: "Drop to EDN exactly where Markdown runs out",
    note: "When Markdown has no syntax for what you mean — a structured requirement, a typed attribute — write the block as literal EDN, inline in the prose. It's read as-is. Same file, same flow, no new format and no context switch.",
    lines: [
      "Failures share the same window as [[:token-ttl]].",
      "",
      "[:req {:id :lockout :severity :high}",  // added
      '  "Lock the account after 5 failed attempts."]',  // added
    ],
    added: new Set([2, 3]),
  },
  {
    file: "verify.clj — repl", lang: "edn", kick: "it's EDN",
    title: "Verify it with plain Clojure",
    note: "Because a medl document is data, checks are ordinary Clojure. Count requirements, assert invariants, and fail CI the instant a reference dangles — with medl.analyze, no bespoke tooling.",
    lines: [
      ";; the document is EDN — checks are ordinary Clojure",
      "(count (blocks-of :req doc))       ;=> 2",       // added
      "(medl.analyze/diagnostics idx ws)  ;=> []",      // added
      "(every? resolved? (refs-of doc))   ;=> true",    // added
    ],
    added: new Set([1, 2, 3]),
  },
  {
    file: "spec.medl", lang: "medl", kick: "compute in-place",
    title: "Compute inside the document",
    note: "An !(…) cell runs in a sandbox and splices a [:result …] sibling back in, notebook-style. The prose and the number it quotes can never drift apart.",
    lines: [
      "A token expires after **!(* 30 60)** seconds.",  // added
      "",
      ";; medl.eval runs the cell and splices the value:",
      "[:result {:eval :ttl} 1800]",  // added
    ],
    added: new Set([0, 3]),
  },
  {
    file: "auth_test.clj", lang: "edn", kick: "embed in code",
    title: "Link tests back to the requirements",
    note: "Carry a requirement's :id straight into a test's metadata. Now :token-ttl knows which test proves it, and each test declares the requirement it serves — traceability that lives in the source.",
    lines: [
      "(deftest ^{:medl/covers :token-ttl} token-expires",  // added
      "  (is (= 1800 (ttl-seconds (issue-token)))))",       // added
      "",
      "(deftest ^{:medl/covers :lockout} locks-after-five",  // added
      "  (is (locked? (fail-login 5))))",                    // added
    ],
    added: new Set([0, 1, 3, 4]),
  },
];

function stepCode(s) {
  let addN = 0;
  return s.lines.map((line, k) => {
    const isAdd = s.added && s.added.has(k);
    const delay = isAdd ? ` style="animation-delay:${(addN++) * 90}ms"` : "";
    const cls = ["ln", isAdd ? "added" : ""].filter(Boolean).join(" ");
    return `<span class="${cls}"${delay}>${hi(line, s.lang) || "&nbsp;"}</span>`;
  }).join("");
}

(function buildSteps() {
  const host = document.getElementById("steps");
  if (!host) return;
  host.innerHTML = steps.map((s, k) => `
    <article class="step reveal">
      <div class="step-num">${String(k + 1).padStart(2, "0")}</div>
      <div class="win anim">
        <div class="win-bar"><span></span><span></span><span></span><i>${esc(s.file)}</i></div>
        <pre class="win-body"><code>${stepCode(s)}</code></pre>
      </div>
      <div class="step-copy">
        <span class="kick">${esc(s.kick)}</span>
        <h3>${esc(s.title)}</h3>
        <p>${esc(s.note)}</p>
      </div>
    </article>`).join("");
})();

/* ── scroll reveal + trigger added-line animation ─────────── */
const revealTargets = document.querySelectorAll(
  ".story-head, .step, .card, .render-copy, .render-shot, .shape-copy, .shape .win, .closer h2, .closer p"
);
revealTargets.forEach((el) => el.classList.add("reveal"));

const rio = new IntersectionObserver((entries) => {
  entries.forEach((e) => {
    if (e.isIntersecting) {
      e.target.classList.add("in");
      e.target.querySelectorAll?.(".win.anim").forEach((w) => w.classList.add("in"));
      rio.unobserve(e.target);
    }
  });
}, { threshold: 0.2 });
revealTargets.forEach((el) => rio.observe(el));
