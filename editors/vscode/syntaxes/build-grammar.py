"""Build medl.tmLanguage.json, the TextMate grammar VS Code highlights medl
with: a highlighter (spec/highlight.medl) whose scopes classes.json maps to
the classes of @highlight/classes. Edit the rules here, then run
`python3 build-grammar.py` from this directory; the conformance corpus checks
the result (test/corpus/highlight-*, bb test)."""
import json, os, sys

OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "medl.tmLanguage.json")

TOK = r'[^\s,;()\[\]{}"]'          # a character of an EDN token
END = r'(?=[\s,;()\[\]{}"]|$)'      # the end of a token
ATT_START = r'(?=[ \t]*(?:#[A-Za-z]|\.[A-Za-z]|:[A-Za-z]' + TOK + r'*:(?=[\s,]|$)))'
ATT_INNER = r'((?:[^{}"\n]|"(?:[^"\\]|\\.)*"|\{[^{}\n]*\})*)'
GLUED = r'(?:(\{)' + ATT_START + ATT_INNER + r'(\}))?'
REF = r'@[A-Za-z][A-Za-z0-9/_-]*(?:\.[A-Za-z0-9/_-]+)*'
def display(stop=None):
    """A reference's display selector; in an emphasis span its word stops
    before `stop`, the span's closer, as @parser finds the closer before it
    reads what the span holds."""
    word, last = r'[^\s\]}{\[("|]', r'[^\s\]}{\[("|.,;:!?)\']'
    if stop:
        word, last = r'(?:(?!' + stop + r')' + word + r')', r'(?:(?!' + stop + r')' + last + r')'
    return r'(?:\|"(?:[^"\\]|\\.)*"|\|' + word + r'*' + last + r')?'

DISPLAY = display()
TRAILING_ATTS = r'(?:[ \t]*\{' + ATT_START + r'(?:[^{}"\n]|"(?:[^"\\]|\\.)*"|\{[^{}\n]*\})*\})*'

MARK = "punctuation.definition.marker.medl"
# A list item's and a quote's marker, and a quote's text, look as in Markdown:
# themes key them on the Markdown grammar's scopes, so the marker sits within
# that scope, MARK inside giving its class; markup.quote adds no class.
LIST_MARK = "punctuation.definition.list.begin.markdown " + MARK
QUOTE_MARK = "punctuation.definition.quote.begin.markdown " + MARK
QUOTE = "markup.quote.medl"
# A head is bold in the text's colour, as markup.bold is; classes.json names
# markup.bold.heading for :heading. Outside markup.heading, no theme rule such as
# `markup.heading entity.name` recolours what the head holds.
HEADING = "markup.bold.heading.medl"
# What writes or adds to a block's structure: the `#` of a heading, the `[` and
# `]` of a bracketed block, the braces of an attachment. Themes show markup.bold
# in bold, in the text's colour; classes.json names markup.bold.medl alone, so
# this scope adds no class: the character keeps its part's class.
STRUCT = "markup.bold.structure.medl"
# Code and math look alike: themes colour markup.inline.raw alone, so every code
# and math part sits within it, its own scope inside giving its class.
RAW = "markup.inline.raw.medl"
CODE_BLOCK = RAW + " markup.raw.block.medl"
MATH_BLOCK = RAW + " markup.math.block.medl"
MATH_INLINE = RAW + " markup.math.inline.medl"

def glued_caps(base):
    """Captures for a glued attachment whose three groups start at `base`."""
    return {str(base + 1): {"name": STRUCT}, str(base + 2): {"patterns": [{"include": "#medn"}]},
            str(base + 3): {"name": STRUCT}}

repo = {}

# --- medn ---------------------------------------------------------------------
repo["string"] = {"name": "string.quoted.double.medl", "begin": '"', "end": '"',
                  "patterns": [{"match": r"\\."}]}
repo["comment"] = {"name": "comment.line.double-semicolon.medl",
                   "match": r"(?:^|(?<=[ \t,]));;.*$"}
repo["clj-list"] = {"begin": r"\(", "end": r"\)",
                    "patterns": [{"include": "#clj-list"}, {"match": r'"(?:[^"\\]|\\.)*"'}, {"match": r"\\."}]}

def data(name, begin, end):
    return {"name": name, "begin": begin, "end": end, "patterns": [{"include": "#medn-data"}]}

repo["medn-data"] = {"patterns": [
    {"include": "#comment"}, {"include": "#string"},
    data("meta.data.vector.medl", r"\[", r"\]"),
    data("meta.data.map.medl", r"#?\{", r"\}"),
    data("meta.data.list.medl", r"\(", r"\)"),
    {"name": "constant.other.medl", "match": TOK + "+"}]}

def block(tag, name, glued, extra=None, lookahead=""):
    begin = r"(\[)([ \t]*)(:" + tag + r")" + END + lookahead
    end = r"(\])" + (GLUED if glued else "")
    r = {"begin": begin, "beginCaptures": {"1": {"name": STRUCT}, "3": {"name": "entity.name.tag.medl"}},
         "end": end, "endCaptures": {"1": {"name": STRUCT}}, "patterns": (extra or []) + [{"include": "#medn"}]}
    if name: r["name"] = name
    if glued: r["endCaptures"].update(glued_caps(1))
    return r

def blocks(glued):
    raw_math = r"(?=[ \t\n]+\[[ \t]*:lang[ \t]+:math[ \t]*\])"
    return [
        block("code(?:-block)?", MATH_BLOCK, glued, lookahead=raw_math),
        block("code(?:-block)?", CODE_BLOCK, glued),
        block("b", "markup.bold.medl", glued),
        block("i", "markup.italic.medl", glued),
        block("s", "markup.strikethrough.medl", glued),
        block("link", "meta.link.inline.medl", glued),
        block("eval", "meta.embedded.eval.medl", glued, extra=[{"include": "#clj-list"}]),
        block("comment", "comment.block.medl", glued),
        block("h", HEADING, glued),
        block("refs?", "entity.name.reference.medl", glued),
        block("id", None, glued, extra=[{"name": "entity.other.attribute-name.id.medl", "match": ":[A-Za-z]" + TOK + "*"}]),
        block("[A-Za-z]" + TOK + "*", "meta.block.medl", glued),
    ]

repo["blocks-medn"] = {"patterns": blocks(False)}
repo["blocks-prose"] = {"patterns": blocks(True)}

def group(glued):
    r = {"name": "entity.name.reference.group.medl", "begin": r"\[(?=[ \t]*@)", "end": r"\]" + (GLUED if glued else ""),
         "patterns": [{"include": "#string"}]}
    if glued: r["endCaptures"] = glued_caps(0)
    return r

def code_span(glued, lead=""):
    r = {"name": RAW, "begin": lead + r"(`+)", "end": r"(?<!`)\1(?!`)" + (GLUED if glued else "")}
    if glued: r["endCaptures"] = glued_caps(0)
    return r

def math(glued, lead=""):
    r = {"name": MATH_INLINE, "begin": lead + r"\$", "end": r"(?<!\\)\$" + (GLUED if glued else "")}
    if glued: r["endCaptures"] = glued_caps(0)
    return r

def ref(glued, lead=r"(?<![A-Za-z0-9/._-])", name=REF, disp=DISPLAY):
    r = {"name": "entity.name.reference.medl", "match": lead + name + disp + (GLUED if glued else "")}
    if glued: r["captures"] = glued_caps(0)
    return r

TOKSTART = r"(?<=[\s,\[\]{}()]|^)"
repo["medn"] = {"patterns": [
    {"include": "#comment"}, {"include": "#string"},
    {"include": "#blocks-medn"}, group(False),
    data("meta.data.vector.medl", r"\[", r"\]"),
    data("meta.data.map.medl", r"#?\{", r"\}"),
    data("meta.data.list.medl", r"\(", r"\)"),
    {"name": "entity.other.attribute-name.id.medl",
     "match": TOKSTART + r"#(?!(?:inst|uuid)" + END + r")[A-Za-z][^\s,;()\[\]{}\"/]*" + END},
    {"name": "entity.other.attribute-name.flag.medl", "match": TOKSTART + r"\.[A-Za-z]" + TOK + "*"},
    {"name": "entity.other.attribute-name.key.medl", "match": TOKSTART + r":[A-Za-z]" + TOK + r"*:(?=[\s,]|$)"},
    ref(False, lead=TOKSTART),
    code_span(False, lead=TOKSTART), math(False, lead=TOKSTART),
    {"name": "constant.other.medl", "match": TOK + "+"}]}

# --- prose --------------------------------------------------------------------
def emphasis(name, begin, end, us=None, stop=None):
    """`us`: in an underscore span, the `_` a reference's name may hold, and
    `stop`: the span's closer, before which a reference's display ends; so that
    a reference never runs over the span's closing delimiter, as @parser finds
    the closer before it reads what the span holds."""
    nm = REF
    if us:
        nm = r"@[A-Za-z](?:[A-Za-z0-9/-]|" + us + r")*(?:\.(?:[A-Za-z0-9/-]|" + us + r")+)*"
    disp = display(stop)
    refs = [ref(True, lead=r"\G", name=nm, disp=disp), ref(True, name=nm, disp=disp)]
    return {"name": name, "begin": begin, "end": end + GLUED, "endCaptures": glued_caps(0),
            "patterns": refs + [{"include": "#inline"}]}

BRACES = {"beginCaptures": {"0": {"name": STRUCT}}, "endCaptures": {"0": {"name": STRUCT}}}
repo["attachment"] = {"name": "meta.attachment.medl", "begin": r"\{" + ATT_START, "end": r"\}",
                      **BRACES, "patterns": [{"include": "#medn"}]}
repo["attachment-trailing"] = {"name": "meta.attachment.trailing.medl", "begin": r"\{" + ATT_START, "end": r"\}",
                               **BRACES, "patterns": [{"include": "#medn"}]}

repo["inline"] = {"patterns": [
    {"name": "constant.character.escape.medl", "match": r"\\[!-/:-@\[-`{-~]"},
    {"include": "#comment"},
    code_span(True), math(True),
    {"name": "meta.embedded.eval.medl", "begin": r"!\(", "end": r"\)" + GLUED, "endCaptures": glued_caps(0),
     "patterns": [{"include": "#clj-list"}, {"match": r'"(?:[^"\\]|\\.)*"'}, {"match": r"\\."}]},
    {"include": "#blocks-prose"}, group(True),
    {"name": "meta.link.inline.medl", "begin": r"\[(?=(?:[^\[\]\\\n]|\\.|\[[^\]\n]*\])*\]\()",
     "end": r"\]\([^)]*\)" + GLUED, "endCaptures": glued_caps(0), "patterns": [{"include": "#inline"}]},
    {"include": "#attachment"},
    ref(True),
    emphasis("markup.bold.medl", r"\*\*(?=\S)", r"(?<=\S)\*\*", stop=r"\*\*"),
    emphasis("markup.bold.medl", r"(?<!\w)__(?=\S)", r"(?<=\S)__(?!\w)", us=r"_(?!_(?!\w))(?=\w)", stop=r"__(?!\w)"),
    emphasis("markup.strikethrough.medl", r"~~(?=\S)", r"(?<=\S)~~", stop=r"~~"),
    emphasis("markup.italic.medl", r"\*(?![\s*])", r"(?<=\S)(?<!\*)\*(?!\*)", stop=r"\*(?!\*)"),
    emphasis("markup.italic.medl", r"(?<!\w)_(?![\s_])", r"(?<=\S)(?<!_)_(?!\w)", us=r"_(?=\w)", stop=r"_(?!\w)"),
]}

HEAD_END = r"(?=" + TRAILING_ATTS + r"[ \t]*(?:;;.*)?$)"

def head(begin):
    return {"name": HEADING, "begin": begin, "end": HEAD_END, "patterns": [{"include": "#inline"}]}

# an attached line: an attachment alone on its line, or a whole comment
# (@parser/attached-line)
ATT_LINE = r"[ \t]*(?:\{" + ATT_START + r'(?:[^{}"\n]|"(?:[^"\\]|\\.)*"|\{[^{}\n]*\})*\}[ \t]*$|;;)'
LEAD = r"^[ \t]*"

def holding(rule, blanks):
    """`rule`, a line rule anchored at the start of a line, wrapped so that the
    block it opens keeps the lines that write its children, which lie in its
    @parser/source-range: an attached line right after it at its indentation,
    and the more indented lines below it, with the blank lines between them
    when `blanks`. The wrapper takes the block's scope; \\1 is its indentation.
    A grammar that reads one line at a time cannot tell an attached line after
    a blank line, which adds to the parent, from one right after the block:
    with `blanks` it takes both as the block's, without it neither."""
    rule = dict(rule)
    name = rule.pop("name", None)
    assert rule["begin"].startswith(LEAD)
    rest = rule["begin"][len(LEAD):]
    rule["begin"] = r"\G[ \t]*" + rest
    end = r"(?!\G)^(?!\1" + ATT_LINE + r")(?!\1[ \t]+\S)" + (r"(?![ \t]*$)" if blanks else "")
    r = {"begin": r"^(?=([ \t]*)" + rest + ")", "end": end,
         "patterns": [rule, {"include": "#attachment"}, {"include": "$self"}]}
    if name: r["name"] = name
    return r

def line_rules(a):
    """The rules a line's marker decides, anchored at `a`: the start of a line,
    or the text of a quote line (\\G). At the start of a line, a fence and a
    line that starts with a bracketed block keep the lines below them that write
    their children (`holding`)."""
    rules = [
        {"name": CODE_BLOCK,
         "begin": a + r"[ \t]*```[^\s{`]*[ \t]*(\{.*\})?[ \t]*$", "end": r"^[ \t]*```[ \t]*$",
         "beginCaptures": {"1": {"patterns": [{"include": "#attachment"}]}}},
        {"name": MATH_BLOCK, "begin": a + r"[ \t]*\$\$[ \t]*$", "end": r"^[ \t]*\$\$[ \t]*$"},
        {"begin": a + r"[ \t]*(#+)(?=[ \t]|$)", "beginCaptures": {"1": {"name": STRUCT + " " + MARK}}, "end": "$",
         "patterns": [head(r"\G[ \t]+(?=\S)"), {"include": "#comment"}, {"include": "#attachment-trailing"}]},
        {"name": QUOTE, "begin": a + r"[ \t]*(>)(?= )", "beginCaptures": {"1": {"name": QUOTE_MARK}}, "end": "$",
         "patterns": [{"include": "#quote-lines"}, {"include": "#inline"}]},
        {"name": MARK, "match": a + r"[ \t]*\|(?:[ \t]*:?-+:?[ \t]*\|)+[ \t]*$"},
        # a table row, whose last bar is not part of an escape (@parser/table-row)
        {"begin": a + r"[ \t]*(?=\|(?:[^\\\n]|\\.)*\|[ \t]*$)", "end": "$",
         "patterns": [{"name": "constant.character.escape.medl", "match": r"\\[!-/:-@\[-`{-~]"},
                      code_span(True), {"name": MARK, "match": r"\|"}, {"include": "#inline"}]},
        {"match": a + r"[ \t]*([-*]|[0-9]+\.)(?=[ \t])(?:[ \t]+(\[[ xX]\])(?=[ \t]|$))?",
         "captures": {"1": {"name": LIST_MARK}, "2": {"name": MARK}}},
    ]
    openers = [opener(a, tag, name) for tag, name in OPENERS]
    if a == "^":
        rules = [holding(rules[0], False), holding(rules[1], False)] + rules[2:]
        openers = [holding(o, True) for o in openers]
    return rules + openers

MATH_LANG = r"(?=[ \t\n]+\[[ \t]*:lang[ \t]+:math[ \t]*\])"
OPENERS = [("code(?:-block)?" + END + MATH_LANG, MATH_BLOCK),
           ("code(?:-block)?" + END, CODE_BLOCK), ("b" + END, "markup.bold.medl"),
           ("i" + END, "markup.italic.medl"), ("s" + END, "markup.strikethrough.medl"),
           ("link" + END, "meta.link.inline.medl"), ("eval" + END, "meta.embedded.eval.medl"),
           ("comment" + END, "comment.block.medl"), ("h" + END, HEADING),
           ("refs?" + END, "entity.name.reference.medl"), ("[A-Za-z]", None)]

def opener(a, tag, name):
    """A line that starts with a bracketed block: the block, then its head and
    the attachments after it, all within that block (@parser/opener), so they
    take its class where its tag has one."""
    r = {"begin": a + r"[ \t]*(?=\[[ \t]*:" + tag + ")", "end": "$",
         "patterns": [{"include": "#blocks-prose"}, head(r"(?<=\])[ \t]+(?=\S)"),
                      {"include": "#comment"}, {"include": "#attachment-trailing"}]}
    if name: r["name"] = name
    return r

repo["quote-lines"] = {"patterns": [r for r in line_rules(r"\G")]}

grammar = {
    "$schema": "https://raw.githubusercontent.com/martinring/tmlanguage/master/tmlanguage.json",
    "name": "medl",
    "scopeName": "source.medl",
    "comment": "The medl highlighter for VS Code (spec/highlight.medl), built by build-grammar.py: edit the rules there. classes.json maps its scopes to the classes of @highlight/classes.",
    "patterns": line_rules("^") + [{"include": "#inline"}],
    "repository": repo,
}
with open(OUT, "w") as f:
    json.dump(grammar, f, indent=2)
    f.write("\n")
