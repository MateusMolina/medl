"""Build medl.tmLanguage.json, the TextMate grammar VS Code highlights medl
with: a highlighter (spec/highlight.medl) whose scopes classes.json maps to
the classes of @highlight/classes. Edit the rules here, then run
`python3 build-grammar.py` from this directory; the conformance corpus checks
the result (test/corpus/highlight-*, bb test)."""
import json, os, sys

OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "medl.tmLanguage.json")

TOK = r'[^\s,;()\[\]{}"]'          # a character of an EDN token
END = r'(?=[\s,;()\[\]{}"]|$)'      # the end of a token
# an attachment's `[`: its first item a `#name`, a block or an `@` (@parser/attachment)
ATT_START = r'(?=[ \t]*(?:#[A-Za-z]|\[[ \t]*:[A-Za-z]|@))'
STR = r'"(?:[^"\\]|\\.)*"'
# what an attachment holds on its line, brackets balanced two deep
_IN0 = r'(?:[^\[\]"\n]|' + STR + r')*'
_IN1 = r'(?:[^\[\]"\n]|' + STR + r'|\[' + _IN0 + r'\])*'
ATT_BODY = r'(?:[^\[\]"\n]|' + STR + r'|\[' + _IN1 + r'\])*'
ATT_INNER = r'(' + ATT_BODY + r')'
GLUED = r'(?:(\[)' + ATT_START + ATT_INNER + r'(\]))?'
# a bare reference's name: it ends in no @parser/ref-punctuation (@parser/ref-at)
REF = r'@[A-Za-z](?:[A-Za-z0-9/_.:*-]*[A-Za-z0-9/-])?'
# a URL after an `@`: to whitespace, `|` or `[`, ending in no
# @parser/ref-punctuation but a `)` that closes a `(` in it (@parser/ref-url)
SCHEME = r'(?:[A-Za-z][A-Za-z0-9+.-]*://|mailto:)'
URL = r'@' + SCHEME + r'(?:[^\s|\[()]|\([^\s|\[()]*\))*(?:[^\s|\[().,;:!?\]}"\'_*~]|\([^\s|\[()]*\))'
def display(stop=None):
    """A reference's display selector; in an emphasis span its word stops
    before `stop`, the span's closer, as @parser finds the closer before it
    reads what the span holds."""
    word, last = r'[^\s\]}{\[("|]', r'[^\s\]}{\[("|.,;:!?)\']'
    if stop:
        word, last = r'(?:(?!' + stop + r')' + word + r')', r'(?:(?!' + stop + r')' + last + r')'
    return r'(?:\|"(?:[^"\\]|\\.)*"|\|' + word + r'*' + last + r')?'

DISPLAY = display()
TRAILING_ATTS = r'(?:[ \t]*\[' + ATT_START + ATT_BODY + r'\])*'

MARK = "punctuation.definition.marker.medl"
# A list item's and a quote's marker, and a quote's text, look as in Markdown:
# themes key them on the Markdown grammar's scopes, so the marker sits within
# that scope, MARK inside giving its class; markup.quote adds no class.
LIST_MARK = "punctuation.definition.list.begin.markdown " + MARK
QUOTE_MARK = "punctuation.definition.quote.begin.markdown " + MARK
QUOTE = "markup.quote.medl"
# A head is plain text, not bold (heads and brackets were too emphasized); classes.json names
# meta.heading for :heading. Outside markup.heading, no theme rule such as
# `markup.heading entity.name` recolours what the head holds.
HEADING = "meta.heading.medl"
# What writes or adds to a block's structure: the `#` of a heading, the `[` and
# `]` of a bracketed block, the brackets of an attachment. Themes show it in
# the text's colour, not bold; classes.json names no such scope, so
# this scope adds no class: the character keeps its part's class.
STRUCT = "punctuation.definition.structure.medl"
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

def data(name, begin, end):
    return {"name": name, "begin": begin, "end": end, "patterns": [{"include": "#medn-data"}]}

repo["medn-data"] = {"patterns": [
    {"include": "#comment"}, {"include": "#string"}, {"include": "#refs-medn"},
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
        block("comment", "comment.block.medl", glued),
        block("h", HEADING, glued),
        block("refs?", "entity.name.reference.medl", glued),
        block("id", None, glued, extra=[{"name": "entity.other.attribute-name.id.medl", "match": ":[A-Za-z]" + TOK + "*"}]),
        block("[A-Za-z]" + TOK + "*", "meta.block.medl", glued),
    ]

repo["blocks-medn"] = {"patterns": blocks(False)}
repo["blocks-prose"] = {"patterns": blocks(True)}

def ref_bracket(glued, disp=DISPLAY):
    """`@[…]` (@parser/ref-bracket): a link when it holds one URL on its line,
    else references; a display after its `]` is part of it."""
    end = r"\]" + disp + (GLUED if glued else "")
    inner = [{"match": r'\|"(?:[^"\\]|\\.)*"'}]
    rs = [{"name": "meta.link.inline.medl", "begin": r"@\[(?=[ \t]*" + SCHEME + r"[^\s\]]*[ \t]*\])", "end": end,
           "patterns": inner},
          {"name": "entity.name.reference.group.medl", "begin": r"@\[", "end": end, "patterns": inner}]
    if glued:
        for r in rs: r["endCaptures"] = glued_caps(0)
    # an `@[` that ends its line: what it opens shows only at its first item, on
    # a later line, so the `@[` takes no class (@highlight/highlight-class) and
    # the item decides: a URL and the `]` after it end it as a link, names and
    # their `]` as references
    g = GLUED if glued else ""
    late_end = (r"(?:(" + SCHEME + r"[^\s\]]*[ \t]*\]" + disp + r")" + g + r")"
                + r"|(?:(\]" + disp + r")" + g + r")")
    late_caps = {"1": {"name": "meta.link.inline.medl"}, ("5" if glued else "2"): {"name": "entity.name.reference.group.medl"}}
    if glued: late_caps.update({**glued_caps(1), **glued_caps(5)})
    late = {"begin": r"@\[(?=[ \t]*$)", "end": late_end, "endCaptures": late_caps,
            "patterns": [{"name": "entity.name.reference.group.medl", "match": r'(?:[^\s\]"]|"(?:[^"\\]|\\.)*")+'}]}
    return [late] + rs

def url(glued, disp=DISPLAY):
    r = {"name": "meta.link.inline.medl", "match": URL + disp + (GLUED if glued else "")}
    if glued: r["captures"] = glued_caps(0)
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
# what an `@` gives in medn (@parser/medn-content), in a block's items and in data alike
repo["refs-medn"] = {"patterns": ref_bracket(False) + [url(False), ref(False, lead=TOKSTART)]}
repo["medn"] = {"patterns": [
    {"include": "#comment"}, {"include": "#string"},
    {"include": "#blocks-medn"}, {"include": "#refs-medn"},
    data("meta.data.vector.medl", r"\[", r"\]"),
    data("meta.data.map.medl", r"#?\{", r"\}"),
    data("meta.data.list.medl", r"\(", r"\)"),
    {"name": "entity.other.attribute-name.id.medl",
     "match": TOKSTART + r"#(?!(?:inst|uuid)" + END + r")[A-Za-z][^\s,;()\[\]{}\"/]*" + END},
    code_span(False, lead=TOKSTART), math(False, lead=TOKSTART),
    {"name": "constant.other.medl", "match": TOK + "+"}]}

# --- prose --------------------------------------------------------------------
def emphasis(name, begin, end, stop=None):
    """`stop`: the span's closer, before which a reference's display ends; so
    that a reference never runs over the span's closing delimiter, as @parser
    finds the closer before it reads what the span holds. A name and a URL end
    in no `_`, `*` or `~` (@parser/ref-punctuation), so neither runs over it."""
    disp = display(stop)
    refs = ref_bracket(True, disp) + [url(True, disp), ref(True, lead=r"\G", disp=disp), ref(True, disp=disp)]
    return {"name": name, "begin": begin, "end": end + GLUED, "endCaptures": glued_caps(0),
            "patterns": refs + [{"include": "#inline"}]}

# A span's closer is the first character of a run that can close: the
# innermost span ends first, as runs pair from the inside out
# (@parser/closing-partner). A run can close when the character before it,
# not before the closer within it, is not whitespace; a run of `_` that goes on
# into a letter or digit is between two of them, and neither opens nor closes.
def after_text(d):
    return r"(?<=[^\s" + d + r"]|[^\s" + d + r"]" + d + r"|[^\s" + d + r"]" + d + d + r")"
US_FREE = r"(?!_*[\p{L}\p{N}])"
# a run of `_` between two letters or digits neither opens nor closes
# (@parser/delimiter-run): one opens when either side is something else
NOT_IN_WORD = r"(?:(?<![\p{L}\p{N}])|" + US_FREE + r")"
STAR_END = after_text(r"\*") + r"\*"
US_END = after_text("_") + r"_" + US_FREE

def first_closer(d):
    """Lookahead from after a run of three `d` to the first run of `d` that can
    close on the line: past code and math spans, escapes and the runs that
    follow whitespace, which open; what comes next is that closer."""
    return r"(?:[^" + d + r"\\`$\n]|\\.|`[^`\n]*`|\$[^$\n]*\$|(?<=\s)" + d + r"+)*?(?<=\S)"

BRACKETS = {"beginCaptures": {"0": {"name": STRUCT}}, "endCaptures": {"0": {"name": STRUCT}}}
repo["attachment"] = {"name": "meta.attachment.medl", "begin": r"\[" + ATT_START, "end": r"\]",
                      **BRACKETS, "patterns": [{"include": "#medn"}]}
repo["attachment-trailing"] = {"name": "meta.attachment.trailing.medl", "begin": r"\[" + ATT_START, "end": r"\]",
                               **BRACKETS, "patterns": [{"include": "#medn"}]}

repo["inline"] = {"patterns": [
    {"name": "constant.character.escape.medl", "match": r"\\[!-/:-@\[-`{-~]"},
    {"include": "#comment"},
    code_span(True), math(True),
    {"include": "#blocks-prose"},
    {"include": "#attachment"},
    *ref_bracket(True), url(True),
    ref(True),
    # a run of three whose first closer on the line is two wide opens emphasis
    # first, the strong inside it pairing first, and so does a run of two whose
    # first closer is one wide, the emphasis inside it pairing first
    # (@parser/closing-partner)
    emphasis("markup.italic.medl", r"\*(?=\*\*[^\s*]" + first_closer(r"\*") + r"\*\*)", STAR_END, stop=r"\*"),
    emphasis("markup.italic.medl", NOT_IN_WORD + r"_(?=__[^\s_]" + first_closer("_") + r"__)", US_END, stop=US_END),
    emphasis("markup.italic.medl", r"\*(?=\*[^\s*]" + first_closer(r"\*") + r"\*(?!\*))", STAR_END, stop=r"\*"),
    emphasis("markup.italic.medl", NOT_IN_WORD + r"_(?=_[^\s_]" + first_closer("_") + r"_(?!_))", US_END, stop=US_END),
    emphasis("markup.bold.medl", r"\*\*(?=\S)", after_text(r"\*") + r"\*\*", stop=r"\*\*"),
    emphasis("markup.bold.medl", NOT_IN_WORD + r"__(?=\S)", after_text("_") + r"__" + US_FREE, stop=r"__" + US_FREE),
    emphasis("markup.strikethrough.medl", r"~~(?=[^\s~])", after_text("~") + r"~~", stop=r"~~"),
    emphasis("markup.italic.medl", r"\*(?![\s*])", STAR_END, stop=r"\*"),
    emphasis("markup.italic.medl", NOT_IN_WORD + r"_(?![\s_])", US_END, stop=US_END),
]}

HEAD_END = r"(?=" + TRAILING_ATTS + r"[ \t]*(?:;;.*)?$)"

# A line that starts with one of these begins a text of its own, and so does a
# blank line's successor and a more indented line (@parser/nest-parent): no
# delimiter read in prose has its closing partner in another text, so every
# span ends where such a line starts (@highlight/highlight-restart).
FENCE_OPEN = r"```[^\s\[`]*[ \t]*(?:\[.*\])?[ \t]*$"
TABLE_ROW = r"\|(?:[^\\\n]|\\.)*\|[ \t]*$"
NEW_TEXT = (r"(?:#+(?=[ \t]|$)|>(?= |[ \t]*$)|[-*](?=[ \t])|[0-9]+\.(?=[ \t])|" + TABLE_ROW
            + r"|" + FENCE_OPEN + r"|\$\$[ \t]*$|\[[ \t]*:[A-Za-z])")
NEVER = r"(?!)"

def text(lead, exact=False):
    """A text read in prose that may go on over the lines joined to it
    (@parser/join): a paragraph's, or a quote's. It holds while the next line
    goes on with it, and ends, with every span still open in it, where a line
    begins a text of its own: a blank line, a line with a marker, a line that
    starts with a block, or a more indented line. \\1 is its indentation.
    A less indented line goes on with it when the two have one parent; where
    it leaves the block the text is in, that block's rule, a container, ends
    first (`holding`, `item`). Inside a block whose rule cannot be a container,
    `exact` ends the text at a less indented line too."""
    goes_on = r"\1(?![ \t])(?!$)" if exact else r"(?![ \t]*$)(?!\1[ \t]+\S)[ \t]*"
    return {"begin": lead + r"([ \t]*)(?=\S)",
            "while": r"(?:^|\G)(?=" + goes_on + r")(?![ \t]*" + NEW_TEXT + r")",
            "patterns": [{"include": "#inline"}]}

def one_line(rule):
    """`rule`, a line's rule whose text ends with its line (a heading's, an
    item's, a table row's), held by a rule that ends at the next line with
    every span still open in it (@highlight/highlight-restart)."""
    r = dict(rule)
    r.pop("end", None)
    r["while"] = NEVER
    return r

# A section head (`## Title`) takes the theme's heading colour; other heads stay plain.
SECTION = "markup.heading.medl " + HEADING

def head(begin, name=HEADING):
    return {"name": name, "begin": begin, "end": HEAD_END, "patterns": [{"include": "#inline"}]}

# an attached line: an attachment alone on its line, or a whole comment
# (@parser/attached-line)
ATT_LINE = r"[ \t]*(?:\[" + ATT_START + ATT_BODY + r'\][ \t]*$|;;)'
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
         "patterns": [rule, {"include": "#attachment"}, {"include": "#lines-exact"}]}
    if name: r["name"] = name
    return r

def held(rule, blanks):
    """`holding` for `rule`, first for a block at the start of a line, whose
    children are its more indented lines: once the block's own lines end, a
    container holds them, so that a text in them ends where they do and goes
    on over a less indented line of theirs (`text`). The lines of a fence's
    body, or of a block that goes on over later lines, may be indented any
    way, so no container can hold the block itself, nor the children of one
    that is indented, whose indentation the container cannot know."""
    h0 = holding(rule, blanks)
    rest = h0["begin"][len(r"^(?=([ \t]*)"):-1]
    h0["begin"] = r"^(?=()" + rest + ")"
    children = {"begin": r"^(?=[ \t]+\S|" + ATT_LINE + r")",
                "while": r"^(?=[ \t]+\S|" + ATT_LINE + (r"|[ \t]*$)" if blanks else ")"),
                "patterns": [{"include": "#attachment"}, {"include": "$self"}]}
    h0["patterns"] = [h0["patterns"][0], children] + h0["patterns"][1:]
    return [h0, holding(rule, blanks)]

def container(rule, begin):
    """`rule`, a line rule anchored at the start of a line whose block closes on
    that line, held by a container: a rule that holds while the next line is
    one of the block's children (`holding`), so that it ends, with every text
    and span open in it, at the first line that is not, whatever that line
    holds. `begin` is a lookahead that captures the indentation, \\1."""
    r = dict(rule)
    name = r.pop("name", None)
    c = {"begin": begin, "while": r"^(?=\1" + ATT_LINE + r"|\1[ \t]+\S|[ \t]*$)",
         "patterns": [rule, {"include": "#attachment"}, {"include": "$self"}]}
    if name: c["name"] = name
    return c

def held_opener(rule):
    """An opener whose block closes on its line holds its children in a
    container; one whose block goes on over later lines, as `holding` does."""
    rest = rule["begin"][len(LEAD):]
    on_line = r"^(?=([ \t]*)" + rest + r")(?=[ \t]*\[" + ATT_BODY + r"\])"
    return [container(one_line(rule), on_line)] + held(rule, True)

def line_rules(a):
    """The rules a line's marker decides, anchored at `a`: the start of a line,
    or the text of a quote line (\\G). At the start of a line, a fence and a
    line that starts with a bracketed block keep the lines below them that write
    their children (`holding`)."""
    rules = [
        {"name": CODE_BLOCK,
         "begin": a + r"[ \t]*```[^\s\[`]*[ \t]*(\[.*\])?[ \t]*$", "end": r"^[ \t]*```[ \t]*$",
         "beginCaptures": {"1": {"patterns": [{"include": "#attachment"}]}}},
        {"name": MATH_BLOCK, "begin": a + r"[ \t]*\$\$[ \t]*$", "end": r"^[ \t]*\$\$[ \t]*$"},
        one_line({"begin": a + r"[ \t]*(#+)(?=[ \t]|$)", "beginCaptures": {"1": {"name": "markup.heading.medl " + MARK}},
         "patterns": [head(r"\G[ \t]+(?=\S)", SECTION), {"include": "#comment"}, {"include": "#attachment-trailing"}]}),
        # a quote's lines hold its text, joined (@parser/join): each `>` a marker
        {"name": QUOTE, "begin": a + r"[ \t]*(>)(?= |[ \t]*$)", "beginCaptures": {"1": {"name": QUOTE_MARK}},
         "while": r"(?:^|\G)[ \t]*(>)(?= |[ \t]*$)", "whileCaptures": {"1": {"name": QUOTE_MARK}},
         "patterns": [{"include": "#quote-lines"}, text(r"\G")]},
        {"name": MARK, "match": a + r"[ \t]*\|(?:[ \t]*:?-+:?[ \t]*\|)+[ \t]*$"},
        # a table row, whose last bar is not part of an escape (@parser/table-row)
        one_line({"begin": a + r"[ \t]*(?=" + TABLE_ROW + r")",
         "patterns": [{"name": "constant.character.escape.medl", "match": r"\\[!-/:-@\[-`{-~]"},
                      code_span(True), {"name": MARK, "match": r"\|"}, {"include": "#inline"}]}),
        item(a),
    ]
    openers = [opener(a, tag, name) for tag, name in OPENERS]
    if a == "^":
        rules = held(rules[0], False) + held(rules[1], False) + rules[2:]
        rules[-1] = {"begin": r"^(?=([ \t]*)(?:[-*]|[0-9]+\.)[ \t])",
                     "while": r"^(?=\1[ \t]+\S|[ \t]*$)", "patterns": [rules[-1], {"include": "$self"}]}
        openers = [h for o in openers for h in held_opener(o)]
    return rules + openers

def item(a):
    """A list item's line: its marker, and its text, which ends with the line.
    At the start of a line, a container holds it and the lines of its
    children (`line_rules`)."""
    return one_line({"begin": a + r"[ \t]*([-*]|[0-9]+\.)(?=[ \t])(?:[ \t]+(\[[ xX]\])(?=[ \t]|$))?",
                     "beginCaptures": {"1": {"name": LIST_MARK}, "2": {"name": MARK}},
                     "patterns": [{"include": "#inline"}]})

MATH_LANG = r"(?=[ \t\n]+\[[ \t]*:lang[ \t]+:math[ \t]*\])"
OPENERS = [("code(?:-block)?" + END + MATH_LANG, MATH_BLOCK),
           ("code(?:-block)?" + END, CODE_BLOCK), ("b" + END, "markup.bold.medl"),
           ("i" + END, "markup.italic.medl"), ("s" + END, "markup.strikethrough.medl"),
           ("link" + END, "meta.link.inline.medl"),
           ("comment" + END, "comment.block.medl"), ("h" + END, HEADING),
           ("refs?" + END, "entity.name.reference.medl"), ("[A-Za-z]", None)]

def opener(a, tag, name):
    """A line that starts with a bracketed block: the block, then its head and
    the attachments after it, all within that block (@parser/opener), so they
    take its class where its tag has one."""
    # it ends with its line, or, when its head's spans held it past that
    # (`one_line`), where the next line starts
    r = {"begin": a + r"[ \t]*(?=\[[ \t]*:" + tag + ")", "end": r"$|(?!\G)^",
         "patterns": [{"include": "#blocks-prose"},
                      one_line({"begin": r"(?=(?<=\])[ \t]+\S)",
                                "patterns": [head(r"\G[ \t]+(?=\S)"), {"include": "#comment"},
                                             {"include": "#attachment-trailing"}]}),
                      {"include": "#comment"}, {"include": "#attachment-trailing"}]}
    if name: r["name"] = name
    return r

repo["quote-lines"] = {"patterns": [r for r in line_rules(r"\G")]}
# the lines inside a block whose rule cannot be a container (`holding`)
repo["lines-exact"] = {"patterns": line_rules("^") + [text("^", exact=True), {"include": "#inline"}]}

grammar = {
    "$schema": "https://raw.githubusercontent.com/martinring/tmlanguage/master/tmlanguage.json",
    "name": "medl",
    "scopeName": "source.medl",
    "comment": "The medl highlighter for VS Code (spec/highlight.medl), built by build-grammar.py: edit the rules there. classes.json maps its scopes to the classes of @highlight/classes.",
    "patterns": line_rules("^") + [text("^"), {"include": "#inline"}],
    "repository": repo,
}
with open(OUT, "w", newline="\n") as f:
    json.dump(grammar, f, indent=2)
    f.write("\n")
