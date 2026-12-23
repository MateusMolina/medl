"""Build medl.tmLanguage.json, the TextMate grammar VS Code highlights medl
with: a highlighter (spec/highlight.medl) whose scopes classes.json maps to
the classes of @highlight/classes. Edit the rules here, then run
`python3 build-grammar.py` from this directory; the conformance corpus checks
the result (test/corpus/highlight-*, bb test)."""
import json, os, sys

OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "medl.tmLanguage.json")

TOK = r'[^\s,;()\[\]{}"]'          # a character of an EDN token
END = r'(?=[\s,;()\[\]{}"]|$)'      # the end of a token
STR = r'"(?:[^"\\]|\\.)*"'
# what a single-line bracket holds, nested brackets balanced two deep
_IN0 = r'(?:[^\[\]"\n]|' + STR + r')*'
_IN1 = r'(?:[^\[\]"\n]|' + STR + r'|\[' + _IN0 + r'\])*'
BRACKET_BODY = r'(?:[^\[\]"\n]|' + STR + r'|\[' + _IN1 + r'\])*'

# bare names (@parser/bare-name), ending in no @parser/ref-punctuation (`. : ! ? _ *`)
NAME_CHAR = r'[\p{L}\p{N}.*+!\-_?$%&=<>:#/]'
NAME_END  = r'[\p{L}\p{N}+\-$%&=<>#/]'
REF = r'@[\p{L}\p{N}](?:' + NAME_CHAR + r'*' + NAME_END + r')?'
ID_CHAR = r'[\p{L}\p{N}.*+!\-_?$%&=<>:#]'
ID_END  = r'[\p{L}\p{N}+\-$%&=<>#]'
ID_NAME = r'::[\p{L}\p{N}](?:' + ID_CHAR + r'*' + ID_END + r')?'

# a keyword in medn stops before `::name` (@parser/medn-content)
KW_END = r'(?=::[\p{L}\p{N}]|[\s,;()\[\]{}"]|$)'
KW_CHAR = r'(?:[^\s,;()\[\]{}":]|:(?!:[\p{L}\p{N}]))'

# a URI scheme for `@[…]` links (@parser/ref-url)
SCHEME = r'(?:[A-Za-z][A-Za-z0-9+.-]*://|mailto:)'

# a single-line `{…}` span body, nested braces one deep
_BR0 = r'(?:[^{}\n]|\\.)*'
BRACE_BODY = r'(?:[^{}\n]|\\.|\{' + _BR0 + r'\})*'

# a bracket that can stand in prose (or glued to a block): starts with `:`, `@`, `[` or `#_`
PROSE_BRACKET = r'\[(?=[ \t,]*(?::|@|\[|#_[ \t,]))' + BRACKET_BODY + r'\]'
# zero or more brackets, `::name` ids or `{…}` spans glued to a block (@parser/glued)
GLUED = r'((?:' + PROSE_BRACKET + r'|' + ID_NAME + r'|\{' + BRACE_BODY + r'\})*)'
# fence items: any balanced `[…]` or `::name` (@parser/fence)
FENCE_ITEM = r'(?:\[' + BRACKET_BODY + r'\]|' + ID_NAME + r')'
FENCE_GLUED = r'((?:' + FENCE_ITEM + r')*)'

MARK = "punctuation.definition.marker.medl"
# A list item's marker looks as in Markdown: themes key it on the Markdown
# grammar's scope, so the marker sits within that scope, MARK inside giving its class
# (keyword.other: see HEADING).
LIST_MARK = "keyword.other.medl punctuation.definition.list.begin.markdown " + MARK
# Where a theme bundled with VS Code colours none of a class's scopes, the class
# also sits within a scope every such theme colours (@editor/editor-highlight),
# outermost so that a theme's own rule for the inner scopes still wins: a head is
# markup.heading, a link string.other.link, a reference markup.underline.link, a
# value of the data role and an escape constant.language, a list marker
# keyword.other, and code and math string.
# A head is as loud as the block it heads: a section's head (`#`, `[:sec]`) is
# markup.heading, coloured and bold in every such theme; any other head is
# strong, bold in the text's own colour, so that the heads of the many openers
# (`[:def::x] Name`, `[:input] text`) stay quiet beside the sections.
SECTION_HEADING = "markup.heading.medl meta.heading.medl"
HEADING = "strong.medl meta.heading.medl"
# What writes or adds to a block's structure: the `[` and `]` of a bracketed
# block, and the `{`/`}` or `{{`/`}}` of spans. classes.json names
# no such scope, so this scope adds no class: the character keeps its part's class.
STRUCT = "punctuation.definition.structure.medl"
# Code and math look alike: themes colour markup.inline.raw alone, so every code
# and math part sits within it, its own scope inside giving its class (string: see HEADING).
RAW = "string.medl markup.inline.raw.medl"
CODE_BLOCK = RAW + " markup.raw.block.medl"
MATH_BLOCK = RAW + " markup.math.block.medl"
MATH_INLINE = RAW + " markup.math.inline.medl"

def glued_caps(base):
    """Capture for a chain of glued items starting at group `base + 1`."""
    return {str(base + 1): {"patterns": [{"include": "#bracket-glued"}]}}

repo = {}

# --- medn ---------------------------------------------------------------------
repo["string"] = {"name": "string.quoted.double.medl", "begin": '"', "end": '"',
                  "patterns": [{"match": r"\\."}]}
# EDN `;` comments inside medn take no @highlight/class (unmapped in classes.json)
repo["edn-comment"] = {"name": "comment.line.semicolon.medl", "match": r";.*$"}

# Discarded forms (`#_ form`) take no class of their own
repo["discard"] = {
    "match": r"#_[ \t,]*(?:" + STR + r"|\[" + BRACKET_BODY + r"\]|\(" + _IN1 + r"\)|#?\{" + BRACE_BODY + r"\}|" + TOK + r"+)"
}

# A `;;…` comment (@parser/comment-open, @parser/comment-end): a run of two or
# more `;` after whitespace or at the start of a line, followed by whitespace or
# the end of the line, to the end of the line; in a `{…}` or `{{…}}` it stops
# before the closing brace. What it holds takes no class of its own.
COMMENT = r"(?<!\S);{2,}(?=\s|$)"
repo["comment"] = {"name": "comment.line.double-semicolon.medl", "match": COMMENT + r"[^\n]*"}
repo["comment-nested"] = {"name": "comment.line.double-semicolon.medl", "match": COMMENT.replace(r"\S", r"[^\s{]") + r"[^\n]*?(?=\}|$)"}

# `::name` (@parser/id-at): a block `[:id :name]`
repo["id-medn"] = {"name": "entity.other.attribute-name.id.medl", "match": ID_NAME}

def bare_id(lead=r"(?<![\p{L}\p{N}/.\-:_])"):
    return {
        "match": lead + r"(" + ID_NAME + r")" + GLUED,
        "captures": {"1": {"name": "entity.other.attribute-name.id.medl"}, **glued_caps(1)},
    }

# `{{…}}` prose escape directly inside a vector, block or list (@parser/medn-prose)
repo["medn-prose"] = {
    "begin": r"\{\{", "beginCaptures": {"0": {"name": STRUCT}},
    "end": r"\}\}", "endCaptures": {"0": {"name": STRUCT}},
    "patterns": [{"include": "#comment-nested"}, {"include": "#inline"}],
}

def data(name, begin, end, inner):
    return {"name": name, "begin": begin, "end": end, "patterns": [{"include": inner}]}

repo["data-vector"] = data("constant.language.medl meta.data.vector.medl", r"\[", r"\]", "#medn")
repo["data-list"] = data("constant.language.medl meta.data.list.medl", r"\(", r"\)", "#medn")
repo["data-map"] = data("constant.language.medl meta.data.map.medl", r"#?\{", r"\}", "#medn-map")

def block(tag, name, glued, extra=None, lookahead=""):
    begin = r"(\[)([ \t]*)(:" + tag + r")" + KW_END + lookahead
    end = r"(\])" + (GLUED if glued else "")
    r = {"begin": begin, "beginCaptures": {"1": {"name": STRUCT}, "3": {"name": "entity.name.tag.medl"}},
         "end": end, "endCaptures": {"1": {"name": STRUCT}}, "patterns": (extra or []) + [{"include": "#medn"}]}
    if name: r["name"] = name
    if glued: r["endCaptures"].update(glued_caps(1))
    return r

def id_block(glued):
    """`[:id :k …]` — only the first child keyword without `/` is the @analysis/id."""
    begin = r"(\[)([ \t]*)(:id)" + KW_END + r"(?:([ \t,]+)(:[^\s,;()\[\]{}\"/:]+)" + KW_END + r")?"
    end = r"(\])" + (GLUED if glued else "")
    r = {"begin": begin,
         "beginCaptures": {"1": {"name": STRUCT}, "3": {"name": "entity.name.tag.medl"},
                           "5": {"name": "entity.other.attribute-name.id.medl"}},
         "end": end, "endCaptures": {"1": {"name": STRUCT}},
         "patterns": [{"include": "#medn"}]}
    if glued: r["endCaptures"].update(glued_caps(1))
    return r

def head_blocks(glued):
    """Vectors starting with `::name` or `@…` (@parser/medn-head)."""
    end = r"(\])" + (GLUED if glued else "")
    ec = {"1": {"name": STRUCT}}
    if glued: ec.update(glued_caps(1))
    return [
        {"begin": r"(\[)([ \t,]*)(?=" + ID_NAME + r")",
         "beginCaptures": {"1": {"name": STRUCT}},
         "end": end, "endCaptures": ec,
         "patterns": [{"include": "#medn"}]},
        {"name": "string.other.link.medl meta.link.inline.medl",
         "begin": r"(\[)([ \t,]*)(?=@\[[ \t]*" + SCHEME + r")",
         "beginCaptures": {"1": {"name": STRUCT}},
         "end": end, "endCaptures": ec,
         "patterns": [{"include": "#medn"}]},
        {"name": "markup.underline.link.medl entity.name.reference.medl",
         "begin": r"(\[)([ \t,]*)(?=@(?:[\p{L}\p{N}]|\[))",
         "beginCaptures": {"1": {"name": STRUCT}},
         "end": end, "endCaptures": ec,
         "patterns": [{"include": "#medn"}]},
    ]

def blocks(glued):
    raw_math = r"(?=(?:" + ID_NAME + r")?[ \t\n]+\[[ \t]*:lang[ \t]+:math[ \t]*\])"
    return [
        *head_blocks(glued),
        block("code(?:-block)?", MATH_BLOCK, glued, lookahead=raw_math),
        block("code(?:-block)?", CODE_BLOCK, glued),
        block("b", "markup.bold.medl", glued),
        block("i", "markup.italic.medl", glued),
        block("s", "markup.strikethrough.medl", glued),
        block("link", "string.other.link.medl meta.link.inline.medl", glued),
        block("h", HEADING, glued),
        block("refs?", "markup.underline.link.medl entity.name.reference.medl", glued),
        id_block(glued),
        block(r"[^\s,;()\[\]{}\":]" + KW_CHAR + r"*", "meta.block.medl", glued),
    ]

repo["blocks-medn"] = {"patterns": blocks(False)}
repo["blocks-prose"] = {"patterns": blocks(True)}
repo["block-row"] = {
    "begin": r"(\[)(?=[ \t,]*(?:\[|#_[ \t,]))",
    "beginCaptures": {"1": {"name": STRUCT}},
    "end": r"(\])",
    "endCaptures": {"1": {"name": STRUCT}},
    "patterns": [
        {"include": "#edn-comment"}, {"include": "#discard"},
        {"include": "#blocks-medn"}, {"include": "#refs-medn"}, {"include": "#id-medn"},
    ],
}
repo["glued-span"] = {
    "begin": r"\{", "beginCaptures": {"0": {"name": STRUCT}},
    "end": r"\}", "endCaptures": {"0": {"name": STRUCT}},
    "patterns": [{"include": "#comment-nested"}, {"include": "#inline"}],
}
repo["bracket-glued"] = {"patterns": [
    {"include": "#id-medn"},
    {"include": "#blocks-medn"},
    {"include": "#block-row"},
    {"include": "#glued-span"},
]}

def ref_bracket(glued):
    """`@[…]` (@parser/ref-bracket): a link when it holds one URL on its line,
    else references."""
    end = r"\]" + (GLUED if glued else "")
    rs = [{"name": "string.other.link.medl meta.link.inline.medl", "begin": r"@\[(?=[ \t]*" + SCHEME + r"[^\s\]]*[ \t]*\])", "end": end},
          {"name": "markup.underline.link.medl entity.name.reference.group.medl", "begin": r"@\[", "end": end}]
    if glued:
        for r in rs: r["endCaptures"] = glued_caps(0)
    # an `@[` that ends its line: what it opens shows only at its first item, on
    # a later line, so the `@[` takes no class (@highlight/highlight-class) and
    # the item decides: a URL and the `]` after it end it as a link, names and
    # their `]` as references
    g = GLUED if glued else ""
    late_end = (r"(?:(" + SCHEME + r"[^\s\]]*[ \t]*\])" + g + r")"
                + r"|(?:(\])" + g + r")")
    late_caps = {"1": {"name": "string.other.link.medl meta.link.inline.medl"}, ("3" if glued else "2"): {"name": "markup.underline.link.medl entity.name.reference.group.medl"}}
    if glued: late_caps.update({**glued_caps(1), **glued_caps(3)})
    late = {"begin": r"@\[(?=[ \t]*$)", "end": late_end, "endCaptures": late_caps,
            "patterns": [{"name": "markup.underline.link.medl entity.name.reference.group.medl", "match": r'(?:[^\s\]"]|"(?:[^"\\]|\\.)*")+'}]}
    return [late] + rs

def code_span(glued, lead=""):
    r = {"name": RAW, "begin": lead + r"(`+)", "end": r"(?<!`)\1(?!`)" + (GLUED if glued else "")}
    if glued: r["endCaptures"] = glued_caps(0)
    return r

def math(glued, lead=""):
    r = {"name": MATH_INLINE, "begin": lead + r"\$", "end": r"(?<!\\)\$" + (GLUED if glued else "")}
    if glued: r["endCaptures"] = glued_caps(0)
    return r

def ref(glued, lead=r"(?<![\p{L}\p{N}/._-])", name=REF):
    r = {"name": "markup.underline.link.medl entity.name.reference.medl", "match": lead + name + (GLUED if glued else "")}
    if glued: r["captures"] = glued_caps(0)
    return r

TOKSTART = r"(?<=[\s,\[\]{}()]|^)"
# what an `@` gives in medn (@parser/medn-content), in a block's items and in data alike
repo["refs-medn"] = {"patterns": ref_bracket(False) + [ref(False, lead=TOKSTART)]}

# a keyword datum in medn stops before `::name` (@parser/medn-content)
MEDN_KW_DATUM = {"name": "constant.language.medl constant.other.medl",
                 "match": r":[^\s,;()\[\]{}\":]" + KW_CHAR + r"*" + KW_END}

# Inside maps and sets: `{{…}}` is NOT medn-prose, just nested maps
repo["medn-map"] = {"patterns": [
    {"include": "#edn-comment"}, {"include": "#discard"}, {"include": "#string"},
    {"include": "#id-medn"}, {"include": "#blocks-medn"}, {"include": "#refs-medn"},
    {"include": "#data-vector"}, {"include": "#data-map"}, {"include": "#data-list"},
    MEDN_KW_DATUM,
    {"name": "constant.language.medl constant.other.medl", "match": TOK + "+"}]}

# Inside blocks, vectors and lists: `{{…}}` IS medn-prose (@parser/medn-prose)
repo["medn"] = {"patterns": [
    {"include": "#edn-comment"}, {"include": "#discard"}, {"include": "#string"},
    {"include": "#id-medn"}, {"include": "#blocks-medn"}, {"include": "#refs-medn"},
    {"include": "#medn-prose"},
    {"include": "#data-vector"}, {"include": "#data-map"}, {"include": "#data-list"},
    MEDN_KW_DATUM,
    {"name": "constant.language.medl constant.other.medl", "match": TOK + "+"}]}

# --- prose --------------------------------------------------------------------
def emphasis(name, begin, end):
    refs = ref_bracket(True) + [ref(True, lead=r"\G"), ref(True), bare_id(lead=r"\G")]
    return {"name": name, "begin": begin, "end": end + GLUED, "endCaptures": glued_caps(0),
            "patterns": refs + [{"include": "#inline"}]}

# `_` neither opens nor closes between two letters or digits (@parser/partner-emphasis)
US_DELIM = r"(?:(?<![\p{L}\p{N}])_|_(?![\p{L}\p{N}]))"

repo["span"] = {
    "begin": r"\{", "beginCaptures": {"0": {"name": STRUCT}},
    "end": r"(\})" + GLUED, "endCaptures": {"1": {"name": STRUCT}, **glued_caps(1)},
    "patterns": [{"include": "#comment-nested"}, {"include": "#inline"}],
}

# In prose a `[…]` is a bracket only when it is a block, a shorthand block, or a
# row of blocks (@parser/bracket); any other `[` is text (@parser/edn-text).
repo["inline"] = {"patterns": [
    {"include": "#comment"},
    {"name": "constant.language.medl constant.character.escape.medl", "match": r"\\[!-/:-@\[-`{-~]"},
    code_span(True), math(True),
    {"include": "#blocks-prose"},
    {"include": "#block-row"},
    {"include": "#span"},
    *ref_bracket(True),
    ref(True),
    bare_id(),
    emphasis("markup.bold.medl", r"\*\*(?=\S)", r"(?<=\S)\*\*"),
    emphasis("markup.strikethrough.medl", r"~~(?=\S)", r"(?<=\S)~~"),
    emphasis("markup.italic.medl", US_DELIM + r"(?=\S)", r"(?<=\S)" + US_DELIM),
]}

# A line that starts with one of these begins a text of its own, and so does a
# blank line's successor and a more indented line (@parser/nest-parent): no
# delimiter read in prose has its closing partner in another text, so every
# span ends where such a line starts (@highlight/highlight-restart).
FENCE_OPEN = r"```(?:[^\s\[`:]|:(?!:))*(?:[ \t]*" + FENCE_ITEM + r")*[ \t]*$"
MATH_FENCE_OPEN = r"\$\$(?:[ \t]*" + FENCE_ITEM + r")*[ \t]*$"
ID_OPENER = ID_NAME + r"(?:" + PROSE_BRACKET + r"|" + ID_NAME + r"|\{" + BRACE_BODY + r"\})*[ \t]*$"
NEW_TEXT = (r"(?:#+(?=[ \t]|$)|-(?=[ \t])|[0-9]+\.(?=[ \t])|"
            + FENCE_OPEN + r"|" + MATH_FENCE_OPEN + r"|" + ID_OPENER + r"|\[[ \t]*(?::[^\s,;()\[\]{}\"]|@))")
NEVER = r"(?!)"

def text(lead, exact=False):
    """A text read in prose that may go on over the lines joined to it
    (@parser/continue). It holds while the next line goes on with it, and ends,
    with every span still open in it, where a line begins a text of its own:
    a blank line, a line with a marker, a line that starts with an opener, or
    a more indented line. \\1 is its indentation."""
    goes_on = r"\1(?![ \t])(?!$)" if exact else r"(?![ \t]*$)(?!\1[ \t]+\S)[ \t]*"
    return {"begin": lead + r"([ \t]*)(?=\S)",
            "while": r"(?:^|\G)(?=" + goes_on + r")(?![ \t]*" + NEW_TEXT + r")",
            "patterns": [{"include": "#inline"}]}

def one_line(rule):
    """`rule`, a line's rule whose text ends with its line (a heading's, an
    opener's head), held by a rule that ends at the next line with every span
    still open in it (@highlight/highlight-restart)."""
    r = dict(rule)
    r.pop("end", None)
    r["while"] = NEVER
    return r

# A head ends where a `;;` comment opens, so the comment takes no scope of the
# head, whose style a theme would give it: the rule holding the head reads it.
HEAD_END = r"(?=" + COMMENT + r")|$"

def head(begin, name=HEADING):
    return {"name": name, "begin": begin, "end": HEAD_END, "patterns": [{"include": "#inline"}]}

LEAD = r"^[ \t]*"

def holding(rule, blanks):
    """`rule`, a line rule anchored at the start of a line, wrapped so that the
    block it opens keeps the lines that write its children, which lie in its
    @parser/source-range: the more indented lines below it, with blank lines
    between them when `blanks`. The wrapper takes the block's scope; \\1 is its
    indentation."""
    rule = dict(rule)
    name = rule.pop("name", None)
    assert rule["begin"].startswith(LEAD)
    rest = rule["begin"][len(LEAD):]
    rule["begin"] = r"\G[ \t]*" + rest
    end = r"(?!\G)^(?!\1[ \t]+\S)" + (r"(?![ \t]*$)" if blanks else "")
    r = {"begin": r"^(?=([ \t]*)" + rest + ")", "end": end,
         "patterns": [rule, {"include": "#lines-exact"}]}
    if name: r["name"] = name
    return r

def held(rule, blanks):
    """`holding` for `rule`, first for a block at the start of a line, whose
    children are its more indented lines: once the block's own lines end, a
    container holds them, so that a text in them ends where they do and goes
    on over a less indented line of theirs (`text`)."""
    h0 = holding(rule, blanks)
    rest = h0["begin"][len(r"^(?=([ \t]*)"):-1]
    h0["begin"] = r"^(?=()" + rest + ")"
    children = {"begin": r"^(?=[ \t]+\S)",
                "while": r"^(?=[ \t]+\S" + (r"|[ \t]*$)" if blanks else ")"),
                "patterns": [{"include": "$self"}]}
    h0["patterns"] = [h0["patterns"][0], children] + h0["patterns"][1:]
    return [h0, holding(rule, blanks)]

def container(rule, begin):
    """`rule`, a line rule anchored at the start of a line whose block closes on
    that line, held by a container: a rule that holds while the next line is
    one of the block's children, so that it ends, with every text and span open
    in it, at the first line that is not."""
    r = dict(rule)
    name = r.pop("name", None)
    c = {"begin": begin, "while": r"^(?=\1[ \t]+\S|[ \t]*$)",
         "patterns": [rule, {"include": "$self"}]}
    if name: c["name"] = name
    return c

def held_opener(rule):
    """An opener that closes on its line, its glued items with it
    (@parser/opener), holds its children in a container; one that goes on over
    later lines, as `holding` does."""
    rest = rule["begin"][len(LEAD):]
    on_line = r"^(?=([ \t]*)" + rest + r")(?=[ \t]*(?:\[" + BRACKET_BODY + r"\])+(?!\[))"
    return [container(one_line(rule), on_line)] + held(rule, True)

def item(exact=False):
    """A list item: its marker, its prose (which may continue onto sibling
    lines by @parser/continue), and its more indented children. At column 0 a
    container holds the children so texts inside them end where the item ends;
    when indented, lines-exact keeps texts from crossing out of the item."""
    goes_on = r"\1(?![ \t])(?!$)" if exact else r"(?![ \t]*$)(?!\1[ \t]+\S)[ \t]*"
    item_head = {
        "begin": r"\G([ \t]*)(-|[0-9]+\.)(?=[ \t])",
        "beginCaptures": {"2": {"name": LIST_MARK}},
        "while": r"^(?=" + goes_on + r")(?![ \t]*" + NEW_TEXT + r")",
        "patterns": [{"include": "#inline"}],
    }
    i0 = {
        "begin": r"^(?=()(?:-|[0-9]+\.)[ \t])",
        "end": r"(?!\G)^(?![ \t]*$)(?![ \t]+\S)",
        "patterns": [
            item_head,
            {"begin": r"^(?=[ \t]+\S)", "while": r"^(?=[ \t]+\S|[ \t]*$)", "patterns": [{"include": "$self"}]},
        ],
    }
    i1 = {
        "begin": r"^(?=([ \t]*)(?:-|[0-9]+\.)[ \t])",
        "end": r"(?!\G)^(?![ \t]*$)(?!\1[ \t]+\S)",
        "patterns": [item_head, {"include": "#lines-exact"}],
    }
    return [i0, i1]

def line_rules(exact=False):
    """The rules a line's marker decides. A fence and an opener keep the lines
    below them that write their children (`holding`)."""
    rules = [
        {"name": CODE_BLOCK,
         "begin": r"^[ \t]*```(?:[^\s\[`:]|:(?!:))*((?:[ \t]*" + FENCE_ITEM + r")*)[ \t]*$",
         "beginCaptures": {"1": {"patterns": [{"include": "#bracket-glued"}]}},
         "end": r"^[ \t]*```" + FENCE_GLUED + r"[ \t]*$",
         "endCaptures": glued_caps(0)},
        {"name": MATH_BLOCK,
         "begin": r"^[ \t]*\$\$((?:[ \t]*" + FENCE_ITEM + r")*)[ \t]*$",
         "beginCaptures": {"1": {"patterns": [{"include": "#bracket-glued"}]}},
         "end": r"^[ \t]*\$\$" + FENCE_GLUED + r"[ \t]*$",
         "endCaptures": glued_caps(0)},
        one_line({"begin": r"^[ \t]*(#+)(?=[ \t]|$)",
                  "beginCaptures": {"1": {"name": "markup.heading.medl " + MARK}},
                  "patterns": [head(r"\G[ \t]+(?=\S)", SECTION_HEADING), {"include": "#comment"}]}),
        *item(exact=exact),
    ]
    openers = [opener(*o) for o in OPENERS]
    rules = held(rules[0], True) + held(rules[1], True) + rules[2:]
    openers = [h for o in openers for h in held_opener(o)]
    return rules + openers

MATH_LANG = r"(?=(?:" + ID_NAME + r")?[ \t\n]+\[[ \t]*:lang[ \t]+:math[ \t]*\])"
OPENERS = [(":code(?:-block)?" + KW_END + MATH_LANG, MATH_BLOCK),
           (":code(?:-block)?" + KW_END, CODE_BLOCK), (":b" + KW_END, "markup.bold.medl"),
           (":i" + KW_END, "markup.italic.medl"), (":s" + KW_END, "markup.strikethrough.medl"),
           (":link" + KW_END, "string.other.link.medl meta.link.inline.medl"),
           (":h" + KW_END, HEADING),
           (":refs?" + KW_END, "markup.underline.link.medl entity.name.reference.medl"),
           (":sec" + KW_END, None, SECTION_HEADING),
           (r"@\[[ \t]*" + SCHEME, "string.other.link.medl meta.link.inline.medl"),
           (r"@(?:[\p{L}\p{N}]|\[)", "markup.underline.link.medl entity.name.reference.medl"),
           (r":[^\s,;()\[\]{}\"]", None)]

def opener(first, name, head_name=HEADING):
    """A line that starts with a bracketed block: the block (with any glued
    items), then its head, all within that block (@parser/opener), so they take
    its class where its tag has one."""
    r = {"begin": r"^[ \t]*(?=\[[ \t]*" + first + ")", "end": r"$|(?!\G)^",
         "patterns": [{"include": "#blocks-prose"},
                      one_line({"begin": r"(?=(?<=\]|[\p{L}\p{N}+\-$%&=<>#\}])[ \t]+\S)",
                                "patterns": [head(r"\G[ \t]+(?=\S)", head_name), {"include": "#comment"}]})]}
    if name: r["name"] = name
    return r

# the lines inside a block whose rule cannot be a container (`holding`)
repo["lines-exact"] = {"patterns": line_rules(exact=True) + [text("^", exact=True), {"include": "#inline"}]}

grammar = {
    "$schema": "https://raw.githubusercontent.com/martinring/tmlanguage/master/tmlanguage.json",
    "name": "medl",
    "scopeName": "source.medl",
    "comment": "The medl highlighter for VS Code (spec/highlight.medl), built by build-grammar.py: edit the rules there. classes.json maps its scopes to the classes of @highlight/classes.",
    "patterns": line_rules() + [text("^"), {"include": "#inline"}],
    "repository": repo,
}
with open(OUT, "w", newline="\n") as f:
    json.dump(grammar, f, indent=2)
    f.write("\n")
