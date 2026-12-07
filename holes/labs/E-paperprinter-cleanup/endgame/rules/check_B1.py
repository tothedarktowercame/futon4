"""B1 census check (claude-19, packet RC-B1): every local name a page line uses is introduced
on the page, in an enclosing scope, before that use.

Typed part: the names that CAN be unintroduced are the local binder names of the declaration's
elaborated terms (lam / letE / forallE binders of value_expression and type_expression, not
`Name.isInternal`), rendered with the printer's own `name_to_latex`.  A page token that is not
one of those displays is never a use (constants, notation, numbers are not locals).

Text part (the census record carries only text): where each name is introduced and used.
  * introductions: the printer's typed intro anchors `\\leanref{}{local:<decl>:<name>}` (emitted
    from the binder that the Let/Suppose/Obtain/Define/Case line introduces); plus the leading
    tokens of an anchorless Let/Fix/Take line (the statement's "Let \\(X, \\iota\\) be types",
    "Take \\(i = …\\)");
  * scope: an introduction holds until the itemize that contains it closes;
  * uses: occurrences of a local display inside math (\\( \\), \\[ \\], align) that are not
    bound in that formula (∀/∃ prefixes, big-operator subscripts, set-builder, (x : T) ↦,
    x ↦, d x) and not inside \\text/\\operatorname/\\mathrm/… or a constant's atomic symbol.
A use with no introduction in scope is a violation; anchor = that line.
Not covered: the rule's second half (the statement shows every hypothesis the proof uses).

Axes (claude-23, SPLIT-B1; appended to the reason, the prefix is unchanged):
  ", origin: O": how the typed term binds the local (the name's binders in the elaborated
      constant): `statement` (one of the type's leading binders, or one of the value's leading
      lambdas that introduce them; a quantifier nested in a hypothesis or the conclusion is
      `other`), `obtain` (a lambda arm of Exists/And/Sigma/
      PSigma/Subtype .casesOn/.rec/.elim), `let` (letE, or the lambda of a letFun), `match` (a
      lambda arm of another .casesOn/.rec/.recOn/.brecOn or a match_ auxiliary), `lambda` (any
      other proof lambda: an intro), `other` (a forall in the value, or a binder in a binder's
      domain), `unknown` (no binder of that name found).  A name bound at several sites takes
      the first of statement, obtain, let, match, lambda, other.
  ", walk: W": `step` if a Step of the record's walk (walk_once.walk, every laid-out list and
      its case follow-ups) has that binder as its name, so the printer omitted its line;
      `no-step` if none does, so the walk dropped it; `unknown` if the walk failed.
"""
import json
import os
import re

RULE = "B1"

_name_to_latex = None


def _n2l(name):
    global _name_to_latex
    if _name_to_latex is None:
        from mfuton.lean.latex_pp.printer_helpers import name_to_latex
        _name_to_latex = name_to_latex
    try:
        return _name_to_latex(name, {})
    except Exception:
        return None


def _is_internal(name):
    return name == "" or "✝" in name or any(p.startswith("_") for p in name.split("."))


_BINDER_CTORS = ("lam", "forallE", "letE")


def _binder_names(expr, out, seen, consts=None):
    from mfuton.lean.latex_pp import _expr
    stack = [expr]
    while stack:
        e = stack.pop()
        if e is None or id(e) in seen:
            continue
        seen.add(id(e))
        if consts is not None and _expr.is_const(e):
            consts.add(str(_expr.const_name(e)))
        if _expr.ctor_of(e) in _BINDER_CTORS:
            n = _expr.binder_name(e)
            if n:
                out.add(str(n))
        try:
            stack.extend(c for c in e.children() if c is not None)
        except Exception:
            pass


class _BinderReadings:
    """W14-B11L (claude-30): the display the printer gives a local binder.  The printer names a
    binder through ApmPaperPrinter._resolve_binder_reading (binder-names.json overrides, ₀-style
    index subscripts, binder-default-rules.json shapes: `tr` -> t_{r}, `hs` -> h_{s}), not through
    name_to_latex (`tr` -> \\mathrm{tr}).  Without it the page's t_{r} is not a local display, and
    its head letter t is read as the local t (148 B1.1 sole-page flags at head-e188106d, 44 of them
    this).  Same resolver, same data files; no names in Python."""
    _layer = None

    def __init__(self, module):
        from types import SimpleNamespace
        if _BinderReadings._layer is None:
            from mfuton.lean.blueprint_render.project_display_layer import display_layer_from
            from pathlib import Path
            base = os.path.join(os.environ.get("MFUTON_HOME", "."), "data/lean/lean-to-tex/apm-proofs/display.json")
            try:
                _BinderReadings._layer = display_layer_from(Path(base))
            except Exception:
                _BinderReadings._layer = False
        lay = _BinderReadings._layer
        self.macro_layer = (SimpleNamespace(module_name=module, binder_names=lay.binder_names,
                                            binder_default_rules=lay.binder_default_rules) if lay else None)

    def _resolve_binder_reading(self, name):
        from mfuton.lean.blueprint_render.paper_walk import ApmPaperPrinter
        return ApmPaperPrinter._resolve_binder_reading(self, name)

    @staticmethod
    def _attach_binder_subscript(reading, digits):
        from mfuton.lean.blueprint_render.paper_walk import ApmPaperPrinter
        return ApmPaperPrinter._attach_binder_subscript(reading, digits)

    def reading(self, name):
        if self.macro_layer is None:
            return None
        try:
            return self._resolve_binder_reading(name)[0]
        except Exception:
            return None


def _local_displays(const, module=None):
    names = set()
    seen = set()
    for f in ("type_expression", "value_expression"):
        e = getattr(const, f, None)
        if e is not None:
            _binder_names(e, names, seen)
    pairs = []
    readings = _BinderReadings(module) if module else None
    for n in sorted(names):  # sorted: a set's order follows PYTHONHASHSEED, and the result must not
        if _is_internal(n):
            continue
        d = _n2l(n)
        if not d or d.startswith("\\mathrm{h") or len(d) > 40:
            d = None  # hypothesis names never print in math
        if d:
            pairs.append((d, n))
        if readings is not None:
            r = readings.reading(n)
            if r and r != d and len(r) <= 40:
                pairs.append((r, n))   # W14-B11L: the printer's display of this binder
    return pairs


def _statement_displays(const):
    """Displays of the statement's leading ∀/→ binders: the printed statement (the record's
    `body`, "For x ∈ S, we have …") introduces them before the proof starts."""
    from mfuton.lean.latex_pp import _expr
    out = set()
    e = getattr(const, "type_expression", None)
    while e is not None and _expr.ctor_of(e) == "forallE":
        n = str(_expr.binder_name(e) or "")
        if not _is_internal(n):
            d = _n2l(n)
            if d:
                out.add(d)
        e = _expr.binder_body(e)
    return out


# constants the printer writes bare (no leanref): a bare display equal to one of these, in a
# declaration whose terms reference the constant, is that constant and not a local
_BARE_CONSTANTS = {"Complex.I": "i"}
# constants whose display ends in a fixed notation letter: the complement S^{c} (W11-T91)
_SUFFIX_NOTATION = {"Compl.compl": "^{c}"}


def _bare_constant_displays(const):
    consts = set()
    for f in ("type_expression", "value_expression"):
        e = getattr(const, f, None)
        if e is not None:
            _binder_names(e, set(), set(), consts)
    return {d for c, d in _BARE_CONSTANTS.items() if c in consts}


# ---------------------------------------------------------------- text helpers
def _group(s, i):
    """s[i] == '{': return (content, index after the matching '}')."""
    depth = 0
    for j in range(i, len(s)):
        if s[j] == "{":
            depth += 1
        elif s[j] == "}":
            depth -= 1
            if depth == 0:
                return s[i + 1:j], j + 1
    return s[i + 1:], len(s)


_ATOM = re.compile(r"^(\\?[A-Za-z]+|\\math\w+\{[^{}]*\}|[A-Za-z]_\{?\w+\}?|\\[A-Za-z]+_\{?\w+\}?)$")
_NOTATION_HEAD = re.compile(r"^(\\?[A-Za-z]+)_")
# W14-B11L: a constant's notation whose head letter sits under an accent, \\overline{B}_{r}(x)
# (Metric.closedBall), or carries a superscript, S^{2}: the head is notation, the rest is read
_ACCENT_HEAD = re.compile(r"^\\(?:overline|widetilde|tilde|hat|widehat|bar|mathring|check)\{(\\?[A-Za-z]+)\}(?=[_^(])|^(\\?[A-Za-z]+)(?=\^)")
_TEXT_BINDER = re.compile(r"\b(for all|for every|for each|for some|for a\.e\.|for almost|frequently|eventually|there (?:is|exists))")
_WRAPS = ("\\text", "\\operatorname", "\\mathrm", "\\mathbb", "\\mathcal", "\\mathfrak",
          "\\mathit", "\\mathsf", "\\mathbf", "\\seqsplit", "\\textit", "\\textbf")


def _sub_norm(t):
    """One subscript form: the printer writes a name's subscript both as L_0 and L_{0}."""
    return re.sub(r"_\{([A-Za-z0-9])\}", r"_\1", t)


def _wrapped_displays(displays):
    """Local displays that contain a wrapper command, longest first."""
    return sorted((d for d in displays if any(w + "{" in d for w in _WRAPS)), key=len, reverse=True)


def _balanced(t):
    depth = 0
    for k, ch in enumerate(t):
        if ch in "{}" and (k == 0 or t[k - 1] != "\\"):
            depth += 1 if ch == "{" else -1
            if depth < 0:
                return False
    return depth == 0


_PRINTER = None
_HEADS = {}
_PLACEHOLDER = "\\leanref{\\text{\\seqsplit{\u00a7"
_HEAD_ARITIES = range(0, 5)


_NAMED_GROUP = re.compile(r"\\(?:text|operatorname|mathrm|mathbb|mathcal|mathfrak|mathit|mathsf|mathbf|seqsplit)\{[^{}]*\}")


def _head_names(t):
    """Single-letter names printed in t (outside command names and wrapped words)."""
    t = re.sub(r"\\[A-Za-z]+", " ", _NAMED_GROUP.sub(" ", t))
    return set(re.findall(r"(?<![A-Za-z])[A-Za-z](?![A-Za-z])", t))


def _printed_heads(const_name):
    """W14-CHKMISC: the fixed text the printer prints before the first argument of `const_name`.

    Typed source: the APM printer is run on the constant applied to 0..4 placeholder constants; where
    it prints the whole application inside the constant's own \\leanref{..}{const_name} (its notation,
    not the generic name fallback), the text before the first placeholder is the head.  A head that is
    empty, not brace-balanced, or the fallback is not kept.  Any failure gives no heads (the line is
    then read as before)."""
    global _PRINTER
    if const_name in _HEADS:
        return _HEADS[const_name]
    heads = set()
    try:
        if _PRINTER is None:
            from mfuton.lean.blueprint_render.paper_walk import ApmPaperPrinter
            _BinderReadings("")  # loads the display layer once
            _PRINTER = ApmPaperPrinter(macro_layer=_BinderReadings._layer) if _BinderReadings._layer else False
        if _PRINTER:
            from mfuton.lean.ast.lean_parser.python_compiled_expression import LeanTypeExpression
            for n in _HEAD_ARITIES:
                e = LeanTypeExpression(const_name, tuple(LeanTypeExpression("\u00a7" + str(k)) for k in range(n)),
                                       argument_binder_infos=(0,) * n)
                tex = _PRINTER.run(e).latex
                if not tex.startswith("\\leanref{"):
                    continue
                inner, end = _group(tex, len("\\leanref"))
                if tex[end:] != "{" + const_name + "}" or inner.startswith("\\text{\\seqsplit{"):
                    continue
                cut = inner.find(_PLACEHOLDER)
                head = inner if cut < 0 else inner[:cut]
                # a head that binds a variable of the print (\sum_{n} ..(n), \bigcup_{i}, \left\{ x \in .. \mid ..x..)
                # is not fixed text: cutting it would unbind the variable.  The printer's own placeholder
                # print shows it: a single-letter name of the head recurs after the first placeholder
                rest = "" if cut < 0 else inner[cut:]
                if _head_names(head) & _head_names(rest):
                    continue
                if head.strip() and re.search(r"[A-Za-z]", head) and _balanced(head):
                    heads.add(head)
    except Exception:
        heads = set()
    _HEADS[const_name] = sorted(heads, key=len, reverse=True)
    return _HEADS[const_name]


def _printed_head(shown, const_name):
    """The longest printer head of `const_name` that the shown text starts with, or None."""
    for h in _printed_heads(const_name):
        if shown.startswith(h) and (len(shown) == len(h) or not shown[len(h)].isalnum() or h[-1] in "({"):
            return h
    return None


def _clean(s, displays, anchors, decl):
    """Drop constant names (leanref 2nd arg; atomic constant symbols), wrapper contents, and
    record intro anchors as markers \x00name\x00."""
    out = []
    i = 0
    n = len(s)
    prefix = "local:" + decl + ":"
    while i < n:
        if s.startswith("\\leanref{", i):
            a, j = _group(s, i + 8)
            if j < n and s[j] == "{":
                b, k = _group(s, j)
            else:
                b, k = "", j
            if a == "" and b.startswith("local:"):
                name = b[len(prefix):] if b.startswith(prefix) else b.rsplit(":", 1)[-1]
                out.append("\x00" + name + "\x00")
            elif b in _SUFFIX_NOTATION and a.rstrip().endswith(_SUFFIX_NOTATION[b]):
                # W11-T91: S^{c}, the complement: the c is the constant's notation, not the local c
                out.append(_clean(a.rstrip()[:-len(_SUFFIX_NOTATION[b])], displays, anchors, decl) + " § ")
            elif (fills := _template_fills(a, b)) is not None:
                # W11-T91: a definition's template reading; its own text is not read, its arguments are
                out.append(" § " + " § ".join(_clean(f, displays, anchors, decl) for f in fills) + " § ")
            elif _ATOM.match(a.strip()) and a.strip() not in displays:
                out.append(" § ")
            elif b and not b.startswith("local:") and (head := _printed_head(a.strip(), b)):
                # W14-CHKMISC K8/K9/K13: the head the printer itself prints for this constant (C_b(,
                # C(, \partial_{y}(, \operatorname{torus\ word\ } a b a^{-1} b^{-1}( ) is its notation,
                # not a use; the arguments after it are read
                # (an opening bracket the head ends with stays, so the arguments' brackets balance)
                cut = len(head) - (1 if head[-1] in "({" else 0)
                out.append(" § " + _clean(a.strip()[cut:], displays, anchors, decl))
            elif (b and not b.startswith("local:")
                  and (h := _NOTATION_HEAD.match(a.strip())) and h.group(1) in displays
                  and not any(len(d) > len(h.group(1)) and _sub_norm(a.strip()).startswith(d)
                              for d in displays)):
                # a constant's subscripted notation, P_{V} (starProjection), H_{0}(X)
                # (singular homology): its head letter is notation, not the local P or H;
                # the subscript and arguments are still read
                out.append(" § " + _clean(a.strip()[h.end(1):], displays, anchors, decl))
            elif (b and not b.startswith("local:")
                  and (h := _ACCENT_HEAD.match(a.strip()))
                  and not any(_sub_norm(a.strip()).startswith(d) for d in displays
                              if len(d) > len(h.group(1) or h.group(2)))):
                out.append(" § " + _clean(a.strip()[h.end():], displays, anchors, decl))
            else:
                out.append(_clean(a, displays, anchors, decl))
            i = k
            continue
        # W14-CHKMISC K11: a local's display that contains a wrapper (h_{\mathrm{weak}}, the printer's
        # binder reading) is matched whole before its wrapper is cleaned, so both sides read the same
        shown = next((d for d in _wrapped_displays(displays) if s.startswith(d, i)
                      and not (i and (s[i - 1].isalpha() or s[i - 1] == "\\"))), None)
        if shown:
            out.append(" " + shown + " ")
            i += len(shown)
            continue
        hit = None
        for w in _WRAPS:
            if s.startswith(w + "{", i):
                hit = w
                break
        if hit:
            a, j = _group(s, i + len(hit))
            whole = s[i:j]
            if whole in displays or whole == "\\mathrm{d}":
                out.append(" " + whole + " ")
            elif hit == "\\text" and a.strip() == "as":
                out.append(" \x01 ")  # W14-B11L: "as n \to a" binds n (read by _bound_tokens)
            elif hit == "\\text" and _TEXT_BINDER.search(a):
                out.append(" \\forall ")  # notation binder: "P(x) for all x near a"
            else:
                out.append(" § ")
            i = j
            continue
        out.append(s[i])
        i += 1
    return "".join(out)


_TEMPLATES = None
_SLOT = re.compile(r"\{\d+\}")


def _template_fills(shown, const_name):
    """The argument texts of a definition printed through its template reading, or None.

    local-definitions.json gives some definitions a template ("{2} \\text{ is a weak solution of }
    -\\Delta u + u = {1} ..."): the text between the numbered slots is the reading's own, and a
    letter in it (the u of the equation) is bound by the reading.  It introduces nothing on the
    page and is not a use on the page.  The constant comes from the leanref target and the fixed
    text from the data file; when the shown text is not that template filled in, nothing is
    skipped (None)."""
    global _TEMPLATES
    if _TEMPLATES is None:
        _TEMPLATES = {}
        base = os.path.join(os.environ.get("MFUTON_HOME", "."), "data/lean/lean-to-tex/apm-proofs")
        try:
            data = json.load(open(os.path.join(base, "local-definitions.json"), encoding="utf-8"))
        except (OSError, ValueError):
            data = {}
        for name, entry in data.items():
            if isinstance(entry, dict) and isinstance(entry.get("template"), str):
                _TEMPLATES[name] = [p.strip() for p in _SLOT.split(entry["template"])]
    pieces = _TEMPLATES.get(const_name)
    if not pieces or len(pieces) < 2:
        return None
    fills, at = [], 0
    for n, piece in enumerate(pieces):
        if not piece:
            start = at if n < len(pieces) - 1 else len(shown)
        elif n == len(pieces) - 1:
            start = shown.rfind(piece, at)
            if start < 0 or shown[start + len(piece):].strip() or not _balanced(shown[at:start]):
                return None
        else:
            # W14-CHKMISC K12: a piece is matched at brace depth 0 only: the "(" of the template's
            # {1}({2} - y) is not the "(" inside the nested \\leanref{\\operatorname{..}(v, \\varphi)}{..}
            start = shown.find(piece, at)
            while start >= 0 and not _balanced(shown[at:start]):
                start = shown.find(piece, start + 1)
            if start < 0:
                return None
        if n == 0:
            if shown[:start].strip():
                return None
        else:
            fills.append(shown[at:start])
        at = start + len(piece)
    return fills


_BIGOPS = r"\\(?:bigcup|bigcap|sum|prod|bigsqcup|bigoplus|lim|limsup|liminf|sup|inf|max|min|iSup|iInf|coprod|bigvee|bigwedge|int|oint|esssup)"
_REL = re.compile(r"\\in\b|\\notin|\\colon|:|=|\\subseteq|\\subset|\\le(?:q)?\b|\\ge(?:q)?\b|<|>|\\to\b|\\ne(?:q)?\b|\\mid")


def _math_segments(line, state):
    """Yield math text of a cleaned line; state tracks open \\[ and align across lines."""
    segs = []
    if state.get("align"):
        if "\\end{align" in line:
            state["align"] = False
            line = line.split("\\end{align", 1)[0]
        segs.append(line)
        return segs
    if "\\begin{align" in line:
        state["align"] = True
        rest = line.split("\\begin{align", 1)[1]
        rest = rest.split("}", 1)[1] if "}" in rest else ""
        if "\\end{align" in rest:
            state["align"] = False
            rest = rest.split("\\end{align", 1)[0]
        segs.append(rest)
        line = line.split("\\begin{align", 1)[0]
    if state.get("display"):
        if "\\]" in line:
            a, line = line.split("\\]", 1)
            segs.append(a)
            state["display"] = False
        else:
            segs.append(line)
            return segs
    for m in re.finditer(r"\\\((.*?)\\\)|\\\[(.*?)(\\\]|$)", line):
        if m.group(1) is not None:
            segs.append(m.group(1))
        else:
            segs.append(m.group(2))
            if m.group(3) == "":
                state["display"] = True
    return segs


_NOT_A_USE = (r"(?![A-Za-z])"
              r"(?!_\{?\\(?:bullet|ast|star|circ)\b)(?!_\{?\*)"   # x_\bullet, x_*: another name
              r"(?!_\{?[+-])")   # f_{+}, f_{-} (fplus, fminus): another name


def _display_rx(alts):
    # W5-B1INTRO (claude-24): `\\mathrm{d}` is the printer's integral differential, kept whole by
    # `_clean` only so `_bound_tokens` can read the integration variable after it; a local's display
    # is never the content of `\\mathrm{}` (every other `\\mathrm{...}` is already §).  Before this,
    # a declaration with any binder named `d` read each integral's differential as a use of it.
    rx = re.compile(r"(?<![A-Za-z\\])(?<!\\mathrm\{)(" + "|".join(re.escape(d) for d in alts) + r")" + _NOT_A_USE)
    return rx


# C^{1}, L^{p}: function classes.  W11-T91: the exponent may be a constant's symbol behind its
# leanref (C^{\leanref{\infty}{Top.top}}_{K}), which _clean has already reduced to "§".
_CLASS_NOTATION = re.compile(r"\^\{?\s*(?:(?:\d+|\\infty|p|k|q)\b|§)\s*\}?")


def _paren_binders(seg):
    """Contents of every balanced "( ... )" directly followed by \\mapsto, nested parentheses in
    the type allowed: "(s : S_{1}(0)) \\mapsto"."""
    out = []
    for i, ch in enumerate(seg):
        if ch != "(":
            continue
        depth = 0
        for j in range(i, len(seg)):
            if seg[j] == "(":
                depth += 1
            elif seg[j] == ")":
                depth -= 1
                if depth == 0:
                    if re.match(r"\s*\\mapsto", seg[j + 1:]) and ":" in seg[i + 1:j]:
                        out.append(seg[i + 1:j])
                    break
    return out


def _top_split(s):
    parts, depth, cur = [], 0, ""
    for ch in s:
        if ch in "({[":
            depth += 1
        elif ch in ")}]":
            depth -= 1
        if ch == "," and depth == 0:
            parts.append(cur); cur = ""
        else:
            cur += ch
    return parts + [cur]


def _bound_tokens(seg, rx):
    """Display tokens bound inside a formula segment."""
    bound = set()
    def toks(t):
        return {m.group(1) for m in rx.finditer(t)}
    sq = re.sub(r"\\[,;:!](?![A-Za-z])", " ", seg)  # spacing macros: "\exists!\, x" has a comma
    for m in re.finditer(r"\\(?:forall|exists!?|nexists)\s*(.*?)(,|$)", sq):
        head = m.group(1)
        r = _REL.search(head)
        if r:
            bound |= toks(head[:r.start()])
            if r.group(0).startswith("\\ne"):
                t = toks(head[r.end():])
                bound |= t
        else:
            bound |= toks(head)
    for m in re.finditer(_BIGOPS + r"\s*_([A-Za-z])(?![A-Za-z])", seg):
        bound |= toks(m.group(1))   # \bigcup_k (after _sub_norm)
    for m in re.finditer(_BIGOPS + r"\s*_\{", seg):
        sub, _ = _group(seg, m.end() - 1)
        r = _REL.search(sub)
        bound |= toks(sub[:r.start()] if r else sub)
    for m in re.finditer(r"(?:\\left)?\\\{\s*(.*?)(\\mid|\\in|:|\|)", seg):
        bound |= toks(m.group(1))
    # CHK-B11-notation-misreads (claude-22, pack 82): the printer's image set-builder (Set.image f E):
    # \{ f(x) \mid x \in E \} binds the names between \mid and \in
    for m in re.finditer(r"(?:\\left)?\\\{[^{}]*?\\mid\s*([^{}]*?)\s*\\in\b", seg):
        bound |= toks(m.group(1))
    for inner in _paren_binders(seg):
        for part in _top_split(inner):
            bound |= toks(part.split(":", 1)[0])
    for m in re.finditer(r"([^\s(),]+)\s*\\mapsto", seg):
        bound |= toks(m.group(1))
    for m in re.finditer(r"\\mathrm\{d\}\s*([A-Za-z\\][A-Za-z_{}0-9]*)|\\,\s*d\s*([A-Za-z])\b", seg):
        bound |= toks(m.group(0))
    for m in re.finditer(r"\\mathrm\{d\}\s*(?:\\?[A-Za-z]+|§)\s*((?:\([^()]*\)\s*)+)", seg):
        bound |= toks(re.findall(r"\(([^()]*)\)", m.group(1))[-1])   # d mu(2)(x): the last group
    for m in re.finditer(r"\)_\{\s*([^{}]*?)\s*(?:\\in\b|=|\})", seg):
        bound |= toks(m.group(1))   # family (D^{i})_{i \in N}
    for m in re.finditer(r"\\lambda\s*(.*?)(,|\.|\\mapsto)", seg):
        bound |= toks(m.group(1))
    # W14-B11L: the printer's derivative of a function literal, D[ body ]_{v = a}: v is bound in body
    for m in re.finditer(r"\\big\]_\{\s*([^{}=]*?)\s*=", seg):
        bound |= toks(m.group(1))
    # W14-B11L: integral against a scripted measure, d m_u(x), d vol^{2}(z): x is the variable
    for m in re.finditer(r"\\mathrm\{d\}\s*(?:\\?[A-Za-z]+|§)\s*(?:_\{?[^{}\s()]*\}?)?\s*(?:\^\{[^{}]*\})?\s*\(([^()]*)\)", seg):
        bound |= toks(m.group(1))
    # W14-B11L: a function literal on a pair, (a, a') \mapsto ...: both names are bound
    for m in re.finditer(r"\(([^()]*,[^()]*)\)\s*\\mapsto", seg):
        if ":" not in m.group(1):
            for part in _top_split(m.group(1)):
                bound |= toks(part)
    # W14-B11L: a limit read "F(n) -> g ... as n -> a": _clean marks \text{ as } with \x01
    for m in re.finditer(r"\x01\s*([^\s\\]+|\\[A-Za-z]+)\s*\\to", seg):
        bound |= toks(m.group(1))
    if not toks("\\Sigma"):
        # W11-T91 (ex): a sigma type "\Sigma x,\, B(x)" binds its variable for its body.  The
        # printer writes exactly one name between \Sigma and the comma; when a local is itself
        # displayed as \Sigma the form is not read as a binder.
        for m in re.finditer(r"\\Sigma\s+([^\s,]+),", seg):
            bound |= toks(m.group(1))
    return bound


_LEAD = re.compile(r"^(?:\\item\s+)?(?:Let|Fix|Take|Choose|Pick|Write|Set|Consider|We take)\b")
_INLINE_INTRO = re.compile(r"(?:^|[.:⟧]\s*)(?:Let|Fix|Take|Choose|Pick|Write|Set|Consider|We take)\s*$")
_BYDEF = re.compile(r"^(?:\\item\s+)?By definition,?\s*\\\(\s*\\leanref\{")


def _claim_forall_heads(line, segs, rx):
    """A claim heading "We claim / we show \\(\\forall x ..., P\\):" opens a block in which x is
    the claim's own variable: an outer x of the same name does not introduce it (m94J05
    eq_zero_of_second_deriv_zero: statement x, claim "forall x in [a, b], w(x) = w(a)")."""
    t = re.sub(r"\s*⟦\d+⟧\s*$", "", line.strip())
    if not t.endswith(":") or not segs:
        return set()
    seg = segs[-1].replace("\x00", " ")
    out = set()
    while True:
        m = re.match(r"\s*\\forall\s+([^,]*),(?:\\\s|\\;|\\,|\s)*", seg)
        if not m:
            break
        head = m.group(1)
        r = _REL.search(head)
        # W14-B11L: the claim's own variable z' (z^{\\prime}) is not the outer z: a token followed by
        # a prime is another name and does not hide z for the claim's block
        out |= {x.group(1) for x in rx.finditer(head[:r.start()] if r else head)
                if not re.match(r"\s*(?:'|\^\{\\prime)", (head[:r.start()] if r else head)[x.end():])}
        seg = seg[m.end():]
    return out


def _bydef_params(raw, rx):
    """'By definition, f(k, x) = ...' unfolds a definition at its own parameters: the names in
    the first leanref's display (the left-hand side) are the definition's formal parameters for
    this line.  (Text rule: the census record does not carry which binders an unfolding uses.)"""
    m = _BYDEF.match(raw.strip())
    if not m:
        return set()
    lhs, _ = _group(raw.strip(), m.end() - 1)
    # W14-LOST554 (claude-31): read the left-hand side in the line's own subscript form (o_{X} -> o_X),
    # as the displays are; a raw o_{X} never matched, so a subscripted parameter was not exempted
    return {t.group(1) for t in rx.finditer(_sub_norm(lhs))}


# W6-B1LAM (claude-26): a lemma's reading printed in a reason ("— by the fact that \(a < b\) implies
# \(a \neq b\)", "— since \((a, b) \subseteq (a, \infty)\)") is the reading table's text verbatim; its
# letters are the lemma's own variables, bound by the reading, not the record's locals.  Where a reading
# from the data files occurs WHOLE in a line, its math segments are not read for uses (a lone segment
# equal to a reading's \(n\) elsewhere in the line is still read).
_READING_FILES = ("citation-readings.json", "rewrite-readings.json", "claim-reasons.json", "simp-lemma-readings.json",
                  "definition-reason-readings.json")
_READINGS = None
_MATH = re.compile(r"\\\((.*?)\\\)")

# Mirror paper_proof_walk.render._linked_head_reading: these are exactly the
# data-owned leading connectives moved outside a reading's lemma link.
_LINKED_READING_LEADS = ("by ", "since ")


def _readings():
    """Every reading string with a math segment, longest first."""
    global _READINGS
    if _READINGS is None:
        out = set()
        base = os.path.join(os.environ.get("MFUTON_HOME", "."), "data/lean/lean-to-tex/apm-proofs")

        def strings(x):
            if isinstance(x, str):
                yield x
            elif isinstance(x, dict):
                for v in x.values():
                    yield from strings(v)
            elif isinstance(x, list):
                for v in x:
                    yield from strings(v)
        for f in _READING_FILES:
            try:
                data = json.load(open(os.path.join(base, f), encoding="utf-8"))
            except (OSError, ValueError):
                continue
            out.update(t for t in strings(data) if _MATH.search(t))
        # `_linked_head_reading` leaves a leading connective outside the
        # `\\leanref` label.  Mask the linked remainder as the same authored
        # reading, so its schematic variables are not mistaken for page locals.
        out.update(t[len(lead):] for t in tuple(out)
                   for lead in _LINKED_READING_LEADS if t.startswith(lead))
        _READINGS = sorted(out, key=len, reverse=True)
    return _READINGS


def _mask_readings(raw):
    """The line with the math segments of every whole reading it contains emptied."""
    for r in _readings():
        if r in raw:
            raw = raw.replace(r, _MATH.sub(r"\\(\\)", r))
    return _mask_cited_statements(raw)


_CITED_STATEMENT = " (\\("


def _mask_cited_statements(raw):
    """W14-CHKMISC K10: a library lemma cited with its statement, \\leanref{reading}{Lemma} (\\(S\\)),
    the form render._justification_phrase prints: S is the lemma's own statement over its own binders
    (rendered with the lemma's binder names), so its math is emptied like a reading's."""
    out, i = [], 0
    while True:
        j = raw.find("\\leanref{", i)
        if j < 0:
            break
        _a, k = _group(raw, j + len("\\leanref"))
        if k >= len(raw) or raw[k] != "{":
            out.append(raw[i:k]); i = k
            continue
        b, m = _group(raw, k)
        out.append(raw[i:m]); i = m
        if b.startswith("local:") or not raw.startswith(_CITED_STATEMENT, m):
            continue
        close = raw.find("\\))", m + len(_CITED_STATEMENT))
        if close < 0:
            continue
        out.append(" (\\(\\))")
        i = close + len("\\))")
    out.append(raw[i:])
    return "".join(out)


def _typed_binder_displays(expression):
    """Displays bound inside one typed formula (not its loose locals)."""
    from mfuton.lean.latex_pp import _expr
    out, stack, seen = set(), [expression] if expression is not None else [], set()
    while stack:
        e = stack.pop()
        if id(e) in seen:
            continue
        seen.add(id(e))
        if _expr.ctor_of(e) in _BINDER_CTORS:
            name = str(_expr.binder_name(e) or "")
            if not _is_internal(name):
                shown = _n2l(name)
                if shown:
                    out.add(_sub_norm(shown))
        try:
            stack.extend(c for c in e.children() if c is not None)
        except Exception:
            pass
    return out


def _typed_line_binders(row, const):
    """Printed sentence -> locals which that sentence's typed formula binds."""
    sentence = {}
    direction = {}
    named = {}
    try:
        import typed_flags
        import walk_once
        walked = walk_once.walk(row, typed_flags.constants)
    except Exception:
        walked = None
    except BaseException as ex:
        if type(ex).__name__ != "CheckTimeout":
            raise
        walked = None
    if walked:
        layouts, sentences = walked
        stack, seen = [s for layout in layouts for s in layout], set()
        while stack:
            step = stack.pop()
            if id(step) in seen:
                continue
            seen.add(id(step))
            text = sentences.get(id(step))
            if text:
                bound = set()
                for field in ("expr", "trans_result_expr"):
                    bound |= _typed_binder_displays(getattr(step, field, None))
                # A direction sentence may fuse lambdas immediately outside
                # its hypothesis into “suppose y ∈ ...”.  Those binders have
                # no standalone Step, but the typed direction Step records
                # them in its render scope.  They are bound on this sentence;
                # do not grant the same exemption to ordinary Steps, where a
                # missing scope introduction remains a B1 violation.
                if getattr(step, "kind", "") == "direction":
                    introduced = set()
                    for binding in getattr(step, "render_scope", ()) or ():
                        name = str(getattr(binding, "name", "") or "")
                        if not _is_internal(name):
                            shown = _n2l(name)
                            if shown:
                                introduced.add(_sub_norm(shown))
                    bound |= introduced
                    direction.setdefault(_sentence_key(str(text)), set()).update(introduced)
                sentence.setdefault(_sentence_key(str(text)), set()).update(bound)
                name = str(getattr(step, "name", "") or "")
                if name:
                    named.setdefault(name, set()).update(bound)
            stack.extend(getattr(step, "case_followups", None) or [])

    domains = {}
    from mfuton.lean.latex_pp import _expr
    e = getattr(const, "type_expression", None)
    while e is not None and _expr.ctor_of(e) == "forallE":
        name = str(_expr.binder_name(e) or "")
        if name:
            domains.setdefault(name, set()).update(
                _typed_binder_displays(_expr.binder_domain(e)))
        e = _expr.binder_body(e)
    for name, bound in named.items():
        domains.setdefault(name, set()).update(bound)
    return sentence, domains, direction


def check(row, const, constants):
    proof = row.get("proof") or ""
    if not proof.strip():
        return []
    if const is None or getattr(const, "value_expression", None) is None:
        return [{"reason": "unmeasured: no elaborated constant/value for the declaration", "anchor": ""}]
    decl = row["declaration"]
    disp = {}
    name_disp = {}  # every display a name produces: two locals (x0, x₀) may share one, and an
    for d, n in _local_displays(const, row.get("module")):  # introduction of either introduces it
        ds = [_sub_norm(d)]
        m = re.match(r"^([A-Za-z]|\\[A-Za-z]+)(\d+)$", d)
        if m:  # name_to_latex("L0") is "L0", the page prints L_{0}
            ds.append(_sub_norm(m.group(1) + "_{" + m.group(2) + "}"))
        for x in ds:
            disp.setdefault(x, n)
            name_disp.setdefault(n, set()).add(x)
    if not disp:
        return []
    # CHK-B11-notation-misreads (claude-22, pack 82): the printer writes a pair coordinate of a binder whose
    # reading is subscripted (Prod.fst tx, tx read t_{x}) as the reading with the index appended,
    # ApmPaperPrinter._proj_sub -> _attach_binder_subscript: t_{x,1}.  That token is a use of tx, not of the
    # locals t and x.  The coordinate is read as a use of tx, so tx's own scope still decides it (a
    # t_{x,1} where tx is not introduced is flagged as tx).  A display another local already owns stays its.
    # (The elaborated constant does not show the projection itself, so it is not a precondition here.)
    coords = {}   # coordinate display -> the display it is a coordinate of
    for d, n in _local_displays(const, row.get("module")):
        if n not in name_disp or "_" not in d:
            continue
        for idx in ("1", "2"):
            try:
                c = _sub_norm(_BinderReadings._attach_binder_subscript(d, idx))
            except Exception:
                continue
            if c not in disp:
                disp[c] = n
                coords[c] = _sub_norm(d)
    alts = sorted(disp, key=len, reverse=True)
    rx = _display_rx(alts)
    bare = _bare_constant_displays(const)
    sentence_binders, intro_domain_binders, direction_binders = _typed_line_binders(row, const)
    scopes = [{_sub_norm(d) for d in _statement_displays(const)}]
    hidden = [set()]   # per scope: names a claim heading's leading forall rebinds (shadowing)
    pending = set()
    state = {}
    hits = []
    reported = set()
    match_names = None   # W11-T91: names bound by a match arm's pattern, from the term
    chosen = None   # W11-T91: sentence -> choose Step, walked on the first Choose line
    for raw in proof.split("\n"):
        s = raw.strip()
        if s.startswith("\\begin{itemize}"):
            scopes.append(set())
            hidden.append(pending)
            pending = set()
            continue
        if s.startswith("\\end{itemize}"):
            if len(scopes) > 1:
                scopes.pop()
                hidden.pop()
            continue
        pending = set()
        line = _sub_norm(_clean(_mask_readings(raw), disp, None, decl))
        # anchors: intro marker followed by its math segment
        intro = set()
        intro_names = set()
        for m in re.finditer("\x00([^\x00]*)\x00", line):
            nm = m.group(1)
            intro_names.add(nm)
            ds = name_disp.get(nm) or {_sub_norm(_n2l(nm))}
            intro |= {d for d in ds if d}
        intro |= direction_binders.get(_sentence_key(s), set())
        lead = _LEAD.match(line.strip())
        segs = _math_segments(line, state)
        # W11-T91: a generated Choose line introduces its witness and nothing else.  The witness
        # symbol's subscripts are uses.  The names come from the choose Step (its name, and the
        # variables its sentence quantifies over: Step.choice_family), not from the TeX.  The
        # family's variables are bound for this line only.
        family = set()
        family_shown = set()
        step = None
        if _CHOOSE_LINE.match(s):
            if chosen is None:
                chosen = _choose_steps(row)
            step = chosen.get(_sentence_key(s))
        if step is not None:
            for nm in [str(getattr(step, "name", "") or "")]:
                intro |= {d for d in (name_disp.get(nm) or {_sub_norm(_n2l(nm))}) if d}
                # W11-T91 (ex): the witness symbol the choose Step generates (x' beside a local
                # x) is its own name wherever it is in scope; marked so a use can tell it apart
                # from a local display that starts it
                intro |= {_WITNESS + _sub_norm(_n2l(nm))} if nm and nm not in name_disp else set()
            for nm, shown, _type in getattr(step, "choice_family", ()) or ():
                family |= {d for d in (name_disp.get(str(nm)) or {_sub_norm(_n2l(str(nm)))}) if d}
                family.add(_sub_norm(str(shown)))
                family_shown.add(_sub_norm(str(shown)))
        elif True:
            # anchorless Let/Take: leading tokens of segments not preceded by an anchor, on a line
            # that starts with Let/Take, or right after an inline "Take"/"Let" (sentences of a
            # flattened sub-proof: "... It suffices to show P. Take \(a = w_x\).")
            for m in re.finditer(r"(\x00[^\x00]*\x00)?\s*\\\((.*?)\\\)", line):
                if m.group(1):
                    continue
                if not lead and not _INLINE_INTRO.search(line[:m.start()]):
                    continue
                seg = m.group(2)
                r = _REL.search(seg)
                intro |= {t.group(1) for t in rx.finditer(seg[:r.start()] if r else seg)}
        before = set()
        for sc_i, hd_i in zip(scopes, hidden):
            before = (before - hd_i) | sc_i
        pending = _claim_forall_heads(line, segs, rx)
        bydef = _bydef_params(raw, rx)
        in_scope = before | intro | bydef | family
        typed_here = set(sentence_binders.get(_sentence_key(s), ()))
        for nm in intro_names:
            typed_here |= intro_domain_binders.get(nm, set())
        # CHK-B11-gapmark-reflag (claude-22, pack 82): the printer already marked this line's B1.1 fallback
        # with \grammargap{B1.1}; the gap keeps the page unclean, so a use flag here counts it twice.
        # The line still introduces what it introduces (scopes below)
        for seg in (() if "\\grammargap{B1.1}" in raw else segs):
            seg_clean = seg.replace("\x00", " ")
            bound = _bound_tokens(seg_clean, rx)
            arms = _case_arms(seg_clean, rx) if "\\begin{cases}" in seg_clean else ()
            for t in rx.finditer(seg_clean):
                d = t.group(1)
                if arms and any(a <= t.start() < b and d in cond for a, b, cond in arms):
                    # W11-T91 (claude-16): a match arm's pattern variable is introduced by the arm's
                    # printed condition ("if n = k + 1"), for that arm's row only
                    if match_names is None:
                        match_names = {n for n, o in _origins(const).items() if "match" in o}
                    if disp[d] in match_names:
                        continue
                if any(seg_clean.startswith(f, t.start()) for f in family_shown):
                    continue  # W11-T91: q_k, a variable of this Choose line's family, not the local q
                if d in in_scope or d in bound or d in typed_here:
                    continue
                if d in coords and (coords[d] in in_scope or coords[d] in bound or coords[d] in typed_here):
                    continue  # CHK-B11-notation-misreads: t_{x,1}, a coordinate of t_{x} in scope
                if any(w.startswith(_WITNESS) and len(w) - 1 > len(d)
                       and seg_clean.startswith(w[1:], t.start())
                       and not seg_clean[t.start() + len(w) - 1:t.start() + len(w)].isalpha()
                       for w in in_scope):
                    continue  # W11-T91 (ex): x'_{z}, a chosen witness in scope, not the local x
                if d in bare:
                    continue  # Complex.I printed as a bare i
                if d in ("C", "L") and _CLASS_NOTATION.match(seg_clean, t.end()):
                    continue  # C^{1}, L^{p} name a function class, not the local C / L
                base = re.sub(r"(?:'+|\^\{\\prime+\})$", "", d)
                if base != d and (base in in_scope or base in bound):
                    continue  # f' read as the derivative of an introduced f
                key = (d, len(scopes))
                if key in reported:
                    continue
                reported.add(key)
                hits.append({"reason": f"uses {d} (local {disp[d]}) with no introduction in scope",
                             "anchor": raw.strip()[:200], "_local": disp[d]})
        scopes[-1] |= intro
    if hits:
        origins = _origins(const)
        named = _walk_names(row)
        for h in hits:
            n = h.pop("_local")
            o = next((k for k in _ORIGIN_ORDER if k in origins.get(n, ())), "unknown")
            w = "unknown" if named is None else ("step" if n in named else "no-step")
            h["reason"] += f", origin: {o}, walk: {w}"
    return hits


# ---------------------------------------------------------------- axes (SPLIT-B1)
_ORIGIN_ORDER = ("statement", "obtain", "let", "match", "lambda", "other")
_OBTAIN_ROOTS = ("Exists", "And", "Sigma", "PSigma", "Subtype")
_ELIMS = ("casesOn", "rec", "recOn", "elim")
_MATCH_ELIMS = ("casesOn", "rec", "recOn", "brecOn")


def _arm_origin(head):
    """Origin of a lambda passed as an argument to an application whose head is `head`."""
    from mfuton.lean.latex_pp import _expr
    if not _expr.is_const(head):
        return None
    name = str(_expr.const_name(head))
    parts = name.split(".")
    if name == "letFun":
        return "let"
    if len(parts) >= 2 and parts[-1] in _ELIMS and parts[-2] in _OBTAIN_ROOTS:
        return "obtain"
    if parts[-1] in _MATCH_ELIMS or any(p.startswith("match_") for p in parts):
        return "match"
    return None


def _origins(const):
    """name -> set of origins of its binders in the declaration's type and value."""
    from mfuton.lean.latex_pp import _expr
    out = {}

    def add(e, origin):
        n = str(_expr.binder_name(e) or "")
        if n:
            out.setdefault(n, set()).add(origin)

    t = getattr(const, "type_expression", None)
    if t is not None:
        # claude-16 review: only the type's LEADING binders are the statement's objects (the page
        # introduces them with Let/Suppose); a binder nested in a formula (a quantifier inside a
        # hypothesis or the conclusion) is bound by that formula: `other`.
        lead_ids = set()
        e = t
        while e is not None and _expr.ctor_of(e) == "forallE":
            lead_ids.add(id(e))
            e = _expr.binder_body(e)
        stack, seen = [t], set()
        while stack:
            e = stack.pop()
            if e is None or id(e) in seen:
                continue
            seen.add(id(e))
            if _expr.ctor_of(e) in _BINDER_CTORS:
                add(e, "statement" if id(e) in lead_ids else "other")
            try:
                stack.extend(c for c in e.children() if c is not None)
            except Exception:
                pass
    v = getattr(const, "value_expression", None)
    if v is None:
        return out
    # the value's leading lambdas introduce the type's leading binders
    lead = 0
    e = t
    while e is not None and _expr.ctor_of(e) == "forallE":
        lead += 1
        e = _expr.binder_body(e)
    stack, seen = [(v, "statement" if lead else None, lead)], set()
    while stack:
        e, chain, left = stack.pop()   # chain: origin of a lambda chain in progress
        if e is None or (id(e), chain) in seen:
            continue
        seen.add((id(e), chain))
        k = _expr.ctor_of(e)
        if k == "mdata":
            stack.append((_expr.mdata_child(e), chain, left))
            continue
        if k == "lam":
            o = chain or "lambda"
            add(e, o)
            nleft = left - 1 if o == "statement" else 0
            nxt = o if (o != "statement" or nleft > 0) else None
            stack.append((_expr.binder_domain(e), "other", 0))
            stack.append((_expr.binder_body(e), nxt, nleft))
            continue
        if k == "letE":
            add(e, "let")
            stack.append((_expr.let_value(e), None, 0))
            stack.append((_expr.binder_domain(e), "other", 0))
            stack.append((_expr.binder_body(e), None, 0))
            continue
        if k == "forallE":
            add(e, "other")
            stack.append((_expr.binder_domain(e), "other", 0))
            stack.append((_expr.binder_body(e), "other", 0))
            continue
        if k == "app":
            head, args = _expr.app_spine(e)
            arm = _arm_origin(head)
            stack.append((head, None, 0))
            for a, _bi in args:
                stack.append((a, arm, 0))
            continue
        try:
            stack.extend((c, None, 0) for c in e.children() if c is not None)
        except Exception:
            pass
    return out


def _case_arms(seg, rx):
    """(start, end, displays in the condition) for each row of a cases display in a math segment.

    A row is "value & condition"; the displays printed in its condition are what the row's own
    condition says about the arm ("if n = k + 1").  A row with no condition text binds nothing."""
    out = []
    a = seg.find("\\begin{cases}")
    b = seg.rfind("\\end{cases}")
    if a < 0 or b < a:
        return out
    at = a + len("\\begin{cases}")
    for row in seg[at:b].split("\\\\"):
        amp = row.rfind("&")
        if amp >= 0:
            out.append((at, at + len(row), {t.group(1) for t in rx.finditer(row[amp:])}))
        at += len(row) + 2
    return out


_CHOOSE_LINE = re.compile(r"^(?:\\item\s+)?(?:Choose\b|For every\b.*?, choose\b)")


_WITNESS = "\x01"   # prefix of a choose Step's witness symbol in the scope sets
_CHOSEN_SYMBOL = re.compile(r"(?:\bChoose|, choose) \\\((.*?) \\in ")


def _sentence_key(text):
    r"""The witness symbol a Choose line (or a choose Step's sentence) introduces.

    The symbol is generated by the printer, one per choice on a page, and is not touched by the
    page's later symbol substitutions (the rest of the sentence is: \mathrm{rep} becomes \rho).
    A line with no such symbol is keyed by its whole text without list marker and fact label."""
    t = re.sub(r"^\\item\s+", "", text.strip())
    m = _CHOSEN_SYMBOL.search(t)
    if m:
        return "symbol:" + _sub_norm(m.group(1).strip())
    return re.sub(r"\s*⟦\d+⟧\s*$", "", t)


def _choose_steps(row):
    """The record's generated choose Steps by their sentence ({} when the walk fails)."""
    try:
        import typed_flags
        import walk_once
        walked = walk_once.walk(row, typed_flags.constants)
    except Exception:
        return {}
    except BaseException as ex:
        if type(ex).__name__ != "CheckTimeout":
            raise
        return {}
    if not walked:
        return {}
    layouts, sentences = walked
    out, stack, seen = {}, [s for steps in layouts for s in steps], set()
    while stack:
        st = stack.pop()
        if id(st) in seen:
            continue
        seen.add(id(st))
        if getattr(st, "kind", "") == "choose" and sentences.get(id(st)):
            out.setdefault(_sentence_key(str(sentences[id(st)])), st)
        stack.extend(getattr(st, "case_followups", None) or [])
    return out


def _walk_names(row):
    """Names of every Step of the record's walk, or None when the walk fails."""
    try:
        import typed_flags
        import walk_once
        walked = walk_once.walk(row, typed_flags.constants)
    except Exception:
        return None
    except BaseException as ex:  # the runner's CheckTimeout: the axis is unknown, the flags stand
        if type(ex).__name__ != "CheckTimeout":
            raise
        return None
    if not walked:
        return None
    names, stack = set(), [s for steps in walked[0] for s in steps]
    seen = set()
    while stack:
        s = stack.pop()
        if id(s) in seen:
            continue
        seen.add(id(s))
        if getattr(s, "name", ""):
            names.add(str(s.name))
        stack.extend(getattr(s, "case_followups", None) or [])
    return names
