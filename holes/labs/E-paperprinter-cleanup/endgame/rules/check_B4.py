"""B4 census check (claude-29, packet W10-B4): a definition introduces a new object.

Sub-rule B4.1 (SUBRULES.md): what a Define names is not a literal, a cast or anonymous
constructor of one, or a variable in scope.  GRAMMAR.md's first case: a97J06 "Define γ = 2".

What it decides.  Every `Define` line that carries the printer's typed anchor
`\\leanref{}{local:<decl>:<name>}` is looked up among the `letE` binders named <name> in the
declaration's elaborated terms (type_expression and value_expression), as check_B2 does.  The let
VALUE is classed on the term alone:
  literal   a raw literal; `OfNat.ofNat` of one; `Neg.neg` of a literal-class value; a value cast
            (CASTS below, at its full arity) of a literal-class value; a constructor application
            whose only explicit non-proof argument is literal-class (an anonymous constructor
            `⟨2, _⟩`).
  variable  a bound or free variable; a value cast or such a constructor of one.
  (none)    anything else: the Define introduces a new object.
Violations:
  B4-literal   every let of the name has a literal-class value: "Define γ = 2".
  B4-variable  every let of the name has a variable-class value, and check_B2's alias test does not
               already flag the line (B2-alias, sub-rule B2.4, takes the bare variable and the
               one-argument wrapper printed as a bare name; this reason takes what is left, so an
               occurrence gets one flag).
A line the printer already printed as the B4.1 gap (`\\grammargap{B4.1}{…}` in place of the word
Define) is not a Define line and is not flagged: the gap is the grammar's answer where no form is
admitted, and G counts it.
Unmeasured: no elaborated constant; a Define anchor whose name binds no let in the terms; a name
with several lets whose values are not all of one class, unless the render's Define evidence joins
the line to one let (its anchor lies in exactly one Define step's sentence span, and that step's
typed `binding_path` resolves to a let of the name); then only that let is classified.  A constructor is recognised by its declaration kind in the module's constants or the
census library (MFUTON_TYPED_TEST_LIBRARY); a head constant in neither is not a constructor.

Cost: one pass over each term to index the lets; no walk.  Page text is used only to find the
Define lines.

The classes follow the printer's `term_walk._introduces_no_new_object` (GEN-EXT) so that the check
finds the Defines the printer's test is not applied to (a Define with a case phrase or a custom
sentence, a walk policy other than apm-paper) and those its test misses.  CASTS repeats the
printer's value-cast table (paper_walk.ApmPaperPrinter._data_let_cast); a cast missing from both
is a miss of both.

Misses:
  * a Define printed without a local anchor;
  * a literal reached through a cast outside CASTS, through a constructor absent from the module
    and the census library, or through a definition that unfolds to one;
  * a value that is an object the page already names by a compound term (`Define A = f(x)` after
    f(x) has been used): "already named" is decided only for variables;
  * shadowed names with lets of different classes (unmeasured, above).
"""
import os
import re

RULE = "B4"

_ANCHOR = re.compile(r"\\leanref\{\}\{local:([^{}]*):([^{}:]*)\}")

#: value casts by constant name -> full arity (the cast value is the last argument)
CASTS = {
    "ENNReal.ofReal": 1, "Complex.ofReal": 1, "NNReal.toReal": 1, "ENNReal.ofNNReal": 1,
    "Nat.cast": 3, "Int.cast": 3, "Rat.cast": 3, "Fin.val": 2, "Subtype.val": 3,
}

_LIB = {}


def _library():
    if "lib" not in _LIB:
        lib = None
        path = os.environ.get("MFUTON_TYPED_TEST_LIBRARY")
        if path:
            try:
                from pathlib import Path
                from mfuton.lean.blueprint_render.library_statements import LibraryStatements
                lib = LibraryStatements(Path(path))
            except Exception:
                lib = None
        _LIB["lib"] = lib
    return _LIB["lib"]


def _strip(e):
    from mfuton.lean.latex_pp import _expr
    while e is not None and _expr.ctor_of(e) == "mdata":
        e = _expr.mdata_child(e)
    return e


def _ctor(e):
    from mfuton.lean.latex_pp import _expr
    return _expr.ctor_of(e) if e is not None else ""


def _is_constructor(name, table):
    """True / False from the declaration kind, None when the constant is in neither table."""
    ci = table.get(name) if table else None
    if ci is None:
        lib = _library()
        ci = lib.get(name) if lib is not None else None
    if ci is None:
        return None
    return getattr(ci, "declaration_kind", "") == "constructor"


def classify(v, table, depth=0):
    """"literal", "variable", or None (a new object)."""
    from mfuton.lean.latex_pp import _expr
    v = _strip(v)
    c = _ctor(v)
    if c == "lit":
        return "literal"
    if c in ("bvar", "fvar"):
        return "variable"
    if c != "app" or depth > 8:
        return None
    head = _strip(_expr.app_head(v))
    if _ctor(head) != "const":
        return None
    name = _expr.const_name(head)
    args = list(_expr.app_args(v))
    if name == "OfNat.ofNat":
        return "literal" if any(_ctor(_strip(a)) == "lit" for a in args) else None
    if name == "Neg.neg" and args:
        inner = _strip(args[-1])
        if _ctor(inner) in ("bvar", "fvar"):
            return None            # -x is a new object
        return classify(inner, table, depth + 1)
    if CASTS.get(name) == len(args):
        return classify(args[-1], table, depth + 1)
    # A head constant in neither the module nor the census library is taken as not a constructor,
    # as the printer's own lookup takes it (584 Defines at ci-da8add3ff have such a head, e.g.
    # Real.conjExponent, Set.ordConnectedProj: functions).  A constructor missing from both tables
    # is a miss, never a false flag.
    if _is_constructor(name, table):
        infos = _expr.app_arg_binder_ordinals(v)
        data = [a for a, bi in zip(args, infos)
                if _expr.binder_info_is_explicit(bi) and _expr.is_proof(a) is not True]
        if len(data) == 1:
            return classify(data[0], table, depth + 1)
    return None


def _lets(const):
    """letE nodes by binder name, over the constant's type and value."""
    lets, seen = {}, set()
    stack = [getattr(const, f, None) for f in ("type_expression", "value_expression")]
    while stack:
        e = stack.pop()
        if e is None or id(e) in seen:
            continue
        seen.add(id(e))
        b = e.binding
        if b is not None and b.kind == "let":
            lets.setdefault(b.name.dotted() if b.name is not None else "", []).append(e)
        if e.function is not None:
            stack.append(e.function)
        stack.extend(a for a in (e.arguments or ()) if a is not None)
    return lets


_TOKEN = re.compile(r"^\\?[A-Za-z]+(?:_\{[^{}()]*\}|_[A-Za-z0-9])?(?:\^\{\\prime\}|')?$")


def _rhs_of_define(text, end_of_anchor):
    m = re.match(r"\\\(((?:(?!\\\)).)*?) = ((?:(?!\\\)).)*)\\\)", text[end_of_anchor:end_of_anchor + 600], re.S)
    if not m:
        return ""
    rhs = m.group(2)
    for _ in range(6):
        rhs = re.sub(r"\\leanref\{((?:[^{}]|\{[^{}]*\})*)\}\{[^{}]*\}", r"\1", rhs)
    return rhs.strip()


def _b2_alias(v, rhs):
    """check_B2's `_is_alias_value`, repeated so the two checks do not flag one line twice."""
    from mfuton.lean.latex_pp import _expr
    v = _strip(v)
    if _ctor(v) in ("bvar", "fvar"):
        return True
    if not _TOKEN.match(rhs or ""):
        return False
    if _ctor(v) != "app" or _ctor(_expr.app_head(v)) != "const":
        return False
    args = _expr.app_args(v)
    infos = _expr.app_arg_binder_ordinals(v)
    explicit = [a for a, bi in zip(args, infos) if _expr.binder_info_is_explicit(bi)]
    return len(explicit) == 1 and _ctor(_strip(explicit[0])) in ("bvar", "fvar")


def _joined_let(row, const, name, at):
    """The one let this printed Define line belongs to, from the render's typed evidence.

    The render records, per Define step, the span of its own sentence in the proof and the
    structural path from the declaration value to its letE (`binding_path`).  A Define line
    whose anchor lies in exactly one such span is decided on that binder alone, so two
    shadowed lets of one name no longer have to agree.  No evidence, or a path that does
    not resolve to a let of this name, falls back to the name lookup (unchanged).
    """
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk
    from mfuton.lean.latex_pp import _expr
    steps = row.get("steps")
    defines = steps.get("defines") if isinstance(steps, dict) else None
    owners = [d for d in defines or ()
              if d.get("span") and d["span"][0] <= at < d["span"][1]]
    if len(owners) != 1:
        return []
    path = owners[0].get("binding_path") or []
    if not path or path[0] != "value":
        return []
    resolve = getattr(term_walk, "expression_at_path", None)   # mfuton trees before c16-V3 lack it
    if resolve is None:
        return []
    node = resolve(const.value_expression, path[1:])
    if node is None or _expr.ctor_of(node) != "letE" or _expr.binder_name(node) != name:
        return []
    return [node]


def check(row, const, constants):
    from mfuton.lean.latex_pp import _expr
    text = row.get("proof") or ""
    decl = row.get("declaration")
    lines = []
    for m in _ANCHOR.finditer(text):
        if m.group(1) != decl or m.group(2) in ("this", ""):
            continue
        start = text.rfind("\n", 0, m.start()) + 1
        lead = re.sub(r"^\\item\s*", "", text[start:m.start()].strip())
        if lead.endswith("Define"):
            end = text.find("\n", m.end())
            lines.append((m, text[start:(len(text) if end < 0 else end)][:200]))
    if not lines:
        return []
    if const is None or getattr(const, "value_expression", None) is None:
        return [{"reason": "unmeasured: no elaborated constant", "anchor": ""}]
    lets = _lets(const)
    table = constants(row["module"])
    hits, unmeasured, seen = [], [], set()
    for m, anchor in lines:
        name = m.group(2)
        if name in seen:          # a restated Define is B2.5; one B4 flag per name
            continue
        seen.add(name)
        nodes = _joined_let(row, const, name, m.start()) or lets.get(name, [])
        if not nodes:
            unmeasured.append({"reason": f"unmeasured: Define {name} binds no let in the terms", "anchor": anchor})
            continue
        values = [_expr.let_value(n) for n in nodes]
        classes = {classify(v, table) for v in values}
        if classes == {None}:
            continue
        if len(classes) > 1:
            unmeasured.append({"reason": f"unmeasured: Define {name}: {len(nodes)} lets named {name}, not all of one class", "anchor": anchor})
            continue
        cls = next(iter(classes))
        if cls == "literal":
            hits.append({"reason": f"B4-literal: Define {name} names a literal (its let value is a numeral, or a cast or constructor of one)", "anchor": anchor})
        elif cls == "variable":
            rhs = _rhs_of_define(text, m.end())
            if not any(_b2_alias(v, rhs) for v in values):
                hits.append({"reason": f"B4-variable: Define {name} names a variable already in scope (its let value is a cast or constructor of one)", "anchor": anchor})
    return hits + unmeasured
