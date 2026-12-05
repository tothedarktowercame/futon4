"""R2: the reason printed for a step is what justifies it (claude-22, 2026-11-27).

Decided for FACT sentences: "We have \\leanref{}{local:<decl>:<NAME>}\\(P\\) ... <reason>", where NAME is
a have/let binder of the declaration's typed proof term.  The step's typed proof is that binder's
value.  Its uses are the local facts (bound variables escaping the value, named by the binder stack)
and the constants it mentions.  The reason is resolved on the page: "(n)" -> the local name whose
anchor carries tag n (⟦n⟧ on its line, or "(n)" after its statement), "\\leanref{Lemma k}{C}" -> C.

Violations:
  * "by (n)" / "using (n)" where the name of (n) is not used by the value;
  * "this is (n)" where the value is not (n) by paper_proof_walk.restated.restates, the predicate the
    printer uses to choose that form (R22-1): its head is not (n), or it is rewritten along another fact
    the page shows (tagged or not), or along a module lemma, or, headed elsewhere, it uses a fact other
    than (n) as a proof (library rewriting and transport are allowed: an unnamed library rewrite is R1);
  * hidden intermediaries (have binders the page never anchors) count as what they were built from;
  * "by Lemma k" where the value never mentions that constant.
  * "by definition of X" where the value's proof sub-terms use lemmas other than transport plumbing
    and X's own equation lemmas (the equation-lemma test goes partly by name: heuristic).
Text is used only to locate sentences and to resolve tags; the decision is on the typed value.
Not decided (and not flagged): closers, displayed-chain rows, step-kind reasons ("by transitivity",
"algebra").  Traversals are memoised: one binder scan per (module, declaration), one use scan and
one proof-head scan per fact value (the constants live in typed_flags' cache, so ids are stable).  A fact sentence whose binder or tag cannot be found
returns "unmeasured".
"""
import re

from mfuton.lean.latex_pp import _expr
from mfuton.lean.blueprint_render.paper_proof_walk import restated as _restated
from mfuton.lean.blueprint_render.paper_proof_walk import uses as _uses_mod

RULE = "R2"

ANCHOR = re.compile(r"\\leanref\{\}\{local:([^}]*)\}")
TAG = re.compile(r"⟦(\d+)⟧")
#: inline math: a "(2)" inside \( v(2) \) is an argument, not a citation
MATH = re.compile(r"\\\(.*?\\\)")
PAREN_TAG = re.compile(r"\\\) \((\d+)\)")
FACT = re.compile(r"^(?:\\item )?We have \\leanref\{\}\{local:([^}]*)\}")
LEMMA = re.compile(r"\\leanref\{Lemma \d+\}\{([^}]*)\}")


def _children(e):
    """(child, binders pushed) pairs for a generic traversal."""
    c = _expr.ctor_of(e)
    if c in ("lam", "forallE"):
        return [(_expr.binder_domain(e), None), (_expr.binder_body(e), _expr.binder_name(e) or "_")]
    if c == "letE":
        return [(_expr.binder_domain(e), None), (_expr.let_value(e), None),
                (_expr.binder_body(e), _expr.binder_name(e) or "_")]
    if c == "mdata":
        return [(_expr.mdata_child(e), None)]
    if c == "proj":
        return [(_expr.proj_struct(e), None)]
    if c == "app":
        head, args = _expr.app_spine(e)
        out = [] if _expr.ctor_of(head) in ("const", "bvar") else [(head, None)]
        return out + [(a, None) for a, _bi in args]
    return []


_BIND_CACHE, _USE_CACHE, _HEAD_CACHE = {}, {}, {}


def _bindings_cached(key, value):
    got = _BIND_CACHE.get(key)
    if got is None or got[0] is not value:
        got = _BIND_CACHE[key] = (value, _bindings(value))
    return got[1]


def _uses_cached(value, names):
    k = (id(value), names)
    got = _USE_CACHE.get(k)
    if got is None or got[0] is not value:
        got = _USE_CACHE[k] = (value, _uses(value, names))
    return got[1]


def _proof_heads_cached(value):
    got = _HEAD_CACHE.get(id(value))
    if got is None or got[0] is not value:
        got = _HEAD_CACHE[id(value)] = (value, _proof_heads(value))
    return got[1]


TYPES_KEY = "\0types"


def _bindings(value):
    """name -> list of (fact value, binder stack at the value): letE binders and letFun continuations."""
    found = {}
    types = {}  # name -> (statement, binder stack): read only for witness provenance
    found[TYPES_KEY] = types
    seen = {}  # shared sub-terms: visit each (node, binder stack) once; values keep ids alive

    def visit(e, names):
        work = [(e, names)]
        while work:
            x, nm = work.pop()
            if (id(x), nm) in seen:
                continue
            seen[(id(x), nm)] = x
            c = _expr.ctor_of(x)
            if c == "letE":
                found.setdefault(_expr.binder_name(x), []).append((_expr.let_value(x), nm))
                types.setdefault(_expr.binder_name(x), []).append((_expr.binder_domain(x), nm))
            elif c == "app":
                head, args = _expr.app_spine(x)
                if (_expr.ctor_of(head) == "const" and _expr.const_name(head) == "letFun"
                        and len(args) >= 4 and _expr.ctor_of(args[3][0]) == "lam"):
                    found.setdefault(_expr.binder_name(args[3][0]), []).append((args[2][0], nm))
                    types.setdefault(_expr.binder_name(args[3][0]), []).append((args[0][0], nm))
            for child, pushed in _children(x):
                work.append((child, nm + (pushed,) if pushed is not None else nm))
    visit(value, ())
    return found


def _uses(value, names):
    """Local names (outside the value) and constants the value mentions."""
    locs, consts = set(), set()
    work = [(value, 0)]
    seen = {}  # values keep the nodes alive, so ids are not reused
    while work:
        x, d = work.pop()
        if (id(x), d) in seen:
            continue
        seen[(id(x), d)] = x
        c = _expr.ctor_of(x)
        if c == "bvar":
            i = _expr.bvar_index(x)
            if i >= d and i - d < len(names):
                locs.add(names[-(i - d + 1)])
            continue
        if c == "const":
            consts.add(_expr.const_name(x))
            continue
        if c == "app":
            head, _args = _expr.app_spine(x)
            hc = _expr.ctor_of(head)
            if hc == "const":
                consts.add(_expr.const_name(head))
            elif hc == "bvar":
                i = _expr.bvar_index(head)
                if i >= d and i - d < len(names):
                    locs.add(names[-(i - d + 1)])
        for child, pushed in _children(x):
            work.append((child, d + (1 if pushed is not None else 0)))
    return locs, consts


def _head_local(value, names):
    """The local fact a value IS (possibly applied / under lambdas), or None."""
    x, d = value, 0
    while _expr.ctor_of(x) in ("lam", "mdata"):
        if _expr.ctor_of(x) == "lam":
            x, d = _expr.binder_body(x), d + 1
        else:
            x = _expr.mdata_child(x)
    head = _expr.app_spine(x)[0] if _expr.ctor_of(x) == "app" else x
    if (_expr.ctor_of(head) == "const"
            and _expr.const_name(head) in ("congrArg", "congrFun", "congrArg'", "congrFun'")):
        # the fact (n) evaluated at a point / under a function: still "(n)" on paper
        for a, _bi in _expr.app_spine(x)[1]:
            a = _expr.mdata_child(a) if _expr.ctor_of(a) == "mdata" else a
            if _expr.ctor_of(a) == "bvar":
                i = _expr.bvar_index(a)
                if i >= d and i - d < len(names):
                    return names[-(i - d + 1)]
    if _expr.ctor_of(head) == "mdata":
        head = _expr.mdata_child(head)
    if _expr.ctor_of(head) == "bvar":
        i = _expr.bvar_index(head)
        if i >= d and i - d < len(names):
            return names[-(i - d + 1)]
    return None


def _expanded(locs, binds, shown, depth=0, seen=None):
    """Local uses with hidden intermediaries replaced by their own uses.

    A have/let binder the page never anchors (not "local:<decl>:<name>}" anywhere) is invisible to the
    reader; a step that uses it really rests on whatever it was built from.  E.g. a00J01-style
    `hαeval := hα.eval` (hidden) used by `minpoly.eq_of_irreducible hP hαeval`: "by (1) and (2)" with
    (2) = hα is honest."""
    seen = set() if seen is None else seen
    out = set()
    for n in locs:
        if n in shown or n not in binds or n in seen or depth > 6:
            out.add(n)
            continue
        seen.add(n)
        for v, nm in binds[n]:
            out |= _expanded(_uses_cached(v, nm)[0], binds, shown, depth + 1, seen)
    return out


#: compiler/tactic-made constants (simp sets, equation lemmas, match/proof auxiliaries): never a "Lemma k"
AUX_LEMMA = re.compile(r"\._(proof|simp|auxLemma|unfold)_|\.(eq_\d+|eq_def|match_\d+|proof_\d+)$|\._@\.")


_INNER_CACHE = {}


def _inner_names(value):
    """Names of binders inside the value (an obtain / intro within the step's own proof)."""
    got = _INNER_CACHE.get(id(value))
    if got is None or got[0] is not value:
        names, work, seen = set(), [value], {}
        while work:
            x = work.pop()
            if id(x) in seen:
                continue
            seen[id(x)] = x
            for child, pushed in _children(x):
                if pushed is not None:
                    names.add(pushed)
                work.append(child)
        got = _INNER_CACHE[id(value)] = (value, names)
    return got[1]


def _internal(name):
    return "._@." in name or "_hyg" in name


def _module_lemmas(consts, module_constants, decl):
    """Constants the value mentions that are theorems of the module (cited on paper as "Lemma k")."""
    out = set()
    for n in consts:
        k = module_constants.get(n)
        if (k is not None and n != decl and not AUX_LEMMA.search(n)
                and _expr.is_prop(k.type_expression) is True):
            out.add(n)
    return out


def _scope(nm, binds, shown, tagged, mod_consts, decl):
    """R22-1: this record's naming of a value's locals, for paper_proof_walk.restated."""
    nm = tuple(nm)

    def key(i):
        return nm[-(i + 1)] if 0 <= i < len(nm) else None

    def expand(keys):
        out = set()
        for n in keys:
            if n in shown or n not in binds:
                out.add(n)
            else:
                for v, vn in binds[n]:
                    out |= _expanded_proofs(v, vn, binds, shown)
        return sorted(out)

    def alias(k):
        if k in shown or k not in binds:
            return None
        av, anm = binds[k][0]
        return av, _scope(anm, binds, shown, tagged, mod_consts, decl)

    return _restated.Scope(key=key, expand=expand, alias=alias, tagged=lambda k: k in tagged or k in shown,
                           module_lemma=lambda n: bool(_module_lemmas({n}, mod_consts, decl)))


_PLOC_CACHE = {}


def _proof_locals(value, names):
    """Outer local names the value uses AS PROOFS (a bvar occurrence, or a bvar-headed application, whose
    node is a proof): hypotheses and facts, not data variables."""
    k = (id(value), names)
    got = _PLOC_CACHE.get(k)
    if got is not None and got[0] is value:
        return got[1]
    out, work, seen = set(), [(value, 0)], {}
    while work:
        x, d = work.pop()
        if (id(x), d) in seen:
            continue
        seen[(id(x), d)] = x
        c = _expr.ctor_of(x)
        b = None
        if c == "bvar":
            b = x
        elif c == "app":
            h = _expr.app_spine(x)[0]
            if _expr.ctor_of(h) == "bvar":
                b = h
        if b is not None and _expr.is_proof(x) is True:
            i = _expr.bvar_index(b)
            if i >= d and i - d < len(names):
                out.add(names[-(i - d + 1)])
        if c == "bvar":
            continue
        for child, pushed in _children(x):
            work.append((child, d + (1 if pushed is not None else 0)))
    _PLOC_CACHE[k] = (value, out)
    return out


def _expanded_proofs(value, names, binds, shown, depth=0):
    """Proof locals of the value, hidden intermediaries replaced by their own proof locals."""
    out = set()
    for n in _proof_locals(value, names):
        if n in shown or n not in binds or depth > 6:
            out.add(n)
            continue
        for v, nm in binds[n]:
            out |= _expanded_proofs(v, nm, binds, shown, depth + 1)
    return out


def _defined_name(reason):
    """The X of "by definition of X": the constant of a \\leanref in the clause, else a word of two or more
    letters in braces (\\operatorname{sinc}), else unnamed ("" -- equation-lemma-like names are accepted).
    A one-letter brace (the p of L^{p}) is notation, not the defined object."""
    m = re.findall(r"\\leanref\{[^{}]*(?:\{[^{}]*\}[^{}]*)*\}\{([^{}]+)\}", reason)
    if m:
        return m[-1]
    words = [w for w in re.findall(r"\{([A-Za-z_][^{}\\]*)\}", reason) if len(w) >= 2]
    return words[-1] if words else ""


def _tag_names(proof, decl):
    """tag number -> local name: the first ⟦n⟧ or "\\) (n)" after an anchor, before the next anchor."""
    tags = {}
    for line in proof.split("\n"):
        anchors = [(m.start(), m.group(1)) for m in ANCHOR.finditer(line)]
        for k, (pos, ref) in enumerate(anchors):
            end = anchors[k + 1][0] if k + 1 < len(anchors) else len(line)
            seg = line[pos:end]
            name = ref.split(":")[-1]
            found = [(m.start(), m.group(1)) for m in TAG.finditer(seg)]
            found += [(m.start(), m.group(1)) for m in PAREN_TAG.finditer(seg)]
            if found:
                tags.setdefault(min(found)[1], name)
    return tags


#: proof constants that transport or unfold, not reasons of their own
PLUMBING = {"Eq.mpr", "Eq.mp", "id", "congrArg", "congrFun", "congr", "Eq.refl", "rfl", "Eq.trans",
            "Eq.symm", "of_eq_true", "eq_self", "propext", "Iff.rfl", "Iff.refl", "Eq.ndrec", "Eq.rec",
            "cast", "Eq.subst", "eq_true", "Eq.casesOn", "letFun", "trivial", "True.intro", "of_eq_false",
            "eq_false", "And.intro", "congrFun'", "congrArg'", "Iff.mpr", "Iff.mp", "Eq.mpr_prop", "Eq.mpr_not", "implies_congr", "forall_congr"}


def _proof_heads(value):
    """Names of constants heading proof sub-terms of the value, outside instance arguments."""
    out = set()
    work = [value]
    seen = {}  # values keep the nodes alive, so ids are not reused
    while work:
        x = work.pop()
        if id(x) in seen:
            continue
        seen[id(x)] = x
        c = _expr.ctor_of(x)
        if c in ("app", "const") and _expr.is_proof(x) is True:
            head = _expr.app_spine(x)[0] if c == "app" else x
            if _expr.ctor_of(head) == "const":
                name = _expr.const_name(head)
                tail = name.split(".")[-1]
                if not (tail.startswith("inst") or re.match(r"to[A-Z]", tail)):
                    out.add(name)
        if c == "app":
            head, args = _expr.app_spine(x)
            if _expr.ctor_of(head) not in ("const", "bvar"):
                work.append(head)
            for a, bi in args:
                if _expr.binder_info_name(bi) != "instImplicit":
                    work.append(a)
            continue
        for child, _p in _children(x):
            work.append(child)
    return out


#: symmetry of a distance or norm: the same quantity read the other way round, not a reason of its own
#: (t94A08 hρr "ρ < r, by definition of the distance, using (12)" rests on mem_ball + dist_comm)
SYMMETRY = {"dist_comm", "edist_comm", "nndist_comm", "norm_sub_rev", "nnnorm_sub_rev", "enorm_sub_rev"}


def _definition_lemma(name, defined):
    """An equation lemma of the defined constant: its own name, X.eq_def/eq_1, or <last>_def/_eq_...

    With no constant named, also a defining equation stated on application, <word>_apply[_<word>]
    (`Equiv.swap_apply_right`, t01A01 "by definition of the transposition"; not
    `ContDiff.continuous_fderiv_apply`), or on membership, mem_<word> (`Metric.mem_ball`).  By name:
    heuristic, like the rest of this test."""
    if name.split(".")[-1] in SYMMETRY:
        return True
    if not defined:  # the reason names no constant: accept equation-lemma-like names only
        tail = name.split(".")[-1]
        return ("def" in tail or "_eq" in tail or tail.startswith("eq_")
                or re.fullmatch(r"[a-z]+_apply(_[a-z]+)?|mem_[A-Za-z]+", tail) is not None)
    last = defined.split(".")[-1]
    tail = name.split(".")[-1]
    return (name == defined or name.startswith(defined + ".") or tail.startswith(last)
            or tail.endswith("_def") and last in tail)


def _reason(line):
    """The reason clause of a fact sentence (after its statement), or ''."""
    m = re.search(r"\\\)(?:\s*⟦\d+⟧)?\s*(— .*|, by .*|, using .*)$", line)
    return m.group(1) if m else ""


# CHK-nested-connective-citation (claude-22, pack 82): a citation's reading that itself starts with a connective,
# printed after the sentence's own connective, reads "by since the summands agree" / "by by linearity of the
# integral".  The reason clause then has two connectives; whatever the step, that reason is misprinted.  The
# reading is the \leanref's first argument (the printed text of a citation-readings entry), checked on every line.
_CONNECTIVE = r"(?:by|since|as|because|using|from|via|hence|thus|so|therefore)"
_NESTED_CONNECTIVE = re.compile(r"\b(by|using|since|from)\s+\\leanref\{\s*(" + _CONNECTIVE + r")\b")


def _nested_connectives(proof):
    hits = []
    for line in proof.split("\n"):
        for m in _NESTED_CONNECTIVE.finditer(line):
            hits.append({"reason": f"citation reading starts with a connective: '{m.group(1)} {m.group(2)} ...'",
                         "anchor": line.strip()[:200]})
    return hits


def check(row, const, constants):
    return _nested_connectives(row.get("proof") or "") + _check_facts(row, const, constants)


ARGUMENT_CLAIM = re.compile(r"^\\item We claim \\\(.*\\\): ⟦(\d+)⟧$")


def _argument_claim_tags(proof):
    """Tags of the page's argument claims: an unanchored numbered "We claim \\(P\\): ⟦n⟧" with a
    block (Q526 D3; render prints a fact's argument claim before the fact, aunk04 hsum)."""
    lines = proof.split("\n")
    return {m.group(1) for k, ln in enumerate(lines)
            if (m := ARGUMENT_CLAIM.match(ln)) and not ANCHOR.search(ln)
            and k + 1 < len(lines) and lines[k + 1].startswith("\\begin{itemize}")}


def _applies_to_lambda(value):
    """The typed value applies a theorem (a constant outside PLUMBING) to a proof lambda, reached
    through mdata and PLUMBING applications only."""
    todo, seen = [value], 0
    while todo and seen < 200:
        e, seen = todo.pop(), seen + 1
        c = _expr.ctor_of(e)
        if c == "mdata":
            todo.append(_expr.mdata_child(e))
            continue
        if c != "app":
            continue
        head, args = _expr.app_spine(e)
        argv = [a for a, _bi in args]
        if _expr.ctor_of(head) == "const" and _expr.const_name(head) not in PLUMBING:
            if any(_expr.ctor_of(_strip_mdata(a)) == "lam" for a in argv):
                return True
            continue
        todo.extend(argv)
    return False


def _strip_mdata(e):
    while _expr.ctor_of(e) == "mdata":
        e = _expr.mdata_child(e)
    return e


def _check_facts(row, const, constants):
    proof = row.get("proof") or ""
    if "We have \\leanref{}{local:" not in proof:
        return []
    if const is None or getattr(const, "value_expression", None) is None:
        return [{"reason": "unmeasured: no typed value", "anchor": ""}]
    binds = None
    tags = None
    hits, unmeasured = [], []
    for line in proof.split("\n"):
        m = FACT.match(line)
        if not m:
            continue
        reason = _reason(line)
        cites = re.findall(r"\((\d+)\)", MATH.sub("", reason)) if ("by (" in reason or "using (" in reason
                                                     or "this is (" in reason) else []
        lemmas = LEMMA.findall(reason)
        defined = []
        if reason.startswith(", by definition of"):
            defined = [_defined_name(reason)]
        if not cites and not lemmas and not defined:
            continue
        if binds is None:
            binds = _bindings_cached((row["module"], row["declaration"]), const.value_expression)
            tags = _tag_names(proof, row["declaration"])
            claim_tags = _argument_claim_tags(proof)
            shown = set(re.findall(r"local:[^}]*:([^:}]*)\}", proof))
            try:
                mod_consts = constants(row["module"])
            except Exception:
                mod_consts = {}
        name = m.group(1).split(":")[-1]
        cands = binds.get(name)
        if not cands:
            unmeasured.append(f"fact {name}: binder not in typed value")
            continue
        uses = [_uses_cached(v, nm) for v, nm in cands]
        anchor = line  # the whole sentence: a binder name can repeat on one page (m93J02 hdiff x2)
        if reason.startswith("— this is ("):
            # "this is (n)[, (m) ...]": the step is the cited fact(s), up to library rewriting and
            # transport.  Violated when a cited fact is not used, or when the value also rests on a
            # fact the page tags but the reason does not name, or on a module lemma.
            targets = []
            for n in dict.fromkeys(cites):
                t = tags.get(n)
                if t is None:
                    unmeasured.append(f"fact {name}: tag ({n}) unresolved")
                    targets = None
                    break
                targets.append(t)
            if targets is None:
                continue
            tagged = set(tags.values())
            verdicts = []
            for (locs, consts), (v, nm) in zip(uses, cands):
                if len(targets) == 1:
                    # R22-1: the predicate is the printer's own (paper_proof_walk.restated), on this
                    # record's binder names
                    vd = _restated.restates(v, targets[0], _scope(nm, binds, shown, tagged, mod_consts,
                                                                    row["declaration"]), self_key=name)
                    why = []
                    if not vd.holds and not vd.rewrites:
                        why.append(f"is not ({cites[0]})={targets[0]} (its head is {vd.head or 'not a local fact'}"
                                   + (f"; also rests on {', '.join(vd.others[:3])}" if vd.others else "")
                                   + (f"; uses module lemma {', '.join(vd.lemmas[:2])}" if vd.lemmas else "") + ")")
                    elif not vd.holds:
                        if vd.others:
                            why.append(f"rewrites with tagged {', '.join(vd.others)}")
                        if vd.lemmas:
                            why.append(f"rewrites with module lemma {', '.join(vd.lemmas)}")
                else:  # "this is (1), (2), and (3)": the value combines exactly the cited facts
                    ex = _expanded(locs, binds, shown)
                    why = [f"does not use {t}" for t in targets if t not in ex]
                verdicts.append(why)
            if all(verdicts):
                hits.append({"reason": f"'this is ({', '.join(dict.fromkeys(cites))})' but the value of {name} "
                                       + "; ".join(dict.fromkeys(verdicts[0])), "anchor": anchor})
            continue
        for n in dict.fromkeys(cites):
            target = tags.get(n)
            if target is None and n in claim_tags and all(_applies_to_lambda(v) for v, _nm in cands):
                # aunk04 bridge_2 hsum (claude-25, 2026-12-05): (n) is an argument claim printed
                # before the fact, the inline proof of an argument of the theorem the fact's value
                # applies; the value uses it when that theorem is applied to a proof lambda.
                # R1 follows (n) into the claim's block for the facts that proof uses.
                continue
            if target is None:
                unmeasured.append(f"fact {name}: tag ({n}) unresolved")
            elif not any(target in _uses_mod.expanded(v, nm, binds, shown, positions="any")[0]
                         or target in _inner_names(v) for v, nm in cands):
                # W5-R1USE-a: the shared predicate (paper_proof_walk.uses), every position; the walk
                # cites from its proof positions, a subset, so a walk citation cannot fail here
                if any(_internal(n) for locs, _c in uses for n in _expanded(locs, binds, shown)):
                    # the value rests on an anonymous (hygienic) binder, e.g. an obtain/intro pattern
                    # variable; it may carry (n), and the binder stack cannot say which fact it is
                    unmeasured.append(f"fact {name}: ({n}) unused but the value uses a hygienic local")
                    continue
                stmt = [_uses_cached(t, tn)[0] for t, tn in binds[TYPES_KEY].get(name, [])]
                prov = any(target in _expanded(sl, binds, set()) for sl in stmt)  # through shown data too
                hits.append({"reason": f"cites ({n})={target}, which the value of {name} does not use"
                                       + ("; (n) occurs only in the statement (provenance of a witness)" if prov else ""),
                             "anchor": anchor})
        for x in defined:
            per = [{h for h in _proof_heads_cached(v) if h not in PLUMBING and not _definition_lemma(h, x)}
                   for v, _nm in cands]
            extra = set().union(*per)
            if extra and all(per):
                hits.append({"reason": f"'by definition of {x or '(unnamed)'}' but the value of {name} uses {', '.join(sorted(extra)[:4])}",
                             "anchor": anchor})
        for c in dict.fromkeys(lemmas):
            if not any(c in consts for _l, consts in uses):
                hits.append({"reason": f"cites Lemma {c}, which the value of {name} does not mention",
                             "anchor": anchor})
    if unmeasured and not hits:
        return [{"reason": "unmeasured: " + "; ".join(unmeasured[:3]), "anchor": ""}]
    return hits
