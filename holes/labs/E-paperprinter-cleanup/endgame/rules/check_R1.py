"""R1: every fact a step uses is cited -- by its tag, by a named lemma, or by a named definition
(claude-22, 2026-11-28).

What it decides.  A STEP is a page sentence whose typed anchor names a have/let/letFun binder of the
declaration's proof term ("We have \\leanref{}{local:<decl>:<NAME>}\\(P\\) ...", "We claim ..."), or
the declaration's own proof (the "main" step: every line outside the anchored steps' zones).  The
step's typed proof is the binder's value (or the declaration's value).  Its OWN uses are computed on
that term, not on text:
  * local facts: bound variables escaping the value whose occurrence is a proof (`is_proof`), named by
    the binder stack; a have the page never anchors (a hidden intermediary) counts as what it was
    built from; the values of anchored binders inside the term are separate steps and are skipped;
  * module lemmas: constants heading proof sub-terms (outside instance arguments) that are theorems of
    the module (`is_prop` type; compiler auxiliaries excluded).
A used local fact that the page TAGS (⟦n⟧ or "(n)" after its statement, i.e. it can be cited) must be
cited in the step's zone, and a used module lemma must be named there ("Lemma k" / \\leanref to it, or
"by definition of X" for X's own equation lemmas).  The zone is the step's line, the display block
(align) that follows it, and the itemize block that follows it (its sub-proof), up to the next step
at the same level; for the main step, every line outside the other zones.

Violations (reason texts; `match` keys in cases.tsv):
  * "uses (n)=<name>, not cited"        -- a tagged local fact the step's term uses;
  * "uses module lemma <C>, not named"  -- a module theorem the step's term uses;
  * "row with an empty reason"          -- a display row with no reason (`&& \\text{}` or no `&&`) in
                                           a zone whose typed term uses a citable fact;
  * "'a library lemma'"                 -- the generic placeholder in a zone whose term uses a theorem;
  * "no reason; its proof is <C>"       -- a fact sentence with no reason at all (or only "by
                                           simplification") whose typed proof IS a named library
                                           theorem applied (its head after transports).
Text is used to locate sentences, zones and citations and to resolve tags; each decision is on the
typed term.  A step whose binder is not in the typed value is "unmeasured" (never guessed clean).

Misses:
  * facts the page prints WITHOUT a tag (they cannot be cited by tag; "We have P." then used later is
    not flagged) and data binders;
  * library theorems inside a multi-lemma proof (simp / rw chains): only the head of a bare sentence
    is checked; rows reading "algebra" / "by simplification" that rewrite with a library lemma are not;
  * per-row attribution: a zone counts as citing (n) if any line in it does; a row that lost its own
    reason while a sibling row still cites the same fact is caught only by the empty-reason test;
  * lines without a typed anchor inside the main step ("Hence ...") are judged together, by the
    declaration's own term.
Cost: one binder scan per declaration and one use scan per step (memoised).

Axes (claude-20, SPLIT-R1, 2026-11-28).  The reason's prefix is unchanged; an axis is appended as
", <axis>: <value>" so the sub-rule patterns (subrules.tsv) still match.
  * "uses (n)=<h>, not cited" + ", walk: premise | not-premise | unknown": is (n) (any tag of h) among
    the premises of the walk's Step for the step (walk_once.walk, matched by binder name; for the main
    step, the root list's Steps the page does not anchor)?  premise: the walk collected the fact and the
    sentence dropped it; not-premise: the walk never collected it; unknown: no matching Step, or the
    walk failed or ran over its alarm.
  * "uses module lemma <C>, not named" + ", position: head | inner": is C the head constant of the
    step's value after the transports the walk strips (term_walk._transport_terminal)?  Then
    ", walk: premise | not-premise | unplaced | unknown": is C the matching Step's species_head, proof_head_name,
    head_theorem, or among its premises?
  * "no reason; its proof is <C>" (R1.5, retired) gets the same position and walk bits.
The walk runs only for a record that has one of these flags.
"""
import re

from mfuton.lean.latex_pp import _expr
from mfuton.lean.blueprint_render.paper_proof_walk.uses import AUX_LEMMA as _uses_AUX_LEMMA, TACTIC_NS as _uses_TACTIC_NS

RULE = "R1"
#: CHK-R1Z: run the per-Step listed-premise pass (env R1_LISTED=0 turns it off)
import os as _os
LISTED = _os.environ.get("R1_LISTED", "1") != "0"

ANCHOR = re.compile(r"\\leanref\{\}\{local:([^}]*)\}")
TAG = re.compile(r"⟦(\d+)⟧")
PAREN_TAG = re.compile(r"\\\) \((\d+)\)")
ARGUMENT_CLAIM = re.compile(r"^\\item We claim \\\(.*\\\): ⟦(\d+)⟧$")
STEP = re.compile(r"^(?:\\item )?(?:We have|We claim) \\leanref\{\}\{local:([^}]*)\}")
LEMMA_REF = re.compile(r"\\leanref\{(?:[^{}]|\{(?:[^{}]|\{[^{}]*\})*\})*\}\{([^{}]+)\}")
CASES_REF = re.compile(r"\\leanref\{the cases of (?:[^{}]|\{(?:[^{}]|\{[^{}]*\})*\})*\}\{([^{}]+)\}")
# W14-MODFIELD (claude-31, 2026-12-03): "\\leanref{the definition of <reading>}{S}" (render.py
# _module_structure_definition_citation) names the fields and constructors of the module structure or
# inductive S.  Which constants those are is decided on the typed table (render's
# _module_structure_owner: a projection of bvar 0 under lambdas, or a constructor), not on names.
STRUCT_DEF_REF = re.compile(r"\\leanref\{the definition of (?:[^{}]|\{(?:[^{}]|\{[^{}]*\})*\})*\}\{([^{}]+)\}")


def _structure_owner(name, mod_consts):
    """The module structure/inductive whose field or constructor `name` is, by the renderer's own
    typed test; "" when the renderer has no such test (heads before mfuton 9296f14d6), which
    excuses nothing and so checks exactly as before."""
    from types import SimpleNamespace
    from mfuton.lean.blueprint_render.paper_proof_walk import render as _render
    owner_of = getattr(_render, "_module_structure_owner", None)
    if owner_of is None:
        return ""
    return owner_of(name, SimpleNamespace(_const_table=mod_consts or {})) or ""
AUX_LEMMA = _uses_AUX_LEMMA
#: proof constants that transport, unfold or assemble, not reasons of their own
PLUMBING = {"Eq.mpr", "Eq.mp", "id", "congrArg", "congrFun", "congr", "Eq.refl", "rfl", "Eq.trans",
            "Eq.symm", "of_eq_true", "eq_self", "propext", "Iff.rfl", "Iff.refl", "Eq.ndrec", "Eq.rec",
            "cast", "Eq.subst", "eq_true", "Eq.casesOn", "letFun", "trivial", "True.intro", "of_eq_false",
            "eq_false", "And.intro", "congrFun'", "congrArg'", "Iff.mpr", "Iff.mp", "Iff.intro",
            "implies_congr", "forall_congr", "absurd", "False.elim", "Or.inl", "Or.inr", "Exists.intro",
            "And.left", "And.right", "Classical.byContradiction", "Not.elim", "le_refl", "le_rfl",
            "Subtype.mk", "Subtype.property", "Exists.choose_spec", "Classical.choose_spec"}
TACTIC_NS = _uses_TACTIC_NS


from mfuton.lean.blueprint_render.paper_proof_walk import uses as _uses  # W5-R1USE-a: shared with the walk

_bindings = _uses.bindings
_own_uses = _uses.own_uses


def _reapplied_motive_arguments(application, args, names):
    """Extra recursor arguments that re-apply the motive's result telescope.

    The producer records both layout fields from Lean's RecursorVal.  This is the check-local
    counterpart of mfuton's typed provenance consumer: no recursor declaration is named here.
    """
    arity = getattr(application, "recursor_arity", None)
    motive_at = getattr(application, "recursor_motive_argument", None)
    if arity is None or motive_at is None or len(args) <= arity or not 0 <= motive_at < len(args):
        return set()
    motive = args[motive_at][0]
    while _expr.ctor_of(motive) == "mdata":
        motive = _expr.mdata_child(motive)
    while _expr.ctor_of(motive) in ("lam", "letE"):
        motive = _expr.binder_body(motive)
        while _expr.ctor_of(motive) == "mdata":
            motive = _expr.mdata_child(motive)
    skipped = set()
    for index in range(arity, len(args)):
        if _expr.ctor_of(motive) != "forallE":
            break
        argument = args[index][0]
        while _expr.ctor_of(argument) == "mdata":
            argument = _expr.mdata_child(argument)
        if _expr.ctor_of(argument) == "bvar":
            position = len(names) - 1 - _expr.bvar_index(argument)
            if (0 <= position < len(names)
                    and names[position] == (_expr.binder_name(motive) or "_")):
                skipped.add(index)
        motive = _expr.binder_body(motive)
        while _expr.ctor_of(motive) == "mdata":
            motive = _expr.mdata_child(motive)
    return skipped


def _inner_shown_uses(value, names, shown):
    """W5-VALCASES (claude-22): the facts a step's value uses that are bound INSIDE it by a `have`
    the page shows as a step of its own (letE / letFun continuation whose binder is anchored).
    `uses.own_uses` counts escaping locals only (an inner binder is no use of an outer fact), so it
    does not see `have heq := …; calc … := by rw [heq]` in the main step, or a nested have a step's
    calc row cites; check_R1 before W5-R1USE-a counted them (r1-c20-merged-rows, r1-n6-congrarg-row-*,
    r1-mine-wrong-tag).  Proof positions as in uses._own("proof"): binder types, data arguments,
    instance arguments and tactic certificates are not uses; the values of anchored binders are not
    entered (their own steps)."""
    out, seen = set(), set()
    work = [(value, tuple(names), (False,) * len(names), True)]
    while work:
        x, nm, mk, live = work.pop()
        key = (id(x), len(nm), mk, live)
        if key in seen:
            continue
        seen.add(key)
        c = _expr.ctor_of(x)
        if c == "mdata":
            work.append((_expr.mdata_child(x), nm, mk, live))
            continue
        if c in ("lam", "forallE"):
            work.append((_expr.binder_body(x), nm + (_expr.binder_name(x) or "_",), mk + (False,),
                         live and _expr.is_proof(x) is not False))
            continue
        if c == "letE":
            bn = _expr.binder_name(x) or "_"
            if bn not in shown:
                v = _expr.let_value(x)
                work.append((v, nm, mk, live and _expr.is_proof(v) is not False))
            work.append((_expr.binder_body(x), nm + (bn,), mk + (bn in shown,), live))
            continue
        head, args = _expr.app_spine(x) if c == "app" else (x, [])
        hc = _expr.ctor_of(head)
        proof = _expr.is_proof(x) is True
        if live and proof and hc == "bvar":
            pos = len(nm) - 1 - _expr.bvar_index(head)
            if len(names) <= pos < len(nm) and mk[pos]:
                out.add(nm[pos])
        if c != "app":
            continue
        hn = _expr.const_name(head) if hc == "const" else ""
        if (hn == "letFun" and len(args) >= 4 and _expr.ctor_of(args[3][0]) == "lam"
                and (_expr.binder_name(args[3][0]) or "") in shown):
            lam = args[3][0]
            work.append((_expr.binder_body(lam), nm + (_expr.binder_name(lam),), mk + (True,), live))
            continue
        child_live = live and proof and not hn.startswith(TACTIC_NS)
        if hc not in ("const", "bvar"):
            work.append((head, nm, mk, child_live))
        reapplied = _reapplied_motive_arguments(x, args, nm)
        for index, (a2, bi) in enumerate(args):
            if index in reapplied:
                continue
            if _expr.binder_info_name(bi) != "instImplicit":
                work.append((a2, nm, mk, child_live and _expr.is_proof(a2) is not False))
    return out


#: W5-VALCASES: names the page anchors exactly once (set by check() for `_expanded`).  Tags are
#: looked up by name, so an inner have whose name the page anchors twice (an untagged inner `h` beside a
#: tagged hypothesis `h`, entire_lower_bound_is_monomial hrpow) would take the other binder's tag.
_ANCHORED_ONCE = [frozenset()]


def _expanded(value, names, binds, shown, depth=0, seen=None):
    """uses.expanded, plus the anchored inner haves the value uses (`_inner_shown_uses`) whose name
    the page anchors once (`_ANCHORED_ONCE`)."""
    locs, consts = _uses.expanded(value, names, binds, shown, depth, seen)
    return set(locs) | (_inner_shown_uses(value, names, shown) & _ANCHORED_ONCE[0]), consts


def _tag_names(proof):
    """tag number -> local name: the first ⟦n⟧ or "\\) (n)" after an anchor, before the next anchor."""
    tags = {}
    for line in proof.split("\n"):
        anchors = [(m.start(), m.group(1)) for m in ANCHOR.finditer(line)]
        for k, (pos, ref) in enumerate(anchors):
            end = anchors[k + 1][0] if k + 1 < len(anchors) else len(line)
            seg = line[pos:end]
            found = [(m.start(), m.group(1)) for m in TAG.finditer(seg)]
            found += [(m.start(), m.group(1)) for m in PAREN_TAG.finditer(seg)]
            if found:
                tags.setdefault(min(found)[1], ref.split(":")[-1])
                st = re.search(r"\\\((.*?)\\\)", seg)
                if st:
                    STATEMENTS[ref.split(":")[-1]] = _norm(st.group(1))
    return tags


STATEMENTS = {}  # local name -> its printed statement (normalised), filled by _tag_names per record


def _norm(tex):
    return re.sub(r"\\[,;! ]|\s+", "", tex)


def _restated(text):
    """Statements a zone restates as its premise ("since \\(c < t\\)")."""
    return {_norm(m) for m in re.findall(r"since \\\((.*?)\\\)", text)}


def _zone_end(lines, i):
    """Index after step i's zone: its line, a following align block, a following itemize block."""
    j = i + 1
    while j < len(lines):
        if lines[j].startswith("\\begin{align"):
            while j < len(lines) and not lines[j].startswith("\\end{align"):
                j += 1
            j += 1
        elif lines[j].startswith("\\begin{itemize}"):
            depth = 0
            while j < len(lines):
                depth += lines[j].count("\\begin{itemize}") - lines[j].count("\\end{itemize}")
                j += 1
                if depth <= 0:
                    break
        else:
            break
    return j


def _cited(text):
    """(tag numbers cited, constant names named, defined names) in a zone's text.  A tag that merely
    labels a statement (⟦n⟧, "\\) (n)") is not a citation."""
    t = TAG.sub("", PAREN_TAG.sub("\\)", text))
    nums = set(re.findall(r"\((\d+)\)", t))
    consts = set(LEMMA_REF.findall(text))
    # W14-R12M (claude-31, 2026-12-02): V1.4A cites a module inductive I's case analysis as
    # "\\leanref{the cases of <reading>}{I}" (render.py:1511); that names the eliminators the term
    # uses, I.casesOn and I.rec.  Only that wording counts: a \\leanref to I that prints I's
    # statement ("x \\sim y") does not name its cases.
    for m in CASES_REF.finditer(text):
        consts |= {m.group(1) + ".casesOn", m.group(1) + ".rec"}
    defined = set()
    for m in re.finditer(r"by definition of ([^,.;&]*)", text):
        frag = m.group(1)
        refs = LEMMA_REF.findall(frag)
        words = [w for w in re.findall(r"\{([A-Za-z_][^{}\\]*)\}", frag) if len(w) >= 2]
        defined |= set(refs) | set(words) | {"?"}
    return nums, consts, defined


def _definition_lemma(name, defined):
    tail = name.split(".")[-1]
    for d in defined:
        if d == "?":
            if "def" in tail or "_eq" in tail or tail.startswith("eq_") or tail.endswith("_apply"):
                return True
            continue
        last = d.split(".")[-1]
        if name == d or name.startswith(d + ".") or tail.startswith(last) or (tail.endswith("_def") and last in tail):
            return True
    return False


_module_lemmas = _uses.module_lemmas  # W5-R1USE-a: shared with the walk


def _head_const(value):
    """The constant a proof term IS, after lambdas, mdata, transports (Eq.mpr/Eq.mp/id/cast/Eq.symm)."""
    x = value
    for _ in range(64):
        c = _expr.ctor_of(x)
        if c == "mdata":
            x = _expr.mdata_child(x)
            continue
        if c == "lam":
            x = _expr.binder_body(x)
            continue
        head, args = _expr.app_spine(x) if c == "app" else (x, [])
        if _expr.ctor_of(head) != "const":
            return None
        n = _expr.const_name(head)
        expl = [a for a, bi in args if _expr.binder_info_name(bi) == "default"]
        if n in ("Eq.mpr", "Eq.mp", "cast") and len(args) >= 4:
            x = args[3][0]
            continue
        if n in ("id", "Eq.symm", "Iff.mp", "Iff.mpr") and expl:
            x = expl[-1] if n == "id" else expl[0]
            continue
        return n
    return None


EMPTY_ROW = re.compile(r"&&\s*\\text\{\s*\}\s*(?:\\\\)?\s*$")


def _empty_rows(zone_lines):
    out, in_align, first = [], False, False
    for ln in zone_lines:
        if ln.startswith("\\begin{align"):
            in_align, first = True, True
            continue
        if ln.startswith("\\end{align"):
            in_align = False
            continue
        if in_align:
            row = ln.strip()  # the census prints one display row per line
            if not row:
                continue
            if first:
                first = False
                if "&&" not in row:
                    continue  # the chain's opening term
            if EMPTY_ROW.search(row) or (row.startswith("&") and "&&" not in row):
                out.append(ln)
    return out


# ---- SPLIT-R1 axes (claude-20) -------------------------------------------------------------------
#: walk deadline: this share of what is left of the runner's per-record alarm (or WALK_ALARM alone)
WALK_ALARM = 120.0
WALK_SHARE = 0.6
_TAGS_IN = re.compile(r"\((\d+)\)")


class _WalkTimeout(BaseException):  # not an Exception: the walk's fallbacks must not swallow it
    pass


class _WalkFailure:
    """Typed result for a walk which did not complete (distinct from a walk with no steps)."""

    def __init__(self, reason):
        self.reason = reason


def _walk_steps(row, constants):
    """Every Step as a tuple, None for no steps, or _WalkFailure when traversal did not complete."""
    import signal, time
    import walk_once

    def _alarm(*_a):
        raise _WalkTimeout("walk over its alarm")
    runner_left, runner_every = signal.getitimer(signal.ITIMER_REAL)
    budget = min(WALK_ALARM, WALK_SHARE * runner_left) if runner_left else WALK_ALARM
    t0 = time.time()
    old = signal.signal(signal.SIGALRM, _alarm)
    signal.setitimer(signal.ITIMER_REAL, max(0.01, budget), 5)
    try:
        got = walk_once.walk(row, constants)
    except _WalkTimeout:
        return _WalkFailure("walk timeout")
    except Exception as ex:
        return _WalkFailure(f"walk error: {type(ex).__name__}")
    finally:
        signal.setitimer(signal.ITIMER_REAL, 0)
        signal.signal(signal.SIGALRM, old)
        if runner_left:
            signal.setitimer(signal.ITIMER_REAL, max(0.01, runner_left - (time.time() - t0)), runner_every)
    if not got:
        return None
    layouts, _sentences = got
    seen, every = set(), []
    for lst in layouts:
        for st in lst:
            if id(st) not in seen:
                seen.add(id(st))
                every.append(st)
    return every, list(layouts[-1]), layouts, _sentences


def _premise_keys(step):
    """The walk's premises of a Step: tag numbers ("(n)" labels, after the citation pass), names of
    premise Steps still unlabelled, and constant names."""
    nums, names = set(), set()
    for p in list(getattr(step, "premises", ()) or ()) + list(getattr(step, "head_premises", ()) or ()):
        if isinstance(p, str):
            nums |= set(_TAGS_IN.findall(p))
            names.add(p)
        else:
            nm = getattr(p, "name", "")
            if nm:
                names.add(nm)
    return nums, names


def _matching_steps(walked, name, is_main, shown):
    if walked is None:
        return []
    every, root = walked[0], walked[1]
    if is_main:
        return [st for st in root if getattr(st, "name", "") not in shown]
    return [st for st in every if getattr(st, "name", "") == name]


def _strip(n):
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    return TW._strip_const(n) if n else ""


def _walk_fact(steps, loc_nums, loc):
    if not steps:
        return "unknown"
    for st in steps:
        nums, names = _premise_keys(st)
        if (nums & loc_nums) or loc in names:
            return "premise"
    return "not-premise"


def _cited_through_reduced_fact(walked, claims, nums, lines):
    """W8-B26 (claude-10): a claim whose proof was reduced to a fact printed before it
    ("We have Y -- by (n). (m)  We have X -- using (m).") cites (n) through (m).

    The relation is typed: the render marks the fact with the claim Step it proves
    (`Step.reduced_claim`, set where `_reduced_claim_after_its_proof` moves the claim's own
    transported closer out of its block).  The claim counts as citing (n) when such a fact (m) has
    every missing (n) among its walk premises, the claim's premises name (m), and (m)'s printed sentence cites
    (n) -- a reduced sentence that does not print the citation leaves the claim missing it."""
    if walked is None or not claims:
        return False
    wanted = {id(c): c for c in claims}
    for fact in walked[0]:
        claim = wanted.get(id(getattr(fact, "reduced_claim", None)))
        tag = getattr(fact, "tag", 0) or 0
        if claim is None or fact.kind == "silent" or tag <= 0:
            continue
        if str(tag) not in _premise_keys(claim)[0] and not any(p is fact for p in claim.premises or ()):
            continue
        typed = _premise_keys(fact)[0] | set(_TAGS_IN.findall(" ".join(
            str(x) for x in getattr(fact, "used_cite", ()) or ())))
        if not nums <= typed:  # claude-16: every missing number, not just one of them
            continue
        mark = "⟦" + str(tag) + "⟧"
        for k, line in enumerate(lines):
            if mark in line:
                printed, _named, _defined = _cited("\n".join(lines[k:_zone_end_align(lines, k)]))
                if nums <= printed:
                    return True
    return False


def _walk_lemma(steps, c):
    if not steps:
        return "unknown"
    sc, tail = _strip(c), c.split(".")[-1]
    for st in steps:
        _nums, names = _premise_keys(st)
        heads = {getattr(st, "species_head", "") or "", getattr(st, "head_theorem", "") or ""}
        phn = getattr(st, "proof_head_name", "") or ""
        if (sc in {_strip(h) for h in heads if h} or c in names or sc in names
                or (phn and (_strip(phn) == sc or (phn == tail) or sc.endswith("." + phn)))):
            return "premise"
    if any(c in (getattr(st, "unplaced_lemmas", ()) or ()) for st in steps):
        return "unplaced"  # W5-R1USE-a: the walk records the use, but no kept closer's term holds it
    return "not-premise"


def _terminal_head(value):
    """The constant heading a proof term after term_walk._transport_terminal, or ""."""
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    try:
        head, _args = TW._spine(TW._transport_terminal(value))
    except Exception:
        return ""
    return _strip(_expr.const_name(head)) if _expr.ctor_of(head) == "const" else ""


def _position(cands, c):
    heads = {_terminal_head(v) for v, _nm in cands}
    return "head" if _strip(c) in heads else "inner"


# ---- CHK-R1Z (claude-22, 2026-11-29): listed premises the sentence leaves out ----------------------
# The zone test above counts (n) cited when ANY line of the zone cites it, so a sentence that drops a
# premise the walk listed on its own Step passes whenever another line of the same zone cites (n) (a
# part with no block, a rewrite fact, an auxiliary closer, a case split: all inside the main zone or a
# claim's zone).  This pass decides per Step, on typed data: the Step's numbered premises (the walk's
# `premises` / `head_premises`, after the labeller), less the numbers the Steps of its block cite (a
# heading with a block cites only what its block does not: claude-19's descendant rule) and the
# numbers its own rewrite rows cite (their `premise_steps` tags).  The page text is used only to find
# the Step's line (its walk sentence, with any citation clause taken out) and to read what that line
# and its display block cite.
_USING = re.compile(r"(?:\s*—\s*|,\s*)using (?:\(\d+\)(?:,? and |, )?)+")
_LINE_TAG = re.compile(r"\s*⟦\d+⟧\s*$")


def _locate_key(text):
    t = text.split("\n")[0]
    t = re.sub(r"^\\item ", "", t.strip())
    t = _LINE_TAG.sub("", t)
    t = _USING.sub("", t)
    return re.sub(r"\s+", " ", t).strip().rstrip(".:")


def _numbered(ps):
    out = set()
    for p in ps or ():
        if isinstance(p, str) and len(p) > 2 and p[0] == "(" and p[-1] == ")" and p[1:-1].isdigit():
            out.add(p[1:-1])
        elif getattr(p, "tag", 0) and getattr(p, "tag", 0) > 0 and not isinstance(p, str):
            out.add(str(p.tag))
    return out


def _row_cited(step):
    nums = set()
    for piece in [step, *(getattr(step, "rewrite_pieces", ()) or ())]:
        for row in getattr(piece, "rewrite_chain", ()) or ():
            for pr in getattr(row, "premise_steps", ()) or ():
                if getattr(pr, "tag", 0) and pr.tag > 0:
                    nums.add(str(pr.tag))
    return nums


def _block_of(lst, i):
    d = getattr(lst[i], "depth", 0)
    out = []
    for st in lst[i + 1:]:
        if getattr(st, "depth", 0) <= d:
            break
        out.append(st)
    return out


def _form(step, has_block):
    if getattr(step, "auxiliary_proof_class", ""):
        return "aux closer"
    if has_block:
        return "heading with a block"
    if step.kind in ("split", "cases") or getattr(step, "species", "") in ("cases", "structural_cases"):
        return "split"
    if step.kind == "part":
        return "part with no block"
    if getattr(step, "rewrite_chain", None) or getattr(step, "rewrite_pieces", None):
        return "rewrite fact"
    return "other"


def _listed_premise_hits(walked, lines, tags, flagged_nums):
    """[(reason, anchor)] for numbered premises a Step's own sentence leaves out (see above)."""
    if walked is None or len(walked) < 4:
        return [], 0
    _every, _root, layouts, sentences = walked
    # W6-R1PREM: what a numbered fact states, from its typed Step (by tag), for the restatement test;
    # STATEMENTS is keyed by the local name, and a page reuses names (h, hx in two cases) or prints
    # an unnamed numbered fact with no anchor
    by_tag = {}
    for st in _every:
        if getattr(st, "tag", 0) and st.tag > 0 and getattr(st, "tex", ""):
            by_tag.setdefault(str(st.tag), _norm(st.tex))
    keys = {}
    for k, ln in enumerate(lines):
        keys.setdefault(_locate_key(ln), []).append(k)
    hits, unlocated, seen = [], 0, set()
    for lst in layouts:
        for i, st in enumerate(lst):
            if id(st) in seen:
                continue
            seen.add(id(st))
            if st.kind == "silent" or getattr(st, "case_closure", "") == "suppress":
                continue
            # `premises` only: `head_premises` of an assembling closer ("Both parts are shown") or a
            # reduction ("It suffices to show") are the facts its parts / its continuation cite
            want = _numbered(st.premises)
            own = str(st.tag) if getattr(st, "tag", 0) else None
            want.discard(own)
            if not want:
                continue
            sent = sentences.get(id(st))
            if not sent:
                continue
            at = keys.get(_locate_key(sent))
            if not at:
                unlocated += 1
                continue
            block = _block_of(lst, i)
            blk = set()
            for d in block:
                if d.kind == "silent" or getattr(d, "case_closure", "") == "suppress":
                    continue
                blk |= _numbered(d.premises) | _numbered(getattr(d, "head_premises", ())) | _row_cited(d)
            want -= blk | _row_cited(st)
            if not want:
                continue
            best = None
            # a line that already prints a grammar gap is counted by R2.1 (no typed reason), not here
            at = [k for k in at if "\\grammargap{" not in lines[k]]
            if not at:
                continue
            # CHK-R1Z2 (claude-28, W14-R11F1-TAIL): the Step's sentence can run over several lines
            # (a reduction's "It suffices to show ...\nThis holds by (3) and (6)."); its zone is all of
            # its own lines that the page prints right after the located one, plus the display after
            # the last of them -- not the first line alone.  A page line that is not the sentence's
            # next line ends the span, so a neighbouring sentence is never read as this Step's.
            rest = [ln.strip() for ln in sent.split("\n")[1:]]
            for k in at:
                span = 1
                while (span <= len(rest) and k + span < len(lines) and rest[span - 1]
                       and lines[k + span].strip().startswith(rest[span - 1])):
                    span += 1
                zone = lines[k:_zone_end_align(lines, k + span - 1)]
                text = "\n".join(zone)
                nums, _c, _d = _cited(text)
                restated = _restated(text)
                miss = {n for n in want if n not in nums
                        and not (tags.get(n) and STATEMENTS.get(tags[n]) in restated)
                        and by_tag.get(n) not in restated}
                if best is None or len(miss) < len(best[0]):
                    best = (miss, lines[k])
            miss, anchor = best
            for n in sorted(miss, key=int):
                key = (n, anchor)
                if key in seen or key in flagged_nums:
                    continue
                seen.add(key)
                hits.append((f"step {st.name or '?'}: uses ({n})={tags.get(n, '?')}, not cited, walk: premise, "
                             f"listed: {_form(st, bool(block))}", anchor))
    return hits, unlocated


def _zone_end_align(lines, i):
    """Index after line i and the display block (align) right after it: a sentence's own rows."""
    j = i + 1
    if j < len(lines) and lines[j].startswith("\\begin{align"):
        while j < len(lines) and not lines[j].startswith("\\end{align"):
            j += 1
        j += 1
    return j


# R1.6 (claude-16 2026-11-30, from W8-R12): a sentence's ", using ..." clause names a lemma the same
# sentence already cites ("by Lemma 1, using Lemma 1").  The zone tests above count each named lemma
# once against one missing use, so the repeat passed them (W8-R12 1c7c33851 printed it on a01A05,
# m98J04, t99J02, a96A04).  Text locates the sentence and its clause; the lemma is compared by the
# page's own reference: the \leanref target, else the page's lemma number.
_SENTENCE = re.compile(r"(?<=\.)\s+(?=[A-Z\\])")
_LEMMA_NUM = re.compile(r"Lemma (\d+)")


def _lemma_keys(text):
    keys = {("decl", n) for n in LEMMA_REF.findall(text)}
    return keys | {("num", n) for n in _LEMMA_NUM.findall(text)}


# R1.6 notation (claude-24, 2026-12-05, claude-16 46166): a \leanref inside an inline formula \( ... \)
# links notation, not a citation: "\(\leanref{\lim_{n \to +\infty} ...}{Filter.Tendsto}\)" is the
# limit sign.  A97J07 printed "We have \(\lim ... \) -- by the product of limits, using (20); where
# \(\lim ... \) by the composition of limits", which names no lemma twice, and R1.6 read the two
# limit signs as "Filter.Tendsto named again".  Only the text outside the formulas is compared; a
# reading's own formula (\leanref{the identity \(1/a = a^{-1}\)}{one_div}) drops its formula and
# keeps its citation.
_INLINE_MATH = re.compile(r"\\\(.*?\\\)", re.S)


def _citation_keys(text):
    return _lemma_keys(_INLINE_MATH.sub(" ", text))


def _repeated_citations(lines):
    out = []
    for ln in lines:
        for sentence in _SENTENCE.split(ln):
            # Each semicolon-separated “where” is its own typed subgoal
            # clause.  A lemma may justify both subgoals without being named
            # twice in either clause; compare only within the owning clause.
            for subgoal in re.split(r";\s*where\s+", sentence):
                head, sep, clause = subgoal.partition(", using ")
                if not sep:
                    continue
                both = _citation_keys(head) & _citation_keys(clause)
                if both:
                    kind, key = sorted(both)[0]
                    ref = key if kind == "decl" else "Lemma " + key
                    out.append((f"repeated citation: {ref} named again in the sentence's 'using' clause", ln))
    return out



# W14-R1INL (claude-28, 2026-12-03): a step whose `have` the elaborator inlined.  The page anchors it
# ("We claim \\leanref{}{local:<decl>:hl}...") and the walk has a visible Step for it, but the
# elaborated value binds no letE / letFun called so (a98J03: hl's proof is the argument of
# Filter.mp_mem under Filter.Tendsto.congr').  `_bindings` then has no reading, the step is unmeasured,
# and the facts its proof uses were charged to the enclosing step.  The walk Step's proof_term is the
# raw subterm up to binder names (the walk cleans hygienic names), so that subterm is located on typed
# data: equal to the Step's proof_term with binder names ignored, and the only such subterm.  It is
# then the step's value, and the enclosing steps do not enter it (as for an anchored letFun value).

def _alpha_eq(a, b, memo):
    """a == b, binder names ignored (`binding.name`); compared fields only."""
    if a is b:
        return True
    key = (id(a), id(b))
    if key in memo:
        return memo[key]
    import dataclasses
    if type(a) is not type(b):
        out = False
    elif dataclasses.is_dataclass(a):
        out = True
        for f in dataclasses.fields(a):
            if not f.compare or (f.name == "name" and hasattr(a, "binder_info")):
                continue
            if not _alpha_eq(getattr(a, f.name), getattr(b, f.name), memo):
                out = False
                break
    elif isinstance(a, tuple):
        out = len(a) == len(b) and all(_alpha_eq(u, v, memo) for u, v in zip(a, b))
    else:
        out = a == b
    memo[key] = out
    return out


def _inlined_step_values(walked, value, names_wanted):
    """name -> [(subterm, binder stack)] for anchored step names the value does not bind: the unique
    raw subterm alpha-equal to the proof_term of the unique visible walk Step of that name."""
    if walked is None or not names_wanted:
        return {}
    every = walked[0]
    want = {}
    for name in names_wanted:
        sts = [st for st in every if getattr(st, "name", "") == name
               and getattr(st, "proof_term", None) is not None]
        terms = {id(st.proof_term): st for st in sts}
        if len(terms) != 1:
            continue  # no Step, or several readings: stays unmeasured
        st = next(iter(terms.values()))
        if getattr(st, "kind", "") == "silent" or getattr(st, "suppress_output", False):
            continue  # hidden: its uses stay with the enclosing step
        want[name] = st.proof_term
    if not want:
        return {}
    found = {n: [] for n in want}
    seen, work = set(), [(value, ())]
    while work:
        x, nm = work.pop()
        if (id(x), nm) in seen:
            continue
        seen.add((id(x), nm))
        for n, pt in want.items():
            if getattr(x, "head", None) == getattr(pt, "head", None) and _alpha_eq(x, pt, {}):
                if all(y is not x for y, _ in found[n]):
                    found[n].append((x, nm))
        for child, pushed in _uses.children(x):
            work.append((child, nm + (pushed,) if pushed is not None else nm))
    return {n: got for n, got in found.items() if len(got) == 1}


def _refers_to_binder(body):
    """Whether `body` has a bound variable that refers to the binder directly outside it (index 0)."""
    stack, seen = [(body, 0)], set()
    while stack:
        x, k = stack.pop()
        if (id(x), k) in seen:
            continue
        seen.add((id(x), k))
        c = _expr.ctor_of(x)
        if c == "bvar" and not getattr(x, "arguments", ()):
            if _expr.bvar_index(x) == k:
                return True
            continue
        if c in ("lam", "forallE"):
            stack.append((_expr.binder_domain(x), k))
            stack.append((_expr.binder_body(x), k + 1))
            continue
        if c == "letE":
            stack.append((_expr.binder_domain(x), k))
            stack.append((_expr.let_value(x), k))
            stack.append((_expr.binder_body(x), k + 1))
            continue
        if c in ("app", "bvar"):
            head, args = _expr.app_spine(x)
            if _expr.ctor_of(head) == "bvar":
                if _expr.bvar_index(head) == k:
                    return True
            else:
                stack.append((head, k))
            stack.extend((a, k) for a, _bi in args)
            continue
        if c == "mdata":
            stack.append((_expr.mdata_child(x), k))
            continue
        if c == "proj":
            stack.append((_expr.proj_struct(x), k))
            continue
    return False


def _dead_have_values(value, shown):
    """ids of the values of `letE` binders the page does not anchor (`shown`) whose body never refers to
    them: a `have` the proof never uses."""
    out, stack, seen = set(), [value], set()
    while stack:
        x = stack.pop()
        if id(x) in seen:
            continue
        seen.add(id(x))
        if _expr.ctor_of(x) == "letE" and (_expr.binder_name(x) or "_") not in shown \
                and not _refers_to_binder(_expr.binder_body(x)):
            out.add(id(_expr.let_value(x)))
        stack.extend(getattr(x, "arguments", ()) or ())
        fn = getattr(x, "function", None)
        if fn is not None:
            stack.append(fn)
    return out


def _without(x, targets, root=True):
    """x with every subterm in `targets` (by id; never x itself) replaced by a plumbing leaf, so the
    enclosing step's uses skip an inlined step's proof."""
    if not root and id(x) in targets:
        import dataclasses
        return dataclasses.replace(x, head="True.intro", arguments=(), function=None, binding=None,
                                   literal=None, metadata=None, projection=None, bound_index=None,
                                   universe_levels=(), argument_binder_infos=())
    args = getattr(x, "arguments", ()) or ()
    fn = getattr(x, "function", None)
    new_args = tuple(_without(a, targets, False) for a in args)
    new_fn = _without(fn, targets, False) if fn is not None else None
    if all(u is v for u, v in zip(new_args, args)) and new_fn is fn:
        return x
    import dataclasses
    return dataclasses.replace(x, arguments=new_args, function=new_fn)


def check(row, const, constants):
    proof = row.get("proof") or ""
    if not proof.strip():
        return []
    if const is None or getattr(const, "value_expression", None) is None:
        return [{"reason": "unmeasured: no typed value", "anchor": ""}]
    decl = row["declaration"]
    value = const.value_expression
    binds = _bindings((row["module"], decl), value)
    anchors = re.findall(r"local:[^}]*:([^:}]*)\}", proof)
    shown = set(anchors)
    _ANCHORED_ONCE[0] = frozenset(n for n in shown if anchors.count(n) == 1)
    STATEMENTS.clear()
    tags = _tag_names(proof)
    tag_of = {}  # a name can label several facts (shadowing: two binders called hx); any of them counts
    for n, name in tags.items():
        tag_of.setdefault(name, set()).add(n)
    try:
        mod_consts = constants(row["module"])
    except Exception:
        mod_consts = {}
    lines = proof.split("\n")
    # Option B (claude-16, 2026-12-02): a numbered fact the page prints WITHOUT a local anchor (a
    # hidden intermediary, "We have P -- by Lemma k ... (2)") whose line names a module lemma.  A step
    # that cites (n) has the lemma named on the cited line; the lemma then counts as named for that
    # step (the reader follows (n) to it), so the owner need not repeat it.
    unanchored_named = {}
    for ln in lines:
        if ANCHOR.search(ln):
            continue
        ns = [m.group(1) for m in TAG.finditer(ln)] + [m.group(1) for m in PAREN_TAG.finditer(ln)]
        if ns:
            refs = set(LEMMA_REF.findall(ln))
            for n in ns:
                unanchored_named.setdefault(n, set()).update(refs)
    # aunk04 bridge_2 hsum (claude-25, 2026-12-05): an argument claim is an unanchored numbered claim
    # with a block ("We claim \\(∀ b ∉ s, f b = 0\\): ⟦4⟧", the inline proof of an argument of the
    # theorem a fact is justified by), printed before the fact, which cites it ("— since …, using
    # (4)").  The facts that proof uses are cited in the claim's block; a step citing (n) counts as
    # citing them too (the reader follows (n) to the block), as Option B does for lemmas.
    claim_cites = {}
    for k, ln in enumerate(lines):
        m = ARGUMENT_CLAIM.match(ln)
        if m and not ANCHOR.search(ln) and k + 1 < len(lines) and lines[k + 1].startswith("\\begin{itemize}"):
            claim_cites[m.group(1)] = _cited("\n".join(lines[k + 1:_zone_end(lines, k)]))[0]
    steps, owned = [], set()
    i = 0
    while i < len(lines):
        m = STEP.match(lines[i])
        if m:
            end = _zone_end(lines, i)
            steps.append((m.group(1).split(":")[-1], i, end))
            # nested steps keep their own zones; the outer zone still covers their lines for citations
            owned.update(range(i, end))
            i += 1
            continue
        i += 1
    hits, unmeasured = [], []
    pending = []  # (name, is_main, cands, anchor, reason, kind, arg)
    # W14-R1INL: anchored steps the value does not bind, located by their walk Step's proof_term
    unbound = [n for n, _i, _e in steps if not binds.get(n) and n in _ANCHORED_ONCE[0]]
    walked, walk_attempted = None, False
    if unbound:
        walked, walk_attempted = _walk_steps(row, constants), True
    walk_failure = walked if isinstance(walked, _WalkFailure) else None
    inlined = (_inlined_step_values(walked, value, unbound)
               if unbound and walk_failure is None else {})
    if inlined and {n for n, _i, _e in steps if not binds.get(n)} - set(inlined):
        # a step of the page the value does not bind stays unlocated (anchored more than once, or
        # no unique subterm); it may sit inside a located one, whose uses would then include its
        # proof (m93J02: e_u around two e_s).  Measure no inlined step.
        inlined = {}
    skip = {id(v) for got in inlined.values() for v, _nm in got}
    # Pilot m01J05 hx₀s / hx₀bij (claude-25, 2026-12-06): a have the page does not anchor and whose body
    # never refers to it is dropped as unused (room elision E_UNUSED_HAVE_DROPPED); no sentence states it,
    # so its proof's uses are no step's uses.
    skip |= _dead_have_values(value, shown)

    def judge(name, cands, zone_lines, anchor, bare_line=None, is_main=False):
        text = "\n".join(zone_lines)
        nums, named, defined = _cited(text)
        reached = set(nums)
        while True:  # a claim's block can cite a claim of its own
            more = set().union(*[claim_cites.get(n, set()) for n in reached]) - reached
            if not more:
                break
            reached |= more
        nums = reached
        if skip:
            cands = [(_without(v, skip), nm) for v, nm in cands]
        per = [_expanded(v, nm, binds, shown) for v, nm in cands]
        # a fact counts as used when every reading of the binder uses it (shadowed names: all)
        locs = set.intersection(*[l for l, _c in per]) if per else set()
        consts = set.intersection(*[c for _l, c in per]) if per else set()
        found = []
        restated = _restated(text)
        for loc in sorted(locs):
            ns = tag_of.get(loc)
            if ns is None or loc == name:
                continue
            if not (ns & nums) and STATEMENTS.get(loc) not in restated:
                found.append((f"uses ({min(ns, key=int)})={loc}, not cited", "fact", (frozenset(ns), loc)))
        via_cited = set().union(*[unanchored_named.get(n, set()) for n in nums]) if nums else set()
        structures = set(STRUCT_DEF_REF.findall(text))
        missing = [c for c in sorted(_module_lemmas(consts, mod_consts, decl))
                   if c not in named and c not in via_cited and not _definition_lemma(c, defined)
                   and not (structures and _structure_owner(c, mod_consts) in structures)]
        # "Lemma k" printed without its \\leanref (inside a row's \\text): the page numbers lemmas per
        # record, so k cannot be resolved here; each such number may stand for one used module lemma.
        plain = set(re.findall(r"(?<!\\leanref\{)Lemma (\d+)(?!\}\{)", text)) - set(
            re.findall(r"\\leanref\{Lemma (\d+)\}", text))
        if len(missing) > len(plain):
            for c in missing:
                found.append((f"uses module lemma {c}, not named", "lemma", c))
        citable = bool(locs & set(tag_of)) or bool(_module_lemmas(consts, mod_consts, decl)) or any(
            c not in PLUMBING and not c.startswith(TACTIC_NS) for c in consts)
        if citable:
            for ln in _empty_rows(zone_lines):
                found.append("row with an empty reason")
                anchor = ln
                break
            if "a library lemma" in text:
                found.append("'a library lemma' names no lemma")
        if bare_line is not None and not found:
            reason = re.search(r"\\\)(?:\s*⟦\d+⟧|\s*\(\d+\))?\s*(.*)$", bare_line)
            tail = reason.group(1).strip() if reason else ""
            # a bare "by simplification" is no reason; "by simplification using <readings>" (a read
            # simp chain, W9-LEMWRAP) names what it rewrites with and is one
            if tail in ("", ".", ":") or (tail.startswith(("— by simplification", ", by simplification"))
                                          and "by simplification using " not in tail):
                hcs = {_head_const(v) for v, _nm in cands}
                if len(hcs) == 1:
                    hc = hcs.pop()
                    k = mod_consts.get(hc) if hc else None
                    if (hc and hc not in PLUMBING and not hc.startswith(TACTIC_NS) and k is None
                            and not AUX_LEMMA.search(hc) and hc not in named and "._" not in hc):
                        found.append((f"no reason; its proof is {hc}", "lemma", hc))
        done = set()
        for f in found:
            text, kind, arg = f if isinstance(f, tuple) else (f, None, None)
            if text in done:
                continue
            done.add(text)
            pending.append((name, is_main, cands, anchor, f"step {name}: {text}", kind, arg))

    for name, i, end in steps:
        cands = binds.get(name) or inlined.get(name)
        if not cands:
            unmeasured.append(f"step {name}: binder not in typed value")
            continue
        zone = lines[i:end]
        judge(name, cands, zone, lines[i], bare_line=lines[i] if end == i + 1 else None)
    main_lines = [ln for k, ln in enumerate(lines) if k not in owned]
    if main_lines:
        body, names = value, ()
        while _expr.ctor_of(body) in ("lam", "mdata"):  # the statement's binders: Let / Suppose / (n)
            if _expr.ctor_of(body) == "mdata":
                body = _expr.mdata_child(body)
            else:
                names, body = names + (_expr.binder_name(body) or "_",), _expr.binder_body(body)
        # The main step has no local anchor of its own.  Its zone is nevertheless
        # known exactly: it is the complement of the typed local-step zones above.
        # Point a violation at the first displayed line in that zone instead of
        # returning an unlocatable page-level flag.
        main_anchor = next((ln for ln in main_lines if ln.strip()), "")
        judge(decl.split(".")[-1], [(body, names)], main_lines, main_anchor, is_main=True)
    if any(kind for *_x, kind, _a in pending) or LISTED:
        if not walk_attempted:
            walked, walk_attempted = _walk_steps(row, constants), True
        walk_failure = walked if isinstance(walked, _WalkFailure) else None
    for name, is_main, cands, anchor, reason, kind, arg in pending:
        if walk_failure is not None and kind in ("fact", "lemma"):
            continue
        if kind == "fact":
            ns, loc = arg
            if _cited_through_reduced_fact(walked, _matching_steps(walked, name, is_main, shown), set(ns), lines):
                continue
            reason += ", walk: " + _walk_fact(_matching_steps(walked, name, is_main, shown), set(ns), loc)
        elif kind == "lemma":
            reason += (", position: " + _position(cands, arg)
                       + ", walk: " + _walk_lemma(_matching_steps(walked, name, is_main, shown), arg))
        hits.append({"reason": reason, "anchor": anchor})
    if LISTED and walk_failure is None:
        flagged = set()  # (n, anchor line) the zone test already flags: the same defect, not counted twice
        for h in hits:
            m = re.match(r"step .*: uses \((\d+)\)=", h["reason"])
            if m:
                flagged.add((m.group(1), h["anchor"]))
        extra, _unloc = _listed_premise_hits(walked, lines, tags, flagged)
        hits += [{"reason": r, "anchor": a} for r, a in extra]
    # W5-R1USE-b (claude-22): a used fact the walk found stated after the citing step and outside its
    # block is left out of the citation list (no citation points forward); the render records it in
    # the census row (`r1_forward_used_facts`, "step <- fact") and it counts here under R1.1.
    for entry in row.get("r1_forward_used_facts") or ():
        step_name, _arrow, fact = entry.partition(" <- ")
        hits.append({"reason": f"step {step_name}: uses (forward)={fact}, not cited, walk: forward",
                     "anchor": ""})
    # W5-GATEFIX-22 (claude-22): a used fact of a closer re-cited after labelling that carries no
    # tag cannot be cited without renumbering the page; the render records it
    # (`r1_untagged_used_facts`, "step <- fact") and it counts here under R1.1.
    for entry in row.get("r1_untagged_used_facts") or ():
        step_name, _arrow, fact = entry.partition(" <- ")
        hits.append({"reason": f"step {step_name}: uses (untagged)={fact}, not cited, walk: untagged",
                     "anchor": ""})
    hits += [{"reason": r, "anchor": a} for r, a in _repeated_citations(lines)]
    if walk_failure is not None:
        hits.append({"reason": "unmeasured: " + walk_failure.reason, "anchor": ""})
        return hits
    if unmeasured and not hits:
        return [{"reason": "unmeasured: " + "; ".join(unmeasured[:3]), "anchor": ""}]
    return hits
