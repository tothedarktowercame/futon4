"""B3 census check (claude-20, packet RC-B3): a defined name stands for its value from then on;
one name names one object.

Decides five things.  Typed data (the declaration's elaborated value/type terms) decides which
page names are binders, which binders are data (not hypotheses), how many distinct binders carry
a name, whether they nest, and what a let's value is; the page text only locates.

  (a) two binders, one display, overlapping scopes.  An introduction (intro anchor
      `\\leanref{}{local:<decl>:<n>}` followed by its formula) of a DATA binder prints display d
      while an earlier introduction of d is still in scope (its itemize is still open) and the two
      are different binders: different binder names, or one name that the term binds at least
      twice with one occurrence inside the other's body.  Reason "two binders printed as d".
  (b) one binder, two displays.  A data binder name the term binds exactly once is introduced
      twice on the page with different leading displays.  Reason "one binder n printed as d1 and d2".
  (c) one display for two objects in one formula (C10, x_{x}).  A formula binds a letter d
      (\\forall/\\exists/set-builder/\\mapsto/big operator, or a text binder "for all sufficiently
      large d") and in the same formula a different object is displayed with head d: a leanref
      whose target is a constant (e.g. a Classical.choose family x_{k}) and whose display is
      d_{...} or d(...).  Typed gate: the term has a binder whose display is d.
      Reason "formula binds d and also shows another object as d".
  (d) a let's value printed where its name stands (P-unfolded-local).  For a `Define n = V` line
      whose n is a letE (or `have`/`fun` applied) DATA binder of the term with a non-atomic value
      (not a numeral, constant or variable), the page rendering of V (leanref wrappers dropped)
      occurs again in a formula after the Define, while n is in scope.  A formula that also occurs
      in the printed statement is exempt (a closing restatement of the theorem's goal is outside
      the let).  Reason "value of n printed where n stands".
  (e) one tag, two facts (P-duplicate-tag).  A tag ⟦k⟧ is attached to two different lines.
      Reason "tag (k) names two facts".

  (f) an anchorless Take/Let binds a letter the page already uses (C1, b94J02 "Take n = m").
      A "Take"/"Let"/"Set"/"Obtain" line with no intro anchor whose formula's leading display d
      is also the display of an ANCHORED introduction in scope, while the term holds at least two
      distinct data binders displayed as d (the anchored one and the anchorless one): the printer
      compared only anchored introductions, so the anchorless Take was never renamed apart.
      Reason "anchorless Take binds d, already the display of <name> in scope".  An anchorless
      Take whose letter has no anchored introduction (a94A01 "Take E = a measurable hull of s":
      E is only the goal's \\exists binder, never introduced) is silent — a different defect
      class (the page never names the object), not a collision.
  (g) a cited fact's printed statement rebinds a page letter (C1, a94A01 "(∀μ, ∀s, …)").  A
      formula segment printed in parentheses directly after a constant's leanref (the statement
      of the cited lemma) binds a letter d (\\forall/\\exists/set-builder) that is the display of
      an anchored data binder in scope at the line: the lemma's bound variable is printed under
      the page's name for a different object.  Reason "cited fact <const> rebinds the page's d".
      Case (c) sees the second object only as a leanref to a constant; here it is the cited
      statement's own local binder.  A formula NOT attached to a constant's leanref (a claim's
      own "We show (∀ m, …)") is the page's and is silent.

A hygienic hypothesis binder (`h._@.…`) is anchored by its base name; an anchor of such a name on a
"suppose"/"assume" line is the hypothesis's and introduces no data binder (W5-B3INTRO).

Unmeasured: no elaborated constant/value for a record with a proof, or a term larger than the
binder walk's budget (400,000 visits).  (f) needs the anchorless binder to appear in the
elaborated term under a name that prints as the colliding display; a witness the term binds only
hygienically is not seen.

Misses:
  * (d) is a text match of the value as the Define line prints it; a copy in another normal form
    is not seen (aunk03 kernel_integral_eq_modified prints R = n + 1/2 and later n + 2^{-1} in a
    lemma's instantiated statement).  Seeing that needs the walker's Step propositions and a
    normaliser (cost: one walk per record).
  * (a)/(b) see introductions only through intro anchors; (f) covers an anchorless Take/Let only
    when its letter also has an anchored introduction.  A binder inside a formula is not
    compared.  Hypotheses (Prop binders) are not compared by display: their names never print;
    their visible key is the tag (e).
  * (c) sees a second object only when it is a leanref to a constant; two locals x in one formula
    (an outer x used under a formula's own \\forall x) cannot be told apart in text and are not flagged.
    (g) covers exactly one such case: the printed statement attached to a cited constant.
    (g) compares against ANCHORED page binders only: the statement's own variables (b94J02's A, C,
    D, printed with "no sentence of their own") have no anchor, so a cited statement rebinding A
    is not flagged (claude-12 review 2026-12-09: constructed case rebinding the anchored m flags,
    the same with A does not).
  * A rename by the printer that keeps one display apart (x', n for atTop) is correct and clean.
    The a94A01 red note "the limit's dummy variable printed x' in one line and n in the next"
    (paperprinter-aligned catalogue row 3) claims otherwise; decided against the note: the two
    limit dummies are distinct binders of two distinct hypotheses (hx and hmul), so no single
    object is named twice, and within one formula the rename apart is what keeps the displays
    distinct.  The cross-line inconsistency the note really points at (same sequence, two dummy
    names, from `convert`) is a readability issue, not one-name-two-objects; detecting it needs
    knowing the two Tendstos are about one sequence, which the text does not show.
"""
import os, re, importlib.util

RULE = "B3"

_B1 = None


def _b1():
    """check_B1's text helpers (formula segments, leanref cleaning, bound tokens)."""
    global _B1
    if _B1 is None:
        here = os.path.dirname(os.path.abspath(__file__))
        for p in (os.path.join(here, "check_B1.py"),
                  os.path.expanduser("~/code/futon4/holes/labs/E-paperprinter-cleanup/endgame/rules/check_B1.py")):
            if os.path.exists(p):
                spec = importlib.util.spec_from_file_location("check_B1_for_B3", p)
                _B1 = importlib.util.module_from_spec(spec)
                spec.loader.exec_module(_B1)
                break
    return _B1


# ---------------------------------------------------------------- typed part
def _binders(const, hygienic=None):
    """name -> list of binder records {data: bool, value: expr|None, node: expr, inner: set of
    ids of same-named binders strictly inside its body}.  `hygienic`, when given, collects the base
    names of hygienic hypothesis binders (`h._@.…._hyg.254`, from `rintro`/`intro`): the page anchors
    them by the base name (`local:<decl>:h`), the name of a user's data binder too (W5-B3INTRO)."""
    from mfuton.lean.latex_pp import _expr
    out = {}
    budget = [400000]

    def is_data(dom):
        try:
            return _expr.is_prop(dom) is False
        except Exception:
            return False

    def walk(root):
        # iterative pre-order with the stack of enclosing binder names
        stack = [(root, ())]
        seen = set()
        while stack and budget[0] > 0:
            e, enclosing = stack.pop()
            if e is None:
                continue
            key = (id(e), enclosing[-3:] if enclosing else ())
            if key in seen:
                continue
            seen.add(key)
            budget[0] -= 1
            c = _expr.ctor_of(e)
            if c in ("lam", "forallE", "letE"):
                n = str(_expr.binder_name(e) or "")
                rec = None
                if n:
                    val = _expr.let_value(e) if c == "letE" else None
                    rec = {"data": is_data(_expr.binder_domain(e)), "value": val, "node": e,
                           "domain": _expr.binder_domain(e), "enclosing": enclosing}
                    out.setdefault(n, []).append(rec)
                    if hygienic is not None and "._@." in n and not rec["data"]:
                        hygienic.add(n.split("._@.")[0])
                stack.append((_expr.binder_domain(e), enclosing))
                if c == "letE":
                    stack.append((_expr.let_value(e), enclosing))
                stack.append((_expr.binder_body(e), enclosing + ((n, id(e)),) if n else enclosing))
                continue
            if c == "app":
                # `(fun n => body) v` (a `have n := v` / `let` elaborated as an applied lambda)
                head, args = _expr.app_spine(e)
                if _expr.ctor_of(head) == "lam" and args:
                    n = str(_expr.binder_name(head) or "")
                    if n:
                        out.setdefault(n, []).append({"data": is_data(_expr.binder_domain(head)),
                                                      "value": args[0][0], "node": head,
                                                      "domain": _expr.binder_domain(head),
                                                      "enclosing": enclosing, "applied": True})
            try:
                stack.extend((ch, enclosing) for ch in e.children() if ch is not None)
            except Exception:
                pass

    for f in ("value_expression", "type_expression"):
        e = getattr(const, f, None)
        if e is not None:
            walk(e)
    if budget[0] <= 0:
        return None  # the term is larger than the walk budget: undecided
    return out


def _nested_same_name(recs):
    """Two binder occurrences of one name, one inside the other's body."""
    ids = {id(r["node"]) for r in recs}
    for r in recs:
        if any(n_id in ids and n_id != id(r["node"]) for _n, n_id in r["enclosing"]):
            return True
    return False


def _atomic(e):
    from mfuton.lean.latex_pp import _expr
    if e is None:
        return True
    c = _expr.ctor_of(e)
    if c in ("bvar", "fvar", "const", "lit", "sort", "mvar"):
        return True
    if c == "mdata":
        return _atomic(_expr.mdata_child(e))
    if c == "app":
        head, args = _expr.app_spine(e)
        if _expr.ctor_of(head) == "const" and str(_expr.const_name(head)) in ("OfNat.ofNat", "OfScientific.ofScientific", "Nat.cast", "Int.cast"):
            return all(_atomic(a) for a, _ in args)
    return False


# ---------------------------------------------------------------- text part
def _strip_links(s):
    """Drop \\leanref{A}{B} -> A (recursively), local intro anchors, sizing and spacing macros."""
    B1 = _b1()
    out, i, n = [], 0, len(s)
    while i < n:
        if s.startswith("\\leanref{", i):
            a, j = B1._group(s, i + 8)
            k = j
            if j < n and s[j] == "{":
                _b, k = B1._group(s, j)
            if a:
                out.append(_strip_links(a))
            i = k
            continue
        out.append(s[i])
        i += 1
    t = "".join(out)
    t = re.sub(r"\\(?:left|right)(?![A-Za-z])", "", t)
    t = re.sub(r"\\[,;:!](?![A-Za-z])", " ", t)
    return re.sub(r"\s+", " ", t).strip()


_SEG = re.compile(r"\\\((.*?)\\\)|\\\[(.*?)\\\]")
_TAG = re.compile(r"⟦(\d+)⟧")
_ANCHOR = re.compile(r"\\leanref\{\}\{local:([^}]*)\}\s*\\\((.*?)\\\)")
#: a hypothesis introduction's verb, just before its anchor ("Conversely, suppose \\leanref…")
_SUPPOSE_BEFORE = re.compile(r"(?:^|[^A-Za-z])(?:[Ss]uppose|[Aa]ssume)\s*$")
_LEADTOK = re.compile(r"^\s*((?:\\math[a-z]+\{[^{}]*\}|\\[A-Za-z]+|[A-Za-z])(?:_\{[^{}]*\}|_[A-Za-z0-9])?(?:\^\{\\prime+\}|'+)?)")
_TEXT_BINDER_VAR = re.compile(
    r"(?:for all|for every|for each|for some|for almost every|frequently|eventually)"
    r"(?: sufficiently large| sufficiently small| near [^}]*)?\s*\}?\s*(?:\\\))?\s*\\?\(?\s*([A-Za-z])(?![A-Za-z])")
#: an introduction verb line with no intro anchor: "Take \(n = m\).", "Let \(u = …\)"
_TAKE_LINE = re.compile(r"^\s*\\item\s+(?:Take|Let|Set|Obtain)\b")
_INTRO_ANCHOR = re.compile(r"\\leanref\{\}\{local:")


def _typed_value_key(e, scope, depth=0):
    """Structural key with loose bvars resolved in their own capture scope.

    This is deliberately syntactic: no reduction or definitional equality.
    Proof and instance arguments are presentation plumbing, as in the paper
    walk's data-let key.
    """
    from mfuton.lean.latex_pp import _expr
    while _expr.ctor_of(e) == "mdata":
        e = _expr.mdata_child(e)
    c = _expr.ctor_of(e)
    if c == "bvar":
        i = _expr.bvar_index(e)
        if i < depth:
            return c, i
        outer = i - depth
        return (("scope", scope[-outer - 1][1]) if outer < len(scope)
                else (c, "loose", outer - len(scope)))
    if c == "app":
        head, args = _expr.app_spine(e)
        return (c, _typed_value_key(head, scope, depth), tuple(
            _typed_value_key(a, scope, depth) for a, bi in args
            if getattr(a, "is_proof", None) is not True and bi != "instImplicit"))
    if c in ("lam", "forallE"):
        return (c, _typed_value_key(_expr.binder_domain(e), scope, depth),
                _typed_value_key(_expr.binder_body(e), scope, depth + 1))
    if c == "letE":
        return (c, _typed_value_key(_expr.binder_domain(e), scope, depth),
                _typed_value_key(_expr.let_value(e), scope, depth),
                _typed_value_key(_expr.binder_body(e), scope, depth + 1))
    if c == "proj":
        return (c, _expr.proj_struct_name(e), _expr.proj_field_index(e),
                _typed_value_key(_expr.proj_struct(e), scope, depth))
    if c == "const":
        return c, str(_expr.const_name(e))
    if c == "lit":
        return c, _expr.lit_is_str(e), _expr.lit_value(e)
    if c == "sort":
        return c, str(_expr.sort_level(e))
    return c, repr(getattr(e, "variable", None))


def _typed_term_uses_binding(root, root_scope, binding_ids):
    """Whether ``root`` refers to one of the recorded Define binders."""
    key = _typed_value_key(root, root_scope)
    if isinstance(key, tuple):
        stack = [key]
        while stack:
            part = stack.pop()
            if (isinstance(part, tuple) and len(part) == 2
                    and part[0] == "scope" and part[1] in binding_ids):
                return True
            if isinstance(part, tuple):
                stack.extend(part)
    return False


def _fact_statement_uses_defined_name(raw, segment_start, segment_end, decl, binders, value_recs):
    """Whether an anchored fact's source type uses the Define binder.

    A literal copy of the value in the source fact is faithful, not an
    unfolding.  Formulae in the sentence's justification are likewise not
    the fact statement.  Return None for a line with no fact anchor, and for an
    anchor whose name more than one binder carries when one of their facts
    states the value (W14-CHKMISC): then the walk's Step for the line decides.
    """
    anchors = list(_ANCHOR.finditer(raw))
    if not anchors:
        return None
    containing = [anchor for anchor in anchors
                  if anchor.start(2) <= segment_start and segment_end <= anchor.end(2)]
    if not containing:
        return False
    for anchor in anchors:
        if anchor not in containing:
            continue
        key = anchor.group(1)
        name = key[len(decl) + 1:] if key.startswith(decl + ":") else key.rsplit(":", 1)[-1]
        facts = [r for r in binders.get(name, ()) if r.get("domain") is not None
                 and all(node_id != id(r["node"]) for _n, node_id in r["enclosing"])]
        if not facts:
            continue
        ambiguous = len({id(r["node"]) for r in binders.get(name, ())}) > 1
        shortest = min(len(r["enclosing"]) for r in facts)
        facts = [r for r in facts if len(r["enclosing"]) == shortest]
        ids = {id(rec["node"]) for rec in value_recs}
        # the value itself, keyed in its own capture scope: a fact whose typed statement contains it
        # (a lemma application states it literally, m94J02 hlower) prints it where the name could
        # stand, which is what the printer's typed refold (W9-B34FACT) replaces
        values = {_typed_value_key(rec["value"], rec["enclosing"]) for rec in value_recs
                  if rec.get("value") is not None}
        if any(_typed_term_uses_binding(r["domain"], r["enclosing"], ids)
               or _typed_term_contains(r["domain"], r["enclosing"], values)
               for r in facts):
            # W14-CHKMISC (B34-check-text-not-term): when the name belongs to more than one binder
            # (m97A04 has h : <Fin equation using q> and h : ↑i + 1 = ↑j), the anchor does not say which
            # typed fact this line states; a fact of one of them stating the value does not decide, the
            # walk's Step for the line does, as for a line with no anchor.  If none of them states it,
            # the line is clean as before.
            return None if ambiguous else True
    return False


def _typed_term_contains(root, root_scope, value_keys):
    """Whether a subterm of ``root`` has the key of one of the Define values.  Bvars bound inside
    ``root`` stay de Bruijn in both keys, loose ones resolve to binder identities, so a subterm key
    is a sub-tuple of the root key."""
    if not value_keys:
        return False
    stack = [_typed_value_key(root, root_scope)]
    while stack:
        part = stack.pop()
        if part in value_keys:
            return True
        if isinstance(part, tuple):
            stack.extend(p for p in part if isinstance(p, tuple))
    return False


# ---- W13-B34-CHECK (claude-22, 2026-12-02): (d) on a line with no fact anchor ----------------------
# A goal sentence (closer, part, split goal) has no anchor and no node in the declaration's term (it is
# the let body's expected type), so the typed data for it comes from the paper walk: the page line is
# located among the walk's sentences (text locates only), and the flag stays only when that Step's
# proposition has a subterm whose refold key equals the Define's value key (the key the printer's fact
# refold uses).  No such subterm: the copy that prints like the value is a different term (aunk03: a
# real sum vs its complex cast), and the line is clean.  Anything undecidable keeps the flag.
#: shifts tried when the goal Step carries no scope of its own (`goal_scope`, if W13-B34-IMPL adds it)
B34_SHIFTS = range(0, 11)
_R1 = None
_UNWALKED = object()


def _r1():
    """check_R1's walk (with its alarm budget) and its sentence locate key."""
    global _R1
    if _R1 is None:
        here = os.path.dirname(os.path.abspath(__file__))
        spec = importlib.util.spec_from_file_location("check_R1_for_B3", os.path.join(here, "check_R1.py"))
        _R1 = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(_R1)
    return _R1


def _subkeys(key):
    stack = [key]
    while stack:
        part = stack.pop()
        yield part
        if isinstance(part, tuple):
            stack.extend(p for p in part if isinstance(p, tuple))


def _unanchored_typed_copy(walked, name, raw):
    """For a page line with no fact anchor that prints the value of Define `name`: True when the walk's
    Step for that line has a subterm with the value's refold key, False when it has none, None when
    undecidable (no walk, line not located, no Define Step, no proposition, a key that raises)."""
    if walked is None:
        return None
    every, _root, _layouts, sentences = walked
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    K = TW._Walk._fact_refold_key
    R1 = _r1()
    want = R1._locate_key(raw)
    if not want:
        return None
    steps = [st for st in every if sentences.get(id(st)) and R1._locate_key(sentences[id(st)]) == want]
    if not steps:
        # W14-B34-MISC (packet 152): the line's own label locates its Step when the walk's sentence text
        # differs from the page line elsewhere (t91A02: the walk prints ebase(...) where the page prints xi(...)):
        # the line's opening words and first local anchor name exactly one Step of the walk with that sentence start
        lab = re.match(r"[^\\]*\\leanref\{\}\{local:[^}]*:([^}:]*)\}", raw)
        if lab:
            named = [st for st in every if sentences.get(id(st)) and getattr(st, "name", None) == lab.group(1)
                     and sentences[id(st)].startswith(raw[:lab.end()])]
            if len(named) == 1:
                steps = named
    defines = [st for st in every if st.kind == "define" and st.name == name
               and getattr(st, "value_expr", None) is not None and getattr(st, "value_scope", None) is not None]
    if not steps or not defines:
        return None
    memo = {}
    for st in steps:
        # W14-B34-MISC (packet 152): a witness ("Take x = w") prints a term, not a proposition; the walk keeps
        # it as witness_expr with the exact scope it was printed under (render_scope)
        witness = st.kind == "witness"
        expr = getattr(st, "witness_expr", None) if witness else getattr(st, "expr", None)
        if expr is None:
            return None
        own = getattr(st, "render_scope", None) if witness else getattr(st, "goal_scope", None)
        for d in defines:
            try:
                vk = K(d.value_expr, d.value_scope, memo=memo)
            except Exception:
                return None
            scopes = ([tuple(own)] if own is not None else
                      [tuple(d.value_scope) + tuple(TW._ScopeBinding("", None) for _ in range(k)) for k in B34_SHIFTS])
            for scope in scopes:
                try:
                    sk = K(expr, scope, memo=memo)
                except Exception:
                    return None
                if any(sub == vk for sub in _subkeys(sk)):
                    return True
    return False


# ---- W14-B34-CHECK (claude-25, 2026-12-02): (d) exempts a calculation row that unfolds n --------------
# A calculation row prints n's value V legitimately when the row's step IS the unfolding of n: its typed
# endpoints (RewriteTransition.before_expr / after_expr) differ exactly by replacing n with its Define value,
# so n's Define Step (value_expr / value_scope) is the row's whole justification.  n is identified by binder
# identity: the owning Step's scope (render_scope, else fact_scope) extends the Define's value_scope, and the
# binding right after it is n's.  The page line only locates the row (its printed `after`).  Undecidable
# (no walk, row not located, no scope) keeps the flag.  Not exempt: a row that changes anything besides n
# (another fact or lemma; bad case a), or one that unfolds a different Define m (bad case b: m's binding is
# another identity).  An unfolding of a constant inside V (a01A12: rw [apm_a01A12_cayley]) is a different
# typed step and is not exempt.
# Decision claude-16 (2026-12-02): the comparison may also be made on the printer's explicit-spine display
# erasure (paper_walk._display_erasure_tree(erasing_heads=True) then _explicit_spine_tree: implicit arguments
# and the data-owned silent coercions of silent-coercions.json dropped) with an anonymous constructor
# Subtype.mk v _ taken as v, on both sides: before with n := V must equal after, before alone must not.
# The printer's own claim RewriteTransition.definition_unfold_steps is NOT taken as proof; it is read only
# to pick which Define of n to test first.  A row whose endpoints differ by more than a silent coercion
# (bad case c) still flags.
# A row AFTER a verified unfolding row of n in the same chain, whose typed endpoints no longer contain n,
# prints V because the calculation continues in the unfolded form (b90A01 heq: '&= c r c^{-1} (c t c^{-1}) ...
# by (3)'); it is exempt too (bad cases d: no earlier unfold row in the chain, or n still in an endpoint).
_REL = re.compile(r"^\s*&\s*(?:[=<>]|\\(?:leq|geq|le|ge|lt|gt|neq|ne|subseteq|subset|supseteq|iff|Leftrightarrow|Longleftrightarrow|to)(?![A-Za-z]))?\s*")


def _row_term(raw):
    """The printed term of an align row: relation and reason (``&& ...``) and the row break dropped."""
    t = raw.split("&&", 1)[0]
    t = re.sub(r"\\\\\s*$", "", t.strip())
    return re.sub(r"\s+", " ", _strip_links(_REL.sub("", t, count=1))).strip()


def _key_refs(k, ref):
    if k == ref:
        return True
    return isinstance(k, tuple) and any(_key_refs(x, ref) for x in k)


def _key_subst(k, ref, val):
    if k == ref:
        return val
    return tuple(_key_subst(x, ref, val) for x in k) if isinstance(k, tuple) else k


def _tree_is_mk(t):
    return (isinstance(t, tuple) and len(t) == 4 and t[0] == "app" and isinstance(t[1], tuple)
            and len(t[1]) == 2 and t[1][0] == "const" and str(t[1][1]) == "Subtype.mk"
            and all(isinstance(a, tuple) and len(a) == 2 and a[0] == "default" for a in t[2:]))


def _tree_anon(t):
    """Explicit-spine tree with every Subtype.mk v _ taken as v."""
    if not isinstance(t, tuple):
        return t
    if _tree_is_mk(t):
        return _tree_anon(t[2][1])
    return tuple(_tree_anon(x) for x in t)


def _tree_map_bvars(t, f, d=0):
    """Apply f(index, depth) to every bvar node of an erasure tree; binder bodies are one deeper."""
    if not isinstance(t, tuple) or not t:
        return t
    if len(t) == 2 and t[0] == "bvar" and isinstance(t[1], int):
        return f(t[1], d)
    if t[0] in ("lam", "forallE") and len(t) == 3:
        return (t[0], _tree_map_bvars(t[1], f, d), _tree_map_bvars(t[2], f, d + 1))
    if t[0] == "letE" and len(t) == 4:
        return (t[0], _tree_map_bvars(t[1], f, d), _tree_map_bvars(t[2], f, d), _tree_map_bvars(t[3], f, d + 1))
    return tuple(_tree_map_bvars(x, f, d) for x in t)


def _erased_unfold(before, after, value, top, lift):
    """before (n is top-level bvar `top`) with n := value (loose bvars lifted by `lift`) equals after on the
    explicit-spine display erasure, while before alone does not.  None when a tree cannot be built."""
    from mfuton.lean.blueprint_render import paper_walk as PW

    def tree(e):
        t = PW._display_erasure_tree(e, erasing_heads=True)
        return None if t is None else _tree_anon(PW._explicit_spine_tree(t))
    tb, ta, tv = tree(before), tree(after), tree(value)
    if tb is None or ta is None or tv is None:
        return None
    seen = []

    def at(i, d):
        if i == top + d:
            seen.append(1)
            return _tree_map_bvars(tv, lambda j, e: ("bvar", j + lift + d) if j >= e else ("bvar", j))
        return ("bvar", i)
    sub = _tree_map_bvars(tb, at)
    return bool(seen) and tb != ta and sub == ta


def _erased_refs(expr, top):
    """Whether bvar `top` (n at the row's top level) occurs in the explicit-spine erasure of expr; None when
    the tree cannot be built."""
    from mfuton.lean.blueprint_render import paper_walk as PW
    t = PW._display_erasure_tree(expr, erasing_heads=True)
    if t is None:
        return None
    seen = []
    _tree_map_bvars(_tree_anon(PW._explicit_spine_tree(t)),
                    lambda i, d: seen.append(1) if i == top + d else None)
    return bool(seen)


def _unfolding_row(walked, name, prefix):
    """True when every walk row the page line locates to is the unfolding of Define `name` (exact on the refold
    key, or on the explicit-spine display erasure), or follows such a row in the same chain with n gone from
    both of its typed endpoints (the calculation continues in the unfolded form)."""
    if walked is None:
        return False
    every = walked[0]
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    K = TW._Walk._fact_refold_key
    # the page line is tied to a chain by position: the align block's terms up to this line must be the chain's
    # opening term (row 0's before) and its rows' afters, in order; the line is then row p-1's after.  A later
    # chain or sentence that reprints a row's text does not match (bad case e)
    prefix = list(prefix)
    if len(prefix) < 2 or not prefix[-1]:
        return False
    defines = [st for st in every if st.kind == "define" and st.name == name
               and getattr(st, "value_expr", None) is not None and getattr(st, "value_scope", None) is not None]
    if not defines:
        return False
    located = []
    for st in every:
        chains = [list(getattr(st, "rewrite_chain", None) or ())]
        for piece in getattr(st, "rewrite_pieces", None) or ():
            chains.append(list(getattr(piece, "rewrite_chain", None) or ()))
        for chain in chains:
            if len(chain) < len(prefix) - 1:
                continue
            texts = [getattr(chain[0], "before", None)] + [getattr(r, "after", None) for r in chain[:len(prefix) - 1]]
            if all(isinstance(t, str) for t in texts) and \
                    [re.sub(r"\s+", " ", _strip_links(t)).strip() for t in texts] == prefix:
                located.append((st, chain, len(prefix) - 2))
    if not located:
        return False
    memo = {}

    def placed(st, r):
        """(define, top index of n, lift of V's loose bvars) for each Define of n whose scope the row's
        extends with n's binding next; at the row's recorded depth, else at guessed shifts (exact test only)."""
        own = st.render_scope if getattr(st, "render_scope", None) is not None else getattr(st, "fact_scope", None)
        if own is None:
            return []
        own = tuple(own)
        claimed = [d for d in (getattr(r, "definition_unfold_steps", None) or ()) if any(d is e for e in defines)]
        out = []
        for d in claimed + [e for e in defines if not any(e is c for c in claimed)]:
            vs = tuple(d.value_scope)
            if len(own) <= len(vs) or any(a.identity is not b.identity for a, b in zip(own, vs)):
                continue
            if own[len(vs)].name != name:
                continue
            out.append((d, own, vs))
        return out

    def unfolds(st, r):
        before, after = getattr(r, "before_expr", None), getattr(r, "after_expr", None)
        if before is None or after is None:
            return False
        bd = getattr(r, "binder_depth", None)
        for d, own, vs in placed(st, r):
            ref = ("scope", own[len(vs)].identity)
            shifts = B34_SHIFTS if bd is None else (range(bd - len(own), bd - len(own) + 1) if bd >= len(own) else ())
            try:
                vk = K(d.value_expr, vs, memo=memo)
                for k in shifts:
                    scope = own + tuple(TW._ScopeBinding("", None) for _ in range(k))
                    kb, ka = K(before, scope, memo=memo), K(after, scope, memo=memo)
                    if kb != ka and _key_refs(kb, ref) and _key_subst(kb, ref, vk) == ka:
                        return True
                if bd is not None and bd >= len(own):
                    if _erased_unfold(before, after, d.value_expr, bd - 1 - len(vs), bd - len(vs)):
                        return True
            except Exception:
                return False
        return False

    def n_gone(st, r):
        """n occurs in neither typed endpoint (erasure tree at the row's recorded depth); undecidable -> False."""
        before, after = getattr(r, "before_expr", None), getattr(r, "after_expr", None)
        bd = getattr(r, "binder_depth", None)
        if before is None or after is None or bd is None:
            return False
        tops = {bd - 1 - len(vs) for _d, own, vs in placed(st, r) if bd >= len(own)}
        if not tops:
            return False
        try:
            return all(_erased_refs(e, top) is False for e in (before, after) for top in tops)
        except Exception:
            return False

    def ok(st, chain, i):
        if unfolds(st, chain[i]):
            return True
        return n_gone(st, chain[i]) and any(unfolds(st, chain[j]) for j in range(i))

    return all(ok(st, chain, i) for st, chain, i in located)



# ---- W14-B34-MISC (claude-30, 2026-12-03, packet 152): (d) an align row decided on its typed endpoints ----------
# An align row is not a walk sentence, so _unanchored_typed_copy cannot locate it (None: undecidable, the flag
# stays).  The row is located as _unfolding_row does (the block's terms up to the line are the chain's opening
# term and its rows' afters, in order), and the decision is the row's typed after_expr, the term the line prints:
# True when it has a subterm with the value refold key of a Define of n, False when it has none, None when
# undecidable (no walk, row not located, no scope, a key that raises).  m97A04 erased_norm_sum_first: q : Fin n
# is i + 1; the row's (i + 1) is a real number, so no subterm has q's value key.  Bad case: a row whose after
# contains n's value as the same term still flags.
def _align_row_typed_copy(walked, name, prefix):
    if walked is None:
        return None
    every = walked[0]
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    K = TW._Walk._fact_refold_key
    prefix = list(prefix)
    if len(prefix) < 2 or not prefix[-1]:
        return None
    defines = [st for st in every if st.kind == "define" and st.name == name
               and getattr(st, "value_expr", None) is not None and getattr(st, "value_scope", None) is not None]
    if not defines:
        return None
    located = []
    for st in every:
        chains = [list(getattr(st, "rewrite_chain", None) or ())]
        for piece in getattr(st, "rewrite_pieces", None) or ():
            chains.append(list(getattr(piece, "rewrite_chain", None) or ()))
        for chain in chains:
            if len(chain) < len(prefix) - 1:
                continue
            texts = [getattr(chain[0], "before", None)] + [getattr(r, "after", None) for r in chain[:len(prefix) - 1]]
            if all(isinstance(t, str) for t in texts) and \
                    [re.sub(r"\s+", " ", _strip_links(t)).strip() for t in texts] == prefix:
                located.append((st, chain[len(prefix) - 2]))
    if not located:
        return None
    memo = {}
    for st, r in located:
        after = getattr(r, "after_expr", None)
        own = st.render_scope if getattr(st, "render_scope", None) is not None else getattr(st, "fact_scope", None)
        bd = getattr(r, "binder_depth", None)
        if after is None or own is None:
            return None
        own = tuple(own)
        shifts = B34_SHIFTS if bd is None else ((bd - len(own),) if bd >= len(own) else ())
        if not shifts:
            return None
        for d in defines:
            try:
                vk = K(d.value_expr, d.value_scope, memo=memo)
                for k in shifts:
                    sk = K(after, own + tuple(TW._ScopeBinding("", None) for _ in range(k)), memo=memo)
                    if any(sub == vk for sub in _subkeys(sk)):
                        return True
            except Exception:
                return None
    return False

# ---- W14-B34-STATED (claude-30, 2026-12-02, pack 68): (d) exempts a calculation that opens at the fact as stated --
# The first term of an align block is the chain's opening term (row 0's before_expr).  When that term is, on the
# explicit-spine display erasure, a side of the owning Step's typed statement, and that side neither refers to n's
# binder nor has a subterm with n's value refold key, the calculation opens at the fact exactly as the fact states
# it, and the fact does not use n: the text that looks like V is not n's value standing for n (tunk01 crosscap
# hget: the goal states edgePoint(2g, 2j+1, t), i1 is defined later as 2j+1 of another type).  This is the
# align-block counterpart of _fact_statement_uses_defined_name (a literal copy in the source fact is faithful).
# The same holds when n is not bound at the Step at all (every Define of n lies in a scope extending the Step's).
# Not exempt: an opening term that is not a stated side (b90A01 before its definition row: the captured product
# with u's value is not the stated side g u g^-1 u^-1); a stated side that refers to n or contains n's value
# as a term (the printer's fact refold owes n there); an undecidable case (no walk, no scope, no tree).
def _relation_sides(expression):
    from mfuton.lean.latex_pp import _expr
    from mfuton.lean.latex_pp.printer_helpers import _spine, _strip_const
    head, args = _spine(expression)
    if not (_expr.is_const(head) and _strip_const(_expr.const_name(head))
            in ("Eq", "LE.le", "LT.lt", "GE.ge", "GT.gt", "Ne", "HasSubset.Subset")):
        return ()
    values = [a for a, _info in args]
    return tuple(values[-2:]) if len(values) >= 2 else ()


def _tree_has(t, v, lift, d=0):
    """Whether erasure tree v (its loose bvars lifted by `lift`) occurs in t; under d binders of t it is lifted by d
    more."""
    if t is None:
        return True
    if t == _tree_map_bvars(v, lambda j, e: ("bvar", j + lift + d) if j >= e else ("bvar", j)):
        return True
    if not isinstance(t, tuple) or not t:
        return False
    if t[0] in ("lam", "forallE") and len(t) == 3:
        return _tree_has(t[1], v, lift, d) or _tree_has(t[2], v, lift, d + 1)
    if t[0] == "letE" and len(t) == 4:
        return any(_tree_has(x, v, lift, d) for x in t[1:3]) or _tree_has(t[3], v, lift, d + 1)
    return any(isinstance(x, tuple) and _tree_has(x, v, lift, d) for x in t)


def _stated_opening(walked, name, prefix):
    """True when the page line is the opening term of every chain it locates to, and that term is a side of the
    chain owner's statement as stated, a side that does not use n (see above)."""
    if walked is None:
        return False
    prefix = list(prefix)
    if len(prefix) != 1 or not prefix[0]:
        return False
    every = walked[0]
    from mfuton.lean.blueprint_render import paper_walk as PW
    from mfuton.lean.blueprint_render.paper_proof_walk import term_walk as TW
    K = TW._Walk._fact_refold_key
    defines = [st for st in every if st.kind == "define" and st.name == name
               and getattr(st, "value_expr", None) is not None and getattr(st, "value_scope", None) is not None]
    if not defines:
        return False

    def tree(e):
        t = PW._display_erasure_tree(e, erasing_heads=True)
        return None if t is None else _tree_anon(PW._explicit_spine_tree(t))
    located = []
    for st in every:
        chains = [list(getattr(st, "rewrite_chain", None) or ())]
        for piece in getattr(st, "rewrite_pieces", None) or ():
            chains.append(list(getattr(piece, "rewrite_chain", None) or ()))
        for chain in chains:
            if chain and isinstance(getattr(chain[0], "before", None), str) and \
                    re.sub(r"\s+", " ", _strip_links(chain[0].before)).strip() == prefix[0]:
                located.append((st, chain[0]))
    if not located:
        return False
    memo = {}
    for st, r in located:
        own = st.render_scope if getattr(st, "render_scope", None) is not None else getattr(st, "fact_scope", None)
        before, bd = getattr(r, "before_expr", None), getattr(r, "binder_depth", None)
        if own is None or before is None or getattr(st, "expr", None) is None or bd != len(own):
            return False
        own = tuple(own)
        placed = [d for d in defines if len(own) > len(d.value_scope) and own[len(d.value_scope)].name == name
                  and all(a.identity is b.identity for a, b in zip(own, d.value_scope))]
        # n not bound at the Step at all: every Define of n is pushed inside a scope extending the Step's own (the
        # Step's scope is an identity-prefix of each value_scope; m93J05 sin_mean_zero: the goal is rewritten by
        # Lemma 1 before `let a`), so the statement cannot use n and no refold of it is owed there
        outside = not placed and bool(defines) and all(len(own) <= len(d.value_scope)
                                     and all(a.identity is b.identity for a, b in zip(own, d.value_scope))
                                     for d in defines)
        if not placed and not outside:
            return False
        try:
            tb = tree(before)
            sides = [side for side in _relation_sides(st.expr) if tb is not None and tree(side) == tb]
            if not sides:
                return False
            for side in sides if placed else ():
                sk = K(side, own, memo=memo)
                for d in placed:
                    vk = K(d.value_expr, tuple(d.value_scope), memo=memo)
                    if _erased_refs(side, len(own) - 1 - len(d.value_scope)) is not False:
                        return False
                    if any(sub == vk for sub in _subkeys(sk)):
                        return False
                    # the value as a term on the erasure tree too (Subtype.mk v _ read as v; b90A01's u)
                    tv = tree(d.value_expr)
                    if tv is None or _tree_has(tree(side), tv, len(own) - len(d.value_scope)):
                        return False
        except Exception:
            return False
    return True


_FAMILY_CONSTS = {"Classical.choose", "Exists.choose", "Classical.choose_spec", "Classical.indefiniteDescription",
                  "Classical.epsilon"}


def _top_ops(value):
    """Binary operators of a rendering outside every bracket: {"add", "mul"}."""
    depth, flat = 0, []
    for ch in value:
        if ch in "({[":
            depth += 1
        elif ch in ")}]":
            depth -= 1
        elif depth == 0:
            flat.append(ch)
    t = "".join(flat)
    ops = set()
    if re.search(r"\s[+-]\s", t):
        ops.add("add")
    if re.search(r"\\cdot|\\times|\\circ|/", t):
        ops.add("mul")
    return ops


def _subterm_match(vrx, seg, value):
    """A match of the value's rendering that is a whole operand: a sum is not glued to a product
    or power (2 \\cdot |x_0| + 2 does not contain the sum |x_0| + 2), a product not to a power.
    A bracketed value ((D)) is a whole operand wherever it stands."""
    ops = _top_ops(value)
    for m in vrx.finditer(seg):
        before = seg[:m.start()].rstrip()
        after = seg[m.end():].lstrip()
        tight = ()
        if "add" in ops:
            tight = ("\\cdot", "\\times", "^", "_", "/", "-", "\\circ")
        elif "mul" in ops:
            tight = ("^", "_")
        if tight and (before.endswith(tight) or after.startswith(tight)):
            continue
        return True
    return False


def _lines_with_scope(proof):
    """Yield (line_index, raw_line, scope_path): scope_path is the tuple of open itemize ids."""
    path, counter = [0], [0]
    for i, raw in enumerate(proof.split("\n")):
        s = raw.strip()
        if s.startswith("\\begin{itemize}"):
            counter[0] += 1
            path.append(counter[0])
            continue
        if s.startswith("\\end{itemize}"):
            if len(path) > 1:
                path.pop()
            continue
        yield i, raw, tuple(path)


def _in_scope(intro_path, here_path):
    return here_path[:len(intro_path)] == intro_path


def check(row, const, constants):
    proof = row.get("proof") or ""
    if not proof.strip():
        return []
    if const is None or getattr(const, "value_expression", None) is None:
        return [{"reason": "unmeasured: no elaborated constant/value for the declaration", "anchor": ""}]
    B1 = _b1()
    decl = row["declaration"]
    hygienic = set()
    binders = _binders(const, hygienic)
    if binders is None:
        return [{"reason": "unmeasured: binder walk budget (400000 nodes) exhausted", "anchor": ""}]
    hits, seen = [], set()

    def hit(reason, anchor):
        if reason in seen:
            return
        seen.add(reason)
        hits.append({"reason": reason, "anchor": anchor.strip()[:200]})

    lines = list(_lines_with_scope(proof))
    prefix = "local:" + decl + ":"

    # (a)/(b): data introductions by anchor
    intros = []   # (line, path, name, display, raw)
    for i, raw, path in lines:
        for m in _ANCHOR.finditer(raw):
            key = m.group(1)
            name = key[len(decl) + 1:] if key.startswith(decl + ":") else key.rsplit(":", 1)[-1]
            recs = binders.get(name)
            if not recs or not all(r["data"] for r in recs):
                continue
            if name in hygienic and _SUPPOSE_BEFORE.search(raw[:m.start()]):
                # W5-B3INTRO: this anchor is a hygienic hypothesis's ("suppose h: z ∈ …"), carrying
                # the base name of a data binder h; it introduces no data binder.  Only this anchor
                # is skipped: the data binder h's own introductions are still compared.
                continue
            t = _LEADTOK.match(_strip_links(m.group(2)))
            if not t:
                continue
            d = B1._sub_norm(t.group(1))
            # an introduction after a sentence on the same item ("First, we show ...: Let i be
            # given.") opens a flattened sub-proof: its scope is that line only
            before = re.sub(r"^\\item\s*", "", raw[:m.start()].strip())
            local = bool(re.search(r"[.:]\s*(?:Let|Fix|Take|Suppose|Define|Obtain|We have|From)?[^.:]*$", before)) and bool(before)
            define = m.group(2) if raw[:m.start()].rstrip().endswith("Define") else None
            intros.append((i, path + (("line", i),) if local else path, name, d, raw, define))
    for a in range(len(intros)):
        i2, p2, n2, d2, raw2, def2 = intros[a]
        for b in range(a):
            i1, p1, n1, d1, _raw1, def1 = intros[b]
            if i1 == i2 or not _in_scope(p1, p2):
                continue
            if def1 is not None and def1 == def2:
                continue  # the same definition restated: one object
            if d1 == d2:
                different = (n1 != n2) or (len(binders[n1]) >= 2 and _nested_same_name(binders[n1]))
                if different:
                    hit(f"two binders printed as {d2} in overlapping scopes ({n1}, {n2})", raw2)
            elif n1 == n2 and len(binders[n1]) == 1:
                hit(f"one binder {n1} printed as {d1} and {d2}", raw2)

    # (c): a formula binding d that also shows a constant-backed object headed d
    local_disp = set()
    for n, recs in binders.items():
        if any(r["data"] for r in recs) and not B1._is_internal(n):
            d = B1._n2l(n)
            if d:
                local_disp.add(B1._sub_norm(d))
    if local_disp:
        rx = B1._display_rx(sorted(local_disp, key=len, reverse=True))
        for i, raw, path in lines:
            for m in _SEG.finditer(raw):
                seg = m.group(1) if m.group(1) is not None else m.group(2)
                # a primed letter (x') is the printer's rename apart: another display
                plain = re.sub(r"(?<![A-Za-z\\])[A-Za-z](?:'+|\^\{\\prime+\})", " § ", _strip_links(seg))
                bound = set(B1._bound_tokens(B1._sub_norm(plain), rx))
                bound |= {v for v in _TEXT_BINDER_VAR.findall(plain) if v in local_disp}
                if not bound:
                    continue
                for lm in re.finditer(r"\\leanref\{", seg):
                    a, j = B1._group(seg, lm.end() - 1)
                    if j >= len(seg) or seg[j] != "{":
                        continue
                    tgt, _ = B1._group(seg, j)
                    if tgt not in _FAMILY_CONSTS:
                        continue  # a family chosen in the proof is a separate object; notation
                                  # over the bound variable itself (a_{j}, f in L^p) is not
                    hm = re.match(r"\s*([A-Za-z])(?:_\{|_[A-Za-z0-9]|\()", _strip_links(a))
                    if hm and hm.group(1) in bound:
                        hit(f"formula binds {hm.group(1)} and also shows another object ({tgt}) as {hm.group(1)}", raw)

    # (f): an anchorless Take/Let binds a letter an anchored introduction in scope already carries
    def _data_displays(d):
        """Data binder records of the term whose display is d: [(name, rec)]."""
        out = []
        for n, recs in binders.items():
            if B1._is_internal(n) or B1._sub_norm(B1._n2l(n) or "") != d:
                continue
            out.extend((n, r) for r in recs if r["data"])
        return out

    for i, raw, path in lines:
        if not _TAKE_LINE.match(raw) or _INTRO_ANCHOR.search(raw):
            continue
        sm = _SEG.search(raw)
        if not sm:
            continue
        t = _LEADTOK.match(_strip_links(sm.group(1) if sm.group(1) is not None else sm.group(2)))
        if not t:
            continue
        d = B1._sub_norm(t.group(1))
        if not d or len(d) != 1:
            continue  # only a bare single-letter display is compared here
        recs_d = _data_displays(d)
        if len({id(r["node"]) for _n, r in recs_d}) < 2:
            continue  # one binder only: no second object the letter could name
        for i1, p1, n1, d1, _raw1, _def1 in intros:
            if i1 < i and d1 == d and _in_scope(p1, path):
                hit(f"anchorless Take binds {d}, already the display of {n1} in scope", raw)
                break

    # (g): a cited constant's printed statement rebinds the display of an in-scope page binder
    for i, raw, path in lines:
        indisp = sorted({d1 for i1, p1, _n1, d1, _r1, _df1 in intros
                         if i1 < i and _in_scope(p1, path) and d1}, key=len, reverse=True)
        if not indisp:
            continue
        rx_in = B1._display_rx(indisp)
        for lm in re.finditer(r"\\leanref\{", raw):
            _a, j = B1._group(raw, lm.end() - 1)
            if j >= len(raw) or raw[j] != "{":
                continue
            tgt, k = B1._group(raw, j)
            if tgt.startswith("local:"):
                continue  # a page fact, not a cited constant
            m = re.match(r"\s*\(?\s*\\\((.*?)\\\)", raw[k:], re.S)
            if not m:
                continue  # no statement printed in parentheses after the citation
            plain = re.sub(r"(?<![A-Za-z\\])[A-Za-z](?:'+|\^\{\\prime+\})", " § ", _strip_links(m.group(1)))
            for d in sorted(set(B1._bound_tokens(B1._sub_norm(plain), rx_in))):
                hit(f"cited fact {tgt} rebinds the page's {d} in its printed statement", raw)

    # (d): Define n = V, V printed again in n's scope
    stmt = _strip_links(row.get("body") or "")
    walked = [_UNWALKED]  # the paper walk, run once and only when an unanchored line needs it
    for i, raw, path in lines:
        m = re.search(r"Define \\leanref\{\}\{" + re.escape(prefix) + r"([^}]*)\}\s*\\\((.*?)\\\)", raw)
        if not m:
            continue
        name, formula = m.group(1), _strip_links(m.group(2))
        recs = [r for r in binders.get(name, ()) if r["data"] and r["value"] is not None]
        if not recs or all(_atomic(r["value"]) for r in recs):
            continue
        lhs_rhs = formula.split("=", 1)
        if len(lhs_rhs) != 2:
            continue
        value = lhs_rhs[1].strip()
        if len(value) < 3 or re.fullmatch(r"[A-Za-z0-9]+", value):
            continue
        # a value starting with "(" must not be an argument list: tr(D) is not a copy of (D)
        ndisp = lhs_rhs[0].strip()
        ndisp_rx = re.compile(r"(?<![A-Za-z\\])" + re.escape(ndisp) + r"(?![A-Za-z0-9])")
        vrx = re.compile((r"(?<![A-Za-z\\}\)\]])" if value[0] in "([" else r"(?<![A-Za-z\\])")
                         + re.escape(value) + r"(?![A-Za-z0-9_^])")
        for j, raw2, path2 in lines:
            if j <= i or not _in_scope(path, path2):
                continue
            if re.search(r"Define \\leanref\{\}\{" + re.escape(prefix + name) + r"\}", raw2):
                break  # redefined
            if re.search(r"Define \\leanref\{\}\{", raw2):
                continue  # another definition's own right-hand side (u_C = the same formula as u_R)
            for sm in _SEG.finditer(raw2):
                seg = _strip_links(sm.group(1) if sm.group(1) is not None else sm.group(2))
                typed_fact = _fact_statement_uses_defined_name(
                    raw2, sm.start(1 if sm.group(1) is not None else 2),
                    sm.end(1 if sm.group(1) is not None else 2), decl, binders, recs)
                if (_subterm_match(vrx, seg, value) and seg not in stmt
                        and not ndisp_rx.search(vrx.sub(" ", seg))
                        and typed_fact is not False):
                    if typed_fact is None:
                        # W13-B34-CHECK: no fact anchor; the walk's Step for this line decides
                        if walked[0] is _UNWALKED:
                            walked[0] = _r1()._walk_steps(row, constants)
                        if _unanchored_typed_copy(walked[0], name, raw2) is False:
                            break
                    hit(f"value of {name} printed where {name} stands ({value[:60]})", raw2)
                    break
        # align blocks
        in_align = False
        block = []
        for j, raw2, path2 in lines:
            s = raw2.strip()
            if "\\begin{align" in s:
                in_align = True
                block = []
            if in_align and "\\begin{align" not in s and "\\end{align" not in s:
                block.append(_row_term(raw2))
            if in_align and j > i and _in_scope(path, path2) and not s.startswith("Define"):
                seg = _strip_links(s)
                if _subterm_match(vrx, seg, value) and "\\begin{align" not in s:
                    # W14-B34-CHECK: a row whose typed step is exactly the unfolding of n is justified by
                    # n's own Define (the walk decides; the text only locates the row)
                    if walked[0] is _UNWALKED:
                        walked[0] = _r1()._walk_steps(row, constants)
                    if _unfolding_row(walked[0], name, block) or _stated_opening(walked[0], name, block):
                        continue
                    # W14-CHKMISC: an align row has no fact anchor; the walk's Step for it decides, as
                    # for an unanchored sentence (m97A04: (i + 1) in a real product, not q : Fin n)
                    if _unanchored_typed_copy(walked[0], name, raw2) is False:
                        continue
                    # W14-B34-MISC: the row's own typed endpoint decides when no sentence locates it
                    if _align_row_typed_copy(walked[0], name, block) is False:
                        continue
                    hit(f"value of {name} printed where {name} stands ({value[:60]})", raw2)
            if "\\end{align" in s:
                in_align = False

    # (e): one tag on two lines
    where = {}
    for i, raw, path in lines:
        for t in set(_TAG.findall(raw)):
            where.setdefault(t, []).append(raw)
    for t, rows in where.items():
        if len(rows) >= 2:
            hit(f"tag ({t}) names two facts", rows[1])
    return hits
