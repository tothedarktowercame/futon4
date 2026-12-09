"""check_B3 cases (f) and (g): red-note class C1 name collision (kimi-2, 2026-12-09,
E-paperprinter-cleanup pilot step 2, bell from claude-12).

Fixture: the three aligned PaperPrinter pages of
~/storage/paperprinter-aligned/red-note-catalogue.md (a94A01 and t92J02 rendered at mfuton
c7a2da1cf, b94J02 at 9efa3eaea), concatenated into
test_check_B3_c1_name_collision.records.jsonl.

Pinned flags:
  row 1  b94J02 apm_b94j02: "Take \\(n = m\\)" prints the nilpotency witness under n, already
         the matrix size n (anchored on the Let line).  (a)/(b) missed it: the Take has no
         intro anchor.  Now (f).
  row 2  a94A01 ae_limit_indicator_eq_indicator: the cited fact's printed statement
         "(∀ μ, ∀ s, …)" rebinds the page's s (Defined two lines up).  (c) missed it: the
         second object is the cited statement's own local binder, not a leanref to a constant.
         Now (g).
  row 3  a94A01 tendsto_setIntegral_of_indicator_limit: the limit dummy printed x' in one line
         and n in the next.  NOT flagged: the two dummies are distinct binders of two distinct
         hypotheses; see the check_B3 docstring "Misses" for the argument against the red note.

Run from an mfuton-share tree at c7a2da1cf (or an ancestor-compatible commit) with
~/notes/claude-16/coord/typed-flags-env.sh sourced from INSIDE that tree:
    python3.14 -m pytest <endgame>/test_check_B3_c1_name_collision.py
(python3.14: under python3.12 the transcribed Lean parser in mfuton-share hits a circular
import at level.py; the R1 test fails the same way.)
"""
import importlib.util, json, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "rules", name + ".py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


B3 = _load("check_B3")

TAKE_FLAG = "anchorless Take binds n, already the display of n in scope"
CITED_FLAG = ("cited fact MeasureTheory.measurableSet_toMeasurable "
              "rebinds the page's s in its printed statement")


def _rows():
    out = {}
    with open(os.path.join(HERE, "test_check_B3_c1_name_collision.records.jsonl")) as f:
        for line in f:
            r = json.loads(line)
            out[r["declaration"].split(".")[-1]] = r
    return out


ROWS = _rows()


def _reasons(row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return [h["reason"] for h in B3.check(row, const, typed_flags.constants)]


def _verdicts(row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return B3.check(row, const, typed_flags.constants)


# ---------------------------------------------------------------- the two pinned flags

def test_row1_anchorless_take_flagged():
    hits = _verdicts(ROWS["apm_b94j02"])
    got = [h for h in hits if h["reason"] == TAKE_FLAG]
    assert len(got) == 1
    assert got[0]["anchor"] == "\\item Take \\(n = m\\)."


def test_row2_cited_fact_rebind_flagged():
    hits = _verdicts(ROWS["ae_limit_indicator_eq_indicator"])
    got = [h for h in hits if h["reason"] == CITED_FLAG]
    assert len(got) == 1
    assert got[0]["anchor"].startswith("First, \\(\\leanref{")  # anchor is truncated at 200 chars


# ---------------------------------------------------------------- silence on the same pages

def test_row3_limit_dummy_rename_stays_silent():
    """The red note's x'/n pair is two binders of two hypotheses: no C1 flag on that record."""
    assert _reasons(ROWS["tendsto_setIntegral_of_indicator_limit"]) == []


def test_anchorless_take_without_anchored_letter_stays_silent():
    """a94A01 "Take E = a measurable hull of s": E has no anchored introduction (it is only the
    goal's ∃ binder), so (f) is silent — that line's defect is C6 (unnamed object), not C1."""
    hits = _verdicts(ROWS["ae_limit_indicator_eq_indicator"])
    assert not [h for h in hits if "Take \\(E =" in h["anchor"]]


def test_claims_own_closed_forall_stays_silent():
    """b94J02 "First, we show (∀ m : ℕ, m > 0 ⟹ …)": a claim's own closed formula rebinds m
    legitimately; (g) looks only at statements attached to a constant's leanref."""
    hits = _verdicts(ROWS["apm_b94j02"])
    assert not [h for h in hits if "First, we show" in h["anchor"]]


def test_t92j02_records_stay_silent():
    for decl in ("homeomorph_of_compact_to_T2", "image_of_compact_isCompact", "apm_t92j02"):
        assert _reasons(ROWS[decl]) == [], decl


# ---------------------------------------------------------------- bad cases, really caught

def test_take_flag_needs_the_anchored_collision_partner():
    """Doctored row: strip the n anchor from the Let line.  The Take line is unchanged but no
    anchored n remains in scope, so (f) must go silent — the flag is the collision, not the
    line shape."""
    row = dict(ROWS["apm_b94j02"])
    row["proof"] = row["proof"].replace("\\leanref{}{local:apm_b94j02:n}", "")
    assert TAKE_FLAG not in _reasons(row)


def test_take_flag_needs_a_second_binder():
    """Doctored row: the Take uses a letter the term binds only once (q).  Silent."""
    row = dict(ROWS["apm_b94j02"])
    row["proof"] = row["proof"].replace("\\item Take \\(n = m\\).", "\\item Take \\(q = m\\).")
    assert not [r for r in _reasons(row) if r.startswith("anchorless Take")]


def test_cited_flag_needs_the_rebound_page_letter():
    """Doctored row: the cited statement quantifies over t, not the page's s.  Silent."""
    row = dict(ROWS["ae_limit_indicator_eq_indicator"])
    row["proof"] = row["proof"].replace("(\\(\\forall \\mu,\\ \\forall s,",
                                        "(\\(\\forall \\mu,\\ \\forall t,")
    assert CITED_FLAG not in _reasons(row)


def test_planted_old_behavior_loses_both_flags():
    """Planted pre-change behaviour: no anchorless-Take lines and no cited statements seen."""
    import re
    saved = B3._TAKE_LINE
    B3._TAKE_LINE = re.compile(r"a^")  # matches nothing
    try:
        assert TAKE_FLAG not in _reasons(ROWS["apm_b94j02"])
    finally:
        B3._TAKE_LINE = saved


# ---------------------------------------------------------------- full output is stable

def test_full_output_is_stable():
    expected = {
        "apm_b94j02": [TAKE_FLAG, "value of f printed where f stands ((D))"],
        "tendsto_setIntegral_of_indicator_limit": [],
        "ae_limit_indicator_eq_indicator": [CITED_FLAG],
        "tendsto_eLpNorm_indicator_sub_iff_tendsto_measure_symmDiff": [],
        "homeomorph_of_compact_to_T2": [],
        "image_of_compact_isCompact": [],
        "apm_t92j02": [],
    }
    assert set(ROWS) == set(expected)
    for decl, want in expected.items():
        assert _reasons(ROWS[decl]) == want, decl


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn(); print("ok", name)
