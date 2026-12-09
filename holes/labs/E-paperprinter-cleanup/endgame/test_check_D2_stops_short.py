"""check_D2 D2.5g (kimi-1, E-paperprinter-cleanup pilot step 2, 2026-12-09): the block's final
closer proves the goal the block worked toward.

Bad cases (red-note catalogue rows 10, 11), real records of the b94J02 aligned page:
  * part (b): after `ext i j` the goal is the pointwise entry C(i, j) = 0, which the ext
    announcement states; the block closes "Hence C = 0 — using (2)." and nothing in the block
    states the entry goal (the `simp` computation tr(B·C) = C(i, j) is never printed).
  * part (c): after "suppose D² = D" the goal is tr(D) = rank(D); the closer proves
    tr(D) = dim_K im f — the final `rw [rank_eq_finrank_range_toLin …, Matrix.toLin_eq_toLin']`
    that closes the stated goal is never printed.
Good cases (the check stays silent):
  * b94J02 part (a): after intro m and assumes m > 0, A^m = 0 the goal is tr(A) = 0 and the
    closer proves exactly that.
  * a94A01 record 1 and t92J02's main theorem: every closer matches its block's goal
    (t92J02's existential closer proves ∃ h : X ≅ Y, h = f — its whole goal; red-note 12, the
    witness's function being f by rfl never said, is a missing statement inside the witness,
    not a goal-short closer, and is NOT this class).
Fixtures: rows of ~/storage/paperprinter-aligned/…records.jsonl (rendered at mfuton-share
9efa3eaea for b94J02, c7a2da1cf for a94A01/t92J02); the flags are identical when the walk runs
at either commit.  Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh
sourced:
    python3 <endgame>/test_check_D2_stops_short.py      (or pytest)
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


D2 = _load("check_D2")

FLAG_EXT = ("stops short: the closer of part (unnamed) proves \\(C = 0\\), "
            "not the pointwise goal C(i, j) = 0 its ext announcement states")
FLAG_RW = ("stops short: the closer of part (unnamed) proves "
           "\\(\\leanref{\\operatorname{tr}(D)}{Matrix.trace} = \\leanref{\\dim_{K} "
           "\\leanref{\\operatorname{im} f}{LinearMap.range}}{Module.finrank}\\), "
           "not the goal left after its 1 intro/assume Steps")


def _row(name):
    with open(os.path.join(HERE, "test_check_D2_stops_short." + name + ".records.jsonl")) as f:
        return json.loads(f.readline())


def _verdicts(row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return D2.check(row, const, typed_flags.constants)


def _reasons(row):
    return [v["reason"] for v in _verdicts(row)]


def test_b94j02_flags_both_bad_closers():
    assert _verdicts(_row("b94J02")) == [
        {"reason": FLAG_EXT, "anchor": ""},
        {"reason": FLAG_RW, "anchor": ""},
    ]


def test_b94j02_part_a_correct_closer_is_silent():
    reasons = _reasons(_row("b94J02"))
    assert not any("tr(A)" in r or "Matrix.trace} = 0" in r for r in reasons), reasons


def test_correct_pages_are_silent():
    for name in ("a94A01", "t92J02"):
        reasons = _reasons(_row(name))
        assert not any(r.startswith("stops short") for r in reasons), (name, reasons)


def test_flags_come_from_the_typed_comparison():
    """Planted vacuity: with the typed equality stubbed to always-true, the check flags
    nothing.  The two fixture flags above are the comparison's output, not a constant."""
    saved = D2._typed_eq
    D2._typed_eq = lambda _a, _b: True
    try:
        assert _verdicts(_row("b94J02")) == []
    finally:
        D2._typed_eq = saved


def test_printed_goal_closer_would_not_flag():
    """The good/bad construction against the real dependency: peel the stated goals and
    compare with what each closer proves.  Part (a)'s peeled goal IS its closer's proposition
    (good, no flag); part (c)'s peeled goal is tr(D) = rank(D), typed-different from the
    printed tr(D) = dim_K im f (bad, flagged)."""
    import walk_once
    layouts, _sentences = walk_once.walk(_row("b94J02"), typed_flags.constants)
    steps = layouts[-1]
    assert [s.kind for s in steps[19:26]] == ["part", "assume", "define", "let", "let", "let", "closer"]
    goal_c = D2._goal_after_intros(steps[19].expr, 1)
    assert goal_c is not None and not D2._typed_eq(goal_c, steps[25].expr)
    goal_a = D2._goal_after_intros(steps[7].expr, 3)
    assert goal_a is not None and D2._typed_eq(goal_a, steps[12].expr)


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn()
            print("ok", name)

