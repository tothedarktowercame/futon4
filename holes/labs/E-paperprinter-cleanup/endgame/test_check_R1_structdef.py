"""check_R1 and "\\leanref{the definition of <reading>}{S}" (W14-MODFIELD, claude-31, 2026-12-03).

The renderer (mfuton 9296f14d6+) cites a field or constructor of a module structure S as the
definition of S.  R1 counts the field as named only when the renderer's typed test
(render._module_structure_owner) says S owns it.  Records: three pages rendered at mfuton f00d94ac2.
Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 <endgame>/test_check_R1_structdef.py      (or pytest)
"""
import importlib.util, json, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

_spec = importlib.util.spec_from_file_location("check_R1", os.path.join(HERE, "rules", "check_R1.py"))
R1 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(R1)
from mfuton.lean.blueprint_render.paper_proof_walk import render as _render  # noqa: E402

A01 = "ApmCanaries.A01A06.distribution_polynomial_decay"
A02 = "ApmCanaries.A02J07.PiecewiseSmoothSlitPath.tendsto_argStar_nhdsGT_zero_or_two_pi_ps"
T96 = "apm_t96j05_BoundedRadialLevel.forget"
PSSP = "ApmCanaries.A02J07.PiecewiseSmoothSlitPath"


def _row(declaration):
    with open(os.path.join(HERE, "test_check_R1_structdef.records.jsonl")) as f:
        return next(r for r in map(json.loads, f) if r["declaration"] == declaration)


def _r1(row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return [h["reason"] for h in R1.check(row, const, typed_flags.constants)
            if not h["reason"].startswith("unmeasured")]


def _unnamed(reasons, prefix):
    return [r for r in reasons if "uses module lemma " + prefix in r and "not named" in r]


def test_definition_citation_names_the_structure_fields():
    # the excuse needs the renderer's typed owner test (mfuton 9296f14d6+); on older heads the
    # guard-off test below covers the check, and this one would fail by design
    if not hasattr(_render, "_module_structure_owner"):
        import pytest
        pytest.skip("renderer before 9296f14d6: no _module_structure_owner")
    for declaration, prefix in ((A01, "ApmCanaries.A01A06.OrliczBound."),
                                (A02, PSSP + "."), (T96, "apm_t96j05_BoundedRadialLevel.")):
        assert _unnamed(_r1(_row(declaration)), prefix) == [], declaration


def test_without_the_renderer_test_nothing_is_excused(monkeypatch):
    # heads before 9296f14d6 have no _module_structure_owner: check exactly as c27de21 did
    saved = _render.__dict__.pop("_module_structure_owner", None)
    try:
        # Isolate this test's structure-owner decision.  Removing a helper which the typed walk also
        # calls is now correctly an unmeasured walk error, covered by test_check_R1_dead_have.
        monkeypatch.setattr(R1, "_walk_steps", lambda *_args, **_kwargs: None)
        assert R1._structure_owner(PSSP + ".avoids", typed_flags.constants("problems.a02J07.lean.Main")) == ""
        assert _unnamed(_r1(_row(A01)), "ApmCanaries.A01A06.OrliczBound.") != []
    finally:
        if saved is not None:
            _render._module_structure_owner = saved


def test_bad_case_definition_of_another_structure_does_not_name_the_field():
    # the page uses PiecewiseSmoothSlitPath.avoids/.continuous; cite SlitPath (same module) instead
    row = dict(_row(A02))
    row["proof"] = row["proof"].replace("}{" + PSSP + "}", "}{ApmCanaries.A02J07.SlitPath}")
    assert _unnamed(_r1(row), PSSP + ".") != []


def test_namespace_theorem_is_not_excused_by_the_definition():
    # PiecewiseSmoothSlitPath.tendsto_gamma_nhdsGT_zero_ps is a theorem in S's namespace, not a field
    table = typed_flags.constants("problems.a02J07.lean.Main")
    assert R1._structure_owner(PSSP + ".tendsto_gamma_nhdsGT_zero_ps", table) == ""
    assert R1._structure_owner(T96, typed_flags.constants("problems.t96J05.lean.Main")) == ""
    row = dict(_row(A02))
    lemma = "\\leanref{Lemma 2}{" + PSSP + ".tendsto_gamma_nhdsGT_zero_ps}"
    assert lemma in row["proof"]
    row["proof"] = row["proof"].replace(
        lemma, "\\leanref{the definition of a piecewise-smooth slit path}{" + PSSP + "}")
    assert _unnamed(_r1(row), PSSP + ".tendsto_gamma_nhdsGT_zero_ps") != []


if __name__ == "__main__":
    fails = 0
    for name, fn in sorted(globals().items()):
        if name.startswith("test_") and callable(fn):
            try:
                fn(); print("PASS", name)
            except Exception as e:  # noqa: BLE001
                fails += 1; print("FAIL", name, repr(e)[:300])
    print("failed", fails); sys.exit(1 if fails else 0)
