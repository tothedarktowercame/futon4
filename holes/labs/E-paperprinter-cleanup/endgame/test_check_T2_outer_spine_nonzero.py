"""T2 uses only unconditional outer-spine denominator certificates."""
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

RULE = os.path.join(HERE, "rules", "check_T2.py")
spec = importlib.util.spec_from_file_location("check_T2_outer_spine_nonzero", RULE)
T2 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(T2)

MODULE = "problems.m98A06.lean.Main"
DECL = "apm_m98A06_stationary_nonresonant_classification_of_duBoisReymond"
BAD_MODULE = "problems.a94J06.lean.Main"
BAD_DECL = "APM94A6.apm_a94J06_at_zero"


def _check(module, declaration):
    const = typed_flags.constants(module)[declaration]
    return T2.check({"declaration": declaration, "proof": ""}, const, typed_flags.constants)


def test_outer_spine_nonzero_certificate_closes_statement_denominator():
    # The outer proof spine establishes `sin a != 0` before constructing the
    # iff whose statement divides by `sin a`.
    assert _check(MODULE, DECL) == []


def test_switching_off_spine_collection_restores_the_unmeasured_site(monkeypatch):
    monkeypatch.setattr(T2, "_collect_outer_spine_nonzero", lambda _e: None)
    assert _check(MODULE, DECL) == [{
        "reason": "unmeasured: x/0 with an undecided denominator ×1",
        "anchor": "",
    }]


def test_really_uncertified_denominator_stays_unmeasured():
    # No outer-spine nonzero fact is available for the integration variable.
    assert _check(BAD_MODULE, BAD_DECL) == [{
        "reason": "unmeasured: x/0 with an undecided denominator ×1",
        "anchor": "",
    }]
