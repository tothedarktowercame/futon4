"""T2 learns nonzeroness from a typed positive norm equality."""
import dataclasses
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

RULE = os.path.join(HERE, "rules", "check_T2.py")
spec = importlib.util.spec_from_file_location("check_T2_norm_nonzero", RULE)
T2 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(T2)

MODULE = "problems.a94J06.lean.Main"
DECL = "APM94A6.conj_eq_inv_on_circle"
DECL_GT = "APM94A6.apm_a94J06_outside"


def _const():
    return typed_flags.constants(MODULE)[DECL]


def test_positive_norm_equality_certifies_inverse_denominator():
    reasons = T2.check({"declaration": DECL, "proof": ""}, _const(), typed_flags.constants)
    assert reasons == []


def test_bad_case_without_norm_certificate_stays_unmeasured():
    const = _const()
    # Remove the typed hypothesis `‖z‖ = 1`, retaining the unconstrained point
    # and conclusion containing z⁻¹.
    body = T2.X.binder_body(const.type_expression)
    conclusion = T2.X.binder_body(body)
    planted = dataclasses.replace(const, type_expression=conclusion, value_expression=None)
    reasons = T2.check({"declaration": DECL, "proof": ""}, planted, typed_flags.constants)
    assert reasons and reasons[0]["reason"].startswith("unmeasured: 0⁻¹ with an undecided denominator")


def test_positive_lower_bound_on_norm_certifies_the_point():
    const = typed_flags.constants(MODULE)[DECL_GT]
    reasons = T2.check({"declaration": DECL_GT, "proof": ""}, const, typed_flags.constants)
    assert reasons == [{
        "reason": "unmeasured: 0⁻¹ with an undecided denominator ×2; "
                  "x/0 with an undecided denominator ×1",
        "anchor": "",
    }]
