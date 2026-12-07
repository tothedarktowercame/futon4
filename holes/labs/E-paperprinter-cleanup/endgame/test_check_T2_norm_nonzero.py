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
STRICT_MODULE = "problems.a95A06.lean.Main"
STRICT_DECL = "summable_lacunary_deriv_terms_of_norm_lt_one"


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


def test_strictly_positive_norm_certifies_its_typed_argument():
    """The binder ``0 < ‖w‖`` certifies ``w``, not only ``‖w‖``."""
    e = typed_flags.constants(STRICT_MODULE)[STRICT_DECL].type_expression
    ctx = T2.Ctx()
    found = False
    while T2.X.ctor_of(T2._strip(e)) == "forallE":
        domain = T2.X.binder_domain(e)
        head, args = T2._head(domain)
        ctx.push(domain)
        if head == "LT.lt" and len(args) == 4 and T2._num(args[2]) == 0:
            norm_head, norm_args = T2._head(args[3])
            if norm_head == "Norm.norm" and norm_args:
                assert ctx.has("nz", norm_args[-1], len(ctx.stack) - 1)
                found = True
                break
        e = T2.X.binder_body(e)
    assert found
