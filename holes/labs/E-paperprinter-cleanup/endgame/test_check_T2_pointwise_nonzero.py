"""T2 reads direct pointwise nonzero hypotheses without leaking conditions."""
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

RULE = os.path.join(HERE, "rules", "check_T2.py")
spec = importlib.util.spec_from_file_location("check_T2_pointwise_nonzero", RULE)
T2 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(T2)

GOOD_MODULE = "problems.a94J08.lean.Main"
GOOD_DECL = "ApmCanaries.A94J08.norm_inv_le_one_of_lower_bound"
BAD_MODULE = "problems.a94J06.lean.Main"
BAD_DECL = "APM94A6.integral_sub_inv_of_mem"
ZERO_DECL = "apm_a94J06_integral_eq_rational"


def _check(module, declaration):
    const = typed_flags.constants(module)[declaration]
    return T2.check({"declaration": declaration, "proof": ""}, const, typed_flags.constants)


def test_direct_pointwise_nonzero_hypothesis_certifies_inverse_application():
    assert _check(GOOD_MODULE, GOOD_DECL) == []


def test_switching_off_pointwise_reader_restores_unmeasured_inverse(monkeypatch):
    monkeypatch.setattr(T2, "_pointwise_nonzero_app_key", lambda _t, _depth: None)
    assert _check(GOOD_MODULE, GOOD_DECL) == [{
        "reason": "unmeasured: 0⁻¹ with an undecided denominator ×1",
        "anchor": "",
    }]


def test_uncertified_inverse_stays_unmeasured():
    assert _check(BAD_MODULE, BAD_DECL) == [{
        "reason": "unmeasured: 0⁻¹ with an undecided denominator ×1",
        "anchor": "",
    }]


def test_real_zero_inverse_use_stays_measured():
    assert _check(BAD_MODULE, ZERO_DECL) == [{
        "reason": "proof: uses inv_zero (0⁻¹ = 0)",
        "anchor": "",
    }]
