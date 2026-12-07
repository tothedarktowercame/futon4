"""B1: a direction sentence owns fused lambda binders from its typed scope."""
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

spec = importlib.util.spec_from_file_location("check_B1_direction_scope", os.path.join(HERE, "rules", "check_B1.py"))
B1 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(B1)

MODULE = "problems.t97A07.lean.Main"
DECL = "T97A07.criticalValues_zero"
DIRECTION = r'Forward direction: suppose \leanref{}{local:T97A07.criticalValues_zero:hy}\(y \in \leanref{\operatorname{set\ of\ critical\ values}(f)}{T97A07.criticalValues}\). ⟦1⟧'
LATER = r'Hence \(y \in \emptyset\) — by (1).'


def _check(proof):
    row = {"module": MODULE, "declaration": DECL, "proof": proof}
    return B1.check(row, typed_flags.constants(MODULE)[DECL], typed_flags.constants)


def test_direction_sentence_introduces_its_fused_lambda_for_later_lines():
    assert _check(DIRECTION + "\n" + LATER) == []


def test_switching_off_direction_ownership_restores_the_flag(monkeypatch):
    original = B1._typed_line_binders

    def without_direction(row, const):
        sentence, domains, _direction = original(row, const)
        return sentence, domains, {}

    monkeypatch.setattr(B1, "_typed_line_binders", without_direction)
    reasons = [hit["reason"] for hit in _check(DIRECTION + "\n" + LATER)]
    assert any("uses y (local y) with no introduction in scope" in reason for reason in reasons)


def test_real_unintroduced_local_is_still_flagged():
    bad = r'We have \(y \in \leanref{\operatorname{set\ of\ critical\ values}(f)}{T97A07.criticalValues}\).'
    reasons = [hit["reason"] for hit in _check(bad)]
    assert any("uses y (local y) with no introduction in scope" in reason for reason in reasons)
