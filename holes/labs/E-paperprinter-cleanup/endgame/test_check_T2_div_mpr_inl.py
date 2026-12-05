"""check_T2 and `div_eq_zero_iff.mpr (Or.inl h)` (claude-35, 2026-12-05; claude-16 45979 Q1).

div_eq_zero_iff states a / b = 0 ↔ a = 0 ∨ b = 0, whose b = 0 disjunct is the convention.  Its
`.mpr` given `Or.inl h` proves a / b = 0 from a = 0 alone and never uses that disjunct, so T2 does
not flag it (apm_a03j06 `hc`, pilot page a03J06).  A use that supplies the b = 0 disjunct (`Or.inr`),
or a disjunction the term does not resolve, is still flagged.
Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 -m pytest <endgame>/test_check_T2_div_mpr_inl.py
"""
import dataclasses, importlib.util, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

_spec = importlib.util.spec_from_file_location("check_T2", os.path.join(HERE, "rules", "check_T2.py"))
T2 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(T2)

MODULE = "problems.a03J06.lean.Main"
MAIN = "apm_a03j06"
FLAG = "uses div_eq_zero_iff"


def _const():
    return typed_flags.constants(MODULE)[MAIN]


def _mpr_uses(e, out):
    """The `Iff.mpr _ _ div_eq_zero_iff _` nodes of a term."""
    e = T2._strip(e)
    n, a = T2._head(e)
    if n == "Iff.mpr" and len(a) == 4 and T2._head(a[2])[0] == "div_eq_zero_iff":
        out.append(e)
    for ch in e.children():
        _mpr_uses(ch, out)
    return out


def _hits(e):
    hits, unknown = [], []
    T2._SEEN.clear()
    T2._rec(e, T2.Ctx(), 0, {"declaration": MAIN, "proof": ""}, hits, unknown, None)
    return [what for _, what, _ in hits]


def _with_last_argument(e, argument):
    assert e.function is None  # a flat const-headed spine: the four arguments are e.arguments
    return dataclasses.replace(e, arguments=e.arguments[:-1] + (argument,))


def _use():
    uses = _mpr_uses(_const().value_expression, [])
    assert len(uses) == 1 and T2._head(T2._head(uses[0])[1][3])[0] == "Or.inl"
    return uses[0]


def test_mpr_given_the_left_disjunct_is_not_flagged():
    assert not any(FLAG in w for w in _hits(_use()))
    reasons = [h["reason"] for h in T2.check({"declaration": MAIN, "proof": ""}, _const(), typed_flags.constants)]
    assert not any(FLAG in r for r in reasons), reasons


def test_bad_case_mpr_given_the_convention_disjunct_is_flagged():
    """Or.inr supplies b = 0: the proof relies on the convention."""
    use = _use()
    inl = T2._strip(use.arguments[-1])
    assert inl.function is None and inl.head == "Or.inl"
    inr = dataclasses.replace(inl, head="Or.inr")
    assert any(FLAG in w for w in _hits(_with_last_argument(use, inr)))


def test_bad_case_mpr_given_an_unresolved_disjunction_is_flagged():
    """A disjunction the term does not resolve (a bound hypothesis a = 0 ∨ b = 0) may be the b = 0 case."""
    opaque = dataclasses.replace(T2._strip(_use().arguments[-1]), head="h", arguments=(),
                                 argument_binder_infos=(), bound_index=0)
    assert T2.X.ctor_of(opaque) == "bvar"
    assert any(FLAG in w for w in _hits(_with_last_argument(_use(), opaque)))


def test_bad_case_without_the_exemption_hc_is_flagged(monkeypatch):
    """Planted defect: the supplied-disjunct table is empty; hc is flagged as at f457ae644."""
    monkeypatch.setattr(T2, "_SUPPLIED", set())
    assert any(FLAG in w for w in _hits(_use()))


if __name__ == "__main__":
    import pytest
    sys.exit(pytest.main([__file__, "-q"]))
