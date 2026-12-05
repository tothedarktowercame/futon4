"""check_T2 and a positive base raised to an exponent that is not a numeral (claude-34, 2026-12-05; claude-16 46077).

apm_a03J06_iteratedDeriv_eq_zero_of_natDegree_lt (pilot page a03J06) divides by 2 ^ (n * (k - m)) and by
(2 ^ n) ^ m * (2 ^ n) ^ (k - m).  T2 read a power as positive only when its base was already "pos", so a positive
numeral base with a non-numeral exponent stayed undecided and the declaration was "unmeasured: x/0 with an
undecided denominator ×2".  A positive base (a positive numeral, or a term known positive) to any exponent is
positive, so those denominators are decided.  Bad cases: a base that is not known positive -- an unconstrained
variable x, or the numeral 0 (0 ^ 0 = 1, 0 ^ (n + 1) = 0) -- still leaves the denominator undecided.
Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 -m pytest <endgame>/test_check_T2_pow_pos_base.py
"""
import dataclasses, importlib.util, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402

RULE = os.path.join(HERE, "rules", "check_T2.py")


def _load(source=None):
    spec = importlib.util.spec_from_file_location("check_T2", RULE)
    mod = importlib.util.module_from_spec(spec)
    if source is None:
        spec.loader.exec_module(mod)
    else:
        exec(compile(source, RULE, "exec"), mod.__dict__)
    return mod


T2 = _load()
MODULE = "problems.a03J06.lean.Main"
DECL = "apm_a03J06_iteratedDeriv_eq_zero_of_natDegree_lt"
UNDECIDED = "x/0 with an undecided denominator"


def _const():
    return typed_flags.constants(MODULE)[DECL]


def _reasons(mod):
    return [h["reason"] for h in mod.check({"declaration": DECL, "proof": ""}, _const(), typed_flags.constants)]


def _two_pow():
    """A 2 ^ e of the declaration whose exponent is not a numeral (2 ^ n, 2 ^ (n * (k - m)))."""
    out = []

    def go(e):
        e = T2._strip(e)
        n, a = T2._head(e)
        if n == "HPow.hPow" and len(a) == 6 and T2._num(a[4]) == 2 and T2._num(a[5]) is None:
            out.append(e)
        for ch in e.children():
            go(ch)
    go(_const().value_expression)
    assert out
    return out[0]


def _with_base(p, base):
    assert p.function is None
    return dataclasses.replace(p, arguments=p.arguments[:4] + (base,) + p.arguments[5:])


def test_positive_numeral_base_is_decided():
    assert T2._value_at_zero(_two_pow(), T2.Ctx(), 0) == "pos"
    reasons = _reasons(T2)
    assert not any(UNDECIDED in r for r in reasons), reasons


def test_bad_case_unconstrained_base_is_undecided():
    """x ^ n with x a bound variable that no hypothesis constrains: still undecided, still flagged unmeasured."""
    p = _two_pow()
    x = dataclasses.replace(T2._strip(p.arguments[4]), head="x", arguments=(), argument_binder_infos=(), bound_index=0,
                            function=None, literal=None)
    assert T2.X.ctor_of(x) == "bvar"
    xp = _with_base(p, x)
    assert T2._value_at_zero(xp, T2.Ctx(), 0) is T2.UNKNOWN
    out = []
    T2._zero_site(xp, T2.Ctx(), 0, out, "x/0")
    assert out == [("unknown", UNDECIDED)]


def test_bad_case_zero_base_is_undecided():
    """0 ^ n: 1 at n = 0, 0 otherwise; not decided."""
    p = _two_pow()
    two = T2._strip(p.arguments[4])
    lit = T2._strip(two.arguments[1])
    zero = dataclasses.replace(two, arguments=(two.arguments[0], dataclasses.replace(lit, literal=dataclasses.replace(lit.literal, value=0)))
                               + two.arguments[2:])
    assert T2._num(zero) == 0
    assert T2._value_at_zero(_with_base(p, zero), T2.Ctx(), 0) is T2.UNKNOWN


def test_bad_case_without_the_decision_a03j06_is_unmeasured():
    """Planted defect: the positive-numeral clause removed; the declaration is unmeasured x/0 ×2 as at 24b1cc5e5."""
    src = open(RULE).read()
    new = 'if b == "pos" or (isinstance(b, int) and b > 0):'
    assert src.count(new) == 1
    reasons = _reasons(_load(src.replace(new, 'if b == "pos":')))
    assert any(UNDECIDED + " ×2" in r for r in reasons), reasons


if __name__ == "__main__":
    import pytest
    sys.exit(pytest.main([__file__, "-q"]))
