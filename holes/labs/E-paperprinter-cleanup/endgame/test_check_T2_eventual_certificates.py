"""c16-W validation for exact-scope eventual-domain and sqrt certificates."""
import dataclasses
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton",
                "/home/joe/code/futon4/holes/labs/E-paperprinter-cleanup/endgame"]
import typed_flags

RULE = os.path.join(HERE, "rules", "check_T2.py")
spec = importlib.util.spec_from_file_location("check_T2_c16W", RULE)
T2 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(T2)


def _const(module, declaration):
    return typed_flags.constants(module)[declaration]


def _find(e, wanted):
    out = []
    def go(x):
        x = T2._strip(x)
        n, _ = T2._head(x)
        if n == wanted:
            out.append(x)
        for ch in x.children():
            go(ch)
    go(e)
    return out


def test_at_top_statement_certifies_only_its_scoped_lambda():
    c = _const("problems.aunk04.lean.Main", "apm_aunk04_bridge_1")
    assert T2.check({"declaration": "apm_aunk04_bridge_1", "proof": ""},
                    c, typed_flags.constants) == []
    tendsto = _find(c.value_expression, "Filter.Tendsto")
    target = next(x for x in tendsto if T2._head(x)[0] == "Filter.Tendsto"
                  and T2.X.ctor_of(T2._head(x)[1][2]) == "lam"
                  and _find(T2._head(x)[1][2], "HDiv.hDiv"))
    lam = T2._head(target)[1][2]
    out = []
    # Planted bad case: the identical denominator lambda outside its owning
    # Tendsto-atTop statement has no eventual-domain certificate.
    T2._sites(lam, T2.Ctx(), 0, out)
    assert ("unknown", "x/0 with an undecided denominator") in out


def test_sqrt_certificate_is_for_the_exact_radicand():
    c = _const("problems.a97J07.lean.Main", "apm_a97j07")
    assert T2.check({"declaration": "apm_a97j07", "proof": ""},
                    c, typed_flags.constants) == []
    sqrt = _find(c.type_expression, "Real.sqrt")[0]
    rad = T2._head(sqrt)[1][0]
    assert T2._scoped_site_key(rad, 7) in T2._CERTIFIED_NONNEG
    assert T2._head(rad)[0] == "HMul.hMul"
    # Planted bad case: a*a is not the certified a*b, even though it has the
    # same operator and scope and looks nearly identical when rendered.
    wrong = dataclasses.replace(rad, arguments=rad.arguments[:-1] + (rad.arguments[-2],))
    out = []
    T2._judge("Real.sqrt", [wrong], T2.Ctx(), 7, out)
    assert out == [("unknown", "√ of an undecided argument")]
