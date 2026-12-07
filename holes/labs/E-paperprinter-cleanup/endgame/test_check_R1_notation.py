"""check_R1 R1.6 and notation (claude-24, 2026-12-05, claude-16 job 46166).

R1.6 flags a sentence whose ", using ..." clause names a lemma that the sentence already cites.  It
compared every \\leanref target on both sides, including the ones inside an inline formula, which
link notation: "\\(\\leanref{\\lim_{n \\to +\\infty} ...}{Filter.Tendsto}\\)" is the limit sign.  On
claude-34's 995c rooms all 13 R1.6 flags were of that kind (a97J07 9, m01J05 3, aunk04 1): a
statement and a "where" statement that both write a limit, an exponential, a norm, "differentiable
on" or "C^n at".  The lines below are a97J07's hc and second hu as rendered at pilot-int 995923cd2.
Self-contained (string lines); run with an mfuton tree's src importable:
    python3 <endgame>/test_check_R1_notation.py      (or pytest)
"""
import importlib.util, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]

_spec = importlib.util.spec_from_file_location("check_R1", os.path.join(HERE, "rules", "check_R1.py"))
R1 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(R1)

HC = '\\item We claim \\leanref{}{local:apm_a97j07:hc}\\(\\leanref{\\lim_{n \\to +\\infty} \\frac{1}{n + 1} \\cdot \\leanref{i}{Complex.I} = 0}{Filter.Tendsto}\\) — using (20): ⟦21⟧ We have \\(\\leanref{\\lim_{x \\to +\\infty} \\frac{1}{x + 1} \\cdot \\leanref{i}{Complex.I} = 0 \\cdot \\leanref{i}{Complex.I}}{Filter.Tendsto}\\) — by \\leanref{the fact that the product of convergent functions tends to the product of the limits}{Filter.Tendsto.mul}, using (20); where \\( \\leanref{\\lim_{n \\to +\\infty} \\frac{1}{n + 1} = 0}{Filter.Tendsto}\\) by \\leanref{the composition of limits}{Filter.Tendsto.comp}, using (20); where \\( \\leanref{\\lim_{x \\to +\\infty} \\leanref{i}{Complex.I} = \\leanref{i}{Complex.I}}{Filter.Tendsto}\\) by \\leanref{the fact that a constant function converges to that constant}{tendsto_const_nhds}. ⟦22⟧ Hence the claim — simplifying (22) using \\leanref{the identity \\(1 / a = a^{-1}\\)}{one_div}, \\leanref{the complex number of an inverse of a real being the inverse}{Complex.ofReal_inv}, \\leanref{the complex number of a sum of reals being the sum}{Complex.ofReal_add} and \\leanref{the identity \\(0 \\cdot a = 0\\)}{MulZeroClass.zero_mul}.'
HU2 = '\\item We claim \\leanref{}{local:apm_a97j07:hu}\\(\\leanref{\\lim_{n \\to +\\infty} u(n) = -1}{Filter.Tendsto}\\) — using (28): ⟦30⟧ We have \\(\\leanref{\\lim_{x \\to +\\infty}  - \\leanref{e^{\\frac{1}{x + 1} \\cdot \\leanref{i}{Complex.I}}}{Complex.exp} = -\\leanref{e^{0}}{Complex.exp}}{Filter.Tendsto}\\) — by \\leanref{the fact that negation preserves convergence}{Filter.Tendsto.neg}, using (28); where \\( \\leanref{\\lim_{n \\to +\\infty} \\leanref{e^{\\frac{1}{n + 1} \\cdot \\leanref{i}{Complex.I}}}{Complex.exp} = \\leanref{e^{0}}{Complex.exp}}{Filter.Tendsto}\\) by \\leanref{the composition of limits}{Filter.Tendsto.comp}, using (28). ⟦31⟧ Hence the claim \\grammargap{R2.1.1}{hypothesis simplification has an unreadable reason}.'
A92 = ("by \\leanref{Lemma 1}{apm_a92J01_p_exponent_lt_neg_one}, using "
       "\\leanref{Lemma 1}{apm_a92J01_p_exponent_lt_neg_one}")
# The hc line with the "where" clause's lemma changed to the sentence's own: a real repeat.
HC_REPEAT = HC.replace("{Filter.Tendsto.comp}, using (20)", "{Filter.Tendsto.mul}, using (20)")
T97 = r'\item We claim \(x \in K \cap \leanref{K^{c}}{Compl.compl}\); where \( x \in K\) by \leanref{the fact that the interior of a set is contained in the set}{interior_subset}, using (12); where \( x \in \leanref{K^{c}}{Compl.compl}\) by \leanref{the fact that the interior of a set is contained in the set}{interior_subset}, using (13):'
T97_REPEAT = T97.replace(
    "using (12)",
    r"using \leanref{the fact that the interior is contained in the set}{interior_subset}",
    1,
)
NOTATION_REPEAT = (r'We have \(\leanref{P}{Filter.Tendsto}\), using '
                   r'\(\leanref{Q}{Filter.Tendsto}\).')


def _reasons(lines):
    return [reason for reason, _ in R1._repeated_citations(lines)]


def test_notation_in_formulas_is_not_a_citation():
    assert _reasons([HC]) == []
    assert _reasons([HU2]) == []


def test_bad_case_formulas_compared():
    """Planted defect: the formulas are not set aside (the rule before this change)."""
    saved = R1._INLINE_MATH
    R1._INLINE_MATH = re.compile(r"(?!)")
    try:
        assert _reasons([NOTATION_REPEAT]) == [
            "repeated citation: Filter.Tendsto named again in the sentence's 'using' clause"]
    finally:
        R1._INLINE_MATH = saved


def test_a_cited_lemma_named_again_is_still_flagged():
    # Reuse in a distinct typed `where` subgoal is not repetition within a
    # using clause; both occurrences own different local premises.
    assert HC_REPEAT != HC and _reasons([HC_REPEAT]) == []
    assert _reasons([A92]) == [
        "repeated citation: apm_a92J01_p_exponent_lt_neg_one named again in the sentence's 'using' clause"]


def test_distinct_where_subgoals_may_name_the_same_lemma():
    assert _reasons([T97]) == []


def test_real_repeat_inside_one_where_using_clause_is_still_flagged():
    assert _reasons([T97_REPEAT]) == [
        "repeated citation: interior_subset named again in the sentence's 'using' clause"]


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn()
            print("ok", name)
