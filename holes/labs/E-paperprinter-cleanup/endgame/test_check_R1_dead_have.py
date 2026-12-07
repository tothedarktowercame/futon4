"""check_R1 and a `have` the proof never uses (claude-25, 2026-12-06, claude-16 job 46692).

m01J05 part 2: `have hx₀s : x₀ ∈ s := (hball hx₀ball).1` and `have hx₀bij := (hball hx₀ball).2`
(Main.lean:131-132) are never used.  The page drops them (room elision E_UNUSED_HAVE_DROPPED), so
no sentence states them.  mfuton 9f464f182 stopped forwarding their facts to the root closer
("Both parts are shown; hence …, using (28) and (30)"), where hball and hx₀ball were out of scope.
R1 then read their values as the main step's uses: "uses (30)=hx₀ball, not cited".  The rule now
skips the value of a letE binder the page does not anchor and whose body never refers to it
(`_dead_have_values`).  Record: that page, rendered at mfuton 9f464f182.
Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 <endgame>/test_check_R1_dead_have.py      (or pytest)
"""
import importlib.util, json, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402
from mfuton.lean.latex_pp import _expr  # noqa: E402


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "rules", name + ".py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R1 = _load("check_R1")
FLAG = "step apm_m01j05: uses (30)=hx₀ball, not cited"
HGDERIV = (r"\item We have \leanref{}{local:apm_m01j05:hGderiv}"
           r"\(\leanref{\mathrm{D}\leanref{\operatorname{newton\ step}(F)}"
           r"{apm_m01J05_newtonStep}(x^{*})}{fderiv} = 0\). ⟦17⟧")
COMPLETED = [
    {"reason": f"step hGderiv: uses ({tag})={name}, not cited, walk: not-premise",
     "anchor": HGDERIV}
    for tag, name in (("13", "hA"), ("7", "hF"), ("8", "hFx"), ("14", "hprod"))
]


def _row():
    with open(os.path.join(HERE, "test_check_R1_dead_have.records.jsonl")) as f:
        return json.loads(f.readline())


def _const(row):
    return typed_flags.constants(row["module"]).get(row["declaration"])


def _reasons(row):
    return [h["reason"].split(", walk")[0] for h in R1.check(row, _const(row), typed_flags.constants)]


def _verdicts(row):
    return R1.check(row, _const(row), typed_flags.constants)


def _lets(value):
    out, stack, seen = {}, [value], set()
    while stack:
        x = stack.pop()
        if id(x) in seen:
            continue
        seen.add(id(x))
        if _expr.ctor_of(x) == "letE":
            out.setdefault(_expr.binder_name(x), []).append(x)
        stack.extend(getattr(x, "arguments", ()) or ())
        if getattr(x, "function", None) is not None:
            stack.append(x.function)
    return out


def test_dead_have_uses_are_no_step_uses():
    row = _row()
    assert "using (28) and (30)." not in row["proof"]
    assert FLAG not in _reasons(row)


def test_only_unused_unanchored_haves_are_dead():
    row = _row()
    value = _const(row).value_expression
    shown = set(re.findall(r"local:[^}]*:([^:}]*)\}", row["proof"]))
    dead = R1._dead_have_values(value, shown)
    lets = _lets(value)
    assert all(id(_expr.let_value(x)) in dead for x in lets["hx₀s"] + lets["hx₀bij"])
    # hx₀ball is used (hiter's proof) and anchored; with the anchor ignored it is still not dead
    assert all(id(_expr.let_value(x)) not in R1._dead_have_values(value, set()) for x in lets["hx₀ball"])


def test_bad_case_dead_haves_counted():
    """Planted defect: no have is taken as dead (the rule before this change)."""
    saved = R1._dead_have_values
    R1._dead_have_values = lambda value, shown: set()
    try:
        assert FLAG in _reasons(_row())
    finally:
        R1._dead_have_values = saved


def test_completed_walk_full_output_is_stable():
    assert _verdicts(_row()) == COMPLETED


def test_walk_timeout_is_one_unmeasured_verdict(monkeypatch):
    import walk_once

    def timeout(*_args, **_kwargs):
        raise R1._WalkTimeout("planted timeout")

    nonwalk = ("repeated citation: planted named again in the sentence's 'using' clause",
               "A planted non-walk R1 line.")
    monkeypatch.setattr(walk_once, "walk", timeout)
    monkeypatch.setattr(R1, "_repeated_citations", lambda _lines: [nonwalk])
    assert _verdicts(_row()) == [
        {"reason": nonwalk[0], "anchor": nonwalk[1]},
        {"reason": "unmeasured: walk timeout", "anchor": ""},
    ]


def test_walk_error_is_one_unmeasured_verdict(monkeypatch):
    import walk_once

    def error(*_args, **_kwargs):
        raise RuntimeError("planted error")

    monkeypatch.setattr(walk_once, "walk", error)
    assert _verdicts(_row()) == [{"reason": "unmeasured: walk error: RuntimeError", "anchor": ""}]


def test_old_none_conversion_does_not_satisfy_timeout_contract(monkeypatch):
    """Planted old behavior: None yields measured unknowns instead of the timeout verdict."""
    monkeypatch.setattr(R1, "_walk_steps", lambda *_args, **_kwargs: None)
    got = _verdicts(_row())
    assert got != [{"reason": "unmeasured: walk timeout", "anchor": ""}]
    assert [v["reason"] for v in got] == [
        f"step hGderiv: uses ({tag})={name}, not cited, walk: unknown"
        for tag, name in (("13", "hA"), ("7", "hF"), ("8", "hFx"), ("14", "hprod"))
    ]


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn(); print("ok", name)
