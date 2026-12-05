"""check_R1 / check_R2 and a fact that cites the argument claim printed before it (claude-25,
2026-12-05, claude-16 job 46224).

aunk04 bridge_2: `have hsum := by refine tsum_eq_sum fun n hn => ?_; …`.  The renderer (mfuton
460e8b50b) prints tsum_eq_sum's inline argument proof as a claim before the fact ("We claim \\(∀ b ∉
s, f b = 0\\): ⟦4⟧" with its block), and the fact cites it: "We have hsum — since the remaining terms
are zero, using (4)."  That clears L1b (the fact was printed before the proof it depends on).  The
facts the argument proof uses, (2) hvanish and (7) h2, are cited in the claim's block; R1 follows
(4) into that block, and R2 resolves (4) as an argument claim of the fact's value (a theorem applied
to a proof lambda).  Record: that page, rendered at mfuton 460e8b50b.
Run from an mfuton tree with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 <endgame>/test_check_R1_argument_claim.py      (or pytest)
"""
import importlib.util, json, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "rules", name + ".py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R1, R2 = _load("check_R1"), _load("check_R2")
HSUM_CITES = "using (4). ⟦8⟧"


def _row():
    with open(os.path.join(HERE, "test_check_R1_argument_claim.records.jsonl")) as f:
        return json.loads(f.readline())


def _reasons(check, row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return [h["reason"] for h in check(row, const, typed_flags.constants)]


def _hsum(reasons):
    return [r for r in reasons if "hsum" in r]


def test_fact_citing_its_argument_claim_is_clean():
    row = _row()
    assert HSUM_CITES in row["proof"]
    assert _hsum(_reasons(R1.check, row)) == []
    assert _hsum(_reasons(R2.check, row)) == []


def test_bad_case_claim_not_followed():
    """Planted defect: argument claims are not recognised (the rules before this change)."""
    saved1, saved2 = R1.ARGUMENT_CLAIM, R2.ARGUMENT_CLAIM
    R1.ARGUMENT_CLAIM = R2.ARGUMENT_CLAIM = __import__("re").compile(r"(?!)")
    try:
        row = _row()
        assert sorted(r.split(", walk")[0] for r in _hsum(_reasons(R1.check, row))) == [
            "step hsum: uses (2)=hvanish, not cited", "step hsum: uses (7)=h2, not cited"]
        assert _hsum(_reasons(R2.check, row)) == ["unmeasured: fact hsum: tag (4) unresolved"]
    finally:
        R1.ARGUMENT_CLAIM, R2.ARGUMENT_CLAIM = saved1, saved2


def test_bad_case_fact_cites_nothing():
    """A fact that does not cite the claim still misses hvanish and h2."""
    row = dict(_row())
    row["proof"] = row["proof"].replace(HSUM_CITES, "⟦8⟧")
    assert len(_hsum(_reasons(R1.check, row))) == 2


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn()
    print("ok")
