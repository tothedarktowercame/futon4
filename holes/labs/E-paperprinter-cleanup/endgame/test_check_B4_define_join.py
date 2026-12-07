"""check_B4 and two shadowed lets of one name (claude-16, 2026-12-07, c16-V2/V3).

m01J05 binds `K` twice: `let K : NNReal := ⟨q, hq0⟩` (part 1, Main.lean:44, printed as a "Let" line)
and `let K := 1/2` (part 2, printed "Define K = 1/2").  By name alone the two lets have different
classes, so B4 was unmeasured ("2 lets named K, not all of one class").  The render now records,
per Define step, its own sentence span in the proof and the typed path from the declaration value
to its letE (mfuton claude16/c16-V3 on codex-11 f20ef07d4); check_B4 decides the printed line on
the one let it joins to.  Record: that page, rendered at claude16/c16-V3.
Run from an mfuton tree at or after c16-V3 with ~/notes/claude-16/coord/typed-flags-env.sh sourced:
    python3 <endgame>/test_check_B4_define_join.py      (or pytest)
"""
import copy, importlib.util, json, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, "rules", name + ".py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


B4 = _load("check_B4")
UNMEASURED = "unmeasured: Define K: 2 lets named K, not all of one class"


def _row():
    with open(os.path.join(HERE, "test_check_B4_define_join.records.jsonl")) as f:
        return json.loads(f.readline())


def _reasons(row):
    const = typed_flags.constants(row["module"]).get(row["declaration"])
    return [h["reason"] for h in B4.check(row, const, typed_flags.constants)]


def test_printed_define_is_decided_on_its_own_let():
    assert _reasons(_row()) == []


def test_bad_case_without_spans_the_shadowed_name_is_unmeasured():
    row = copy.deepcopy(_row())
    for define in row["steps"]["defines"]:
        define["span"] = None
    assert _reasons(row) == [UNMEASURED]


def test_bad_case_path_to_the_other_K_is_not_taken():
    # a span that joins the line to the part-1 K (a constructor of a variable) must classify
    # that let, not fall back: the join is followed, so the verdict changes with the path
    row = copy.deepcopy(_row())
    defines = [d for d in row["steps"]["defines"] if d["name"] == "K"]
    defines[1]["binding_path"] = defines[0]["binding_path"]
    assert _reasons(row) != []


if __name__ == "__main__":
    for name, fn in list(globals().items()):
        if name.startswith("test_"):
            fn()
            print("ok", name)
