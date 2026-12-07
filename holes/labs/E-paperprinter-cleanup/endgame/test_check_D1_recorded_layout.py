"""D1 reads enumeration ordinals through typed recorded layout spans."""
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]

RULE = os.path.join(HERE, "rules", "check_D1.py")
spec = importlib.util.spec_from_file_location("check_D1_recorded_layout", RULE)
D1 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(D1)


class Step:
    def __init__(self, case_index):
        self.kind = "part"
        self.case_index = case_index
        self.depth = 0
        self.tex = ""
        self.goal = ""


STEPS = [Step(1), Step(2)]


def _row(first="First, A.", first_entry=None, second_entry=None):
    second = "Second, B."
    page = first + "\n" + second
    first_entry = first_entry or ["part", 1, 0, [0, len(first)]]
    second_entry = second_entry or [
        "part", 2, 0, [len(first) + 1, len(page)],
    ]
    return {
        "proof": page,
        "steps": {"layouts": [[first_entry, second_entry]]},
    }


def _check(monkeypatch, row):
    monkeypatch.setattr(D1, "_walk", lambda _row, _constants: ([STEPS], {}))
    return D1.check(row, None, None)


def test_first_and_second_are_read_through_recorded_spans(monkeypatch):
    assert _check(monkeypatch, _row()) == []


def test_first_span_without_ordinal_reports_the_violation(monkeypatch):
    assert _check(monkeypatch, _row(first="A.")) == [{
        "reason": "second without first: part 2 prints its ordinal, part 1 does not",
        "anchor": "",
    }]


def test_disagreeing_typed_layout_is_unmeasured(monkeypatch):
    row = _row(first_entry=["have", 1, 0, [0, 9]])
    assert _check(monkeypatch, row) == [{
        "reason": "unmeasured: enumeration part not found on the page",
        "anchor": "",
    }]


def test_out_of_bounds_span_is_unmeasured(monkeypatch):
    row = _row(first_entry=["part", 1, 0, [0, 10_000]])
    assert _check(monkeypatch, row) == [{
        "reason": "unmeasured: enumeration part not found on the page",
        "anchor": "",
    }]


def test_typed_hidden_enumeration_is_not_guessed_from_page(monkeypatch):
    row = _row(
        first_entry=["part", 1, 0, ""],
        second_entry=["part", 2, 0, ""],
    )
    assert _check(monkeypatch, row) == []


def test_partly_hidden_enumeration_is_unmeasured_not_skipped(monkeypatch):
    # claude-16 review: the hidden-group skip needs every member's span empty;
    # one hidden member beside a printed one is not evidence of a hidden group
    row = _row(first_entry=["part", 1, 0, ""])
    assert _check(monkeypatch, row) == [{
        "reason": "unmeasured: enumeration part not found on the page",
        "anchor": "",
    }]
