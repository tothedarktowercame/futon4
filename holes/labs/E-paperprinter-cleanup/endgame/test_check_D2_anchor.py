"""check_D2 locates an owner's page line by its own tag, and owners sharing a name in page order
(claude-25, 2026-12-05; claude-16 46070).

aunk04 bridge_1 has three owners named `heq` (hpow's, hden's, hlim's); only the first printed a
tag.  `_anchor` returned the first line carrying the tag or the shared local anchor
`local:<decl>:heq`, so all three D2 page flags were anchored, and their page blocks read, on the
first heq's line.  The page below has that shape; the second and third heq blocks end on
"Suppose", the first closes.  Run: python3 <endgame>/test_check_D2_anchor.py (or pytest)."""
import importlib.util
import os
from types import SimpleNamespace

HERE = os.path.dirname(os.path.abspath(__file__))
_spec = importlib.util.spec_from_file_location("check_D2", os.path.join(HERE, "rules", "check_D2.py"))
D2 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(D2)

DECL = "apm_x"
HEQ = "\\leanref{}{local:apm_x:heq}"
PAGE = "\n".join([
    "\\begin{itemize}",
    "\\item We claim " + HEQ + "\\(f = g\\) — by L: ⟦10⟧",
    "\\begin{itemize}",
    "\\item Suppose \\(R > 0\\).",
    "\\item Hence \\(f = g\\).",
    "\\end{itemize}",
    "\\item We claim " + HEQ + "\\(u = v\\) — by L:",
    "\\begin{itemize}",
    "\\item Suppose \\(R > 0\\).",
    "\\end{itemize}",
    "\\item We claim " + HEQ + "\\(p = q\\) — by L:",
    "\\begin{itemize}",
    "\\item Suppose \\(R > 0\\).",
    "\\end{itemize}",
    "\\end{itemize}",
])
LINES = PAGE.split("\n")
FIRST, SECOND, THIRD = (SimpleNamespace(name="heq", tag=10), SimpleNamespace(name="heq", tag=0),
                        SimpleNamespace(name="heq", tag=0))
OWNERS = [FIRST, SECOND, THIRD]


def _anchor_fc56374(proof, decl, s, same_name=None):
    """The locator as at futon4 fc56374: the first announcing line with the tag or the name."""
    keys = []
    if s.name:
        keys.append("\\leanref{}{local:" + decl + ":" + s.name + "}")
    if s.tag:
        keys.append("⟦" + str(s.tag) + "⟧")
    lines = proof.split("\n")
    for n, line in enumerate(lines):
        if any(k in line for k in keys) and D2._announcing(lines, n):
            return line
    return ""


def _last_items(anchor):
    """The last item of each owner's page block, read where `anchor` locates it."""
    out = []
    for owner in OWNERS:
        line = anchor(PAGE, DECL, owner, OWNERS)
        items, _found = D2._page_block(LINES, LINES.index(line))
        out.append(items[-1])
    return out


def test_shared_name_owners_anchor_on_their_own_lines():
    assert [D2._anchor(PAGE, DECL, owner, OWNERS) for owner in OWNERS] == [LINES[1], LINES[6], LINES[10]]
    assert _last_items(D2._anchor) == ["Hence \\(f = g\\).", "Suppose \\(R > 0\\).", "Suppose \\(R > 0\\)."]


def test_count_mismatch_leaves_the_owner_unlocated():
    """A fourth `heq` owner with no line of its own is not anchored on another's line."""
    fourth = SimpleNamespace(name="heq", tag=0)
    assert D2._anchor(PAGE, DECL, fourth, OWNERS + [fourth]) == ""


def test_bad_case_first_line_wins():
    """Planted defect: the fc56374 locator.  Every heq reads the first heq's block, which closes,
    so the two blocks that end on "Suppose" are judged as closed."""
    assert [_anchor_fc56374(PAGE, DECL, owner) for owner in OWNERS] == [LINES[1]] * 3
    assert _last_items(_anchor_fc56374) == ["Hence \\(f = g\\)."] * 3


if __name__ == "__main__":
    for name, test in list(globals().items()):
        if name.startswith("test_"):
            test()
    print("ok")
