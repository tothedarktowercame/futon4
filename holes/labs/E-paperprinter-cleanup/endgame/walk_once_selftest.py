#!/usr/bin/env python3
"""Constructed cases for walk_once.rows_dropped (D2.5f).  Run: python3 walk_once_selftest.py

Propositions are strings and typed equality is string equality, so each case is the typed shape only.
"""
import ast, os, sys
from types import SimpleNamespace as N

# rows_dropped is pure; load it without walk_once's printer imports
src = open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "walk_once.py"), encoding="utf-8").read()
fn = next(n for n in ast.parse(src).body if isinstance(n, ast.FunctionDef) and n.name == "rows_dropped")
ns = {}
exec(compile(ast.Module([fn], []), "walk_once.rows_dropped", "exec"), ns)
rows_dropped = ns["rows_dropped"]
eq = lambda a, b: a == b


def row(b, a):
    return N(before_expr=b, after_expr=a)


def step(expr, chain=()):
    return N(expr=expr, rewrite_chain=list(chain), apm_merged_conclusion_rows=())


def case(name, steps_in, steps_out, want):
    got = [(r.before_expr, r.after_expr) for r in rows_dropped(steps_in, steps_out, eq)]
    assert got == want, (name, got, want)
    print("ok", name)


G, M, F, C, P, Q = "G", "M", "F", "C", "P", "Q"
# the defect: the closer proves C, the only row G -> C is cut, G is not C (m00A06)
r = row(G, C)
case("cut row not at the closer's proposition flags", [step(C), step(G, [r])], [step(C)], [(G, C)])
# the same row kept on the chain
case("kept row is carried", [step(C), step(G, [r])], [step(G, [r]), step(C)], [])
# a row that restates (before == after) is never owed
case("restating row not owed", [step(C), step(C, [row(C, C)])], [step(C)], [])
# W10-D25b: closer proves M; rows G -> M (kept), M -> F (cut): F is past the proved proposition
r0, r1 = row(G, M), row(M, F)
case("row starting at the closer's proposition not owed", [step(M), step(G, [r0, r1])], [step(G, [r0]), step(M)], [])
# an earlier endpoint equals the closer: G -> M kept, M -> P, P -> F cut
r2, r3 = row(M, P), row(P, F)
case("row after an earlier endpoint at the closer not owed",
     [step(M), step(G, [r0, r2, r3])], [step(G, [r0]), step(M)], [])
# the closer's proposition is only reached at the END of the chain: both cut rows are still owed
ra, rb = row(G, P), row(P, M)
case("rows before the closer's endpoint still flag", [step(M), step(G, [ra, rb])], [step(M)], [(G, P), (P, M)])
# another chain's row starts at this closer's proposition; the cut row of the second chain has its own closer Q
other = row(M, F)
cut = row(G, C)
case("a different chain's closer exempts nothing",
     [step(M), step(G, [r0, other]), step(Q), step(G, [cut])],
     [step(G, [r0]), step(M), step(Q)], [(G, C)])
# and a row whose before equals the closer of ANOTHER reduction (M), not its own (Q), still flags
stray = row(M, C)
case("before equal to another reduction's closer still flags",
     [step(M), step(G, [r0]), step(Q), step(G, [stray])],
     [step(M), step(G, [r0]), step(Q)], [(M, C)])
# a carried row that a later pass rebuilt as an equal copy is still carried (typed match, not identity)
case("rebuilt-but-equal carried row is carried", [step(C), step(G, [r])], [step(G, [row(G, C)]), step(C)], [])
# a copy with the same before but a different after carries nothing
case("copy with a different after does not carry", [step(C), step(G, [r])], [step(G, [row(G, M)]), step(C)], [(G, C)])
