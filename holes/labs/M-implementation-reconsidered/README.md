# Cube board: several cubes on one board (first cut, 2026-12-08)

claude-9 with Joe. A toy co-op incubator in Triangle Cubed's terms, for
`M-implementation-reconsidered` (its worked case is Triangle Cubed's
contribution and ownership rules). It carries over the island models in
`futon7/holes/labs/E-island-cybersyn/`: ADICO exchange rules, Leontief
composition, Max-Neef needs scored one at a time, information speed.

**Joe's framing:** several games on one board that are not inherently
opposed to each other, though they may be opposed to outsiders.

**Status of every mechanism: an assumption to put to Murch.** The sources
are Triangle Cubed's public wording and the two witnessed readings in
`futon3c/holes/excursions/E-triangle-cubed-interview-run-2026-12-05.md`: T1
(passive capture of work creates credit; "acceptance must be tested") and T2
("Agents can be first class entities in the business"). The cubes are
invented. Nothing here describes Triangle Cubed, and nothing here may go on
Cascade Live: publication permission has not been asked.

## The board and its rules

The statements are in the docstring of `cube_board.py`, in brief:

- 24 people and 6 agents, 40 hours a period each; three cubes (kitchen,
  learning, makers) that supply each other and serve the community's needs;
  a commons that the cubes draw on and that stewardship hours repair.
- C1: a contribution is a recorded and accepted work event. R1: cubes must
  record work, at a capture rate per activity (kitchen 0.6, learning 0.9,
  makers 0.7, stewardship 0.4; agents always 1.0). R2: ownership follows
  credited hours. R3 (switch): stewardship is credited. R4 (switch): a local
  arena where a member may dispute unrecorded work. R5 (switch): a rule for
  the outsider (none, a commons fee, or exclusion).
- Members choose where to work by the credit they expect per hour (a
  strategy, no deontic). They either know the rules (visible) or learn from
  their own ledger (optionally seen late). A member whose credited share of
  their own hours falls below 0.6 leaves for the outsider if there is one.

## First results (8 seeds × 80 periods; `python3 -I cube_board.py`)

| run | worst need | mean commons | members at end |
|---|---|---|---|
| stewardship credited, rules visible | 73% | 1.00 | 24 |
| stewardship credited, members learn from ledger | 81% | 1.00 | 24 |
| stewardship not credited, rules visible | 61% | 0.80 | 24 |
| outsider, no rule, arena | 71% | 0.98 | 23.6 |
| outsider, no rule, no arena | 29% | 0.49 | 4.4 |
| outsider excluded from commons, no arena | 46% | 1.00 | 4.4 |

1. **What is easy to record is what gets done.** With every rule in place,
   the community's worst need is still only 73%: learning (capture 0.9) gets
   172% of the reference level and the kitchen 73%. Members follow credit,
   and credit follows capture. Visible rules make this worse than learning
   from the ledger (73% vs 81%), because members chase credit more
   precisely. This bears on T1: passive capture that works better on some
   surfaces than others (Murch: web surfaces are easier) steers work toward
   those surfaces. Question for Murch: does credit weight by need, or only
   by recorded hours?
2. **Uncredited stewardship costs the commons**: 0.80 instead of 1.00, and
   the worst need falls to 61%.
3. **The arena keeps members.** Against an outsider, with no arena, most
   members leave (24 -> 4.4) and the commons falls to 0.10 by the end; with
   the arena, almost all stay. The direction holds at leaving thresholds 0.5,
   0.6 and 0.7, but the size depends on the threshold (with no arena: 20.8,
   4.4 and 0.1 members stay), and the threshold is invented.
4. **Outsider rules protect the commons, not the membership.** A fee or an
   exclusion keeps the commons at 1.00, but once members have gone the
   worst need stays at 46%.
5. **Agents as owners** changed nothing in the outcomes of this cut. It only
   moves the share agents own (6 of 30 seats, always recorded). Whether that
   is legitimate is Murch's open question from T2.

## Interview questions this raises

- Q1 (from result 1): is credit per hour the same for every kind of work, or
  weighted by what the community needs? If capture differs by surface, how
  is the difference corrected?
- Q2 (result 3): where are disputes over credit settled now, how fast, and
  at what cost?
- Q3 (T2, result 5): do agents' credited hours dilute members' ownership?
- Q4: what counts as the commons of a cube board (space, tools, members'
  attention, reputation)? Who stewards it, and is that work recorded?

## Known simplifications

Members care only about credit. Capture is independent random loss. Cube
demand is unlimited (output above need still earns credit). There are no
prices between cubes. The leaving threshold, the arena's restore rate and
the commons rates are invented.
