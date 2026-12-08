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

## Clients accept, the board admits (same day, second round)

Joe: clients come to the board as players with their own Max-Neef needs, and
acceptance may sit outside Triangle Cubed: only a client can **accept**,
while inside the board a contribution is **admitted**, a lower-stakes bar.

Model: three clients (family, school, workshop), each with four needs; their
demand is what an even split of work would supply. Clients accept a cube's
output need by need, up to their demand, so output beyond demand is not
accepted. Credit per recorded hour in a cube is ADMIT_W + ACCEPT_W × the share
of that cube's output accepted last period. Stewardship has no client and is
credited by rule (R3).

| credit mode (admit, accept weights) | rules | family | school | workshop | hours kitchen/learning/makers | period-to-period swing in kitchen share |
|---|---|---|---|---|---|---|
| admit only (1, 0) | visible | 73% | 73% | 99% | .24/.46/.29 | .004 |
| admit only | learned | 81% | 81% | 98% | .27/.42/.31 | .010 |
| admit + accept (.3, .7) | visible | 89% | 89% | 90% | .28/.40/.32 | .047 |
| admit + accept | learned | 93% | 93% | 100% | .30/.37/.33 | .012 |
| accept only (0, 1) | visible | 84% | 85% | 84% | .29/.39/.32 | .087 |
| accept only | learned | 95% | 95% | 100% | .31/.36/.33 | .013 |

(Client figures: each client's worst-met need, mean over the run. Family and
school match because both count Subsistence, the worst-met need.)

6. **Client acceptance corrects the skew of result 1.** With credit tied to
   acceptance, work moves back toward the kitchen and the family's worst
   need rises from 73-81% to 89-95%. Need-weighting does not have to be a
   rule; it arrives through who accepts.
7. **Acceptance alone, seen instantly, makes work swing.** With visible
   accept-only credit, everyone moves to whichever cube was under-supplied
   last period. The kitchen's share swings about 0.09 a period, and clients
   do worse (84%) than when members learn more slowly (95%). The admitted
   floor (.3) halves the swing.
8. **The admitted floor keeps members.** Against an outsider (arena on),
   accept-only credit is riskier for members: 20.1 of 24 stay, against 23.6
   under admit-only, and the clients' worst need falls to 62%. With
   admit + accept, 21.8 stay and the worst need is 74%.

So the two-tier design does two different jobs in this model. Acceptance
steers work toward what clients need. Admission gives members a steady floor
that keeps them and damps the swings.

## Interview questions this raises

- Q1 (from result 1): is credit per hour the same for every kind of work, or
  weighted by what the community needs? If capture differs by surface, how
  is the difference corrected?
- Q2 (result 3): where are disputes over credit settled now, how fast, and
  at what cost?
- Q3 (T2, result 5): do agents' credited hours dilute members' ownership?
- Q5 (results 6-8): is "admitted" a word Triangle Cubed uses? What does an
  admitted contribution earn before any client accepts, and who admits it?
  Can a cube be credited for work no client will ever accept (stewardship,
  tooling)?
- Q4: what counts as the commons of a cube board (space, tools, members'
  attention, reputation)? Who stewards it, and is that work recorded?

## Known simplifications

Members care only about credit. Capture is independent random loss. Cube
demand is unlimited (output above need still earns credit). There are no
prices between cubes. The leaving threshold, the arena's restore rate and
the commons rates are invented.
