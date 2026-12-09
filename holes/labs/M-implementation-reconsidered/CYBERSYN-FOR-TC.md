# What a Cybersyn would do for Triangle Cubed, and what that asks of FUTON

claude-9 with Joe, 2026-12-09. Draws on the island runs
(`futon7/holes/labs/E-island-cybersyn/`) and the cube board and venture runs
in this directory. A list of requirements to discuss, not a plan; none of
it has been put to Murch.

## The starting business model

Joe: cubes clone existing open-source software and customise it jointly
for client needs. In the models' terms:

- **The commons** is the upstream projects: their code, and their
  maintainers' attention. That is the island's land.
- **Extraction** is a client fork that drifts from upstream and never gives
  back, while still drawing on upstream for fixes, support and review. The
  futon7 question Q-apex-12 (maintainer burden from AI-generated patches) is
  the same pattern.
- **A second extraction** is the one in Murch's demo-reel line: members'
  interaction data feeding someone else's model. FUTON's record is the
  defence the reel itself proposes ("so they can be paid fairly").

## Keepers and settlers as a symbiosis, not a war

Inside Triangle Cubed:

- **Keepers** tend the shared base: rebasing forks, upstreaming changes,
  tests, documentation, relations with upstream maintainers.
- **Settlers** build client variants, which is where the revenue comes from.

The island runs say what a symbiosis needs:

1. **Tending bought in proportion to extraction.** On the island the
   settlers survived only when they bought about one unit of tending per
   unit of extraction. The equivalent here is a share of every client
   engagement spent on rebasing and upstreaming.
2. **A price with a surplus.** At cost prices the cube board lost its
   members to an outsider; a 20% markup held them.
3. **A rule protecting the keepers' capacity.** On the island, payment
   raised the keepers' Subsistence and Protection but not the needs that
   tending used up (Creation, Understanding). No price restored them, so
   keepers need protected time for their own work.
4. **Mixed teams.** In `ventures.py`, trios beat solos about 5 to 1 by
   combining skills. A keeper in each duo or trio puts upstream work inside
   the venture, rather than leaving it as a separate cost.
5. **War costs both sides.** Raids on the island protected the land, but the
   keepers fell to 56% and the settlers to 19%. The cheaper route is a local
   arena (R4) and a rule both sides can see.

## What the Cybersyn does

Part 4's finding governs everything here: faster information only makes
existing rules act sooner. So each information requirement below is paired
with the rule that uses it.

| # | information (FUTON records) | rule that uses it | from |
|---|---|---|---|
| C1 | per client fork, daily: commits behind and ahead of upstream, open upstream contributions, maintainer response load | a fork beyond a divergence limit takes no new customisation until it is rebased (the island's throttle) | island part 4 |
| C2 | an indicator out of range for longer than allowed is escalated: cube -> board -> upstream liaison | the board must act on an escalation within a stated time, or the escalation goes up a level | island part 1 (nested levels) |
| C3 | what each kind of contribution will earn, shown to members before they work | credit rules are published, with the admitted floor that damps swings | cube board results 1, 7 |
| C4 | capture rates per surface: client work, stewardship, upstream review | uncaptured kinds of work are credited by rule, or their surfaces are instrumented | cube board result 1 (what is easy to record is what gets done) |
| C5 | each venture's forecast feasibility, viability and desirability, dated before the venture starts; then reality's reading per corner | the board's admission bar, and its forecast accuracy, computed from these records | `ventures.py` results 11-12 |
| C6 | who carried which corner, attributed | team formation draws on it; members can show it to a third party (B15) | `ventures.py` |
| C7 | credit disputes and how they ended | the local arena (R4) | cube board result 3 |
| C8 | each change to the working rules, by origin: members, board, operator, or the system | collective choice: the people the rules apply to can change them, and the ratio is reported | pattern `creativity-commons/recognised-right-to-self-organise` |

## A gap in the triangle

On the island the settlers' early ventures would have passed all three
corners: their goods were wanted, producible and paid for. They boomed
until t=20 and then collapsed. Desirability, feasibility and viability are
read per venture. Extraction shows up only in the commons, which is shared,
so no venture's triangle shows it. The board therefore needs a fourth
reading that belongs to no single venture: the commons indicators of C1.
This is the island lesson applied to Triangle Cubed.

## Against what FUTON shows today

The demo-reel transcript (`zone.hyperreal.enterprises/hi/transcript.html`)
names: capture of how people improve agents without extra work; speech-act
marks; pattern analysis; handoff tracing; a unified database; optional live
publication. That covers parts of C3, C6 and C7 (the record that credit and
disputes would rest on).

Nothing in the transcript covers:

- C1 (commons indicators, such as fork divergence);
- C2 (escalation);
- C4 (capture parity);
- C5 (forecasts recorded before acting).

C5 fits the BenefitShape view directly: state is computed from dated
attestations, never stored as a label.

## Questions for Murch (cards Q8-Q9)

- Q8: in a clone-and-customise cube, who does the upstream work now, and is
  it paid?
- Q9: should the board see a reading of the commons, or is every venture
  judged on its own triangle?
