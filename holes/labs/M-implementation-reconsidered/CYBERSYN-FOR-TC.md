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

## Benefits along every need, or "you can't eat software" (Joe, 2026-12-09)

Joe: a Cybersyn-complete Triangle Cubed has to convey benefits, and
viability, along all of Max-Neef's needs: "you can't eat software. Well YOU
can eat software, but I can't."

Software is an economic good in Max-Neef's sense. It reaches a need only
through a satisfier, and the satisfier belongs to the client organisation.
Joe's grid (`~/max-neef-grid.md`) already names the route. Software sits in
the **Having** column (tools, knowledge). It reaches a need through the
**Doing** of someone working in one of the **Interacting** settings: farms
and kitchens for Subsistence, clinics and courts for Protection, schools and
labs for Understanding, co-ops and councils for Participation, and so on.
So Triangle Cubed covers the nine needs through its portfolio of client
settings, not through its products.

Needs are read at three levels:

1. **Members of Triangle Cubed**: pay (Subsistence), fair records and
   ownership (Protection, Identity), collective choice (Participation), and
   the work itself (Creation, Understanding).
2. **Client organisations**: lasting capabilities from opened software, in
   the sense of Joe's capability theory (the organisation can do things
   afterwards that it could not before).
3. **The people those organisations serve**: the needs the client's own
   output meets: meals, care, teaching.

Cybersyn's indicators counted production in each plant's own terms
(output, stocks), not the telex network's activity. The equivalent here:

| # | information | rule that uses it |
|---|---|---|
| C9 | a nine-by-three coverage table: for each need and each level, which ventures and clients reach it, with the client setting named from the grid | portfolio selection weights ventures and clients that reach uncovered needs (as the pooled view of round 5 weighted shared demand) |
| C10 | client indicators in the client's own terms (meals served, waiting times, members active), never software usage | a venture counts as a benefit only if a client indicator moves and stays moved (gain, not exercise) |

The models so far score needs from goods directly (S). C9 and C10 need the
two-stage map instead: software -> the client's functionings in a setting
-> its people's needs. That is the next model change, if any.

## Coverage as a hard constraint (Joe, 2026-12-09)

Joe: coverage is a hard constraint. "If the company is NOT covering the
client settings properly, then it is, in fact, an extractive company by some
other name."

Proposed reading (mine; "properly" is not yet defined by Joe or Murch). The
constraint is placed on each client setting Triangle Cubed enters, not on
covering all nine needs at once. A small Triangle Cubed cannot serve every
setting, and not being somewhere is not extraction. Extraction is about
what it does where it is. The spread across the nine needs stays a weight
(C9).

**C11 (rule).** Triangle Cubed MUST NOT continue an engagement in a client
setting unless, within N periods:

1. at least one client indicator, in the client's own terms (C10), has
   moved and stayed moved: a gain, not exercise;
2. no need of the people the client serves has been made worse: the
   software is not an inhibiting satisfier there (for example, lock-in
   inhibiting Freedom while serving Protection);
3. for each tool delivered, it is stated who runs it once delivered, what
   that costs them (time, money, attention, being woken at night), what
   happens to the benefit if the tool stops, and whether it works for people
   outside Triangle Cubed's own tool culture; and the client can run it,
   change it, or leave it.

OR ELSE the engagement is recorded as extractive, its revenue beyond cost is
held for the client, and the cube earns no credit from it until the
conditions are met.

In the models' terms, C11 is the appropriation-and-provision rule applied to
clients: what Triangle Cubed takes from a setting (payment, data,
attention) is tied to the lasting capability it leaves there. An engagement
that is paid and viable on the triangle but fails C11 is the settlers' early
boom: viable for the venture, extractive for the island.

## Needs debt: accounting across all nine needs (Joe, 2026-12-09)

Joe: this is a notion "not of 'technical debt' but of something a bit like
that." Most companies ask whether the test suite is green and the bank
balance is black, and stop there. Triangle Cubed needs an accounting across
all of Max-Neef's dimensions.

**Needs debt** (a working name): an obligation to some holder, on one
particular need, that the company has incurred and not yet met, and that
grows if left unserviced, as technical debt does. A **needs ledger** records
it: a nine-by-three balance sheet (needs × members, client organisations,
the people they serve). Each cell holds:

- **assets**: lasting gains, each evidenced by a client or member reading
  taken after the work (C10), not by a claim;
- **liabilities**: a need held back (an inhibiting satisfier, such as
  lock-in against Freedom); a handover the client cannot run (C11.3); a
  promised gain not yet seen; a cost shifted onto the holder.

**What makes it debt rather than a score:**

1. **It accrues interest.** The models show three kinds. Fork divergence
   grows each round until rebased (round 5): technical debt proper. Land
   damage spreads to neighbours (the island): ecological debt. Lock-in
   raises switching cost the longer it lasts.
2. **It is denominated per need, with no exchange rate.** Island part 3
   showed that payment raised the keepers' Subsistence and Protection but
   could not repay what tending took from their Creation and Understanding.
   A debt in one need cannot be paid off in another need's currency, which
   is why one bottom line, or even three, does not suffice. "Green and
   black" covers roughly two cells: the product's test suite (Protection,
   client level) and the bank balance (Subsistence, members).
3. **C11 is its covenant.** No cell may carry a liability that is still
   growing after N periods. A company that breaches it is extractive by
   another name (Joe).

**A precedent to check (from memory, not verified):** the Economy for the
Common Good's "Common Good Balance Sheet" is a matrix of values (human
dignity; solidarity and social justice; environmental sustainability;
transparency and co-determination) against stakeholder groups (suppliers,
owners and financiers, employees, customers and business partners, the
social environment). It is close in form: a matrix accounting with
stakeholders on one axis. The differences: Max-Neef's needs replace values,
and here entries are evidenced readings that accrue interest, not
self-assessed points.

## The ledger in compositional terms (Joe: "via a different route")

Joe: the Economy for the Common Good is a reference, but we can likely get
there by treating Max-Neef compositionally. Worked example:
`needs_ledger.py` (illustrative numbers). Two compositions, both matrix
products, each keeping every need in its own row:

1. **Along the supply chain.** Embodied debt = D (I - A)^-1, with D[need,
   sector] the debt a sector adds directly per unit of output. Environmentally
   extended input-output analysis computes embodied carbon the same way; here
   there are nine rows, and no row is converted into another. In the
   example, a model provider's Identity debt (contributors' work used
   without attribution) reaches a clinic's output through the Triangle Cubed
   platform: 0.01 per unit, by way of 0.2 × 0.1. So Triangle Cubed's ledger
   inherits its suppliers' debts in proportion to what it buys from them,
   including the AI providers it runs on. That bears directly on the
   demo-reel pitch.
2. **Along the satisfier chain** (Max-Neef: economic goods -> satisfiers ->
   needs). Needs reached = S G: goods to the client's functionings, then
   functionings to its people's needs. In the example an open and a
   locked-in scheduling tool give the same Subsistence (0.30), because both
   keep appointments. The locked-in one is negative on Understanding,
   Participation, Creation, Identity and Freedom (-0.12 to -0.30). Those are
   the inhibiting entries, and they propagate through the product like any
   other.

What composition gives that a balance sheet by stakeholder does not:

- **Debts travel.** A clean balance sheet at Triangle Cubed can carry an
  embodied debt from upstream.
- **The same function can be different satisfiers.** Two products with
  equal "does the job" rows differ elsewhere, and the difference only
  appears when the map is followed to the needs.
- **No netting across needs, and none across holders.** In the example
  the Freedom debt falls on Triangle Cubed (lock-in to its provider) while
  the Freedom gain goes to the clinic's staff. The ledger keeps the holder
  (the three levels) as well as the need.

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
