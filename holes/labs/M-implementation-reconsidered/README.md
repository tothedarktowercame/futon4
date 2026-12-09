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

## Clients accept and pay, the board admits (same day, rounds 2-3)

Joe: clients come to the board as players with their own Max-Neef needs, and
acceptance may sit outside Triangle Cubed: only a client can **accept**,
while inside the board a contribution is **admitted**, a lower-stakes bar.
"Admit" was coined in this session; it is not Triangle Cubed's word. Round 3
(Joe: "clients don't pay is a strange condition"): clients pay.

Model: three clients (family, school, workshop), each with four needs; their
demand is what an even split of work would supply. Clients accept a cube's
output need by need, up to their demand, and pay MARKUP × the cost price for
what they accept. Cost prices are Leontief's, p = (W0/PROD)(I - A)^-1, and the
cubes pay each other p for inputs. A cube's income per hour over W0 is its
**viability**. Credit per recorded hour is ADMIT_W + PAID_W × viability.
Stewardship has no client and is credited by rule (R3).

Clients paying cost prices (MARKUP 1.0):

| credit mode (admit, paid weights) | rules | family | school | workshop | hours kitchen/learning/makers |
|---|---|---|---|---|---|
| admit only (1, 0) | visible | 73% | 73% | 99% | .24/.46/.29 |
| admit only | learned | 81% | 81% | 98% | .27/.42/.31 |
| admit + paid (.3, .7) | visible | 89% | 89% | 89% | .28/.40/.31 |
| admit + paid | learned | 93% | 93% | 100% | .30/.37/.33 |
| paid only (0, 1) | visible | 82% | 82% | 82% | .29/.39/.32 |
| paid only | learned | 95% | 95% | 99% | .31/.37/.33 |

Against an outsider (arena on), members staying out of 24 and the clients'
worst need, by markup:

| markup | admit only | admit + paid | paid only |
|---|---|---|---|
| 1.0 (cost) | 23.6, 71% | 8.8, 68% | 0.0, 44% |
| 1.2 | 23.6, 71% | 23.4, 83% | 22.4, 78% |
| 1.5 | 23.6, 71% | 24.0, 81% | 24.0, 77% |

6. **Payment by clients corrects the skew of result 1.** Work moves back
   toward the kitchen and the family's worst need rises from 73-81% to
   89-95%. Weighting by need arrives through who accepts and pays.
7. **Pay seen instantly makes work swing.** With visible paid-only credit,
   everyone moves to whichever cube was short last period: the kitchen's
   share moves about 0.095 a period, against 0.052 with the admitted floor
   and 0.004 with admission alone.
8. **At cost prices the cubes cannot keep members against an outsider.**
   Cost prices mean a cube at best breaks even, so paid credit stays below
   what members expect and they leave (all of them under paid-only). A 20%
   markup holds them. Viability needs a surplus over cost, not only
   acceptance. The admitted floor holds members at any price, but without
   payment it does not steer work.

## The triangle: feasibility, viability, desirability (round 3)

Murch, via Joe: the "triangle" is Feasibility, Viability and Desirability;
ascertaining each is a key functioning inside Triangle Cubed and should be a
capability. The run now records all three for each cube in each period:

- **Desirability**: the share of the cube's output clients accept.
- **Viability**: income per hour over W0.
- **Feasibility**: output per hour against plan. In this cut it reduces to
  commons health (1.00 throughout the runs above). It needs other limits
  (skills, tools, inputs another cube cannot supply) before it says anything.

Example (admit + paid, learned): kitchen 1.00/1.00/1.00, learning
1.00/0.81/0.80, makers 1.00/0.94/0.94. Learning is over-supplied, so it is
neither desirable nor viable at its current size.

Against Joe's capability theory (`~/notes/claude-27/cascade-live/benefit-shape-draft-2026-11-30.md`
§7-8, `BenefitShape.lean`): a capability is an ability to bring about a
lasting growth in what a holder can do; exercise that recurs and falls back
is not gain; the holder may be an assembly, and its capability is not shared
out among its members. So:

- Reading F, V and D for one cube in one period is a **functioning** of the
  board.
- The **capability** belongs to the board as an assembly: being able to read
  F, V and D for a venture that does not exist yet, before it starts, well
  enough that its founders and clients end up able to do more than they
  could (B11: "startups that would simulate a business before acting").
- What would show it is a sequence of proposed cubes: forecast each one's
  triangle before admitting it, run it, and compare. The capability is there
  if forecast error falls across the sequence and stays down. That is the
  next experiment; it is not built.
- Clients' needs met each period are exercise, in the theory's terms. A
  lasting gain would be a growth in a client's own capability (a school
  whose students can do more afterwards). The model has no stocks of client
  capability yet; the island model's stock/flow distinction is where to
  start.

## Ventures need teams; reality arbitrates (round 4, 2026-12-09, `ventures.py`)

Joe: desirability (design), feasibility (engineering) and viability
(business model) are properties of the product in the world; "the board
might be able to 'rule' but the reality would be the final arbitrator."
Headway needs the right personnel. One person could wear all three hats,
but more realistically the skills sit in duos or trios who must combine them
to meet a specific business need.

Model: 24 members with true skills in D, F and V (80% specialists, 20%
generalists); 1% turnover a round, newcomers unknown to the board. Two
business needs arrive each round, each requiring a level in D, F and V. The
board picks the team it forecasts best and admits the venture if the
forecast success is above its bar (the board's rule). Reality decides each
corner: chance sigmoid(8 × (the team's best skill on that corner −
required)), and the venture succeeds only if all three corners do. A team is
busy for 4 rounds. After each venture the board sees which corners failed
and updates its estimate of whoever carried each one.

Successes over 200 rounds (mean of 4 seeds):

| team size | board knows nothing, no learning | learns, bar 0.3 | learns, bar 0.1 | knows true skills |
|---|---|---|---|---|
| 1 | 3.0 | 7.5 | 28.2 | 40.8 |
| 2 | 7.5 | 24.2 | 65.5 | 123.0 |
| 3 | 9.8 | 55.0 | 141.0 | 210.0 |

Trio, learning, bar 0.1, by 50-round window: successes 26 -> 31.5 -> 43.5
-> 40; the rank correlation between the board's forecast and the true chance
0.46 -> 0.59 -> 0.68 -> 0.80.

9. **Personnel decides.** Even a board that knows everyone's true skills
   gets about 5 times as many successes from trios as from solos (210 vs
   41). Most members are specialists, and a solo succeeds only when the
   member is a generalist or the need is easy.
10. **A board that does not know its people can do almost nothing.** With
    no knowledge and no learning, the board's forecasts stay low, it admits
    about one venture in 20, and it gets 3-10 successes. Its forecasts still
    rank needs fairly well (about 0.7), but only by how hard the need is,
    not by who could meet it.
11. **The board learns only from what reality returns, so its bar decides
    how fast.** With the cautious bar (0.3) it admits few ventures and learns
    little: trios reach 55 successes and the skill-estimate error barely
    moves (0.25 -> 0.24). With the lower bar (0.1) it admits more, fails
    more early, learns who can do what, and reaches 141, two-thirds of what
    full knowledge gives.
12. **This is the capability in Joe's sense.** It is held by the board, not
    by any member. It grows across the sequence of ventures (forecast-truth
    rank 0.46 -> 0.80), and it lasts despite 1% turnover a round. It is an
    ability to read the triangle before acting, and reality is what
    corrects it.

Known simplifications: the board knows each need's requirements exactly,
whereas finding out what is desirable is itself the design corner's work.
The board forms the teams; in practice duos and trios may form themselves.
Only the member who carried a corner is updated. There are no agents yet
(T2). The response curve and the skill distributions are invented.

## Long-term viability in a contribution commons (round 5, `contribution_commons.py`)

Joe: Triangle Cubed is a "contribution commons". The simulation should ask
how to run more projects that are viable for more of the time, as time goes
by. And Triangle Cubed might not only have a Cybersyn but be one for a
larger pool of clients.

Model (clone-and-customise; details in the docstring): a shared base with a
quality per kind of need that **grows** when work is upstreamed, which the
island's land could not do. Client ventures drift from upstream, and drift
costs maintenance hours. A venture whose maintenance costs more than its
client pays, three rounds running, loses the client. A keeper share KAPPA of
hours goes to rebasing and upstreaming, accepted upstream at a rate that
depends on Triangle Cubed's standing there. Contributions raise the
standing; the support load of drifting private forks lowers it. **View**:
local (first come, first served; upstream whatever is most divergent) or
pooled (Triangle Cubed as a Cybersyn for the pool: build and upstream by how
many clients share the need).

Viable ventures, first 100 rounds -> last 100 (mean of 6 seeds):

| keeper share | local | pooled |
|---|---|---|
| 0 | 13.8 -> 13.3 | 13.8 -> 13.3 |
| 0.1 | 16.6 -> 16.4 | 17.8 -> 19.9 |
| 0.2 | 22.6 -> 24.1 | 28.0 -> 67.5 |
| 0.3 | 37.2 -> 57.5 | 49.8 -> 65.0 (hours run out) |

Sensitivity (keeper share 0.2, local -> pooled, last 100 rounds): as built
24 / 68; upstream acceptance halved 22 / 27; drift doubled 12 / 23;
standing upstream with no effect 60 / 74.

13. **With no keeper work, viability is a treadmill.** Ventures are viable
    when built, drift, lose their clients, and are replaced. The count is
    flat (about 13.5) for 300 rounds. Every venture passes its triangle at
    the start, and none lasts.
14. **There is a threshold.** Below a certain keeper share the commons does
    not grow faster than forks drift, and the count stays flat. Above it,
    growth compounds: upstreamed kinds cost less to build and drift less.
    Where the threshold sits depends on the upstream acceptance rate and the
    drift rate, both invented. It moves a lot (sensitivity line).
15. **Being a Cybersyn for the pool lowers the threshold.** At keeper share
    0.2, the pooled view grows from 28 to 67.5 viable ventures; the local
    view stays at about 24. The difference is entirely which upstream work
    gets done: the kinds many clients share, rather than whichever fork is
    in most trouble.
16. **Early extraction raises the threshold.** With standing upstream having
    no effect, even keeper share 0.1 grows (pooled 19 -> 50). With it,
    drifting forks erode standing early, upstreaming is accepted less, and
    the same share stalls. This is the island lesson in commons form:
    extraction damages the relationship that contribution needs.

So long-term viability is a property of the board's rules (keeper share,
pooled view) and of its standing with upstream, not of any one venture's
triangle. In Joe's terms, "more viable for more of the time" needs the
keeper share above the threshold, and the threshold is lowest when the board
sees the whole pool.

## Sales and platform, with cash and a competitor (round 6, `sales_and_platform.py`)

Joe: there are two primary roles. Sales is like the settlers, and is not
bad: it brings in cash by selling to outsiders. In-house platform
development is like the keepers: it maintains the quality of the build and
the advantage over any other organisation trying a similar model.

Model: as round 5 (pooled view), plus a sales share of hours that brings in
new clients; a competitor whose quality rises from 0.1 to 0.7 over 300
rounds; clients choosing between the two by platform quality; and cash.
Every hour is paid, viable ventures pay revenue, and the team shrinks when
cash runs out and grows when there is a buffer.

Viable ventures in the last 100 rounds (mean of 6 seeds):

| sales share \ platform share | 0 | 0.1 | 0.2 | 0.3 |
|---|---|---|---|---|
| 0.1 | 0 | 13 | 135 | 115 |
| 0.2 | 0 | 101 | 115 | 95 |
| 0.3 | 0 | 95 | 95 | 75 |

17. **With no platform work, every sales level ends at zero.** Forks drift,
    the competitor overtakes, clients leave, and cash runs out. This held in
    every sensitivity run (leads halved, a stronger competitor, half the
    runway).
18. **At a thin platform share (0.1), sales decides the outcome.** More
    sales carries the organisation over the threshold: 13 viable ventures at
    sales 0.1, 101 at 0.2. This is the knife-edge region, and the outcome
    there flips with the invented rates.
19. **Once the platform is ahead, more of either role costs.** At platform
    0.2 the platform reaches full quality; further hours in sales or
    platform come out of building and maintenance, and the plateau falls
    (135 -> 115 -> 95). The best split is the smallest one that clears the
    threshold, and it depends on the parameters.

So the two roles complement each other, as Joe described. Sales is
necessary for cash and decides the outcome near the threshold. Platform work
is what makes any amount of sales last.

## The needs ledger in a portfolio (round 7, `portfolio_ledger.py`)

Joe: add the ledger, and recognise that "a week in which Murch and I only
build software is already accruing some kind of debt." The playout is how to
balance the portfolio while meeting the needs of customers "*and their
customers*" better, which "kind of reverses PageRank."

Model: two founders, ten 8-hour blocks a week, 104 weeks. The ledger is a
debt per need per holder (the founders; four client organisations from
Joe's grid: clinic, food co-op, school, makerspace; and the people each one
serves), with interest at 1% a week and no netting across needs or holders.
The founders' nine needs each have a weekly floor: building meets Creation
and Understanding, client work meets Participation and Identity, rest meets
Idleness and Affection, cash meets Subsistence, Protection and Freedom.
Paying for use is not debt (the glass of water). Revenue beyond the week's
use is a promise, and becomes debt on the client's and its people's needs
until a lasting gain (growth in the client's capability) repays it.

| policy | founders' debt, week 26 -> 103 | clients' / people's debt, week 103 | lasting reach to people, week 103 | cash, week 103 |
|---|---|---|---|---|
| build-first (26 weeks building only, then balanced) | 199 -> 334 | 0 / 0 | 5.25 | 72 |
| green-black (revenue and platform, no rest, ledger unread) | 62 -> 363 | 168 / 156 | 1.30 | 265 |
| balanced (fixed: build 3, client 5 spread, rest 2) | 9 -> 0 | 0 / 0 | 5.28 | 133 |
| ledger (blocks to the largest debt-weighted effect) | 5 -> 5 | 0.7 / 0.7 | 1.30 | 49 |
| ledger + reach (also weighs unmet needs of unserved people) | 5 -> 4 | 0 / 0 | 4.85 | 49 |

20. **Half a year of building alone leaves a debt two years do not clear.**
    Build-first reaches week 26 with founders' debt of 199 (Affection first,
    then cash). Interest compounds, and the balanced schedule that follows
    cannot pay it down by week 103 (334). The platform is excellent (Q 0.98)
    and nothing else is.
21. **Green and black, ledger red.** Green-black ends with the most cash
    (265) and a top-quality platform. It also has the largest founders'
    debt (Affection: no rest), and debt to one client and its people that
    keeps growing. It keeps selling to the client whose capability is
    already saturated, beyond what that client uses each week. That is the
    extraction C11 names.
22. **A ledger driven only by debt stays with those it already owes.** The
    pure ledger policy keeps every debt small but serves only one setting
    (reach 1.30). Priority flows back from existing debts, and people not
    yet served carry none. This is the reversed PageRank with no restart
    vector.
23. **The restart is what reaches customers' customers.** Adding the unmet
    needs of people in every setting to the priority gives reach 4.85 with
    debts still small. In this symmetric toy, though, the fixed balanced
    schedule does as well or better (5.28, no debt, more cash). The ledger
    rule would only earn its place when settings differ or something goes
    wrong, which this run does not test.

"Reversing PageRank", concretely: PageRank sends importance along links
toward pages that are linked to, with a restart vector for random jumps.
Here priority is sent backward along the supply and satisfier chains, from
the needs of the people at the end (customers' customers), through their
organisations, to the founders' blocks of work. The debts are where it
starts from; the restart vector is the unmet needs of people not yet
served.

## Which activities TC is made of (round 8, 2026-12-09, `tc_profile.py`, `activity_network.py`)

Joe: the question is "what system do we need to build to translate [our
needs] into something that helps others satisfy their needs, and again in
terms of helping them satisfy their clients' needs"; TC's needs should be
met "through something that *also* differentially helps others". Farming
and weekend music would meet TC's needs and feed and entertain others, but
would change no one's ability.

`tc_profile.py` (a TC can profile, nine sliders) answers only whether TC's
needs are met. `activity_network.py` replaces it with a portfolio of
activities. Each activity is a row of a tensor: TC's needs met, needs
consumed by others, clients' ability raised, and the clients' people's
needs met through that ability. Constraints: T (TC's needs reach the
floor), U and P (each client's worst need, and its people's worst need,
rise through ability only, never consumption), and A (for each of TC's
needs, at least α of what meets it comes from activities that also raise
clients' ability). A is Ostrom's appropriation-provision link (2B) taken
need by need.

Results, with invented activities and rates:

24. Farm and fun meets T and fails U, P and A. Software alone (open build,
    teaching, interop) fails U and P by exactly zero, because the worst
    need of the registry and the credit union is Affection, and of the
    co-op Idleness, and no software activity raises those.
25. Two covering conditions do not depend on the rates. (1) Every need
    that is some client's worst must be raised by some activity in the
    mix. (2) Every one of TC's nine needs must be met by some activity that
    also raises clients' ability. In this activity list only convivial
    co-working covers Affection and Idleness on both sides; removing it
    leaves no viable mix (of 20,000), and removing open build leaves 0.02%.
    Whether such an activity exists for TC is a question for Murch.

## Business functions, not human needs, for client businesses (round 9, `business_functions.py`)

Joe: a fruit seller has the same human needs as anyone, but the business
needs stock, premises (furniture, shade), supplier intelligence, inventory,
pricing, analytics, marketing, cover (licence, insurance, hedging),
payments, banking, design and layout. Businesses do not all need the same
things but overlap a lot, so even selling fruit, thought through, stands
for business; the bare minimum is simpler than the nine Max-Neef needs.
Also: in round 8 no single row but farming met all of TC's needs, but the
rows add up (the notebook now shows the mix's summed row).

The levels now have different bases: TC's members (Max-Neef), client
businesses (11 functions, need and current level), and the clients' people
(Max-Neef, met through the client's functions, measured against what that
kind of business can give, over the needs it serves at all).

26. The fruit stall's function needs are mostly shared: kitchen and co-op
    shop 98%, clinic, care home and makerspace 86%, credit union 78%,
    school 72%, registry 64% (invented profiles).
27. Farming raises a function (stock, for the food businesses), so it
    counts towards A; the "add the farm" mix passes T, U, P and A.
28. Software alone fails U: after it, the worst-met function becomes cover
    or design and layout, which no software row raises.
29. Cover is raised only by governance tooling (a mutual, pooled
    purchasing). Without it no random mix is viable (of 20,000); without
    open build 0.15%, without co-working 0.18%, with everything 1.4%.

30. Whole activities. Farming was the only row meeting all nine of TC's
    needs, because it is a livelihood in itself. Three activities built the
    same way but with clients (a food hub, an embedded season in a client,
    a market day run with clients) each meet all nine and raise 5-7 client
    functions. With them the viable share of random mixes goes from 1.6%
    to 14.4%, but mostly on TC's side (T 26% -> 64%, A 30% -> 55%; U 53% ->
    75%, P 28% -> 43%). Per hour they do no more for clients than the
    specialist rows, and their client effects are invented, not grounded
    (Joe: "I'm not seeing or believing" them). The embedded season is
    spread over all nine clients, when it would go deep in one.

## Interview questions this raises

- Q1 (from result 1): is credit per hour the same for every kind of work, or
  weighted by what the community needs? If capture differs by surface, how
  is the difference corrected?
- Q2 (result 3): where are disputes over credit settled now, how fast, and
  at what cost?
- Q3 (T2, result 5): do agents' credited hours dilute members' ownership?
- Q5 (results 6-8): inside a cube, before any client has accepted or paid,
  does a contribution earn anything, and who decides that it counts? (We
  have been calling this "admitted"; the word is ours.) Can work no client
  will ever pay for (stewardship, tooling) be credited?
- Q6 (triangle): how is each of feasibility, viability and desirability
  ascertained now, by whom, and how would anyone know that ascertaining has
  got better across ventures?
- Q7 (results 9-12): how are teams formed now: by the board, or do duos and
  trios find each other? How does Triangle Cubed learn who is good at
  desirability, feasibility and viability work, and does it admit ventures
  partly to find out?
- Q10 (results 13-16): what share of a cube's hours goes to upstream work
  now? Does Triangle Cubed see demand across all its clients, or cube by
  cube?
- Q4: what counts as the commons of a cube board (space, tools, members'
  attention, reputation)? Who stewards it, and is that work recorded?

## Known simplifications

Members care only about credit. Capture is independent random loss. Cube
demand is unlimited (output above need still earns credit). There are no
prices between cubes. The leaving threshold, the arena's restore rate and
the commons rates are invented.
