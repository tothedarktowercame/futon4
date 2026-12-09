"""Balancing a small portfolio against a needs ledger (claude-9 with Joe,
2026-12-09). Exploratory; every rate is invented.

Joe: "a week in which Murch and I only build software is already accruing
some kind of debt"; the playout is "how to balance the portfolio while
satisfying the needs of customers *and their customers* better. So it kind
of reverses PageRank."

The ledger: a debt per need (nine) per holder: the members; each client
organisation; the people each client serves. No netting across needs or
across holders. Debt accrues interest (1% a week).

  members    two founders, 80 hours a week in ten 8-hour blocks. Each of
             their nine needs has a floor of 1 a week; what is not met is
             added to their debt. Building meets Creation and
             Understanding; client work meets Participation and Identity;
             rest meets Idleness and Affection; pay from cash meets
             Subsistence; a cash reserve meets Protection (4 weeks of costs)
             and Freedom (8 weeks).
  platform   quality Q, raised by building, slowly eroded (drift).
  clients    four settings from Joe's grid: clinic, food co-op, school,
             makerspace. Client work in a setting raises that client's
             capability k_s (a lasting stock) at a rate that grows with Q,
             and earns revenue. Taking revenue creates an obligation (C11):
             debt on the client's needs and its people's needs. Only lasting
             gains repay it: the growth of k_s, not its weekly use.

Policies:
  build-first   26 weeks of building only, then as balanced
  green-black   revenue and platform; no rest; the ledger is not read
  balanced      fixed shares: build 3, client work 5 (spread), rest 2
  ledger+reach  the same, with the unmet needs of people in every setting
                (served yet or not) weighted heavily: PageRank's restart
  ledger        each block goes to the action with the most debt-weighted
                effect, counting effects downstream: building raises Q, Q
                raises clients' gains, clients' gains reach their people.
                That is the "reversed PageRank": priority flows back from
                the debts of customers' customers to the work that reaches
                them.

Run: python3 -I portfolio_ledger.py
"""
import numpy as np

NEEDS = ["Subsistence", "Protection", "Affection", "Understanding",
         "Participation", "Idleness", "Creation", "Identity", "Freedom"]
N = {n: i for i, n in enumerate(NEEDS)}
SETTINGS = ["clinic", "food co-op", "school", "makerspace"]
PEOPLE = np.zeros((4, 9))          # what a client's capability reaches in its people
PEOPLE[0, N["Protection"]], PEOPLE[0, N["Subsistence"]] = 1.0, 0.3
PEOPLE[1, N["Subsistence"]], PEOPLE[1, N["Affection"]] = 1.0, 0.3
PEOPLE[2, N["Understanding"]], PEOPLE[2, N["Participation"]] = 1.0, 0.4
PEOPLE[3, N["Creation"]], PEOPLE[3, N["Freedom"]] = 1.0, 0.3
ORG = np.zeros(9)                  # what an open platform does for a client org
ORG[N["Understanding"]], ORG[N["Participation"]], ORG[N["Freedom"]], ORG[N["Creation"]] = .5, .4, .3, .2

T, BLOCKS, R = 104, 10, 0.01
WEEK_COST = 2.0                    # cash the founders need each week
GAIN_WEEKS = 20                    # a lasting unit of k is worth 20 weeks of use
USE_PRICE = 3.0                    # what a week of use is worth at k = 1

def effects(state, action):
    """Linear effects of one 8-hour block: members' needs met, dQ, dk, revenue."""
    Q, k = state["Q"], state["k"]
    met = np.zeros(9); dQ = 0.0; dk = np.zeros(4); rev = 0.0
    if action == "build":
        met[N["Creation"]] += 0.6; met[N["Understanding"]] += 0.4
        dQ = 0.03 * (1 - Q)
    elif action == "rest":
        met[N["Idleness"]] += 0.6; met[N["Affection"]] += 0.6
    else:
        s = action
        met[N["Participation"]] += 0.4; met[N["Identity"]] += 0.3; met[N["Understanding"]] += 0.1
        dk[s] = 0.04 * (0.2 + Q) * (1 - k[s])
        rev = 0.6 * (0.2 + Q)
    return met, dQ, dk, rev

ACTIONS = ["build", "rest"] + list(range(4))
# the "restart" weight: how much the unmet needs of people in every setting,
# served yet or not, pull on the allocation (PageRank's restart vector)
RESTART = {"ledger": 0.2, "ledger+reach": 2.0}

def value(state, action, restart):
    """Debt-weighted effect of a block, counting downstream reach."""
    met, dQ, dk, rev = effects(state, action)
    mem, org, ppl = state["mem"], state["org"], state["ppl"]
    v = met @ mem
    # cash: Subsistence, Protection, Freedom of members
    short = max(0.0, WEEK_COST - state["cash"]) > 0 or state["cash"] < 8 * WEEK_COST
    v += rev * (mem[N["Subsistence"]] + mem[N["Protection"]] + mem[N["Freedom"]]) * (1.0 if short else 0.2)
    # lasting gains to clients and their people repay what is owed there
    for s in range(4):
        if dk[s]:
            v += GAIN_WEEKS * dk[s] * (ORG @ org[s] + PEOPLE[s] @ ppl[s]
                                       + restart * (1 - state["k"][s]) * PEOPLE[s].sum())
            promise = max(0.0, rev - USE_PRICE * state["k"][s] / BLOCKS)
            v -= promise * (PEOPLE[s].sum() + ORG.sum()) * 0.5     # obligation a promise creates
    # building reaches clients and their people through Q (downstream)
    if dQ:
        reach = sum(0.04 * (1 - state["k"][s]) * GAIN_WEEKS *
                    (ORG @ org[s] + PEOPLE[s] @ ppl[s] + restart * (1 - state["k"][s]) * PEOPLE[s].sum())
                    for s in range(4))
        v += dQ * reach * 4
    return v

def plan(policy, state, t):
    if policy == "build-first":
        if t < 26:
            return ["build"] * BLOCKS
        return plan("balanced", state, t)
    if policy == "green-black":
        return ["build"] * 3 + [int(np.argmax(state["k"] + 1e-3 * np.arange(4)))] * 7
    if policy == "balanced":
        return ["build"] * 3 + [t % 4, (t + 1) % 4, (t + 2) % 4, (t + 3) % 4, t % 4] + ["rest"] * 2
    out = []
    for _ in range(BLOCKS):
        a = max(ACTIONS, key=lambda a: value(state, a, RESTART[policy]))
        out.append(a)
        met, dQ, dk, rev = effects(state, a)       # update a scratch view
        state = dict(state, mem=np.maximum(state["mem"] - met, 0), Q=state["Q"] + dQ,
                     k=state["k"] + dk, cash=state["cash"] + rev)
    return out

def run(policy):
    st = dict(Q=0.0, k=np.zeros(4), cash=10.0, mem=np.zeros(9),
              org=np.zeros((4, 9)), ppl=np.zeros((4, 9)))
    hist = []
    for t in range(T):
        acts = plan(policy, st, t)
        met = np.zeros(9); rev = 0.0; dk_tot = np.zeros(4); rev_s = np.zeros(4)
        for a in acts:
            m, dQ, dk, r = effects(st, a)
            met += m; st["Q"] = min(1.0, st["Q"] + dQ); st["k"] = np.minimum(1, st["k"] + dk)
            rev += r; dk_tot += dk
            if isinstance(a, int):
                rev_s[a] += r
        st["Q"] *= 0.995                         # drift
        st["cash"] += rev - WEEK_COST
        met[N["Subsistence"]] += 1.0 if st["cash"] >= 0 else 0.0
        # a reserve above the floor lets past shortfalls be made good
        met[N["Protection"]] += float(np.clip(st["cash"] / (4 * WEEK_COST), 0, 2))
        met[N["Freedom"]] += float(np.clip(st["cash"] / (8 * WEEK_COST), 0, 2))
        # members: floor 1 per need; shortfall adds debt, surplus repays
        st["mem"] = np.maximum(st["mem"] * (1 + R) + (1.0 - met), 0)
        # clients and their people. Paying for use is not debt (the glass of
        # water): the week's use is k_s x USE_PRICE. Revenue beyond that is a
        # promise (C11): it becomes debt on the client's and its people's
        # needs, repaid only by lasting gains (growth of k_s).
        for s in range(4):
            promise = max(0.0, rev_s[s] - USE_PRICE * st["k"][s])
            st["ppl"][s] += promise * PEOPLE[s] * 0.5
            st["org"][s] += promise * ORG * 0.5
            st["ppl"][s] = np.maximum(st["ppl"][s] * (1 + R) - GAIN_WEEKS * dk_tot[s] * PEOPLE[s], 0)
            st["org"][s] = np.maximum(st["org"][s] * (1 + R) - GAIN_WEEKS * dk_tot[s] * ORG, 0)
        hist.append(dict(t=t, mem=st["mem"].copy(), org=st["org"].sum(), ppl=st["ppl"].sum(),
                         worst_mem=st["mem"].max(), cash=st["cash"], Q=st["Q"],
                         reach=(st["k"][:, None] * PEOPLE).sum(0), acts=acts))
    return hist

if __name__ == "__main__":
    print("week | members' debt (total, worst need) | clients' debt | their people's debt | cash | Q | lasting reach to people (sum k x profile)")
    for pol in ("build-first", "green-black", "balanced", "ledger", "ledger+reach"):
        h = run(pol)
        print(f"-- {pol}")
        for w in (4, 26, 52, 103):
            x = h[w]
            worst = NEEDS[int(np.argmax(x["mem"]))]
            print(f"  {w:3d} | {x['mem'].sum():6.1f} {x['worst_mem']:5.1f} ({worst[:11]}) | {x['org']:5.1f} | {x['ppl']:5.1f} |"
                  f" {x['cash']:6.1f} | {x['Q']:.2f} | {x['reach'].sum():.2f}")
        acts = [a for x in h[52:] for a in x["acts"]]
        share = {lab: sum(1 for a in acts if (a == lab if isinstance(lab, str) else isinstance(a, int))) / len(acts)
                 for lab in ("build", "rest", 0)}
        print(f"  weeks 52-103 blocks: build {share['build']:.0%}, rest {share['rest']:.0%}, client {share[0]:.0%}")
