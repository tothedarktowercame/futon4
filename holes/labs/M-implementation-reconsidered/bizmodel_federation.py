"""The federation written in bizmodel forms, and checked (claude-10 with Joe,
2026-12-09). Every quantity is invented; the kinds-by-functions table is
business_functions.NEED_F.

Five kinds of model, each a few lines, composed in different ways:

  customer(kind)   a business of that kind: asks to use each function at the
                   level it needs.
  incumbent(kind)  the suite vendor it buys from today, and the contract terms
                   that lock it in.
  platform(kinds)  what the federation operates: a capability per function,
                   kept at the highest level any of `kinds` needs.
  coop(kind)       the operating co-op for a kind: uses platform capabilities,
                   serves customers, and carries the federation's terms.
  ownership(...)   Triangle Cubed's "ownership follows recorded work" as IG
                   statements (after claude-5's sketch; not Murch's rule).

Run: python3 -I bizmodel_federation.py
"""
import sys
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bizmodel as bm
import federation_gtm as fg
from business_functions import CLIENTS as KINDS, FUNCTIONS, NEED_F as NEED

FEE, DISCOUNT = 3.0, 0.2          # incumbent's fee per unit of need; the co-op's discount
TEAM_H, RUN_H = 40.0, 1.0         # hours a month per unit of platform level; per unit of need per customer
ARENA = "the federation arena"


def cap(f):
    return f"capability: {f}"


def need_of(kind):
    return {f: float(NEED[KINDS.index(kind), i]) for i, f in enumerate(FUNCTIONS)}


def customer(kind):
    me = f"a {kind}"
    return bm.model(me, agents=[me], intents=[bm.request(me, "use", f, q) for f, q in need_of(kind).items()])


def incumbent(kind):
    """The vendor, with a contract that locks its customer in."""
    me, cust = f"the {kind} suite vendor", f"a {kind}"
    terms = [
        bm.regulative(cust, "must not", "terminate", "the suite contract", Cex="before the term ends",
                      O=bm.regulative(cust, "must", "pay", "the 3 months remaining", me, months=3.0)),
        bm.regulative(me, "may", "withhold", "transaction history"),
        bm.regulative(me, "may", "withhold", "catalogue and price list"),
    ]
    return bm.model(me, agents=[me],
                    intents=[bm.offer(me, "use", f, q, price=FEE) for f, q in need_of(kind).items()],
                    agreements=[bm.agreement(f"{kind} suite contract", statements=terms)],
                    costs={"transaction history": 4.0, "catalogue and price list": 1.5})


def platform(kinds, levy=None):
    """Capabilities at the highest level any of `kinds` needs. `levy` is what a co-op pays the
    platform per unit of capability it uses (None: nothing is asked in return)."""
    me = "the federation platform"
    level = np.max([NEED[KINDS.index(k)] for k in kinds], axis=0) if kinds else np.zeros(len(FUNCTIONS))
    return bm.model(
        me, agents=[me],
        recipes=[bm.recipe(f"operate {f}", me,
                           [bm.flow("work", "operating hours", TEAM_H), bm.flow("consume", "hosting", 0.2),
                            bm.flow("cite", f"open-source {f} software", 1.0)],
                           [bm.flow("produce", cap(f), 1.0)]) for f in FUNCTIONS],
        intents=[bm.offer(me, "use", cap(f), float(l), price=levy) for f, l in zip(FUNCTIONS, level) if l > 0])


def coop(kind):
    me, cust = f"the {kind} co-op", f"a {kind}"
    n = need_of(kind)
    terms = [
        bm.regulative(cust, "must not", "terminate", "the service", Cex="without a month's notice",
                      O=bm.regulative(cust, "must", "pay", "one month's fee", me, months=1.0)),
        bm.regulative(me, "must", "export", "transaction history", cust, Cac="the customer asks",
                      O=bm.regulative(ARENA, "may", "suspend", me)),
        bm.regulative(me, "must not", "withhold", "transaction history", O=bm.regulative(ARENA, "may", "suspend", me)),
        bm.regulative(me, "must not", "withhold", "catalogue and price list",
                      O=bm.regulative(ARENA, "may", "suspend", me)),
    ]
    return bm.model(
        me, agents=[me, ARENA],
        recipes=[bm.recipe(f"serve a {kind}", me,
                           [bm.flow("use", cap(f), q) for f, q in n.items()]
                           + [bm.flow("work", "operating hours", RUN_H * sum(n.values()))],
                           [bm.flow("produce", f"{kind} service", 1.0)])],
        intents=[bm.request(me, "use", cap(f), q) for f, q in n.items()]
        + [bm.offer(me, "use", f, q, price=(1 - DISCOUNT) * FEE) for f, q in n.items()],
        agreements=[bm.agreement(f"{kind} service terms", statements=terms)])


def ownership(coop_name, members, promised):
    """'Ownership follows recorded work': a member may claim a share when a work event of theirs is
    recorded, must not when none is, or else the claim goes to the arena."""
    ss = [bm.constitutive("a contribution", None, "is", "a recorded and accepted work event")]
    for mem in members:
        ss.append(bm.regulative(mem, "may", "claim", "a share", coop_name, Cac=f"a work event of {mem} is recorded"))
        ss.append(bm.regulative(mem, "must not", "claim", "a share", coop_name,
                                Cac=f"no work event of {mem} is recorded",
                                O=bm.regulative(coop_name, "may", "refer", "the claim", ARENA),
                                event={"provider": mem, "action": "claim"}))
    work = [bm.commitment(mem, coop_name, "work", "operating hours", h) for mem, h in promised.items()]
    pay = [bm.commitment(coop_name, mem, "transfer", "a share", h) for mem, h in promised.items()]
    return bm.model("ownership rules", agents=list(members), statements=ss,
                    agreements=[bm.agreement("membership", work, pay)])


def section(title):
    print(f"\n== {title}")


if __name__ == "__main__":
    section("1. A fruit stall today: composed with its incumbent")
    locked = bm.compose("fruit stall, locked in", customer("fruit stall"), incumbent("fruit stall"))
    print(f"   open requests: {len(bm.requests(locked))}; agreements made by composing: "
          f"{len(locked['agreements']) - 1}; monthly fee "
          f"{sum(c['resourceQuantity'] for a in locked['agreements'] for c in a['stipulatesReciprocal']):.1f}")
    months, why = bm.exit_cost(locked, "a fruit stall", "the fruit stall suite vendor")
    print(f"   cost of leaving, read off the contract: {months:.1f} months of fee")
    for w in why:
        print(f"     - {w}")
    assert not bm.requests(locked) and months == 8.5

    section("2. The same stall with the co-op")
    served = bm.compose("fruit stall, served", customer("fruit stall"), coop("fruit stall"), platform(["fruit stall"]))
    m2, why2 = bm.exit_cost(served, "a fruit stall", "the fruit stall co-op")
    print(f"   open requests: {len(bm.requests(served))}; cost of leaving the co-op: {m2:.1f} months of fee")
    for w in why2:
        print(f"     - {w}")
    assert not bm.requests(served) and m2 == 1.0

    section("3. Expanding: what the platform lacks for each next kind (shortfall of composing its co-op)")
    order, extra = fg.expansion_path("fruit stall")
    done = []
    for i, k in enumerate(order):
        kind = KINDS[k]
        gap = bm.shortfall(coop(kind), platform(done))
        top = ", ".join(f"{s.split(': ')[1]} +{q:.1f}" for s, q in sorted(gap.items(), key=lambda x: -x[1])[:4])
        print(f"   {kind:13s} {sum(gap.values()):4.1f}   {top if i else '(everything)'}")
        assert abs(sum(gap.values()) - extra[i].sum()) < 1e-9, (kind, gap)     # agrees with federation_gtm
        done.append(kind)

    section("4. What a month's customers call for, down the recipes")
    demand_n = {"fruit stall": 45, "kitchen": 70, "registry": 60}
    kinds3 = list(demand_n)
    fed = bm.compose("federation", platform(kinds3), *[coop(k) for k in kinds3])
    bought, levels = bm.requirements(fed, {f"{k} service": n for k, n in demand_n.items()})
    apart = {}
    for k, n in demand_n.items():
        b, _ = bm.requirements(bm.compose(k, platform([k]), coop(k)), {f"{k} service": n})
        for s, q in b.items():
            apart[s] = apart.get(s, 0.0) + q
    serve_h = sum(n * RUN_H * NEED[KINDS.index(k)].sum() for k, n in demand_n.items())
    print(f"   one federation:      operating hours {bought['operating hours']:7.1f}"
          f"   (platform {bought['operating hours'] - serve_h:.1f}, serving {serve_h:.1f})   hosting {bought['hosting']:.2f}")
    print(f"   three separate ones: operating hours {apart['operating hours']:7.1f}"
          f"   (platform {apart['operating hours'] - serve_h:.1f}, serving {serve_h:.1f})   hosting {apart['hosting']:.2f}")
    caps = sum(l for s, l in levels.items() if s.startswith("capability: "))
    print(f"   platform levels kept: {caps:.1f} units, "
          f"against {sum(NEED[KINDS.index(k)].sum() for k in kinds3):.1f} if each kind kept its own")
    nine = bm.compose("federation of nine", platform(KINDS), *[coop(k) for k in KINDS])
    b9, _ = bm.requirements(nine, {f"{k} service": 0.0 for k in KINDS})
    assert abs(b9["operating hours"] - 372.0) < 1e-6          # federation_gtm's platform cost for nine kinds
    assert abs(bought["operating hours"] - serve_h - TEAM_H * caps) < 1e-6

    section("5. Checks on the federation of nine")
    one_sided = bm.duality(nine)
    print(f"   duality: {len(one_sided)} agreements promise something and get nothing back, e.g. '{one_sided[0]}'")
    print("            the co-ops use the platform and nothing says what they give for it")
    levied = bm.compose("federation of nine, with a levy", platform(KINDS, levy=0.5), *[coop(k) for k in KINDS])
    print(f"   with a levy of 0.5 per unit of capability used: {len(bm.duality(levied))} one-sided agreements; "
          f"the platform is promised "
          f"{sum(c['resourceQuantity'] for a in levied['agreements'] for c in a['stipulatesReciprocal']):.1f} a month, "
          f"and its nine capabilities-worth of hours cost {b9['operating hours']:.0f}")
    print(f"   conflicts: {len(bm.conflicts(nine))}; obligations with no or-else: {len(bm.unenforced(nine))}")
    reseller = bm.extend(coop("kitchen"), "a co-op reselling the incumbent's suite",
                         statements=[bm.regulative("the kitchen co-op", "may", "withhold", "transaction history")])
    bad = bm.conflicts(reseller)
    print(f"   a co-op that resells the closed suite and inherits its term: {len(bad)} conflict")
    for a, b in bad:
        print(f"     - {a}\n       against: {b}")
    assert one_sided and not bm.duality(levied) and not bm.conflicts(nine) and len(bad) == 1

    section("6. Rules over a record: ownership follows recorded work")
    rules = ownership("the kitchen co-op", ["member-a", "member-b"], {"member-a": 40.0, "member-b": 40.0})
    events = [
        {"provider": "member-a", "receiver": "the kitchen co-op", "action": "work",
         "resourceConformsTo": "operating hours", "resourceQuantity": 32.0},
        {"provider": "member-b", "action": "claim", "resourceConformsTo": "a share"},
    ]
    worked = {e["provider"] for e in events if e["action"] == "work"}
    facts = {f"a work event of {m} is recorded" if m in worked else f"no work event of {m} is recorded"
             for m in ("member-a", "member-b")}
    kept, ruled = bm.run(rules, events, facts)
    for k in kept:
        c = k["commitment"]
        if c["action"] == "work":
            print(f"   {c['provider']} promised {c['resourceQuantity']:.0f} hours, recorded {k['happened']:.0f}")
    for r in ruled:
        print(f"   {r['status']:6s} {r['statement']}" + (f"\n          -> {r['or_else']}" if r["or_else"] else ""))
    assert [r["status"] for r in ruled] == ["idle", "broken"]
    print("\nall checks passed")
