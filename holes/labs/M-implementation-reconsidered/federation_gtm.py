"""Go-to-market for a federation of co-operatives that OPERATES open-source
software for businesses locked in to an incumbent (claude-10 with Joe,
2026-12-09). Exploratory: every number is invented and is a parameter. The
model is there to show which numbers decide the outcome, not to forecast.

Joe, 2026-12-09: "It's not about selling the software, it is about
operating the software & becoming a conglomerate or federation of
co-operatives." "The GTM is building a credible operating team that can
unlock locked in businesses, and win the existing locked-in customers over;
in the near term, grab the early economics & expand to adjacent businesses
as the services that these new businesses need." "expanding to the
'adjacent businesses' means that we could provide more and more of the
platform for new businesses. For instance, if we serve fruit sellers, we
could expand to kitchens next, by serving just a few more needs."

The table of kinds and functions is business_functions.NEED_F (claude-9
with Joe, same day): nine kinds of business by eleven business functions
(stock, premises, payments, ...), each entry how much that kind needs that
function. It is invented, and it lists only functions every business has,
so it leaves out what is special to a kind (a clinic's patient records, a
kitchen's food-safety log). The overlaps it shows are therefore too high.

Who is in it
  businesses   PER_KIND of each kind. Each buys a suite covering its needs
               from an incumbent at UNIT_FEE x (sum of its needs) a month.
               Leaving costs it SWITCH[i] months of that fee: the lock-in.
  platform     what the federation operates: a level per function. A kind
               can be served once the platform's level reaches that kind's
               need on every function. To enter a kind the federation builds
               only the shortfall:  extra[k] = sum_f max(0, NEED[k, f] - level[f]).
  co-ops       one operating co-op per kind entered. It charges
               (1 - discount) x the incumbent's current price, and once it
               covers its costs it does not follow the incumbent below its
               own average cost.
  federation   holds what the co-ops share: the platform, the track record
               (credibility), and the fund surpluses go into and entries
               come out of.

What happens each month
  credibility  c = c0 + (1 - c0)(1 - exp(-E / e_half)), E = customer-months
               operated so far, across all kinds.
  switching    a business of an entered kind moves when
                   c x saving x horizon >= SWITCH[i] x incumbent's starting price
               At most `onboard` businesses a month per co-op, easiest first.
  incumbent    each kind has its own. Once it has lost `react_at` of its
               customers it cuts its price by `react_rate` a month, down to
               twice the co-op's running cost per customer.
  costs        running a customer: RUN x (sum of its needs). Operating the
               platform: TEAM x (sum of levels) a month, whatever the number
               of customers.
  entry        the next kind is the one with the least extra to build. It is
               entered when the co-ops already running cover the platform's
               cost between them and the fund holds the entry cost
               (BUILD x extra + ENTRY) plus `reserve_months` of the larger
               platform's cost.
  fund         += revenue - running costs - platform cost. Below zero, the
               federation has failed.

Three places where size matters (each can be switched off)
  platform     reuse=False: each kind gets its own platform, built from
               nothing and operated separately (nine separate vertical
               software companies under one fund).
  track        shared_track=False: each co-op has only its own record.
  expansion    expand=False: the first kind only.

Run: python3 -I federation_gtm.py
"""
import sys
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))   # so that python3 -I finds the sibling module
from business_functions import CLIENTS as KINDS, FUNCTIONS, NEED_F as NEED

K, F = NEED.shape
SIZE = NEED.sum(1)                 # a kind's whole need, in units

DEFAULTS = dict(
    start="fruit stall", per_kind=300, T=120, seed=0,
    c0=0.4, e_half=600.0,          # starting credibility; customer-months to get halfway to 1
    switch_mean=12.0,              # mean lock-in, in months of the incumbent's fee
    lock_floor=1.5,                # the least locked-in business's lock-in, same unit
    horizon=24.0,                  # months of saving a business counts
    discount=0.2,                  # co-op price = (1 - discount) x incumbent's price
    onboard=8,                     # businesses a co-op can take on per month
    react_at=0.15, react_rate=0.02,
    unit_fee=3.0,                  # incumbent's fee per unit of need per month
    run=1.0,                       # co-op's cost per unit of need per customer per month
    team=40.0,                     # platform cost per unit of level per month
    build=400.0,                   # one-off cost per unit of level built
    entry=200.0,                   # one-off cost of entering a kind, besides building
    start_cash=4000.0, reserve_months=3.0,
    reuse=True, shared_track=True, expand=True,
)


def expansion_path(start="fruit stall", need=NEED):
    """Kinds in the order entered (least extra first), with the extra each needs on arrival."""
    level = np.zeros(F); left = list(range(K)); k = KINDS.index(start)
    order, extra = [], []
    while True:
        e = np.clip(need[k] - level, 0, None)
        order.append(k); extra.append(e)
        level = np.maximum(level, need[k]); left.remove(k)
        if not left:
            return np.array(order), np.array(extra)
        k = min(left, key=lambda c: np.clip(need[c] - level, 0, None).sum())


def run(**kw):
    p = {**DEFAULTS, **kw}
    M, T = int(p["per_kind"]), int(p["T"])
    rng = np.random.default_rng(p["seed"])
    switch = p["lock_floor"] + rng.exponential(max(p["switch_mean"] - p["lock_floor"], 1e-9), size=(K, M))
    order, extra = expansion_path(p["start"])
    extra_units = extra.sum(1) if p["reuse"] else SIZE[order]      # what entering each kind costs to build
    inc0 = p["unit_fee"] * SIZE; inc = inc0.copy()
    run_cost = p["run"] * SIZE
    on = np.zeros((K, M), bool)
    live = np.zeros(K, bool); entered_at = np.full(K, -1)
    level = np.zeros(F); own_units = np.zeros(K)                   # own_units: used when reuse is off
    exp_k = np.zeros(K); failed_at = -1
    fund = p["start_cash"]

    def platform_cost():
        return p["team"] * (level.sum() if p["reuse"] else own_units.sum())

    def enter(i, t):
        nonlocal fund, level
        k = order[i]
        fund -= p["build"] * extra_units[i] + p["entry"]
        level = np.maximum(level, NEED[k]); own_units[k] = SIZE[k]
        live[k] = True; entered_at[k] = t

    enter(0, 0)
    out = {k: [] for k in ("customers", "fund", "cred", "price", "inc", "platform", "surplus", "saving")}
    for t in range(T):
        n = on.sum(1)
        # each co-op's share of the platform cost, by customers, for its average-cost floor
        pc = platform_cost()
        share = pc / max(n[live].sum(), 1)
        price = np.maximum((1 - p["discount"]) * inc, np.minimum(run_cost + share, (1 - p["discount"]) * inc0))
        for k in np.flatnonzero(live):
            e = exp_k.sum() if p["shared_track"] else exp_k[k]
            c = p["c0"] + (1 - p["c0"]) * (1 - np.exp(-e / p["e_half"]))
            barrier = switch[k] * inc0[k]
            ready = (~on[k]) & (c * (inc[k] - price[k]) * p["horizon"] >= barrier)
            idx = np.flatnonzero(ready)
            on[k, idx[np.argsort(barrier[idx])][: int(p["onboard"])]] = True
        n = on.sum(1)
        surplus = (n * (price - run_cost)).sum() - pc
        fund += surplus
        exp_k += n
        inc = np.where(n / M >= p["react_at"], np.maximum(2 * run_cost, inc * (1 - p["react_rate"])), inc)
        if fund < 0 and failed_at < 0:
            failed_at = t
        i = int(live.sum())
        if p["expand"] and failed_at < 0 and i < K and surplus >= 0:
            grown = p["team"] * (extra_units[i] if p["reuse"] else SIZE[order[i]])
            if fund >= p["build"] * extra_units[i] + p["entry"] + p["reserve_months"] * (pc + grown):
                enter(i, t + 1)
        e = exp_k.sum()
        out["customers"].append(n.copy()); out["fund"].append(fund)
        out["cred"].append(p["c0"] + (1 - p["c0"]) * (1 - np.exp(-e / p["e_half"])))
        out["price"].append(np.where(live, price, np.nan)); out["inc"].append(inc.copy())
        out["platform"].append(platform_cost()); out["surplus"].append(surplus)
        out["saving"].append((n * (inc0 - price)).sum())           # all customers together, per month
        if failed_at >= 0:
            break
    res = {k: np.array(v) for k, v in out.items()}
    res.update(entered_at=entered_at, failed_at=failed_at, order=order, extra_units=extra_units,
               per_kind=M, params=p)
    return res


def stages(res):
    """One label per month for the federation as a whole:
    'cost' (no revenue yet), 'part' (revenue covers part of the costs), 'covers' (covers its
    costs), 'funds' (a month in which a new kind was entered out of the fund)."""
    n = res["customers"].sum(1)
    lab = np.where(n == 0, "cost", np.where(res["surplus"] < 0, "part", "covers")).astype(object)
    for t in res["entered_at"]:
        if 0 < t <= len(lab):
            lab[t - 1] = "funds"
    return lab


def outcome(res):
    """'failed', 'stalled' (alive, one kind, under 10% of it) or 'spread'."""
    if res["failed_at"] >= 0:
        return "failed"
    kinds = int((res["entered_at"] >= 0).sum())
    return "spread" if kinds > 1 or res["customers"][-1].max() >= 0.1 * res["per_kind"] else "stalled"


VARIANTS = {
    "federation": {},
    "a platform per kind": {"reuse": False},
    "no shared track record": {"shared_track": False},
    "one kind only": {"expand": False},
}

if __name__ == "__main__":
    order, extra = expansion_path()
    print("expansion path from the fruit stall: extra to build on arrival, of the kind's whole need")
    for k, e in zip(order, extra):
        top = ", ".join(f"{FUNCTIONS[f]} +{e[f]:.1f}" for f in np.argsort(-e)[:4] if e[f] > 1e-9)
        print(f"  {KINDS[k]:13s} {e.sum():4.1f} of {SIZE[k]:4.1f} ({e.sum() / SIZE[k]:4.0%})   {top}")
    print(f"  built once {extra.sum():.1f}; a platform per kind {SIZE.sum():.1f}\n")
    for name, kw in VARIANTS.items():
        r = run(**kw)
        kinds = int((r["entered_at"] >= 0).sum())
        print(f"{name:24s} {outcome(r):8s} kinds {kinds}  customers {int(r['customers'][-1].sum()):3d}"
              f"  fund {r['fund'][-1]:7.0f}  platform cost/month {r['platform'][-1]:5.0f}"
              f"  entered in months {' '.join(str(int(t)) for t in r['entered_at'][r['order']] if t >= 0)}")
