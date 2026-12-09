"""Go-to-market for a federation of co-operatives that OPERATES open-source
software for businesses locked in to an incumbent (claude-10 with Joe,
2026-12-09). Exploratory: every number is invented and is a parameter. The
model is there to show which numbers decide the outcome, not to forecast.

Joe, 2026-12-09: "It's not about selling the software, it is about
operating the software & becoming a conglomerate or federation of
co-operatives." "The GTM is building a credible operating team that can
unlock locked in businesses, and win the existing locked-in customers over;
in the near term, grab the early economics & expand to adjacent businesses
as the services that these new businesses need."

Who is in it
  businesses   M of them. Each uses the same J services (payments,
               inventory, ...) and today buys each from an incumbent at
               INC_PRICE[j] a month. Leaving costs it SWITCH[i, j]: months
               of the incumbent's fee (migration, retraining, risk). That
               cost is the lock-in.
  service      one co-operative per service. It operates the open-source
  co-ops       equivalent for its customers: a team costing FIXED[j] a month
               whatever the number of customers, plus MARGINAL[j] a customer.
               It charges (1 - discount) x the incumbent's current price,
               but once it covers its costs it does not follow the incumbent
               below its own average cost (customers who have moved stay).
  federation   holds what the co-ops share: the track record (credibility),
               the fund that surpluses go into and launches come out of, and
               the customer base.

What happens each month
  credibility  c = c0 + (1 - c0)(1 - exp(-E / e_half)), E = customer-months
               operated so far by all the co-ops together. An unproven
               operator's promised saving is discounted by c.
  switching    a business moves service j to the federation when
                   c x saving x horizon >= SWITCH[i, j] x p_inc0[j] x (1 - beta x a)
               saving = incumbent's price now - federation's price; a = the
               share of that business's other services already with the
               federation (data already moved, the team already known). At
               most `onboard` businesses a month per co-op, easiest first.
  incumbent    once it has lost `react_at` of a service's customers it cuts
               its price by `react_rate` a month, down to twice the co-op's
               marginal cost. The co-op's price follows it down as far as
               average cost, so the margin is widest early and later
               customers are offered a smaller saving.
  launch       service j + 1 (the adjacent one) is launched as a new co-op
               when the co-ops already running cover their costs between
               them and the fund holds LAUNCH[j + 1] plus `reserve_months` of
               its fixed cost.
  inputs       the co-ops are businesses too. For each customer it serves,
               a co-op needs `gamma` units of each other service. It buys
               them from the incumbent at the incumbent's price until the
               federation runs that service, and from then on from the sister
               co-op at marginal cost. (Joe: "expand to adjacent businesses
               as the services that these new businesses need".)
  fund         += sum over co-ops of customers x (price - MARGINAL) - FIXED
               - inputs. If it falls below zero the federation has failed.

Four places where size matters (each can be switched off)
  track        credibility is earned by every co-op and used by all
               (shared_track=False: each co-op has only its own record).
  adjacency    beta > 0: a business already served switches more easily.
  inputs       each service the federation runs is one the other co-ops
               stop buying from an incumbent, and the sister co-op's use
               counts toward the track record (internal=False: co-ops keep
               buying from incumbents).
  expansion    surplus from one service pays for launching the next
               (expand=False: one service only, an ordinary single-product
               company).

Run: python3 -I federation_gtm.py
"""
import numpy as np

SERVICES = ["payments", "inventory", "pricing & analytics", "banking", "cover"]
J = len(SERVICES)
#                     pay   inv   p&a   bank  cover     (money per business per month)
INC_PRICE = np.array([10.0, 8.0, 8.0, 12.0, 14.0])     # the incumbent's price at the start
MARGINAL = np.array([2.0, 1.5, 1.5, 3.0, 5.0])         # co-op's cost per customer
FIXED = np.array([150.0, 120.0, 120.0, 250.0, 300.0])  # co-op's operating team, per month
LAUNCH = np.array([0.0, 300.0, 300.0, 800.0, 1000.0])  # one-off cost of starting the co-op

DEFAULTS = dict(
    M=300, T=72, seed=0,
    c0=0.25, e_half=600.0,          # starting credibility; customer-months to get halfway to 1
    switch_mean=12.0,               # mean lock-in, in months of the incumbent's fee
    lock_floor=0.0,                 # the least locked-in business's lock-in, same unit
    gamma=0.05,                     # units of each other service a co-op needs per customer
    horizon=24.0,                   # months of saving a business counts
    discount=0.2,                   # federation price = (1 - discount) x incumbent's price
    beta=0.5,                       # adjacency: cut in switching cost when all else is already moved
    onboard=8,                      # businesses a co-op can take on per month
    react_at=0.15, react_rate=0.02, # incumbent's response
    start_cash=1500.0, reserve_months=3.0,
    shared_track=True, expand=True, internal=True,
)


def input_cost(inc, live, internal, gamma):
    """What each co-op pays per customer for the other services it needs: marginal cost from a
    sister co-op where the federation runs the service, the incumbent's price where it does not."""
    unit = np.where(live & bool(internal), MARGINAL, inc)
    return gamma * (unit.sum() - unit)


def fed_price(inc, n, discount, in_cost=0.0):
    """Co-op prices: the discounted incumbent price, not below average cost (inputs included),
    never above the discounted starting price."""
    avg_cost = MARGINAL + in_cost + FIXED / np.maximum(n, 1)
    return np.maximum((1 - discount) * inc, np.minimum(avg_cost, (1 - discount) * INC_PRICE))


def run(**kw):
    p = {**DEFAULTS, **kw}
    M, T = int(p["M"]), int(p["T"])
    rng = np.random.default_rng(p["seed"])
    # lock-in differs between businesses and services (exponential: many lightly locked, a few deeply)
    switch = p["lock_floor"] + rng.exponential(max(p["switch_mean"] - p["lock_floor"], 1e-9), size=(M, J))
    on = np.zeros((M, J), bool)
    live = np.zeros(J, bool); live[0] = True
    launched_at = np.full(J, -1); launched_at[0] = 0
    inc = INC_PRICE.copy()
    fund = p["start_cash"]; exp_j = np.zeros(J); failed_at = -1
    out = {k: [] for k in ("customers", "fund", "cred", "margin", "saving", "inc", "surplus", "inputs")}
    for t in range(T):
        e_all = exp_j.sum()
        for j in np.flatnonzero(live):
            e = e_all if p["shared_track"] else exp_j[j]
            c = p["c0"] + (1 - p["c0"]) * (1 - np.exp(-e / p["e_half"]))
            in_cost = input_cost(inc, live, p["internal"], p["gamma"])
            price = fed_price(inc, on.sum(0), p["discount"], in_cost)[j]
            others = (on.sum(1) - on[:, j]) / (J - 1)
            barrier = switch[:, j] * INC_PRICE[j] * (1 - p["beta"] * others)
            ready = (~on[:, j]) & (c * (inc[j] - price) * p["horizon"] >= barrier)
            idx = np.flatnonzero(ready)
            idx = idx[np.argsort(barrier[idx])][: int(p["onboard"])]
            on[idx, j] = True
        n = on.sum(0)
        in_cost = input_cost(inc, live, p["internal"], p["gamma"])
        price = fed_price(inc, n, p["discount"], in_cost)
        vol = np.where(live, n, 0)
        need = p["gamma"] * (vol.sum() - vol)                       # (J,) units of k the co-ops need
        inside = live & bool(p["internal"])
        inputs = vol * in_cost                                      # paid by each co-op, per month
        surplus = np.where(live, n * (price - MARGINAL) - FIXED, 0.0)
        fund += surplus.sum() - inputs.sum()
        exp_j += n + np.where(inside, need, 0.0)
        lost = n / M
        floor = 2 * MARGINAL
        inc = np.where(lost >= p["react_at"], np.maximum(floor, inc * (1 - p["react_rate"])), inc)
        if fund < 0 and failed_at < 0:
            failed_at = t
        nxt = int(live.sum())
        if p["expand"] and failed_at < 0 and nxt < J and surplus.sum() - inputs.sum() >= 0 and \
                fund >= LAUNCH[nxt] + p["reserve_months"] * FIXED[nxt]:
            fund -= LAUNCH[nxt]; live[nxt] = True; launched_at[nxt] = t + 1
        e = exp_j.sum()
        out["customers"].append(n.copy()); out["fund"].append(fund)
        out["cred"].append(p["c0"] + (1 - p["c0"]) * (1 - np.exp(-e / p["e_half"])))
        out["margin"].append(np.where(live, price - MARGINAL, np.nan))
        # what a business saves a month, against the incumbents' starting prices
        out["saving"].append((on * (INC_PRICE - price)[None]).sum(1).mean())
        out["inc"].append(inc.copy()); out["surplus"].append(surplus.copy()); out["inputs"].append(inputs.copy())
        if failed_at >= 0:
            break
    res = {k: np.array(v) for k, v in out.items()}
    res.update(launched_at=launched_at, failed_at=failed_at, on=on, M=M, params=p)
    return res


def months_to_share(res, share=0.25):
    """For each service: months from its launch until `share` of the M businesses use it
    (nan if never launched or never reached). Falling numbers = later services spread faster."""
    out = np.full(J, np.nan)
    for j in range(J):
        if res["launched_at"][j] < 0:
            continue
        hit = np.flatnonzero(res["customers"][:, j] >= share * res["M"])
        if hit.size:
            out[j] = hit[0] + 1 - res["launched_at"][j]
    return out


def first_month_uptake(res, months=6):
    """Customers a service has `months` after its launch (nan if not launched or run too short)."""
    out = np.full(J, np.nan)
    for j in range(J):
        t = res["launched_at"][j] + months - 1
        if res["launched_at"][j] >= 0 and t < len(res["customers"]):
            out[j] = res["customers"][t, j]
    return out


def outcome(res):
    """'failed', 'stalled' (alive but under 10% of the market on every service) or 'spread'."""
    if res["failed_at"] >= 0:
        return "failed"
    return "spread" if (res["customers"][-1] >= 0.1 * res["M"]).any() else "stalled"


VARIANTS = {
    "federation (all three)": {},
    "no shared track record": {"shared_track": False},
    "no adjacency": {"beta": 0.0},
    "co-ops buy from incumbents": {"internal": False},
    "one service only": {"expand": False},
}

if __name__ == "__main__":
    for name, kw in VARIANTS.items():
        r = run(**kw)
        n = r["customers"][-1]
        print(f"{name:27s} {outcome(r):8s} services {int((r['launched_at'] >= 0).sum())}"
              f"  customers {' '.join(f'{int(x):3d}' for x in n)}"
              f"  fund {r['fund'][-1]:8.0f}  saving/business {r['saving'][-1]:5.1f}"
              f"  after 6 months: {' '.join('  -' if np.isnan(x) else f'{int(x):3d}' for x in first_month_uptake(r))}")
    for floor in (0.0, 1.5):
        print(f"\noutcome by starting credibility (rows) and mean lock-in in months of fee (columns);"
              f" least locked-in business: {floor} months")
        locks = [4, 8, 12, 16, 20, 24]
        print("        " + " ".join(f"{s:>8d}" for s in locks))
        for c0 in (0.1, 0.2, 0.3, 0.4, 0.5, 0.6):
            print(f"  {c0:4.1f}  " + " ".join(f"{outcome(run(c0=c0, switch_mean=s, lock_floor=floor)):>8s}"
                                             for s in locks))
