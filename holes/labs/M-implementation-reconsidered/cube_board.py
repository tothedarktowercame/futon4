"""Several cubes on one board: a toy co-op incubator in Triangle Cubed's
terms, first cut (claude-9 with Joe, 2026-12-08).

Read from Triangle Cubed's public wording and two witnessed interview
readings (futon3c/holes/excursions/E-triangle-cubed-interview-run-2026-12-05.md);
every mechanism below is an assumption to put to Murch, not a description of
Triangle Cubed. The cubes are invented examples.

The board
  - members: 24 people and 6 agents, 40 hours a period each
  - a commons (shared space, tools, community attention), health c in [0, 1]:
    the cubes draw on it, it regrows a little, stewardship hours repair it
  - three cubes, which supply each other (input matrix A) and serve the
    community's needs (Max-Neef, scored one need at a time)
  - optionally an outsider venture that hires members away and draws on
    the commons without stewardship

Institutions, as IG statements (kind: rule unless said)
  C1 constitutive: a contribution IS a work event that is recorded and accepted.
  R1 each cube MUST record members' work events (passive capture), at the
     cube's capture rate; OR ELSE the hours earn no credit.
  R2 ownership MUST follow accepted contributions (share = credited hours /
     all credited hours).
  R3 [switch steward_credit] stewardship hours MUST be credited like cube
     hours; without it stewardship is unrecorded work.
  R4 [switch arena] a member MAY dispute an unrecorded work event at the
     local arena, which restores it with probability 0.8 next period, at
     a cost of 0.5 arena hours per dispute.
  R5 [switch outsider_rule] the outsider MUST pay a commons fee (fee) / MUST
     NOT draw on the commons (excluded) / no rule (open).
  Members' choice of where to work is a strategy (no deontic).

Information
  rules_visible: members know what an hour in each activity earns under the
  rules. Otherwise they estimate it from their own ledger, which they see
  ledger_lag periods late.

Run: python3 -I cube_board.py   (numpy only)
"""
import numpy as np

CUBES = ["kitchen", "learning", "makers"]
ACTS = CUBES + ["steward"]
K = len(CUBES)
# A[i, j]: units of cube i's output used per unit of cube j's output
A = np.array([[0.00, 0.10, 0.10],    # kitchen feeds learning events, makers
              [0.05, 0.00, 0.10],    # learning trains kitchen, makers staff
              [0.10, 0.05, 0.00]])   # makers fix kitchen kit, build kits
PROD = np.array([1.0, 0.8, 0.9])     # output per hour at full commons health
DRAW = np.array([0.003, 0.001, 0.004]) / 100   # commons drawn per unit of output
CAPTURE = np.array([0.6, 0.9, 0.7, 0.4])       # R1 capture rate per activity
NEEDS = ["Subsistence", "Protection", "Affection", "Understanding",
         "Participation", "Idleness", "Creation", "Identity", "Freedom"]
S = np.zeros((K + 1, len(NEEDS)))    # last row: the outsider's output
def srow(k, **v):
    for n, x in v.items():
        S[k, NEEDS.index(n)] = x
srow(0, Subsistence=1, Affection=.4, Idleness=.2)
srow(1, Understanding=1, Participation=.5, Identity=.2)
srow(2, Creation=1, Protection=.4, Freedom=.2)
srow(3, Subsistence=.6, Idleness=.4)  # outsider: delivery meals, say

N_HUMAN, N_AGENT, HOURS, T = 24, 6, 40.0, 80
REGROW, STEWARD_EFF = 0.02, 0.002

# Clients (Joe, 2026-12-08): players with their own Max-Neef needs. Only a
# client can ACCEPT a cube's output; inside the board a recorded contribution
# is ADMITTED, a lower bar. Credit per recorded hour in a cube is
# ADMIT_W + PAID_W x (the cube's income per hour last period, over W0; see
# PRICE). Stewardship has no client; R3 credits it as a whole. "Admit" is a
# word coined in this session (Joe, 2026-12-08), not Triangle Cubed's.
CLIENTS = {"family":   ["Subsistence", "Affection", "Idleness", "Protection"],
           "school":   ["Understanding", "Participation", "Identity", "Subsistence"],
           "workshop": ["Creation", "Protection", "Freedom", "Understanding"]}
CREDIT_MODES = {"admit": (1.0, 0.0),         # every recorded hour counts in full
                "admit+paid": (0.3, 0.7),
                "paid": (0.0, 1.0)}
# Clients pay (Joe: "clients don't pay is a strange condition"). Prices are
# cost prices, Leontief: p = (W0 / PROD) (I - A)^-1, with W0 the credit an
# hour is worth; clients pay MARKUP x p for the output they accept, cubes
# pay p for each other's inputs. A cube's income per hour, over W0, is its
# viability; credit per recorded hour is ADMIT_W + PAID_W x viability.
W0, MARKUP = 1.0, 1.0
PRICE = (W0 / PROD) @ np.linalg.inv(np.eye(K) - A)

def acceptance(final, out_y):
    """Clients accept output up to their demand, need by need. Returns the
    share of each cube's output accepted and, per need, demand met."""
    supply = np.concatenate([final, [out_y]]) @ S
    m = supply > 0
    frac = np.ones(len(NEEDS))
    frac[m] = np.minimum(1.0, DEMAND[m] / supply[m])
    acc = (S[:K] @ frac) / S[:K].sum(1)
    met = np.where(DEMAND > 0, np.minimum(supply, DEMAND) / np.maximum(DEMAND, 1e-9), 1.0)
    return acc, met

def run(steward_credit=True, arena=True, rules_visible=True, ledger_lag=0,
        outsider=None, agent_owners=True, credit_mode="admit", seed=0):
    rng = np.random.default_rng(seed)
    n = N_HUMAN + N_AGENT
    agent = np.arange(n) >= N_HUMAN
    active = np.ones(n, bool)            # False = left for the outsider
    c = 1.0
    credit_rate = np.array([1, 1, 1, 1.0 if steward_credit else 0.0])
    admit_w, paid_w = CREDIT_MODES[credit_mode]
    viab = np.ones(K)                     # last period's income per hour / W0
    est = np.ones((n, len(ACTS)))        # each member's estimated credit per hour
    ledger = []                           # per period: (n, acts) credited hours
    true_hours = np.zeros(n)
    credited = np.zeros(n)
    pending = np.zeros(n)                 # disputed hours awaiting the arena
    fair = np.ones(n)                     # running credited / worked
    hist = []
    for t in range(T):
        credit_rate = np.concatenate([admit_w + paid_w * viab, credit_rate[3:]])
        # --- members choose where to work (a strategy) ---
        if rules_visible:
            belief = np.tile(credit_rate * CAPTURE, (n, 1))
        else:
            belief = est
        logits = 3.0 * belief
        p = np.exp(logits - logits.max(1, keepdims=True))
        p /= p.sum(1, keepdims=True)
        # each member splits hours by p, with some noise; leavers work outside
        share = rng.dirichlet(np.ones(len(ACTS)) * 20, size=n) * 0.3 + p * 0.7
        hours = share * HOURS * active[:, None]
        if arena:
            arena_hours = 0.5 * pending.sum()
            # the arena is staffed from stewardship time
            st = hours[:, 3].sum()
            if st > 0:
                hours[:, 3] *= max(0.0, 1 - arena_hours / st)
        # --- recording (R1, R3) and disputes (R4) ---
        rec_prob = np.where(agent[:, None], 1.0, CAPTURE[None, :])
        recorded = hours * (rng.random(hours.shape) < rec_prob)
        credit = recorded * credit_rate
        missed = (hours - recorded).sum(1)
        restored = np.zeros(n)
        if arena:
            restored = pending * (rng.random(n) < 0.8)
            pending = missed * (~agent) * 0.5   # half of missed hours disputed
        else:
            pending[:] = 0
        got = credit.sum(1) + restored
        if not agent_owners:
            got = got * (~agent)
        worked = hours.sum(1)
        true_hours += worked * (~agent if not agent_owners else 1)
        credited += got
        ok = worked > 0
        fair[ok] = 0.8 * fair[ok] + 0.2 * (got[ok] / worked[ok])
        ledger.append(credit / np.maximum(hours, 1e-9))
        if not rules_visible and t >= ledger_lag:
            seen = ledger[t - ledger_lag]
            est = 0.7 * est + 0.3 * np.where(hours > 0, seen, est)
        # --- production, commons ---
        cube_hours = hours[:, :K].sum(0)
        y = PROD * cube_hours * c
        final = np.clip(y - A @ y, 0, None)
        out_y = 0.0
        if outsider:
            # outsider pays a wage of 1.2 credit per hour, now, no ownership;
            # members whose fairness falls below 0.6 leave to it
            leave = active & ~agent & (fair < 0.6)
            active[leave] = False
            out_hours = (~active).sum() * HOURS
            out_y = 1.0 * out_hours * c
            draw_out = {"open": 0.02, "fee": 0.02, "excluded": 0.0}[outsider] / 100 * out_y
            # the fee buys exactly the repair its draw needs
            fee_steward = draw_out / (STEWARD_EFF / 10) if outsider == "fee" else 0.0
        else:
            draw_out, fee_steward = 0.0, 0.0
        steward = hours[:, 3].sum() + fee_steward
        c += REGROW * c * (1 - c) - (DRAW @ y + draw_out) + STEWARD_EFF * steward / 10
        c = float(np.clip(c, 0, 1))
        needs = np.concatenate([final, [out_y]]) @ S
        acc, met = acceptance(final, out_y)
        # payment: clients pay for accepted output; cubes pay for inputs
        inter = A @ y                                 # each cube's output used by others
        net = (MARKUP * PRICE * acc * final + PRICE * inter
               - (PRICE @ A) * y)                     # sales less inputs bought
        viab = np.clip(net / np.maximum(cube_hours, 1e-9) / W0, 0, None)
        own = credited / max(credited.sum(), 1e-9)
        tru = true_hours / max(true_hours.sum(), 1e-9)
        hist.append(dict(c=c, needs=needs, met=met, acc=acc.copy(),
                         # the triangle per cube: feasibility (output per hour
                         # against plan), viability, desirability
                         F=y / np.maximum(PROD * cube_hours, 1e-9), V=viab.copy(), D=acc.copy(),
                         cube_hours=cube_hours / max(cube_hours.sum(), 1e-9),
                         active=active[~agent].sum(),
                         own_gap=0.5 * np.abs(own - tru).sum(),
                         steward=steward))
    return hist

# reference: everyone splits time evenly, healthy commons, no outsider
_base_y = PROD * (N_HUMAN + N_AGENT) * HOURS * 0.25
BASE = np.concatenate([np.clip(_base_y - A @ _base_y, 0, None), [0]]) @ S
DEMAND = BASE.copy()   # clients want what the even split would supply

def summary(h):
    m = BASE > 0
    worst = np.mean([(x["needs"][m] / BASE[m]).min() for x in h])
    met = np.mean([x["met"] for x in h], 0)
    clients = {c: min(met[NEEDS.index(n)] for n in ns) for c, ns in CLIENTS.items()}
    return dict(worst_need=worst, client_worst=min(clients.values()),
                **{f"client_{c}": v for c, v in clients.items()},
                cube_share=np.mean([x["cube_hours"] for x in h], 0),
                F=np.mean([x["F"] for x in h], 0), V=np.mean([x["V"] for x in h], 0),
                D=np.mean([x["D"] for x in h], 0),
                commons=np.mean([x["c"] for x in h]),
                commons_end=h[-1]["c"], members_end=h[-1]["active"],
                own_gap=h[-1]["own_gap"], steward=np.mean([x["steward"] for x in h]))

def avg(seeds=8, **kw):
    rs = [summary(run(seed=s, **kw)) for s in range(seeds)]
    return {k: np.mean([r[k] for r in rs], 0) for k in rs[0]}

def show(label, r):
    print(f"{label:44s} {r['worst_need']:5.0%} {r['commons']:5.2f} {r['commons_end']:5.2f}"
          f" {r['members_end']:5.1f} {r['own_gap']:6.2f} {r['steward']:7.0f}")

if __name__ == "__main__":
    print(f"{'(mean of 8 seeds, 80 periods)':44s} {'worst':>5s} {'comm':>5s} {'c_end':>5s}"
          f" {'ppl':>5s} {'owngap':>6s} {'stewhr':>7s}")
    print("-- 1. stewardship credit x information about the rules")
    for sc in (True, False):
        for vis, lag in ((True, 0), (False, 0), (False, 6)):
            show(f"steward_credit={sc} visible={vis} lag={lag}",
                 avg(steward_credit=sc, rules_visible=vis, ledger_lag=lag))
    print("-- 2. local arena for credit disputes (outsider open)")
    for ar in (True, False):
        show(f"arena={ar}", avg(arena=ar, outsider="open"))
    print("-- 3. outsider rule (arena off, so some members leave)")
    for o in (None, "open", "fee", "excluded"):
        show(f"outsider={o}", avg(arena=False, outsider=o))
    print("-- 5. who accepts and pays: credit modes (clients accept and pay, the board admits)")
    print(f"{'':44s} {'family':>7s} {'school':>7s} {'wkshop':>7s}  hours: kitchen/learning/makers")
    for cm in CREDIT_MODES:
        for vis in (True, False):
            r = avg(credit_mode=cm, rules_visible=vis)
            print(f"{cm + ' visible=' + str(vis):44s} {r['client_family']:7.0%} {r['client_school']:7.0%}"
                  f" {r['client_workshop']:7.0%}  " + "/".join(f"{x:.2f}" for x in r["cube_share"]))
            print(f"{'':44s} triangle F/V/D: " + "  ".join(
                f"{c}={r['F'][k]:.2f}/{r['V'][k]:.2f}/{r['D'][k]:.2f}" for k, c in enumerate(CUBES)))
    print("-- 4. agents as owners")
    for ao in (True, False):
        show(f"agent_owners={ao}", avg(agent_owners=ao))
