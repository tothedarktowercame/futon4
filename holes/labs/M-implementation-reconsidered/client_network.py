"""Benefits to clients and their clients: a network model (claude-9 with
Joe, 2026-12-09). Exploratory; the rates are invented, the structure is the
point.

Question: for which settings of what Triangle Cubed controls does its work
convey lasting benefit, along all nine of Max-Neef's needs, to its clients
and to their clients, without making any need worse, while Triangle Cubed
itself stays viable?

Network
  TC          one node; H hours a week; a share KAPPA on the shared platform
              (quality Q), the rest spread over the engaged clients.
  clients     nine organisations, one per row of Joe's Max-Neef grid
              (kitchen, clinic, care home, school, co-op, park, makerspace,
              registry, credit union). TC engages the first B of them. Work
              builds a client's lasting capability k (a stock).
  interop     open delivery links the clients: each one's effective
              capability is its own k plus IOTA x OPENNESS x the mean k of
              the others. Clients TC does not engage benefit too, but pay
              nothing.
  their       each client serves people; the people's needs met are the
  people      client's effective capability times its satisfier profile
              (its own need, plus a synergic second one).
  the client  open delivery adds to a client's own Understanding,
  itself      Participation, Freedom, Creation and Identity; closed delivery holds
              Freedom, Participation, Understanding and Identity back in
              proportion to (1 - openness) x k: an inhibiting satisfier.

Constraints (the viable region is where all hold over 104 weeks)
  C  cash: TC's cash never falls below zero (engaged clients pay
     PRICE x their effective capability; every hour costs 1).
  L  no need made worse: no engaged client ends with any need below zero.
  G  gain in time: every engaged client reaches k >= 0.2 by week 26
     (C11 clause 1; otherwise TC took money for a promise).
  N  coverage: every one of the nine needs, summed over all clients'
     people, reaches the floor.

Run: python3 -I client_network.py   (prints one map as text)
"""
import numpy as np

NEEDS = ["Subsistence", "Protection", "Affection", "Understanding",
         "Participation", "Idleness", "Creation", "Identity", "Freedom"]
N = {n: i for i, n in enumerate(NEEDS)}
CLIENTS = ["kitchen", "clinic", "care home", "school", "co-op",
           "park", "makerspace", "registry", "credit union"]
# PROFILE[c, n]: how far client c's capability reaches need n among the
# people it serves. Diagonal = the client's own row of the Max-Neef grid;
# off-diagonal = synergic effects (a kitchen also serves Affection and
# Identity). Invented, row by row, from Joe's grid.
PROFILE = np.array([
    # Sub  Pro  Aff  Und  Par  Idl  Cre  Ide  Fre
    [1.0, 0.2, 0.4, 0.1, 0.2, 0.2, 0.2, 0.3, 0.0],   # kitchen
    [0.3, 1.0, 0.3, 0.2, 0.0, 0.0, 0.0, 0.1, 0.2],   # clinic
    [0.3, 0.4, 1.0, 0.0, 0.1, 0.2, 0.0, 0.2, 0.0],   # care home
    [0.0, 0.1, 0.2, 1.0, 0.4, 0.1, 0.3, 0.3, 0.3],   # school
    [0.2, 0.2, 0.2, 0.3, 1.0, 0.0, 0.1, 0.4, 0.3],   # co-op
    [0.0, 0.1, 0.4, 0.1, 0.2, 1.0, 0.2, 0.2, 0.2],   # park
    [0.0, 0.0, 0.1, 0.4, 0.2, 0.2, 1.0, 0.3, 0.2],   # makerspace
    [0.0, 0.3, 0.0, 0.2, 0.2, 0.0, 0.0, 1.0, 0.3],   # registry
    [0.4, 0.4, 0.0, 0.1, 0.2, 0.0, 0.0, 0.1, 1.0],   # credit union
])
ORG_OPEN = np.zeros(9)
for _n, _v in (("Understanding", .5), ("Participation", .4), ("Freedom", .4), ("Creation", .3), ("Identity", .3)):
    ORG_OPEN[N[_n]] = _v
LOCK = np.zeros(9)
for _n, _v in (("Freedom", .6), ("Participation", .3), ("Understanding", .3), ("Identity", .3)):
    LOCK[N[_n]] = _v

T, IOTA = 104, 0.6

def run(breadth=4, openness=0.5, kappa=0.2, price=1.5, hours=40.0, start_cash=400.0):
    engaged = np.arange(9) < breadth
    k = np.zeros(9); Q = 0.0; cash = start_cash; min_cash = cash
    k_at_26 = None
    for t in range(T):
        Q += 0.004 * kappa * hours * (1 - Q)
        h = (1 - kappa) * hours / breadth
        k = np.where(engaged, k + 0.012 * h * (0.2 + Q) * (1 - k), k)
        k_eff = np.minimum(1.0, k + IOTA * openness * (k.sum() - k) / 8)
        cash += price * 10 * (k_eff * engaged).sum() - hours
        min_cash = min(min_cash, cash)
        if t == 25:
            k_at_26 = k.copy()
    org = k[:, None] * (openness * ORG_OPEN - (1 - openness) * LOCK)[None, :]
    people = k_eff @ PROFILE
    spill = k_eff - k
    board_direct = k[:, None] * PROFILE      # via Triangle Cubed's own work for that client
    board_spill = spill[:, None] * PROFILE   # via the other clients, through open delivery
    return dict(k=k, k_eff=k_eff, board_direct=board_direct, board_spill=board_spill, Q=Q, cash=cash, min_cash=min_cash, org=org,
                people=people, engaged=engaged, k_at_26=k_at_26)

def check(r, floor=0.8):
    fails = []
    if r["min_cash"] < 0:
        fails.append("C")
    if (r["org"][r["engaged"]] < -1e-9).any():
        fails.append("L")
    if (r["k_at_26"][r["engaged"]] < 0.2).any():
        fails.append("G")
    if (r["people"] < floor).any():
        fails.append("N")
    return fails

BREADTHS = list(range(1, 10))
OPENNESS = [round(x, 1) for x in np.linspace(0, 1, 11)]

def region(floor=0.8, **kw):
    return [[check(run(b, o, **kw), floor) for b in BREADTHS] for o in OPENNESS]

if __name__ == "__main__":
    reg = region()
    print("openness \\ breadth  " + " ".join(f"{b:>4d}" for b in BREADTHS))
    for o, row in zip(OPENNESS, reg):
        print(f"{o:17.1f}  " + " ".join(f"{''.join(f) or 'ok':>4s}" for f in row))
