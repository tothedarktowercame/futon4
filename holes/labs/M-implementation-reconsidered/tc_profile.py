"""What Max-Neef profile should Triangle Cubed have? (claude-9 with Joe,
2026-12-09). Exploratory: the clients' profiles below are invented from
Joe's grid, and every rate is a guess. The structure is the point.

Joe: each client has a Max-Neef "need" profile and a Max-Neef "can"
profile. "The question is what kind of MN profile TC should have to get all
of its needs met & demonstrably upgrade both the satisfaction of needs for
the clients and their ability to help their own clients satisfy their
needs."

Three levels
  TC            a can profile c_T over the nine needs (what it is able to do
                for others), with total capacity B = sum(c_T), and its own
                members' needs.
  clients       nine organisations, one per row of the grid. Each has a need
                profile NEED[c] (how much of each need it has) and a can
                profile CAN[c] (what it can do). Its own needs are met by its
                own capability (CAN @ R) plus TC's direct service.
  their clients the people each client serves; their needs are met by the
                client's capability, through the same R.

R[k, m]: how far being able to do k meets need m (identity plus a few
synergic pairs, e.g. Understanding also serves Participation).

What TC does for client c, with its share of hours h_c (shared by need):
  upgrade   the client's can rises where TC can and the client cannot:
            dCAN[c, k] = TAU x c_T[k] x h_c x (1 - CAN[c, k])  (a lasting gain)
  serve     TC meets the client's remaining need directly:
            direct[c, k] = SIGMA x c_T[k] x h_c x gap[c, k]     (exercise)

TC's own needs
  money     clients pay PRICE per unit of value delivered (upgrade + serve);
            money meets Subsistence, Protection and Freedom.
  the work  exercising a capability meets the members' own need of that
            kind a little (doing teaching meets Understanding).
  rest      a share of hours kept back meets Affection and Idleness.
  co-op     being a member-owner gives some Participation and Identity.

Constraints (a profile is viable when all hold)
  T  TC's own nine needs all reach the floor.
  U  every client's worst-met need rises by at least DELTA (demonstrable).
  P  every client's people: worst-met need rises by at least DELTA.
"""
import numpy as np

NEEDS = ["Subsistence", "Protection", "Affection", "Understanding",
         "Participation", "Idleness", "Creation", "Identity", "Freedom"]
SHORT = ["Subs", "Prot", "Affe", "Unde", "Part", "Idle", "Crea", "Iden", "Free"]
I = {n: i for i, n in enumerate(NEEDS)}
CLIENTS = ["kitchen", "clinic", "care home", "school", "co-op",
           "park", "makerspace", "registry", "credit union"]

R = np.eye(9)
for a, b in (("Understanding", "Participation"), ("Creation", "Identity"),
             ("Protection", "Subsistence"), ("Affection", "Idleness"),
             ("Participation", "Identity"), ("Freedom", "Participation"),
             ("Subsistence", "Protection")):
    R[I[a], I[b]] = 0.2

#                Sub  Pro  Aff  Und  Par  Idl  Cre  Ide  Fre
CAN = np.array([[0.8, 0.3, 0.4, 0.1, 0.2, 0.2, 0.3, 0.3, 0.1],   # kitchen
                [0.3, 0.8, 0.4, 0.4, 0.1, 0.1, 0.1, 0.2, 0.2],   # clinic
                [0.3, 0.4, 0.8, 0.1, 0.2, 0.3, 0.1, 0.3, 0.1],   # care home
                [0.1, 0.2, 0.3, 0.8, 0.4, 0.2, 0.4, 0.3, 0.2],   # school
                [0.3, 0.2, 0.3, 0.3, 0.8, 0.1, 0.2, 0.4, 0.4],   # co-op
                [0.1, 0.2, 0.4, 0.2, 0.3, 0.8, 0.3, 0.3, 0.3],   # park
                [0.1, 0.1, 0.2, 0.4, 0.3, 0.3, 0.8, 0.4, 0.3],   # makerspace
                [0.1, 0.4, 0.1, 0.3, 0.2, 0.1, 0.1, 0.8, 0.3],   # registry
                [0.4, 0.4, 0.1, 0.2, 0.2, 0.1, 0.1, 0.2, 0.8]])  # credit union
NEED = np.array([[1.0, 0.8, 0.9, 1.0, 1.0, 0.6, 0.6, 0.8, 1.0],
                 [0.8, 1.0, 0.9, 1.0, 0.8, 0.6, 0.5, 0.7, 0.9],
                 [0.9, 1.0, 1.0, 0.8, 0.8, 0.8, 0.6, 0.8, 0.7],
                 [0.8, 0.8, 0.9, 1.0, 1.0, 0.7, 0.9, 0.8, 0.9],
                 [0.9, 0.7, 0.8, 1.0, 1.0, 0.6, 0.7, 0.9, 1.0],
                 [0.7, 0.8, 0.9, 0.8, 0.9, 1.0, 0.8, 0.8, 0.8],
                 [0.7, 0.7, 0.7, 1.0, 0.9, 0.7, 1.0, 0.9, 1.0],
                 [0.7, 1.0, 0.6, 0.9, 0.8, 0.5, 0.6, 1.0, 0.9],
                 [1.0, 1.0, 0.6, 0.9, 0.8, 0.5, 0.5, 0.7, 1.0]])
PEOPLE_NEED = np.ones(9)

TAU, SIGMA, PRICE, WORK_MEETS = 0.6, 0.5, 0.05, 1.0
CO_OP = 0.5          # what being a member-owner of a co-op gives Participation and Identity

def met(can, direct=0.0):
    return can @ R + direct

def evaluate(c_T, rest=0.2):
    """c_T: (..., 9) TC can profiles. Returns before/after boards and TC's needs."""
    c_T = np.atleast_2d(c_T)
    gap = np.clip(NEED - np.minimum(met(CAN), NEED), 0, None)              # (9 clients, 9)
    h = 9 * (1 - rest) * gap.sum(1) / gap.sum()                             # hours by client need (mean ~ 1 - rest)
    up = TAU * c_T[:, None, :] * h[None, :, None] * (1 - CAN)[None]         # (P, 9, 9)
    can_after = np.minimum(1.0, CAN[None] + up)
    gap_after = np.clip(NEED[None] - np.minimum(met(can_after), NEED[None]), 0, None)
    direct = SIGMA * c_T[:, None, :] * h[None, :, None] * gap_after
    client_before = np.minimum(met(CAN), NEED) / NEED
    client_after = np.minimum(met(can_after) + direct, NEED[None]) / NEED[None]
    people_before = np.minimum(met(CAN), 1.0)
    people_after = np.minimum(met(can_after), 1.0)
    value = up.sum((1, 2)) + direct.sum((1, 2))
    tc = np.zeros(c_T.shape)
    money = PRICE * value
    for n in ("Subsistence", "Protection", "Freedom"):
        tc[:, I[n]] += money
    tc += WORK_MEETS * (1 - rest) * c_T                                     # doing what you can
    for n in ("Participation", "Identity"):                                 # being a member-owner
        tc[:, I[n]] += CO_OP
    for n in ("Understanding", "Creation"):                                 # working at all
        tc[:, I[n]] += 0.3 * (1 - rest)
    for n in ("Affection", "Idleness"):
        tc[:, I[n]] += 4.0 * rest
    return dict(client_before=client_before, client_after=client_after,
                people_before=people_before, people_after=people_after,
                can_after=can_after, tc=tc, value=value)

def constraints(ev, floor=0.8, delta=0.05):
    T = (ev["tc"] >= floor).all(1)
    U = (ev["client_after"].min(2) - ev["client_before"].min(1)[None] >= delta).all(1)
    P = (ev["people_after"].min(2) - ev["people_before"].min(1)[None] >= delta).all(1)
    return T, U, P

def sample(n=40000, seed=0):
    """TC can profiles drawn uniformly from [0, 1]^9; capacity B = row sum."""
    return np.random.default_rng(seed).uniform(0, 1, size=(n, 9))

if __name__ == "__main__":
    prof = sample()
    B = prof.sum(1)
    T, U, P = constraints(evaluate(prof))
    ok = T & U & P
    for lo in np.arange(2.0, 8.0, 1.0):
        sel = (B >= lo) & (B < lo + 1)
        print(f"B {lo:.0f}-{lo+1:.0f} (n={sel.sum():5d}): viable {ok[sel].mean():6.1%}"
              f"  (T {T[sel].mean():.0%}, U {U[sel].mean():.0%}, P {P[sel].mean():.0%})")
    if ok.any():
        print("viable: lowest can per need (5th pct):",
              " ".join(f"{s}:{v:.2f}" for s, v in zip(SHORT, np.percentile(prof[ok], 5, 0))))
        print("viable: median can per need:          ",
              " ".join(f"{s}:{v:.2f}" for s, v in zip(SHORT, np.median(prof[ok], 0))))
        print(f"smallest viable B: {B[ok].min():.2f}")
