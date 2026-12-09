"""Which activities should Triangle Cubed be made of? (claude-9 with Joe,
2026-12-09). Exploratory: activities, client profiles and every rate are
invented. The structure is the point.

Joe: the question is "what system do we need to build to translate [our
needs] into something that helps others satisfy their needs, and again in
terms of helping them satisfy their clients' needs". "We need to be
satisfying our needs through something that *also* differentially helps
others satisfy their needs." Farming and weekend music would meet our needs
and feed and entertain others, but would not raise anyone's ability to meet
their own people's needs.

So the design variable is not TC's need profile but a portfolio of
activities, x[a] = share of TC's hours spent on activity a. Each activity is
a slice of a tensor, per unit of hours:

  SELF[a, n]   TC's members' need n met by doing a          (level 1)
  SERVE[a, n]  others' need n met by consuming what a makes  (levels 2-3, once)
  LIFT[a, k]   a client's ability (can) in k raised by a     (level 2, lasting)

and a client's can reaches its people through R (as in tc_profile.py):
people's need m is met by sum_k can[c, k] R[k, m]. So LIFT is the only
route by which TC changes what a client can do for its own people.

Money: clients and buyers pay PRICE per unit of SERVE and LIFT delivered;
money meets TC's Subsistence, Protection and Freedom.

Constraints (a portfolio is viable when all hold)
  T  TC's nine needs all reach FLOOR.
  U  every client's worst-met need, from its own can, rises by DELTA.
  P  every client's people's worst-met need, through the client's can,
     rises by DELTA. Consumption (SERVE) is reported but does not count:
     it is the surplus food, not a change in what the client can do.
  A  for every one of TC's needs, at least ALPHA of what meets it comes
     from activities that also lift clients. This is Joe's "through
     something that also helps". It is the appropriation-provision link
     (Ostrom 2B) taken need by need: what TC takes in a need is tied to
     what it provides, with no exchange rate between needs.
"""
import numpy as np

from tc_profile import CAN, CLIENTS, I, NEED, NEEDS, R, SHORT  # noqa: F401

ACTIVITIES = ["farming", "weekend music", "rest", "closed SaaS resale",
              "open build with clients", "teaching client staff",
              "governance tooling", "shared interop links", "convivial co-working"]
A_SHORT = ["farm", "music", "rest", "closed SaaS", "open build", "teaching",
           "governance", "interop", "co-working"]


def _v(**kw):
    out = np.zeros(9)
    for k, val in kw.items():
        out[I[k]] = val
    return out


#            what doing it meets for TC                                   consumed by others                  raises clients' can
SPEC = {
    "farming": (_v(Subsistence=.4, Protection=.2, Understanding=.15, Participation=.1, Idleness=.2,
                    Creation=.2, Affection=.2, Freedom=.2, Identity=.1), _v(Subsistence=.5), _v()),
    "weekend music": (_v(Idleness=.4, Affection=.4, Creation=.4, Identity=.4, Participation=.3, Understanding=.1), _v(Idleness=.3, Affection=.1), _v()),
    "rest": (_v(Idleness=.6, Affection=.4), _v(), _v()),
    "closed SaaS resale": (_v(Understanding=.1), _v(Protection=.3, Subsistence=.1),
                           _v(Understanding=.05, Freedom=-.15, Participation=-.05)),
    "open build with clients": (_v(Understanding=.3, Creation=.4, Participation=.1, Identity=.15),
                                _v(Protection=.1),
                                _v(Understanding=.2, Creation=.2, Freedom=.3, Protection=.1, Identity=.1)),
    "teaching client staff": (_v(Understanding=.4, Affection=.1, Participation=.1),
                              _v(),
                              _v(Understanding=.4, Participation=.15, Creation=.1, Subsistence=.1)),
    "governance tooling": (_v(Participation=.4, Identity=.3),
                           _v(),
                           _v(Participation=.4, Identity=.25, Freedom=.15, Protection=.1)),
    "shared interop links": (_v(Creation=.2, Understanding=.2),
                             _v(),
                             _v(Protection=.15, Freedom=.15, Participation=.1, Subsistence=.15)),
    "convivial co-working": (_v(Affection=.4, Idleness=.3, Identity=.2, Participation=.1),
                             _v(Affection=.1, Idleness=.1),
                             _v(Affection=.25, Idleness=.25, Identity=.1)),
}
SELF = np.array([SPEC[a][0] for a in ACTIVITIES])
SERVE = np.array([SPEC[a][1] for a in ACTIVITIES])
LIFT = np.array([SPEC[a][2] for a in ACTIVITIES])
ALIGNED = (np.clip(LIFT, 0, None).sum(1) > 0)

TAU, PRICE, H = 0.6, 0.05, 8.0
FLOOR, DELTA, ALPHA = 0.8, 0.05, 0.5

PRESETS = {
    "farm and fun":      {"farming": .5, "weekend music": .3, "rest": .2},
    "SaaS shop":         {"closed SaaS resale": .7, "rest": .2, "weekend music": .1},
    "open build only":   {"open build with clients": .8, "rest": .2},
    "build + teach + rest": {"open build with clients": .4, "teaching client staff": .2,
                             "governance tooling": .2, "rest": .2},
    "all aligned":       {"open build with clients": .3, "teaching client staff": .15,
                          "governance tooling": .15, "shared interop links": .1,
                          "convivial co-working": .2, "rest": .1},
}


def preset(name):
    x = np.zeros(len(ACTIVITIES))
    for a, v in PRESETS[name].items():
        x[ACTIVITIES.index(a)] = v
    return x


def _client_share():
    gap = np.clip(NEED - np.minimum(CAN @ R, NEED), 0, None)
    return gap.sum(1) / gap.sum()                      # hours to each client by shortfall


G = _client_share()


def evaluate(x, hours=H):
    """x: (..., n_activities) hour shares. Returns the three levels before/after."""
    x = np.atleast_2d(np.asarray(x, float))
    h = hours * x                                      # (P, A) hours per activity
    dose = h[:, None, :] * G[None, :, None] * 9        # (P, clients, A): mean dose per client = h
    lift = dose @ LIFT                                 # (P, clients, needs)
    up = TAU * np.where(lift > 0, lift * (1 - CAN)[None], lift * CAN[None])
    can_after = np.clip(CAN[None] + up, 0, 1)
    client_before = np.minimum(CAN @ R, NEED) / NEED
    client_after = np.minimum(can_after @ R, NEED[None]) / NEED[None]
    people_before = np.minimum(CAN @ R, 1.0)
    people_after = np.minimum(can_after @ R, 1.0)
    consumed = h @ SERVE                               # (P, needs), to buyers, once
    # money and its sources
    rev_by_a = PRICE * (h * SERVE.sum(1)[None] + (dose @ np.diag(np.clip(LIFT, 0, None).sum(1))).sum(1))
    money = rev_by_a.sum(1)
    tc_by_a = h[:, :, None] * SELF[None]               # (P, A, needs)
    for n in ("Subsistence", "Protection", "Freedom"):
        tc_by_a[:, :, I[n]] += rev_by_a
    tc = tc_by_a.sum(1)
    aligned_share = (tc_by_a * ALIGNED[None, :, None]).sum(1) / np.maximum(tc, 1e-9)
    return dict(client_before=client_before, client_after=client_after,
                people_before=people_before, people_after=people_after,
                can_after=can_after, consumed=consumed, money=money,
                tc=tc, tc_by_a=tc_by_a, aligned_share=aligned_share)


def constraints(ev, floor=FLOOR, delta=DELTA, alpha=ALPHA):
    T = (ev["tc"] >= floor).all(1)
    U = (ev["client_after"].min(2) - ev["client_before"].min(1)[None] >= delta).all(1)
    P = (ev["people_after"].min(2) - ev["people_before"].min(1)[None] >= delta).all(1)
    A = (ev["aligned_share"] >= alpha).all(1)
    return T, U, P, A


def tensor_per_hour():
    """Per hour of each activity: TC's needs met | consumed by others |
    clients' can raised | clients' people's needs met (mean over clients)."""
    people = np.zeros((len(ACTIVITIES), 9))
    for a in range(len(ACTIVITIES)):
        up = TAU * np.where(LIFT[a] > 0, LIFT[a] * (1 - CAN), LIFT[a] * CAN)
        people[a] = (np.minimum((CAN + up) @ R, 1) - np.minimum(CAN @ R, 1)).mean(0)
    return SELF, SERVE, LIFT, people


def sample(n=20000, seed=0):
    return np.random.default_rng(seed).dirichlet(np.full(len(ACTIVITIES), 0.7), size=n)


if __name__ == "__main__":
    for name in PRESETS:
        ev = evaluate(preset(name))
        T, U, P, A = (bool(c[0]) for c in constraints(ev))
        tc = ev["tc"][0]
        print(f"{name:22s} T{'+' if T else '-'} U{'+' if U else '-'} P{'+' if P else '-'} A{'+' if A else '-'}"
              f"  TC min {SHORT[tc.argmin()]} {tc.min():.2f}"
              f"  client worst rise {(ev['client_after'][0].min(1) - ev['client_before'].min(1)).min():+.2f}"
              f"  people worst rise {(ev['people_after'][0].min(1) - ev['people_before'].min(1)).min():+.2f}"
              f"  aligned min {SHORT[ev['aligned_share'][0].argmin()]} {ev['aligned_share'][0].min():.2f}")
    xs = sample()
    T, U, P, A = constraints(evaluate(xs))
    ok = T & U & P & A
    print(f"\nrandom portfolios: viable {ok.mean():.1%} (T {T.mean():.0%} U {U.mean():.0%} "
          f"P {P.mean():.0%} A {A.mean():.0%}; T&U&P without A {(T & U & P).mean():.1%})")
    if ok.any():
        print("viable: median hour share per activity:",
              " ".join(f"{s}:{v:.2f}" for s, v in zip(A_SHORT, np.median(xs[ok], 0))))
