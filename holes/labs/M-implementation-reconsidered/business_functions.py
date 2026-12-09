"""Business needs are not human needs (claude-9 with Joe, 2026-12-09).
Exploratory: functions, profiles, activities and rates are invented.

Joe: "a fruit seller has the same human needs as any other human, but their
business is not the same as a telecom. They will need (in some ideal case)
product, furniture, protection from the sun, possibly some intelligence on
options for suppliers, maybe some form of inventory management, pricing,
analytics, marketing, possibly licensing or insurance, or some other form of
hedged bets or derivatives, an ability to take payments, banking... maybe
some design/layout". Businesses do not need all the same things, but they
overlap a lot, and even selling fruit is representative of business if
thought through. The bare minimum is simpler than the nine Max-Neef needs.

So the levels now have different bases:
  TC's members      Max-Neef needs (they are people)
  a client business business FUNCTIONS (below); need[c, f] and have[c, f]
  its people        Max-Neef needs, met through the client's functions:
                    people_met[c] = have[c] @ W[c], W[c][f, n] = how far
                    function f of client c serves its people's need n.
                    Measured as a share of what that kind of business can
                    give (have = need), only over the needs it serves at
                    all: a fruit stall is not expected to meet Creation.

Activities are rows of a tensor, per hour:
  SELF[a]   TC's members' Max-Neef needs met by doing a
  SERVE[a]  people's needs met by consuming what a makes (once; not counted)
  LIFT[a]   client functions raised by a (lasting)

Constraints: T (TC's needs reach the floor), U (every client's worst-met
function rises by DELTA), P (every client's people's worst-met need rises by
DELTA, through functions only), A (each of TC's needs is met at least ALPHA
through activities that raise some client function).
"""
import numpy as np

from tc_profile import I, NEEDS, SHORT  # noqa: F401

FUNCTIONS = ["stock", "premises", "payments", "pricing", "inventory", "supplier intel",
             "marketing", "analytics", "design & layout", "cover", "banking"]
F_NOTE = {"stock": "the product itself", "premises": "stall, furniture, shade",
          "cover": "licence, insurance, hedging"}
F = {f: i for i, f in enumerate(FUNCTIONS)}
CORE = ["stock", "premises", "payments", "pricing"]          # the fruit stall's bare minimum

CLIENTS = ["fruit stall", "kitchen", "clinic", "care home", "school",
           "co-op shop", "makerspace", "registry", "credit union"]
PRIMARY = ["Subsistence", "Subsistence", "Protection", "Affection", "Understanding",
           "Participation", "Creation", "Identity", "Freedom"]
FOOD = np.array([c in ("fruit stall", "kitchen", "care home", "co-op shop") for c in CLIENTS], float)

#                 stk  prem pay  pri  inv  sup  mkt  ana  des  cov  bank
NEED_F = np.array([[1.0, 1.0, 0.8, 0.8, 0.3, 0.4, 0.2, 0.1, 0.3, 0.4, 0.5],   # fruit stall
                   [1.0, 1.0, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.5, 0.7, 0.6],   # kitchen
                   [0.9, 1.0, 0.6, 0.3, 0.8, 0.5, 0.2, 0.6, 0.4, 1.0, 0.6],   # clinic
                   [0.8, 1.0, 0.6, 0.4, 0.6, 0.4, 0.3, 0.4, 0.7, 1.0, 0.6],   # care home
                   [0.6, 1.0, 0.3, 0.2, 0.4, 0.3, 0.4, 0.5, 0.6, 0.7, 0.5],   # school
                   [1.0, 0.9, 0.8, 0.8, 0.7, 0.7, 0.5, 0.4, 0.4, 0.5, 0.7],   # co-op shop
                   [0.7, 1.0, 0.6, 0.5, 0.6, 0.6, 0.5, 0.3, 0.6, 0.6, 0.5],   # makerspace
                   [0.3, 0.6, 0.5, 0.3, 0.3, 0.2, 0.3, 0.6, 0.3, 0.8, 0.5],   # registry
                   [0.3, 0.7, 1.0, 0.7, 0.2, 0.3, 0.4, 0.8, 0.4, 1.0, 1.0]])  # credit union
HAVE_F = np.array([[0.7, 0.5, 0.3, 0.4, 0.1, 0.2, 0.1, 0.0, 0.2, 0.1, 0.3],
                   [0.7, 0.7, 0.5, 0.4, 0.3, 0.3, 0.2, 0.1, 0.3, 0.4, 0.4],
                   [0.6, 0.7, 0.4, 0.2, 0.4, 0.3, 0.1, 0.3, 0.2, 0.6, 0.4],
                   [0.5, 0.7, 0.3, 0.2, 0.3, 0.2, 0.1, 0.1, 0.3, 0.6, 0.3],
                   [0.4, 0.7, 0.2, 0.1, 0.2, 0.1, 0.2, 0.2, 0.3, 0.4, 0.3],
                   [0.6, 0.5, 0.4, 0.4, 0.3, 0.3, 0.2, 0.1, 0.2, 0.2, 0.4],
                   [0.4, 0.6, 0.3, 0.2, 0.2, 0.2, 0.2, 0.1, 0.4, 0.2, 0.2],
                   [0.2, 0.5, 0.3, 0.2, 0.2, 0.1, 0.1, 0.3, 0.1, 0.4, 0.3],
                   [0.2, 0.6, 0.6, 0.5, 0.1, 0.2, 0.2, 0.4, 0.2, 0.6, 0.7]])


def _people_map():
    """W[c, f, n]: how far function f of client c serves its people's need n."""
    W = np.zeros((len(CLIENTS), len(FUNCTIONS), 9))
    for c, p in enumerate(PRIMARY):
        W[c, F["stock"], I[p]] += .5
        W[c, F["premises"], I[p]] += .2
        W[c, F["premises"], I["Idleness"]] += .1
        W[c, F["premises"], I["Affection"]] += .1
        W[c, F["payments"], I["Freedom"]] += .2
        W[c, F["payments"], I["Participation"]] += .1
        W[c, F["pricing"], I["Subsistence"]] += .2
        W[c, F["pricing"], I["Freedom"]] += .1
        W[c, F["inventory"], I[p]] += .15
        W[c, F["supplier intel"], I[p]] += .1
        W[c, F["supplier intel"], I["Protection"]] += .05
        W[c, F["marketing"], I["Understanding"]] += .15
        W[c, F["marketing"], I["Identity"]] += .05
        W[c, F["analytics"], I[p]] += .1
        W[c, F["design & layout"], I["Idleness"]] += .15
        W[c, F["design & layout"], I["Affection"]] += .1
        W[c, F["design & layout"], I["Identity"]] += .1
        W[c, F["design & layout"], I["Creation"]] += .05
        W[c, F["cover"], I["Protection"]] += .25
        W[c, F["banking"], I["Protection"]] += .1
        W[c, F["banking"], I["Freedom"]] += .1
        W[c, F["banking"], I["Participation"]] += .05
    return W


W = _people_map()
PEOPLE_SCALE = 1.6           # so that a client with every function at 1 meets its primary need fully


def people_met(have):
    """have: (..., clients, functions) -> (..., clients, needs), capped at 1."""
    return np.minimum(1.0, PEOPLE_SCALE * np.einsum("...cf,cfn->...cn", have, W))


POTENTIAL = None   # set below: people's needs met when every function meets the client's need
SERVED = None      # the needs this kind of business serves at all (potential >= 0.1)


def people_share(have):
    """People's needs met as a share of what this kind of business can give them;
    needs the business does not serve are set to 1 (another business's job)."""
    return np.where(SERVED, people_met(have) / np.maximum(POTENTIAL, 1e-9), 1.0)


def overlap_with_core(need=NEED_F, ref=0):
    """Share of the reference client's function needs that client c also has."""
    return np.minimum(need, need[ref]).sum(1) / need[ref].sum()


POTENTIAL = people_met(NEED_F)
SERVED = POTENTIAL >= 0.1

ACTIVITIES = ["farming", "weekend music", "rest", "closed SaaS resale", "open build with clients",
              "teaching client staff", "design work", "governance tooling", "shared interop links",
              "convivial co-working", "food hub with clients", "embedded season in a client",
              "market day with clients"]
A_SHORT = ["farm", "music", "rest", "closed SaaS", "open build", "teaching", "design",
           "governance", "interop", "co-working", "food hub", "embedded", "market day"]


def _n(**kw):
    out = np.zeros(9)
    for k, v in kw.items():
        out[I[k]] = v
    return out


def _f(**kw):
    out = np.zeros(len(FUNCTIONS))
    for k, v in kw.items():
        out[F["design & layout" if k == "design" else k.replace("_", " ")]] = v
    return out


#   TC members' needs met by doing it;  consumed by people;  client functions raised (lasting)
SPEC = {
    "farming": (_n(Subsistence=.4, Protection=.2, Understanding=.15, Participation=.1, Idleness=.2,
                   Creation=.2, Affection=.2, Freedom=.2, Identity=.1), _n(Subsistence=.5), _f(stock=.3)),
    "weekend music": (_n(Idleness=.4, Affection=.4, Creation=.4, Identity=.4, Participation=.3,
                         Understanding=.1), _n(Idleness=.3, Affection=.1), _f()),
    "rest": (_n(Idleness=.6, Affection=.4), _n(), _f()),
    "closed SaaS resale": (_n(Understanding=.1), _n(),
                           _f(payments=.15, inventory=.1, analytics=.1, pricing=-.1)),
    "open build with clients": (_n(Understanding=.3, Creation=.4, Participation=.1, Identity=.15), _n(),
                                _f(payments=.25, inventory=.25, pricing=.15, analytics=.2, marketing=.1)),
    "teaching client staff": (_n(Understanding=.4, Affection=.1, Participation=.1), _n(),
                              _f(pricing=.2, analytics=.2, marketing=.15, inventory=.1)),
    "design work": (_n(Creation=.4, Identity=.2, Understanding=.1), _n(),
                    _f(design=.4, marketing=.2, premises=.1)),
    "governance tooling": (_n(Participation=.4, Identity=.3), _n(),
                           _f(cover=.3, stock=.1, banking=.1, supplier_intel=.1)),
    "shared interop links": (_n(Creation=.2, Understanding=.2), _n(),
                             _f(supplier_intel=.3, banking=.2, payments=.15, stock=.05)),
    "convivial co-working": (_n(Affection=.4, Idleness=.3, Identity=.2, Participation=.1),
                             _n(Affection=.1, Idleness=.1), _f(premises=.2, design=.1, marketing=.05)),
    # Whole activities: like farming, each is a livelihood in itself (its own product, place,
    # people and customers), so it meets all nine of TC's needs; unlike farming, it raises
    # several client functions at once.
    "food hub with clients": (_n(Subsistence=.3, Protection=.15, Affection=.2, Understanding=.2,
                                 Participation=.3, Idleness=.1, Creation=.15, Identity=.2, Freedom=.15),
                              _n(Subsistence=.3),
                              _f(stock=.25, supplier_intel=.25, inventory=.15, pricing=.1, premises=.1, cover=.05)),
    "embedded season in a client": (_n(Subsistence=.25, Protection=.15, Affection=.25, Understanding=.3,
                                       Participation=.25, Idleness=.1, Creation=.2, Identity=.15, Freedom=.1),
                                    _n(),
                                    _f(inventory=.15, pricing=.15, analytics=.15, marketing=.1, design=.1,
                                       payments=.1, premises=.05)),
    "market day with clients": (_n(Subsistence=.2, Protection=.1, Affection=.3, Understanding=.15,
                                   Participation=.3, Idleness=.3, Creation=.25, Identity=.25, Freedom=.15),
                                _n(Affection=.1, Idleness=.2),
                                _f(premises=.2, marketing=.2, payments=.1, design=.1, supplier_intel=.05)),
}
SELF = np.array([SPEC[a][0] for a in ACTIVITIES])
SERVE = np.array([SPEC[a][1] for a in ACTIVITIES])
LIFT = np.array([SPEC[a][2] for a in ACTIVITIES])
ALIGNED = np.clip(LIFT, 0, None).sum(1) > 0
# farming raises stock only where the stock is food
RELEVANCE = np.ones((len(ACTIVITIES), len(CLIENTS), len(FUNCTIONS)))
RELEVANCE[ACTIVITIES.index("farming"), :, F["stock"]] = FOOD
RELEVANCE[ACTIVITIES.index("food hub with clients"), :, F["stock"]] = FOOD
WHOLE = (SELF > 0).all(1)          # meets all nine of TC's needs by itself

TAU, PRICE, H = 0.6, 0.05, 8.0
FLOOR, DELTA, ALPHA = 0.8, 0.05, 0.5

PRESETS = {
    "farm and fun": {"farming": .5, "weekend music": .3, "rest": .2},
    "SaaS shop": {"closed SaaS resale": .7, "rest": .2, "weekend music": .1},
    "software only": {"open build with clients": .4, "teaching client staff": .2,
                      "shared interop links": .2, "rest": .2},
    "software + institutions": {"open build with clients": .25, "teaching client staff": .1,
                                "governance tooling": .2, "shared interop links": .15,
                                "design work": .1, "convivial co-working": .1, "rest": .1},
    "whole activities": {"food hub with clients": .25, "embedded season in a client": .25,
                         "market day with clients": .2, "governance tooling": .15, "rest": .15},
    "add the farm": {"open build with clients": .2, "teaching client staff": .1,
                     "governance tooling": .15, "shared interop links": .1, "design work": .1,
                     "convivial co-working": .1, "farming": .15, "rest": .1},
}


def preset(name):
    x = np.zeros(len(ACTIVITIES))
    for a, v in PRESETS[name].items():
        x[ACTIVITIES.index(a)] = v
    return x


_gap = np.clip(NEED_F - HAVE_F, 0, None)
G = _gap.sum(1) / _gap.sum()


def evaluate(x, hours=H):
    x = np.atleast_2d(np.asarray(x, float))
    h = hours * x                                                    # (P, A)
    dose = h[:, :, None] * G[None, None, :] * len(CLIENTS)          # (P, A, clients)
    lift = np.einsum("pac,acf,af->pcf", dose, RELEVANCE, LIFT)       # (P, clients, functions)
    up = TAU * np.where(lift > 0, lift * (1 - HAVE_F)[None], lift * HAVE_F[None])
    have_after = np.clip(HAVE_F[None] + up, 0, 1)
    client_before = np.minimum(HAVE_F, NEED_F) / NEED_F
    client_after = np.minimum(have_after, NEED_F[None]) / NEED_F[None]
    people_before = people_share(HAVE_F)
    people_after = people_share(have_after)
    pos = np.einsum("pac,acf,af->pa", dose, RELEVANCE, np.clip(LIFT, 0, None))
    rev_by_a = PRICE * (pos + h * SERVE.sum(1)[None])
    tc_by_a = h[:, :, None] * SELF[None]
    for n in ("Subsistence", "Protection", "Freedom"):
        tc_by_a[:, :, I[n]] += rev_by_a
    tc = tc_by_a.sum(1)
    aligned_share = (tc_by_a * ALIGNED[None, :, None]).sum(1) / np.maximum(tc, 1e-9)
    return dict(client_before=client_before, client_after=client_after, have_after=have_after,
                people_before=people_before, people_after=people_after,
                consumed=h @ SERVE, tc=tc, tc_by_a=tc_by_a, aligned_share=aligned_share)


def constraints(ev, floor=FLOOR, delta=DELTA, alpha=ALPHA):
    T = (ev["tc"] >= floor).all(1)
    U = (ev["client_after"].min(2) - ev["client_before"].min(1)[None] >= delta).all(1)
    P = (ev["people_after"].min(2) - ev["people_before"].min(1)[None] >= delta).all(1)
    A = (ev["aligned_share"] >= alpha).all(1)
    return T, U, P, A


def tensor_per_hour():
    """Per hour: TC's needs | consumed | client functions raised (mean over clients) | people (mean)."""
    lifted = (RELEVANCE * LIFT[:, None, :]).mean(1)
    people = np.zeros((len(ACTIVITIES), 9))
    for a in range(len(ACTIVITIES)):
        l = RELEVANCE[a] * LIFT[a]
        up = TAU * np.where(l > 0, l * (1 - HAVE_F), l * HAVE_F)
        people[a] = (people_share(np.clip(HAVE_F + up, 0, 1)) - people_share(HAVE_F)).mean(0)
    return SELF, SERVE, lifted, people


def sample(n=20000, seed=0):
    return np.random.default_rng(seed).dirichlet(np.full(len(ACTIVITIES), 0.7), size=n)


if __name__ == "__main__":
    print("overlap with the fruit stall's function needs:",
          " ".join(f"{c}:{v:.2f}" for c, v in zip(CLIENTS, overlap_with_core())))
    cb = np.minimum(HAVE_F, NEED_F) / NEED_F
    print("worst function before:", " ".join(f"{c}:{FUNCTIONS[j]}" for c, j in zip(CLIENTS, cb.argmin(1))))
    pb = people_share(HAVE_F)
    print("needs each business serves:", " ".join(f"{c}:{''.join(s[0] for s, v in zip(SHORT, SERVED[i]) if v)}"
                                                  for i, c in enumerate(CLIENTS)))
    print("people's worst need before:", " ".join(f"{c}:{SHORT[j]} {pb[i, j]:.2f}"
                                                for i, (c, j) in enumerate(zip(CLIENTS, pb.argmin(1)))))
    for name in PRESETS:
        ev = evaluate(preset(name))
        T, U, P, A = (bool(c[0]) for c in constraints(ev))
        cr = ev["client_after"][0].min(1) - ev["client_before"].min(1)
        pr = ev["people_after"][0].min(1) - ev["people_before"].min(1)
        print(f"{name:24s} T{'+' if T else '-'} U{'+' if U else '-'} P{'+' if P else '-'} A{'+' if A else '-'}"
              f"  TC min {SHORT[ev['tc'][0].argmin()]} {ev['tc'][0].min():.2f}"
              f"  client worst rise min {cr.min():+.2f} ({CLIENTS[cr.argmin()]})"
              f"  people min {pr.min():+.2f} ({CLIENTS[pr.argmin()]})"
              f"  aligned min {SHORT[ev['aligned_share'][0].argmin()]} {ev['aligned_share'][0].min():.2f}")
    xs = sample()
    T, U, P, A = constraints(evaluate(xs))
    ok = T & U & P & A
    print(f"\nrandom: viable {ok.mean():.1%} (T {T.mean():.0%} U {U.mean():.0%} P {P.mean():.0%} A {A.mean():.0%})")
    for i, a in enumerate(A_SHORT):
        y = xs.copy(); y[:, i] = 0; y /= y.sum(1, keepdims=True)
        T2, U2, P2, A2 = constraints(evaluate(y))
        print(f"  without {a:11s} {(T2 & U2 & P2 & A2).mean():.2%}")
