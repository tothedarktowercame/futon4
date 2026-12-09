"""Long-term viability in a contribution commons (claude-9 with Joe,
2026-12-09). An assumption to put to Murch, not a description of Triangle
Cubed.

Joe: Triangle Cubed is a "contribution commons"; the simulation should ask
how to run more projects that are viable for more of the time as time goes
by; and Triangle Cubed might not only HAVE a Cybersyn but BE one for a
larger pool of clients.

Business model: clone open-source software and customise it for clients.

  shared base   for each of F kinds of need, a quality q_f in [0, 1]: how much
                of that customisation exists upstream. Unlike the island's
                land, contributions make it grow: upstreaming adds to q_f.
  requests      clients raise needs (Zipf-popular kinds); a request waits up
                to 10 rounds to be built, then is lost.
  ventures      a built customisation with a client paying REVENUE a round.
                It needs maintenance hours 1 + 10 d each round, where d is
                its divergence from upstream. d grows by DRIFT (1 - q_f) a
                round, so upstreamed kinds drift less. A round in which the
                venture costs more than it brings in, or gets no
                maintenance, is an unviable round; three in a row and the
                client leaves.
  hours         H a round. Maintenance first (settler work); then the keeper
                share KAPPA of H on rebasing (cuts d) and upstreaming
                (raises q_f, accepted at a rate that depends on Triangle
                Cubed's standing upstream: contributions raise it, each
                private fork's support load lowers it); the rest builds new
                ventures at cost 30 (1 - 0.8 q_f).
  view          "local": requests are built first come, first served, and
                keepers upstream the kind of whichever venture is most
                divergent. "pooled" (Triangle Cubed as a Cybersyn for the
                pool): build and upstream by how many clients share the
                kind of need.

Run: python3 -I contribution_commons.py   (numpy only)
"""
import numpy as np

F, T, H = 8, 300, 100.0
REVENUE, WAGE, DRIFT = 6.0, 1.0, 0.03
NEW_PER_ROUND = 3
POP = 1 / np.arange(1, F + 1); POP /= POP.sum()

def sig(z):
    return 1 / (1 + np.exp(-z))

def run(kappa=0.15, view="local", seed=0):
    rng = np.random.default_rng(seed)
    q = np.zeros(F)
    standing = 0.0                       # Triangle Cubed's standing upstream
    ventures = []                        # dicts: kind, d, bad
    queue = []                           # (kind, round arrived)
    hist = []
    for t in range(T):
        for _ in range(rng.poisson(NEW_PER_ROUND)):
            queue.append((rng.choice(F, p=POP), t))
        queue = [(k, a) for k, a in queue if t - a <= 10]
        # 1. maintenance (most divergent served last)
        hours = H
        viable = 0
        for v in sorted(ventures, key=lambda v: v["d"]):
            need = 1 + 10 * v["d"]
            if hours >= need:
                hours -= need
                ok = REVENUE >= WAGE * need
            else:
                ok = False
            v["bad"] = 0 if ok else v["bad"] + 1
            viable += ok
        ventures = [v for v in ventures if v["bad"] < 3]
        # 2. keeper work: half rebasing, half upstreaming
        keep = min(hours, KAPPA_OF(kappa))
        hours -= keep
        reb, up = keep / 2, keep / 2
        for v in sorted(ventures, key=lambda v: -v["d"]):
            if reb <= 0:
                break
            use = min(reb, v["d"] / 0.05)
            v["d"] -= 0.05 * use
            reb -= use
        if ventures or queue:
            if view == "pooled":
                demand = np.bincount([v["kind"] for v in ventures] + [k for k, _ in queue],
                                     minlength=F).astype(float)
                target = int(np.argmax(demand * (1 - q)))
            else:
                target = max(ventures, key=lambda v: v["d"])["kind"] if ventures else queue[0][0]
            accept = sig(standing)
            q[target] = min(1.0, q[target] + 0.004 * (up + reb) * accept)
            standing += 0.02 * (up + reb) / 10
        standing -= 0.02 * sum(1 for v in ventures if v["d"] > 0.3)   # support load
        standing = float(np.clip(standing, -3, 3))
        # 3. build new ventures
        if view == "pooled":
            counts = np.bincount([k for k, _ in queue], minlength=F)
            queue.sort(key=lambda x: -counts[x[0]])
        while queue:
            k, _ = queue[0]
            cost = 30 * (1 - 0.8 * q[k])
            if hours < cost:
                break
            hours -= cost
            queue.pop(0)
            ventures.append(dict(kind=k, d=0.0, bad=0))
        # 4. drift
        for v in ventures:
            v["d"] = min(1.0, v["d"] + DRIFT * (1 - q[v["kind"]]))
        hist.append(dict(live=len(ventures), viable=viable, commons=q.sum(),
                         standing=standing, d=np.mean([v["d"] for v in ventures]) if ventures else 0))
    return hist

def KAPPA_OF(kappa):
    return kappa * H

def summary(h, w=100):
    rows = []
    for a in range(0, T, w):
        seg = h[a:a + w]
        live = np.mean([x["live"] for x in seg]); via = np.mean([x["viable"] for x in seg])
        rows.append((via, via / max(live, 1e-9), seg[-1]["commons"]))
    return rows

if __name__ == "__main__":
    print("per 100 rounds: viable ventures (mean) / share of live ventures viable / commons at window end; mean of 6 seeds")
    print(f"{'':24s} {'rounds 0-99':>18s} {'100-199':>18s} {'200-299':>18s}")
    for view in ("local", "pooled"):
        for kappa in (0.0, 0.1, 0.2, 0.3):
            rs = np.mean([summary(run(kappa, view, s)) for s in range(6)], 0)
            print(f"{view:6s} keeper share {kappa:.1f}  " + " ".join(
                f"{a:6.1f} {b:4.0%} {c:4.1f}" for a, b, c in rs))
