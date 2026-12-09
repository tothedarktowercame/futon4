"""Sales and platform: the two roles, with cash and a competitor (claude-9
with Joe, 2026-12-09). Exploratory: every rate is invented. It shows what
the design depends on; it does not forecast Triangle Cubed.

Joe: two primary roles. Sales (like the island's settlers) brings cash in
from outside, and is not bad. In-house platform development (like the
keepers) maintains the quality of the build and the advantage over any
other organisation trying a similar business model.

Extends contribution_commons.py (pooled view throughout):
  sales      SIGMA x H hours a round; new clients arrive at a rate that
             grows with sales hours and with the chance a client picks
             Triangle Cubed over the competitor.
  platform   KAPPA x H hours: rebasing and upstreaming, as before; the
             platform's quality Q is the shared base weighted by how common
             each kind of need is.
  competitor its quality rises steadily from 0.1 to 0.7 over the run.
             A client picks Triangle Cubed with chance sig(6 (Q - Qc));
             existing clients leave for the competitor at 1% a round x
             sig(6 (Qc - Q)).
  cash       viable ventures pay REVENUE; every hour is paid WAGE. Cash
             below zero: 5% of hours leave a round. Cash above a buffer:
             hire 2% a round, up to 200 hours.

Run: python3 -I sales_and_platform.py
"""
import numpy as np

F, T = 8, 300
REVENUE, WAGE, DRIFT = 6.0, 1.0, 0.03
LEAD_RATE, START_CASH = 0.3, 1000.0   # leads per sales hour at win chance 1; runway
COMP_END, START_H = 0.7, 100.0        # competitor quality at the end; starting team hours
POP = 1 / np.arange(1, F + 1); POP /= POP.sum()

def sig(z):
    return 1 / (1 + np.exp(-z))

def run(sigma=0.2, kappa=0.2, seed=0):
    rng = np.random.default_rng(seed)
    q = np.zeros(F); standing = 0.0
    H, cash = START_H, START_CASH
    ventures, queue, hist = [], [], []
    for t in range(T):
        Q = POP @ q
        Qc = 0.1 + (COMP_END - 0.1) * t / T
        win = sig(6 * (Q - Qc))
        sales = sigma * H
        for _ in range(rng.poisson(LEAD_RATE * sales * win)):
            queue.append((rng.choice(F, p=POP), t))
        queue = [(k, a) for k, a in queue if t - a <= 10]
        ventures = [v for v in ventures if rng.random() > 0.01 * sig(6 * (Qc - Q))]
        hours = H - sales
        viable = 0
        for v in sorted(ventures, key=lambda v: v["d"]):
            need = 1 + 10 * v["d"]
            ok = hours >= need and REVENUE >= WAGE * need
            if hours >= need:
                hours -= need
            v["bad"] = 0 if ok else v["bad"] + 1
            viable += ok
        ventures = [v for v in ventures if v["bad"] < 3]
        keep = min(hours, kappa * H); hours -= keep
        reb = keep / 2
        for v in sorted(ventures, key=lambda v: -v["d"]):
            if reb <= 0:
                break
            use = min(reb, v["d"] / 0.05); v["d"] -= 0.05 * use; reb -= use
        up = keep / 2 + reb
        demand = np.bincount([v["kind"] for v in ventures] + [k for k, _ in queue], minlength=F).astype(float)
        target = int(np.argmax((demand + POP) * (1 - q)))
        q[target] = min(1.0, q[target] + 0.004 * up * sig(standing))
        standing = float(np.clip(standing + 0.002 * up - 0.02 * sum(v["d"] > 0.3 for v in ventures), -3, 3))
        counts = np.bincount([k for k, _ in queue], minlength=F)
        queue.sort(key=lambda x: -counts[x[0]])
        while queue:
            cost = 30 * (1 - 0.8 * q[queue[0][0]])
            if hours < cost:
                break
            hours -= cost
            ventures.append(dict(kind=queue.pop(0)[0], d=0.0, bad=0))
        for v in ventures:
            v["d"] = min(1.0, v["d"] + DRIFT * (1 - q[v["kind"]]))
        cash += REVENUE * viable - WAGE * H
        if cash < 0:
            H *= 0.95
        elif cash > 200:
            H = min(2 * START_H, H * 1.02)
        hist.append(dict(viable=viable, H=H, cash=cash, Q=Q, Qc=Qc, win=win))
    return hist

def summary(h):
    w = [h[a:a + 100] for a in (0, 100, 200)]
    return [np.mean([x["viable"] for x in s]) for s in w] + [h[-1]["H"], h[-1]["Q"], h[-1]["win"]]

if __name__ == "__main__":
    print("viable ventures per 100 rounds (0-99, 100-199, 200-299) | hours at end | platform quality at end (competitor 0.70) | win chance at end; mean of 6 seeds")
    for sigma in (0.1, 0.2, 0.3):
        for kappa in (0.0, 0.1, 0.2, 0.3):
            r = np.mean([summary(run(sigma, kappa, s)) for s in range(6)], 0)
            print(f"sales {sigma:.1f} platform {kappa:.1f}   {r[0]:5.1f} {r[1]:5.1f} {r[2]:5.1f} | {r[3]:5.0f} | {r[4]:.2f} | {r[5]:.2f}")
