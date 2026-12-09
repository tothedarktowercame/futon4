"""Ventures need teams: desirability, feasibility, viability are judged by
reality; the board can only forecast and admit (claude-9 with Joe,
2026-12-09). An assumption to put to Murch, not a description of Triangle
Cubed.

Joe: products must be desirable (design), feasible (engineering) and viable
(business model); "the board might be able to 'rule' but the reality would
be the final arbitrator"; headway needs the right personnel; one person can
wear three hats, but more realistically skills sit in duos or trios who must
combine them to meet a specific business need.

  members   24, each with a true skill in D, F, V (0..1): mostly specialists,
            a few generalists. Some leave each round (TURNOVER) and are
            replaced by newcomers the board knows nothing about.
  needs     two business needs arrive each round, each with a required level
            in D, F, V and a client need it would serve.
  board     estimates each member's skills; for each need it picks the team
            (of TEAM_SIZE, from members not already on a venture) with the
            best forecast, and admits the venture if the forecast success is
            at least ADMIT_AT. That is the board's rule.
  reality   each corner succeeds with chance sigmoid(8 (cover - required)),
            where cover is the team's best skill on that corner (whoever
            carries it). The venture succeeds only if all three do. A team
            is busy for DURATION rounds.
  learning  after each venture the board sees which corners failed and moves
            its estimate of the member who carried each corner toward that
            result. With learn=False it keeps its first guesses.

The board's capability (Joe's sense: lasting, held by the board as an
assembly) shows up as forecast error falling across the sequence of
ventures and staying down despite turnover.

Run: python3 -I ventures.py   (numpy only)
"""
import itertools
import numpy as np

CORNERS = ["D", "F", "V"]
N, ROUNDS, PER_ROUND, DURATION = 24, 200, 2, 4
TURNOVER, ADMIT_AT, LR = 0.01, 0.3, 0.3

def sig(z):
    return 1 / (1 + np.exp(-z))

def new_member(rng):
    if rng.random() < 0.2:                     # generalist
        return np.clip(rng.normal(0.55, 0.08, 3), 0, 1)
    s = np.clip(rng.normal(0.2, 0.08, 3), 0, 1)
    s[rng.integers(3)] = np.clip(rng.normal(0.8, 0.08), 0, 1)
    return s

def corner_p(skills, team, req):
    cover = skills[list(team)].max(0)
    return sig(8 * (cover - req))

def run(team_size=3, learn=True, oracle=False, admit_at=ADMIT_AT, seed=0):
    rng = np.random.default_rng(seed)
    true = np.array([new_member(rng) for _ in range(N)])
    est = np.full((N, 3), 0.5)
    busy = np.zeros(N, int)                    # rounds left on a venture
    log = []
    for t in range(ROUNDS):
        for i in range(N):                     # turnover
            if rng.random() < TURNOVER and busy[i] == 0:
                true[i], est[i] = new_member(rng), 0.5
        for _ in range(PER_ROUND):
            req = rng.uniform(0.3, 0.75, 3)
            free = np.flatnonzero(busy == 0)
            if len(free) < team_size:
                log.append(dict(t=t, admitted=False, no_team=True))
                continue
            view = true if oracle else est
            best, team = -1, None
            for tm in itertools.combinations(free, team_size):
                f = corner_p(view, tm, req).prod()
                if f > best:
                    best, team = f, tm
            truth_p = corner_p(true, team, req)
            if best < admit_at:
                log.append(dict(t=t, admitted=False, no_team=False,
                                forecast=best, true_p=truth_p.prod()))
                continue
            ok = rng.random(3) < truth_p       # reality, corner by corner
            busy[list(team)] = DURATION
            log.append(dict(t=t, admitted=True, forecast=best, true_p=truth_p.prod(),
                            success=bool(ok.all()), failed=[CORNERS[k] for k in range(3) if not ok[k]]))
            if learn and not oracle:
                fc = corner_p(est, team, req)
                for k in range(3):
                    carrier = team[int(np.argmax(est[list(team), k]))]
                    est[carrier, k] = np.clip(est[carrier, k] + LR * (ok[k] - fc[k]) * 0.5, 0, 1)
        busy = np.maximum(busy - 1, 0)
    return log, np.abs(est - true).mean()

def windows(log, w=50):
    """Per window: successes; how well the board's forecast ranks the true
    chance over every need it looked at (Spearman; the capability to read
    the triangle before acting); ventures admitted."""
    out = []
    for a in range(0, ROUNDS, w):
        seen = [x for x in log if a <= x["t"] < a + w and "forecast" in x]
        adm = [x for x in seen if x["admitted"]]
        f = np.array([x["forecast"] for x in seen]); q = np.array([x["true_p"] for x in seen])
        if len(seen) > 2 and f.std() > 0 and q.std() > 0:
            rank = np.corrcoef(f.argsort().argsort(), q.argsort().argsort())[0, 1]
        else:
            rank = float("nan")
        out.append((sum(x["success"] for x in adm), rank, len(adm)))
    return out

if __name__ == "__main__":
    print("successes / forecast-vs-truth rank correlation / ventures admitted, per 50 rounds; mean of 4 seeds")
    print(f"{'board':26s} {'rounds 0-49':>16s} {'50-99':>16s} {'100-149':>16s} {'150-199':>16s}  total  skill-err")
    for ts in (1, 2, 3):
        for label, kw in (("no learning, bar .3", dict(learn=False)),
                          ("learns, bar .3", dict(learn=True)),
                          ("learns, bar .1", dict(learn=True, admit_at=0.1)),
                          ("knows true skills", dict(oracle=True))):
            ws, errs, tot = [], [], 0
            for s in range(4):
                log, err = run(team_size=ts, seed=s, **kw)
                ws.append(windows(log)); errs.append(err)
                tot += sum(x.get("success", False) for x in log)
            ws = np.array(ws, dtype=float)
            cells = [f"{np.nanmean(ws[:, i, 0]):5.1f} {np.nanmean(ws[:, i, 1]):5.2f} {np.nanmean(ws[:, i, 2]):4.0f}"
                     for i in range(ws.shape[1])]
            print(f"size {ts} {label:19s} " + " ".join(f"{c:>16s}" for c in cells)
                  + f"  {tot / 4:5.1f}  " + ("  -  " if kw.get("oracle") else f"{np.mean(errs):.2f}"))
