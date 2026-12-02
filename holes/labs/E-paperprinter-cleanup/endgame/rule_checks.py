#!/usr/bin/env python3
"""Run every rule check (rules/check_<RULE>.py) over a census; write one flag per violation.

  rule_checks.py 'SHARDS_GLOB' OUT.jsonl [RULES_DIR]

A check module defines
    RULE = "T2"                       # a rule id in grammar.tsv
    def check(row, const, constants): # -> list of {"reason": str, "anchor": str}
row is the census record (module, declaration, proof, ...); const is that declaration's
elaborated constant (type_expression, value_expression) or None; constants(module) returns the
module's constants by dotted name.  Decide on typed data; use the page text only to locate the
violation (anchor: a verbatim substring of row["proof"], or "" for the statement / whole record).
A check that cannot decide a record returns [{"reason": "unmeasured: ...", "anchor": ""}];
those are written with "unmeasured": true and are not violations.

Run like typed_flags.py: from a git-archive snapshot of the census head, with
~/notes/claude-16/coord/typed-flags-env.sh sourced.  rule_gate.py reads OUT.jsonl (GRAMMAR.md).
"""
import glob, hashlib, importlib.util, json, os, signal, sys, time
from concurrent.futures import ProcessPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = ["src", ".", "test/mfuton", HERE]
import typed_flags  # noqa: E402  (constants(module) with the corpus provider)


def load_checks(rules_dir):
    checks = []
    for path in sorted(glob.glob(os.path.join(rules_dir, "check_*.py"))):
        spec = importlib.util.spec_from_file_location(os.path.basename(path)[:-3], path)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        checks.append(mod)
    return checks


#: claude-16, 2026-11-28: a per-record, per-check alarm.  check_D1 re-walks every record with no
#: deadline, and one walk in q309h-k-02-s00 ran for over three hours and held up the whole run.  A
#: check over max(ALARM_MIN, ALARM_MULT x the census render time) is unmeasured, never clean.  A
#: check that sets its own SIGALRM (check_D4) replaces this one for its own walk.
ALARM_MIN = float(os.environ.get("RULE_CHECK_ALARM_MIN", "120"))
ALARM_MULT = float(os.environ.get("RULE_CHECK_ALARM_MULT", "5"))


def _alarm_seconds(row):
    """claude-16, 2026-12-02: a record whose census render hit its own deadline (proof_error "timeout",
    proof_seconds = the deadline) gets ALARM_MIN, not ALARM_MULT x the deadline.  Audit 713caa592 sat
    50 min in each re-walking check (D1, D2, L1, R1, ...) on t00A04 ..._aux_zero_cover (600 s render
    timeout -> 3000 s alarm).  The verdict is unchanged: such a re-walk is unmeasured either way."""
    if row.get("proof_error") == "timeout":
        return ALARM_MIN
    return max(ALARM_MIN, ALARM_MULT * (row.get("proof_seconds") or 0))


class CheckTimeout(BaseException):
    """claude-23 (GEN-STALL): not an Exception.  The walk turns any Exception from a render call into
    a fallback (52 `except Exception` sites in paper_proof_walk/, paper_walk.py, latex_pp/paper/), so
    a TimeoutError raised there is swallowed and the walk carries on with no alarm left armed."""


#: claude-16, 2026-11-30 (Joe / claude-29: "check only pages whose text changed"): a flag cache.  A
#: check's verdict on a record is reused when the record (every field but its timings), the check's own
#: file, the rules dir's shared helpers and, for a check with a re-walk CAP, the over-cap bit are all the
#: same.  Since 2026-12-02 the snapshot's walk/printer code and display data are in the key too
#: (_walk_code_hash): before that, a tip render was scored with verdicts cached under base code.  The
#: accept recheck still runs with RULE_CHECK_CACHE=off (the measurement of record).  Unmeasured verdicts are never cached (alarms and caps depend on load).
CACHE = os.environ.get("RULE_CHECK_CACHE", os.path.expanduser("~/storage/apm-endgame/flag-cache"))
#: claude-16, 2026-11-30: a run with the wrong environment (MFUTON_HOME not the snapshot: claude-10 sourced
#: typed-flags-env.sh before cd) can return wrong *measured* verdicts on some checks, which the cache would
#: then serve to every later run.  So the cache is used only when the snapshot's display data is there.


def _env_ok():
    home = os.environ.get("MFUTON_HOME", "")
    return bool(home) and os.path.exists(os.path.join(home, "data", "lean", "lean-to-tex", "apm-proofs", "display.json"))


_TIMINGS = ("proof_seconds", "proof_cpu_seconds", "seconds")


def _file_hash(paths):
    h = hashlib.sha256()
    for p in sorted(paths):
        with open(p, "rb") as f:
            h.update(f.read())
    return h.hexdigest()


def _walk_code_hash():
    """claude-16, 2026-12-02: the snapshot's printer and walk code and its display data are part of every
    check's key.  Without them a tip render was scored with verdicts cached from base code (claude-24's
    CLOSERCHAIN yield: B1 changed on 4 text-identical pages, R1 served stale on aunk03; 937 of its verdicts
    came from the cache).  Checks that re-walk (D1, D4, R1) or read printer state (B1 binder readings)
    answer from this code, so a different snapshot never shares a cached verdict."""
    home = os.environ.get("MFUTON_HOME", "")
    paths = [p for p in glob.glob(os.path.join(home, "src", "mfuton", "lean", "**", "*.py"), recursive=True)
             if os.path.isfile(p)]
    paths += [p for p in glob.glob(os.path.join(home, "data", "lean", "lean-to-tex", "**", "*.json"), recursive=True)
              if os.path.isfile(p)]
    return _file_hash(paths)


def _check_keys(checks, rules_dir):
    shared = [p for p in glob.glob(os.path.join(rules_dir, "*.py")) if not os.path.basename(p).startswith("check_")]
    base = _file_hash(shared) + _walk_code_hash()
    return {c.RULE: hashlib.sha256((base + _file_hash([c.__file__])).encode()).hexdigest() for c in checks}


def _record_key(row):
    return hashlib.sha256(json.dumps({k: v for k, v in row.items() if k not in _TIMINGS},
                                     sort_keys=True, ensure_ascii=False).encode()).hexdigest()


def _cache_path(rule, ckey, rkey, row, c):
    cap = getattr(c, "CAP", None)
    if cap is not None:
        took = row.get("proof_cpu_seconds")
        took = float(took if took is not None else (row.get("proof_seconds") or 0))
        rkey += "-over" if took > cap else "-under"
    k = hashlib.sha256((ckey + rkey).encode()).hexdigest()
    return os.path.join(CACHE, rule, k[:2], k + ".json")


def _over_alarm(*_a):
    raise CheckTimeout("check over its per-record alarm")


def run_shard(args):
    """One shard in its own process: constants are loaded once per module (typed_flags caches them)."""
    path, part, rules_dir = args
    checks = load_checks(rules_dir)
    ckeys = _check_keys(checks, rules_dir) if CACHE != "off" and _env_ok() else {}
    if CACHE != "off" and not ckeys:
        print("rule_checks: flag cache NOT used: MFUTON_HOME has no apm-proofs display data "
              "(cd into the snapshot before sourcing typed-flags-env.sh)", file=sys.stderr)
    counts = {c.RULE: [0, 0, 0.0] for c in checks}  # violations, unmeasured, seconds
    hits_cached = 0
    with open(part, "w", encoding="utf-8", buffering=1) as out:  # line-buffered: progress is visible
        for line in open(path, encoding="utf-8"):
            row = json.loads(line)
            try:
                const = typed_flags.constants(row["module"]).get(row["declaration"])
            except Exception as ex:
                print(f"ERROR constants {row['module']}: {str(ex)[:120]}", file=sys.stderr)
                const = None
            rkey = _record_key(row) if ckeys else ""
            for c in checks:
                t0 = time.time()
                cpath = _cache_path(c.RULE, ckeys[c.RULE], rkey, row, c) if ckeys else None
                if cpath and os.path.exists(cpath):
                    with open(cpath, encoding="utf-8") as f:
                        hits = json.load(f)
                    hits_cached += 1
                    _emit(out, c, row, hits, counts)
                    continue
                signal.signal(signal.SIGALRM, _over_alarm)
                # re-fires every 5 s until cleared: one swallowed alarm does not disarm the deadline
                signal.setitimer(signal.ITIMER_REAL, _alarm_seconds(row), 5)
                try:
                    hits = c.check(row, const, typed_flags.constants) or []
                except CheckTimeout:
                    hits = [{"reason": "unmeasured: check over its per-record alarm", "anchor": ""}]
                except Exception as ex:  # report, never guess
                    hits = [{"reason": f"unmeasured: check raised {type(ex).__name__}: {str(ex)[:100]}", "anchor": ""}]
                finally:
                    # the alarm re-fires every 5 s: one can land here, after the check has returned and
                    # before the timer is cleared, and escape the try (codex-12's W9-B21DEF census died so,
                    # 2026-11-30).  The check finished; keep its answer and clear the timer again.
                    while True:
                        try:
                            signal.setitimer(signal.ITIMER_REAL, 0)
                            break
                        except CheckTimeout:
                            continue
                counts[c.RULE][2] += time.time() - t0
                if cpath and not any(h["reason"].startswith("unmeasured") for h in hits):
                    os.makedirs(os.path.dirname(cpath), exist_ok=True)
                    tmp = f"{cpath}.{os.getpid()}"
                    with open(tmp, "w", encoding="utf-8") as f:
                        json.dump([{"reason": h["reason"], "anchor": h.get("anchor", "")} for h in hits], f,
                                  ensure_ascii=False)
                    os.replace(tmp, cpath)
                _emit(out, c, row, hits, counts)
    print(f"{os.path.basename(path)}: {hits_cached} verdicts from the flag cache", file=sys.stderr)
    return counts


def _emit(out, c, row, hits, counts):
    for h in hits:
        um = h["reason"].startswith("unmeasured")
        counts[c.RULE][1 if um else 0] += 1
        out.write(json.dumps({"rule": c.RULE, "module": row["module"],
                              "declaration": row["declaration"], "reason": h["reason"],
                              "anchor": h.get("anchor", ""), "unmeasured": um},
                             ensure_ascii=False, sort_keys=True) + "\n")


def main(pattern, out_path, rules_dir):
    """Shards run in parallel, one process each (a census has 6): loading every module's
    constants is the cost, about 45 minutes serially."""
    # The checks load constants through paper_walk_test.CORPUS / LIBRARY, which sit beside the snapshot
    # (<snapshot>/../codex4-r4/...; /tmp/codex4-r4 is a link for /tmp snapshots).  Without them every
    # check comes back "unmeasured: no elaborated constant", and a page with only unmeasured rows counted
    # as clean: codex-12's W9-B21DEF census (snapshot under ~/notes) reported 3,607 -> 5,554 clean pages
    # from 85,041 unmeasured rows (2026-11-30).  Refuse instead.
    side = os.path.join(os.path.dirname(os.getcwd()), "codex4-r4", "data", "tmp")
    missing = [d for d in ("apm-proofs-typed", "apm-library-statements-robformat")
               if not os.path.isdir(os.path.join(side, d))]
    if missing:
        sys.exit(f"rule_checks: {side}/{{{','.join(missing)}}} not found: the checks would all be unmeasured. "
                 f"Run from a snapshot under /tmp (or link {os.path.dirname(os.getcwd())}/codex4-r4 to "
                 f"/home/joe/worktrees/mfuton-share/codex4-r4).")
    paths = sorted(glob.glob(pattern))
    # a pattern matching no census file used to check nothing and exit 0 (codex-22's W14-R11-F5 rechecks,
    # 2026-12-02: two "comparisons" of zero records).  Refuse instead.
    if not paths:
        sys.exit(f"rule_checks: {pattern!r} matches no census file (cwd {os.getcwd()}): nothing would be checked.")
    jobs =[(p, f"{out_path}.part{i}", rules_dir) for i, p in enumerate(paths)]
    total = {}
    # under heavy.py, no more workers than the tokens the job holds (a 4-token job ran 8 shards, 2026-11-30)
    cap = int(os.environ.get("HEAVY_TOKENS") or 0) or len(jobs) or 1
    # and no more than free memory allows: tokens count cores, not memory (58401d679's audit checks peaked at
    # 50 GB with 18 workers and were OOM-killed beside a run sample's renders on a 62 GB box, 2026-12-01)
    try:
        avail = next(int(l.split()[1]) for l in open("/proc/meminfo") if l.startswith("MemAvailable:")) / 2**20
        cap = min(cap, max(1, int(avail // float(os.environ.get("RULE_CHECK_GB_PER_WORKER") or 3.5))))
    except (OSError, StopIteration, ValueError):
        pass
    with ProcessPoolExecutor(max_workers=max(1, min(len(jobs) or 1, cap))) as pool:
        for counts in pool.map(run_shard, jobs):
            for rule, (v, u, s) in counts.items():
                t = total.setdefault(rule, [0, 0, 0.0])
                t[0] += v; t[1] += u; t[2] += s
    with open(out_path, "w", encoding="utf-8") as out:
        for _p, part, _r in jobs:
            with open(part, encoding="utf-8") as f:
                out.write(f.read())
            os.remove(part)
    for rule, (v, u, s) in total.items():
        print(f"{rule}\tviolations {v}\tunmeasured {u}\tcheck time {s:.0f}s", file=sys.stderr)
    # Which checks ran (ledger.py): a rule with no rows is clean only if its check ran here.
    with open(out_path + ".rules", "w", encoding="utf-8") as f:
        for rule, (v, u, s) in sorted(total.items()):
            f.write(f"{rule}\t{v}\t{u}\t{s:.0f}\n")


if __name__ == "__main__":
    if len(sys.argv) not in (3, 4):
        sys.exit(__doc__)
    main(sys.argv[1], sys.argv[2], sys.argv[3] if len(sys.argv) == 4 else os.path.join(HERE, "rules"))
