"""Sub-rules (subrules.tsv, approved by Joe 2026-11-28): assign each check flag and each gap marker
to exactly one sub-rule.

  subrules.tsv  id  parent  status  counted_as  statement  measure  pattern  note

- status: active, unchecked, retired (its occurrences are counted under `counted_as`), moved
  (the id was renumbered in the draft and never issued; kept so it is not reused).
- measure "flag:<CHECK>": a flag from rules/check_<CHECK>.py whose reason matches `pattern`
  (a regex, searched).  measure "gap": a `\\grammargap{<id>}{<why>}` marker whose id is this
  sub-rule, or whose id is the parent rule and whose why is `pattern` exactly (markers printed
  before the printer emitted sub-rule ids).
- measure "gapclass": the second axis of R2.1 (Joe 2026-11-29, SPLIT-R21).  An R2.1.x marker's why
  ends in " (<family>)", the class of the step's proof term; it is assigned to the one gapclass
  row whose `pattern` (a regex) fullmatches the family.  Every R2.1 marker has one site sub-rule
  (R2.1.1-.5, where the gap sits) and one class sub-rule (R2.1.a-, what proves it); a packet fixes
  one class at every site.  Markers printed before the suffix are not on this axis.
- Ids are never renumbered.  A flag or marker that matches no row, or more than one, is
  reported as unassigned, never guessed: the patterns follow the checks' reason texts until the
  checks emit the id themselves.

  python3 subrules.py HEAD_DIR      # prints the sub-rule ledger and writes HEAD_DIR/subrule-ledger.tsv
"""
import collections, csv, glob, json, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
_CLASS = re.compile(r" \(([a-z_]+(?::[A-Za-z_]+)?)\)$")
_MARKER = re.compile(r"\\grammargap\{([A-Z][0-9](?:\.[0-9]+)*)\}\{([^{}]*)\}")


def load(path=os.path.join(HERE, "subrules.tsv")):
    with open(path, encoding="utf-8") as f:
        return [r for r in csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE)]


class Subrules:
    def __init__(self, rows=None):
        self.rows = rows if rows is not None else load()
        self.by_id = {r["id"]: r for r in self.rows}
        self.flag_rows = collections.defaultdict(list)
        self.gap_by_why = {}
        self.class_rows = []
        for r in self.rows:
            if r["measure"].startswith("flag:"):
                self.flag_rows[r["measure"][5:]].append((r["id"], re.compile(r["pattern"])))
            elif r["measure"] == "gap":
                self.gap_by_why[(r["parent"], r["pattern"])] = r["id"]
            elif r["measure"] == "gapclass":
                self.class_rows.append((r["id"], re.compile(r["pattern"])))

    def counted(self, sid):
        """The id an occurrence of `sid` is counted under (a retired id's successor)."""
        return self.by_id[sid].get("counted_as") or sid

    def parent(self, sid):
        return self.by_id[sid]["parent"]

    def flag(self, check, reason):
        """The sub-rule id of a check flag, or None when no row (or several rows) match."""
        hits = [sid for sid, pat in self.flag_rows.get(check, ()) if pat.search(reason)]
        return hits[0] if len(hits) == 1 else None

    def gap(self, marker_id, why):
        """The sub-rule id of a gap marker, or None when the marker names no known sub-rule."""
        if marker_id in self.by_id:
            return marker_id
        return self.gap_by_why.get((marker_id, why))

    def gap_class(self, why):
        """(class sub-rule id or None, family) of an R2.1 marker's why; (None, "") without a suffix."""
        m = _CLASS.search(why)
        if not m:
            return None, ""
        hits = [sid for sid, pat in self.class_rows if pat.fullmatch(m.group(1))]
        return (hits[0] if len(hits) == 1 else None), m.group(1)

    def is_id(self, marker_id):
        return marker_id in self.by_id


def markers(text):
    return _MARKER.findall(text or "")


def main(head_dir):
    head_dir = os.path.abspath(os.path.expanduser(head_dir))
    head = os.path.basename(head_dir).removeprefix("head-")
    S = Subrules()
    v, vrec, g, grec = (collections.Counter(), collections.defaultdict(set),
                        collections.Counter(), collections.defaultdict(set))
    unassigned = collections.Counter()
    with open(os.path.join(head_dir, "rule-flags.jsonl"), encoding="utf-8") as f:
        for line in f:
            r = json.loads(line)
            if r["rule"] == "GAP" or r.get("unmeasured") in (True, "True") or r["reason"].startswith("unmeasured"):
                continue
            sid = S.flag(r["rule"], r["reason"])
            if sid is None:
                unassigned[(r["rule"], r["reason"][:60])] += 1
                continue
            sid = S.counted(sid)
            v[sid] += 1
            vrec[sid].add((r["module"], r["declaration"]))
    for path in sorted(glob.glob(os.path.join(head_dir, "*h-k-[0-9][0-9].jsonl"))):
        with open(path, encoding="utf-8") as f:
            for line in f:
                r = json.loads(line)
                for field in ("body", "proof"):
                    for mid, why in markers(r.get(field)):
                        sid = S.gap(mid, why)
                        if sid is None:
                            unassigned[("gap " + mid, why[:60])] += 1
                            continue
                        sid = S.counted(sid)
                        g[sid] += 1
                        grec[sid].add((r["module"], r["declaration"]))
                        if sid.startswith("R2.1."):
                            cid, family = S.gap_class(why)
                            if cid is not None:
                                g[cid] += 1
                                grec[cid].add((r["module"], r["declaration"]))
                            elif family:
                                unassigned[("class " + sid, family)] += 1
    out = os.path.join(head_dir, "subrule-ledger.tsv")
    cols = ["id", "parent", "status", "V", "V_records", "G", "G_records", "statement", "head"]
    with open(out, "w", encoding="utf-8", newline="") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow(cols)
        for r in S.rows:
            sid = r["id"]
            w.writerow([sid, r["parent"], r["status"] + (" -> " + r["counted_as"] if r["counted_as"] else ""),
                        v[sid], len(vrec[sid]), g[sid], len(grec[sid]), r["statement"], head])
    with open(out, encoding="utf-8") as f:
        sys.stdout.write(f.read())
    if unassigned:
        print(f"\nUNASSIGNED ({sum(unassigned.values())}):")
        for (src, why), n in unassigned.most_common():
            print(f"  {n}\t{src}\t{why}")
    else:
        print("\nevery flag and gap marker is assigned to exactly one sub-rule")
    return v, vrec, g, grec, unassigned


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
