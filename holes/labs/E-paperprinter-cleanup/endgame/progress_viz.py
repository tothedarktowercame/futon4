#!/usr/bin/env python3
"""Progress infographic for the paper printer (Joe 2026-11-29: "something more like a distribution than
a percent ... link it from the lineup").  One self-contained HTML page from one or more accepted heads.

  python3 progress_viz.py OUT.html HEAD_DIR [HEAD_DIR ...]     # oldest head first

Panels:
  1. page state per head: clean (no flag, no gap) / gaps only (honest about what it cannot say) /
     violations (at least one sub-rule flag).  The successor of ink%.
  2. distance from clean: pages by the number of distinct sub-rules they violate (latest head).
  3. sub-rule map (latest head): one row per family, each sub-rule a segment whose width is the pages
     violating it; shade = the parent rule's ledger level; a second strip for gap markers.
  4. problems: the corpus has one Lean file per problem and one page per declaration in it (the main
     theorem plus the lemmas the proof was split into), so pages outnumber problems; this panel counts
     whole problems.
Reads HEAD_DIR/*h-k-NN.jsonl, rule-flags.jsonl, grammar-ledger.tsv; sub-rule assignment is subrules.py.
"""
import collections, csv, glob, html, json, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import subrules as SR  # noqa: E402

FAMILY = {"B": "binding", "R": "reasons", "D": "derivation", "L": "language", "V": "vocabulary",
          "T": "typesetting"}


#: a check's answer that it did not judge the page at all (as opposed to one fact on it)
# 2026-11-30: also the reasons a check gives when it could not load the module at all (codex-12's B21DEF
# census, missing corpus: 85,041 such rows, every one skipped here, so those pages counted clean)
_WHOLE_PAGE = re.compile(r"re-walk cap|re-render failed|no elaborated value|laid out no Steps|check raised"
                         r"|no elaborated constant|no typed value|MissingEntitySurfaceArtifactError")


def measure(head_dir, S):
    pages = {}
    for p in sorted(glob.glob(os.path.join(head_dir, "*h-k-[0-9][0-9].jsonl"))):
        with open(p, encoding="utf-8") as f:
            for line in f:
                r = json.loads(line)
                k = (r["module"], r["declaration"])
                pg = pages[k] = {"v": collections.Counter(), "g": collections.Counter(),
                                 "proof": bool((r.get("proof") or "").strip())}
                for fld in ("body", "proof"):
                    for mid, why in SR.markers(r.get(fld)):
                        sid = S.gap(mid, why)
                        if sid:
                            pg["g"][S.counted(sid)] += 1
    unmeasured = set()  # (page, check) pairs a check could not decide (a re-walk over its cap, ...)
    with open(os.path.join(head_dir, "rule-flags.jsonl"), encoding="utf-8") as f:
        for line in f:
            r = json.loads(line)
            if r["rule"] != "GAP" and (r.get("unmeasured") in (True, "True") or r["reason"].startswith("unmeasured")):
                if _WHOLE_PAGE.search(r["reason"]):  # not a per-fact "unmeasured: fact h: ..."
                    unmeasured.add(((r["module"], r["declaration"]), r["rule"]))
                continue
            if r["rule"] == "GAP":
                continue
            sid = S.flag(r["rule"], r["reason"])
            k = (r["module"], r["declaration"])
            if sid and k in pages:
                sid = S.counted(sid)
                # a deferred sub-rule (V1.3: library lemmas cited by name until their readings, Joe
                # 2026-11-29) is completeness still owed, like a gap, not a wrong sentence
                deferred = S.by_id.get(sid, {}).get("status") == "deferred"
                pages[k]["g" if deferred else "v"][sid] += 1
    levels = {}
    lp = os.path.join(head_dir, "grammar-ledger.tsv")
    if os.path.exists(lp):
        with open(lp, encoding="utf-8") as f:
            for row in csv.DictReader(f, delimiter="\t"):
                levels[row["rule"]] = int((row["level"] or "0").split()[0])
    state = collections.Counter()
    dist = collections.Counter()
    sub_v, sub_g = collections.Counter(), collections.Counter()
    flags_v, flags_g = collections.Counter(), collections.Counter()
    prob = collections.defaultdict(set)
    for (mod, _decl), pg in pages.items():
        s = ("no proof" if not pg["proof"] else "clean" if not pg["v"] and not pg["g"]
             else "gaps only" if not pg["v"] else "violations")
        state[s] += 1
        prob[mod].add(s)
        if pg["proof"]:
            dist[min(len(pg["v"]), 6)] += 1
        for sid, n in pg["v"].items():
            sub_v[sid] += 1
            flags_v[sid] += n
        for sid, n in pg["g"].items():
            sub_g[sid] += 1
            flags_g[sid] += n
    pstate = collections.Counter()
    for mod, ss in prob.items():
        ss = ss - {"no proof"}
        pstate["clean" if ss <= {"clean"} else "no violations" if "violations" not in ss else "violations"] += 1
    return {"head": os.path.basename(head_dir).removeprefix("head-"), "pages": len(pages), "state": state,
            "dist": dist, "sub_v": sub_v, "sub_g": sub_g, "flags_v": flags_v, "flags_g": flags_g, "levels": levels, "problems": len(prob),
            "pstate": pstate, "page_flags": {k: pg["v"] + pg["g"] for k, pg in pages.items()},
            "unmeasured": unmeasured, "note": _note(head_dir)}


def _note(head_dir):
    """HEAD_DIR/progress-note.txt: what this column is, when it is not a plain accepted head (a
    re-measurement of an older head's pages by newer checks).  Plain text, one paragraph."""
    path = os.path.join(head_dir, "progress-note.txt")
    return open(path, encoding="utf-8").read().strip() if os.path.exists(path) else ""


CSS = """
:root{color-scheme:light;--surface-1:#fff;--plane:#f9f9f9;--ink:#191919;--ink2:#666;--grid:#e7e7e7;
--good:#0aac23;--warn:#fbb315;--crit:#dc3c3d;--s1:#257de0;
--l0:#cce3fd;--l1:#9dc8f7;--l2:#6aabf1;--l3:#2370cd;--l4:#0e3d7e;--onl:#191919;--ond:#fff;--ring:rgba(11,11,11,.10)}
@media (prefers-color-scheme:dark){:root{color-scheme:dark;--surface-1:#191919;--plane:#0b0b0b;--ink:#efefef;
--ink2:#9c9c9c;--grid:#303030;--s1:#338ced;--l0:#0e3d7e;--l1:#1757ac;--l2:#2370cd;--l3:#519ced;--l4:#b6d5f8;
--onl:#efefef;--ond:#0b0b0b;--ring:rgba(255,255,255,.10)}}
body{margin:0;background:var(--plane)}
.viz-root{font-family:system-ui,-apple-system,"Segoe UI",sans-serif;color:var(--ink);max-width:1100px;margin:0 auto;
padding:20px 16px 60px}
h1{font-size:1.35rem;margin:.2em 0 .1em}h2{font-size:1.05rem;margin:0 0 .2em}
.sub{color:var(--ink2);font-size:.88rem;margin:0 0 12px}
.card{background:var(--surface-1);border:1px solid var(--ring);border-radius:8px;padding:14px 16px;margin:14px 0}
.seg{display:flex;gap:2px;height:28px;margin:4px 0}
.seg>div{border-radius:4px;display:flex;align-items:center;justify-content:center;font-size:.78rem;
white-space:nowrap;overflow:hidden;min-width:2px}
.seg>div.hide{color:transparent!important}
@media (max-width:600px){.lbl{grid-template-columns:96px minmax(0,1fr)}}
.lbl{display:grid;grid-template-columns:150px minmax(0,1fr);gap:8px;align-items:center}
.lbl>span{font-size:.8rem;color:var(--ink2);font-variant-numeric:tabular-nums}
.legend{display:flex;gap:14px;flex-wrap:wrap;font-size:.8rem;color:var(--ink2);margin:6px 0}
.legend i{display:inline-block;width:10px;height:10px;border-radius:3px;margin-right:5px;vertical-align:-1px}
.tiles{display:flex;gap:12px;flex-wrap:wrap}.tile{min-width:150px}.tile b{display:block;font-size:1.6rem;font-weight:600}
.tile span{color:var(--ink2);font-size:.8rem}
.hist{display:flex;align-items:flex-end;gap:10px;height:170px;border-bottom:1px solid var(--grid);padding-top:16px}
.hist>div{flex:1;display:flex;flex-direction:column;align-items:center;justify-content:flex-end;height:100%}
.hist .bar{width:70%;background:var(--s1);border-radius:4px 4px 0 0}
.hist .v{font-size:.75rem;color:var(--ink2);margin-bottom:3px;font-variant-numeric:tabular-nums}
.hx{display:flex;gap:10px}.hx>div{flex:1;text-align:center;font-size:.78rem;color:var(--ink2);padding-top:4px}
table{border-collapse:collapse;font-size:.8rem;font-variant-numeric:tabular-nums}td,th{padding:2px 10px 2px 0;
text-align:left;border-bottom:1px solid var(--grid)}details{margin-top:8px;font-size:.85rem}
#tip{position:fixed;pointer-events:none;background:var(--surface-1);color:var(--ink);border:1px solid var(--ring);
border-radius:6px;padding:6px 8px;font-size:.8rem;max-width:340px;box-shadow:0 2px 8px rgba(0,0,0,.15);display:none}
[data-tip]{cursor:default}[data-tip]:hover{outline:2px solid var(--ink);outline-offset:-2px}
a{color:var(--s1)}
"""

JS = """
function fit(){document.querySelectorAll('.seg>div').forEach(d=>{d.classList.remove('hide');
if(d.scrollWidth>d.clientWidth+1)d.classList.add('hide')})}fit();addEventListener('resize',fit);
const tip=document.getElementById('tip');
function show(e){const t=e.target.closest('[data-tip]');
if(!t){tip.style.display='none';return}tip.innerHTML=t.dataset.tip;tip.style.display='block';
const x=Math.min(e.clientX+14,innerWidth-360);tip.style.left=x+'px';tip.style.top=(e.clientY+14)+'px'}
document.addEventListener('mousemove',show);document.addEventListener('click',show);
"""

STATE = [("clean", "--good", "✓ clean", "no flag and no gap"),
         ("gaps only", "--warn", "◌ gaps only", "no rule broken; some steps print a marked gap"),
         ("violations", "--crit", "✗ violations", "at least one sub-rule flag")]


def esc(s):
    return html.escape(str(s), quote=True)


def segbar(parts, total, label_min=0.06, scale=None):
    """`scale`: the total the label threshold is measured against (the widest row), when this bar is
    drawn shorter than full width."""
    out = []
    for value, color, text, tip, ink in parts:
        if not value:
            continue
        shown = esc(text)
        out.append(f'<div style="flex:{value} 0 0;background:var({color});color:var({ink})" '
                   f'data-tip="{esc(tip)}">{shown}</div>')
    return '<div class="seg">' + "".join(out) + "</div>"


def page(heads, S):
    last = heads[-1]
    body = [f'<h1>Paper printer progress</h1><p class="sub">Accepted heads {esc(heads[0]["head"])} … '
            f'{esc(last["head"])}. {last["pages"]:,} pages (one per declaration) from {last["problems"]} problems. '
            'Hover any mark for its count; tables under each panel.</p>']
    body += [f'<p class="sub"><b>{esc(h["head"])}:</b> {esc(h["note"])}</p>' for h in heads if h["note"]]
    # 1. page state per head
    rows = []
    for h in heads:
        n = h["pages"]
        parts = []
        for key, color, text, desc in STATE:
            v = h["state"][key]
            ink = "--onl" if key == "gaps only" else "--ond" if key == "clean" else "--ond"
            parts.append((v, color, f"{text} {100*v/n:.0f}%",
                          f"<b>{esc(h['head'])}</b> · {esc(text)}: {v:,} of {n:,} pages ({100*v/n:.1f}%)<br>{esc(desc)}",
                          "--onl" if key == "gaps only" else "--ond"))
        rows.append(f'<div class="lbl"><span>{esc(h["head"])}</span>{segbar(parts, n)}</div>')
    legend = "".join(f'<span><i style="background:var({c})"></i>{esc(t)}: {esc(d)}</span>' for _k, c, t, d in STATE)
    tbl = "<table><tr><th>head</th>" + "".join(f"<th>{esc(k)}</th>" for k, *_ in STATE) + "<th>no proof</th></tr>" + "".join(
        f"<tr><td>{esc(h['head'])}</td>" + "".join(f"<td>{h['state'][k]:,}</td>" for k, *_ in STATE)
        + f"<td>{h['state']['no proof']}</td></tr>" for h in heads) + "</table>"
    body.append('<div class="card"><h2>Page state</h2><p class="sub">The successor of ink%: the clean band '
                'should grow. A packet that turns wrong text into an honest gap moves pages from red to amber.</p>'
                + "".join(rows) + f'<div class="legend">{legend}</div><details><summary>table</summary>{tbl}</details></div>')
    # totals owed (Joe 2026-11-30: flag and gap totals on the page; V1.3 shown on its own)
    def owed(h):
        fv = sum(h["flags_v"].values())
        v13 = h["flags_g"].get("V1.3", 0)
        fg = sum(h["flags_g"].values()) - v13
        return fv, fg, v13
    fv, fg, v13 = owed(last)
    prev = heads[-2] if len(heads) > 1 else None

    def delta(now, before):
        return "" if before is None else f" ({now - before:+,} since {esc(prev['head'])})"
    pv = owed(prev) if prev else (None, None, None)
    body.append('<div class="card"><h2>Total owed</h2><p class="sub">Every sub-rule flag and every marked gap at '
                f'{esc(last["head"])}, counted once per occurrence. V1.3 (library lemmas cited by name until their '
                'readings) is shown on its own.</p><div class="tiles">'
                f'<div class="tile"><b>{fv + fg:,}</b><span>total owed{delta(fv + fg, None if prev is None else pv[0] + pv[1])}</span></div>'
                f'<div class="tile"><b>{fv:,}</b><span>✗ sub-rule flags{delta(fv, pv[0])}</span></div>'
                f'<div class="tile"><b>{fg:,}</b><span>◌ marked gaps{delta(fg, pv[1])}</span></div>'
                f'<div class="tile"><b>{v13:,}</b><span>V1.3 readings owed{delta(v13, pv[2])}</span></div></div></div>')
    # 4. problems (stat tiles)
    ps = last["pstate"]
    body.append('<div class="card"><h2>Whole problems</h2><p class="sub">A problem is one Lean file; its pages are the '
                'main theorem and the lemmas its proof was split into (median 8 per problem, up to 180), so pages '
                'outnumber problems. A problem counts here only when every one of its pages does.</p><div class="tiles">'
                + "".join(f'<div class="tile"><b>{ps[k]}</b><span>{esc(t)}</span></div>' for k, t in
                          [("clean", "✓ every page clean"), ("no violations", "◌ no violations, some gaps"),
                           ("violations", "✗ at least one page with a violation")])
                + f'<div class="tile"><b>{last["problems"]}</b><span>problems rendered</span></div></div></div>')
    # 2. distance histogram
    d = last["dist"]
    mx = max(d.values()) or 1
    cols = "".join(f'<div data-tip="{d[i]:,} pages violate {"6 or more" if i == 6 else i} distinct sub-rule'
                   f'{"" if i == 1 else "s"}"><span class="v">{d[i]:,}</span>'
                   f'<div class="bar" style="height:{max(2, 140*d[i]/mx):.0f}px"></div></div>' for i in range(7))
    xs = "".join(f'<div>{"6+" if i == 6 else i}</div>' for i in range(7))
    body.append('<div class="card"><h2>Distance from clean</h2><p class="sub">Pages by the number of distinct '
                f'sub-rules they violate, at {esc(last["head"])}. Pages at 1–2 are the near misses a single packet can '
                f'finish.</p><div class="hist">{cols}</div><div class="hx">{xs}</div></div>')
    # 3. sub-rule map
    lev = last["levels"]

    def strip(counter, what):
        fam = collections.defaultdict(list)
        for sid, n in counter.items():
            fam[sid[0]].append((sid, n))
        tot = max((sum(n for _s, n in v) for v in fam.values()), default=1)
        out = []
        for f in sorted(fam, key=lambda f: -sum(n for _s, n in fam[f])):
            items = sorted(fam[f], key=lambda x: x[0])
            ftot = sum(n for _s, n in items)
            parts = []
            for sid, n in items:
                L = lev.get(S.parent(sid), 0)
                stmt = S.by_id[sid]["statement"]
                parts.append((n, f"--l{min(L, 4)}", sid,
                              f"<b>{esc(sid)}</b> · {n:,} pages {what}<br>{esc(stmt)}<br>rule {esc(S.parent(sid))} "
                              f"at level {L}", "--onl" if L <= 2 else "--ond"))
            width = 100.0 * ftot / tot
            out.append(f'<div class="lbl"><span>{esc(f)} {esc(FAMILY.get(f, ""))} · {ftot:,}</span>'
                       f'<div style="width:{width:.1f}%">{segbar(parts, ftot, 0.04, scale=tot)}</div></div>')
        return "".join(out)
    lv = "".join(f'<span><i style="background:var(--l{i})"></i>level {i}</span>' for i in range(5))
    rows_v = sorted(last["sub_v"].items(), key=lambda x: -x[1])
    tbl = "<table><tr><th>sub-rule</th><th>pages violating</th><th>pages with gap</th><th>statement</th></tr>" + "".join(
        f"<tr><td>{esc(s)}</td><td>{n:,}</td><td>{last['sub_g'].get(s, 0):,}</td><td>{esc(S.by_id[s]['statement'])}</td></tr>"
        for s, n in rows_v) + "".join(
        f"<tr><td>{esc(s)}</td><td>0</td><td>{n:,}</td><td>{esc(S.by_id[s]['statement'])}</td></tr>"
        for s, n in sorted(last["sub_g"].items(), key=lambda x: -x[1]) if s not in last["sub_v"]) + "</table>"
    body.append('<div class="card"><h2>Where the defects are</h2><p class="sub">One row per family; each segment is a '
                'sub-rule, its width the pages that violate it (a page can count under several). Shade is the parent '
                f'rule\'s ledger level (4 = done). At {esc(last["head"])}.</p>' + strip(last["sub_v"], "violate it")
                + f'<div class="legend">{lv}</div>'
                + '<h2 style="margin-top:14px">Marked gaps</h2><p class="sub">Pages carrying a gap marker, by the sub-rule '
                'the gap stands for: completeness still owed, not errors.</p>' + strip(last["sub_g"], "carry this gap")
                + f'<details><summary>table</summary>{tbl}</details></div>')
    # 5. flags per sub-rule beside pages, against the previous head
    body.append(flag_panel(heads, S))
    return ("<!doctype html><html lang=en><head><meta charset=utf-8><meta name=viewport content='width=device-width,"
            "initial-scale=1'><title>Paper printer progress</title><style>" + CSS + "</style></head><body>"
            '<div class="viz-root">' + "".join(body) + '</div><div id="tip"></div><script>' + JS + "</script></body></html>")


def flag_panel(heads, S):
    """Joe 2026-11-29 ("no visible progress between fa24ff83 and 81f70fde"): a page stays violating until
    its last flag goes, so page counts hide most fixes.  Flags (check flags and gap markers) per sub-rule,
    beside pages, for the last two heads."""
    last = heads[-1]
    prev = heads[-2] if len(heads) > 1 else None
    rows = []
    # like-for-like: the re-walk checks (D4, L1) skip a page whose census render ran over their cap,
    # and render time moves with load, so the same page can be measured at one head and not the next.
    # The change over pages present at both heads and measured there by the sub-rule's check.
    check_of = {sid: chk for chk, pats in S.flag_rows.items() for sid, _p in pats}

    def same_basis(sid):
        if not prev:
            return 0
        chk = check_of.get(sid)
        d = 0
        for k, cb in last["page_flags"].items():
            ca = prev["page_flags"].get(k)
            if ca is None or (chk and ((k, chk) in prev["unmeasured"] or (k, chk) in last["unmeasured"])):
                continue
            d += cb.get(sid, 0) - ca.get(sid, 0)
        return d
    for kind, fk, pk, what in (("flags", "flags_v", "sub_v", "check flags"), ("gaps", "flags_g", "sub_g", "gap markers")):
        ids = set(last[fk]) | (set(prev[fk]) if prev else set())
        for sid in ids:
            a = prev[fk].get(sid, 0) if prev else 0
            b = last[fk].get(sid, 0)
            pa = prev[pk].get(sid, 0) if prev else 0
            pb = last[pk].get(sid, 0)
            rows.append((kind, sid, a, b, pa, pb, what, same_basis(sid) if kind == "flags" else None))
    mx = max([max(r[2], r[3]) for r in rows] or [1]) or 1

    def like(n):
        if not prev or n is None:
            return "<td></td>" if prev else ""
        return f'<td style="color:var({"--good" if n < 0 else "--crit" if n > 0 else "--ink2"})">{n:+,}</td>'

    def bar(n, var):
        return (f'<div style="height:6px;margin:1px 0;border-radius:3px;background:var({var});'
                f'width:{max(0.3, 100 * n / mx):.1f}%"></div>')

    def delta(a, b):
        d = b - a
        return "" if not prev else f'<td style="color:var({"--good" if d < 0 else "--crit" if d > 0 else "--ink2"})">{d:+,}</td>'
    ph = esc(prev["head"]) if prev else ""
    lh = esc(last["head"])
    head = ("<tr><th>sub-rule</th><th>kind</th>" + (f"<th>{ph}</th>" if prev else "") + f"<th>{lh}</th>"
            + ("<th>change</th><th>change, both measured</th>" if prev else "") + (f"<th>pages {ph}</th>" if prev else "") + f"<th>pages {lh}</th>"
            + ("<th>change</th>" if prev else "") + '<th style="width:30%">flags (grey: previous, blue: now)</th></tr>')
    body = []
    for kind, sid, a, b, pa, pb, what, lk in sorted(rows, key=lambda r: (r[3] - r[2], -r[3])):
        stmt = S.by_id.get(sid, {}).get("statement", "")
        tip = f"<b>{esc(sid)}</b> · {esc(what)}<br>{esc(stmt)}"
        body.append(f'<tr data-tip="{esc(tip)}"><td>{esc(sid)}</td><td>{kind}</td>'
                    + (f"<td>{a:,}</td>" if prev else "") + f"<td>{b:,}</td>" + delta(a, b) + like(lk)
                    + (f"<td>{pa:,}</td>" if prev else "") + f"<td>{pb:,}</td>" + delta(pa, pb)
                    + "<td>" + (bar(a, "--grid") if prev else "") + bar(b, "--s1") + "</td></tr>")
    tf = lambda h, k: sum(h[k].values())
    tiles = ""
    if prev:
        tiles = ('<div class="tiles">' + "".join(
            f'<div class="tile"><b>{tf(prev, k):,} → {tf(last, k):,}</b><span>{esc(t)} ({tf(last, k) - tf(prev, k):+,})</span></div>'
            for k, t in (("flags_v", "check flags"), ("flags_g", "gap markers"))) + "</div>")
    return ('<div class="card"><h2>Flags per sub-rule</h2><p class="sub">A page counts as violating until its last '
            'flag goes, so page counts hide most fixes. Here every flag and gap marker is counted, '
            + (f"{ph} against {lh}, " if prev else "") + 'largest fall first. A gap marker that becomes a citation '
            'is a fall; a wrong sentence that becomes an honest gap is a check flag falling and a gap rising. '
            '"Change, both measured" counts only pages the sub-rule\'s check measured at both heads: the '
            're-walk checks skip a page whose render ran over their time cap, which moves with load.</p>'
            + tiles + f"<table>{head}{''.join(body)}</table></div>")


def main(out, head_dirs):
    S = SR.Subrules()
    heads = [measure(os.path.abspath(os.path.expanduser(h)), S) for h in head_dirs]
    with open(out, "w", encoding="utf-8") as f:
        f.write(page(heads, S))
    print(out, [(h["head"], dict(h["state"])) for h in heads])


if __name__ == "__main__":
    if len(sys.argv) < 3:
        sys.exit(__doc__)
    main(sys.argv[1], sys.argv[2:])
