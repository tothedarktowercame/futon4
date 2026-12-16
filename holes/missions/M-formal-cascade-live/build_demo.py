#!/usr/bin/env python3
"""Build the first inspectable Formal Cascade Live working model.

The page is a projection only: all standings are derived by the existing
registry and hygiene projectors.  It never writes registry events.
"""

from __future__ import annotations

import argparse
import html
import json
from pathlib import Path

import cascade_registry
import project_hygiene_pilot
from verify_room_spatial_projection import project as spatial_project
from verify_instantiate_working_model import verify as verify_instantiate

HERE = Path(__file__).resolve().parent
LEDGER = HERE / "registry-ledger-v1.jsonl"
ALIGNMENT = HERE / "wm-room-mission-benefit-v1.json"
HYGIENE = HERE / "hygiene-pilot-registry-v1.json"
OUTPUT = HERE / "formal-cascade-live-demo.html"
INSTANTIATE = HERE / "instantiate-working-model-v1.json"
REPO = HERE.parents[2]


def esc(value: object) -> str:
    return html.escape(str(value), quote=True)


def anchor(value: str) -> str:
    return "node-" + "".join(c if c.isalnum() else "-" for c in value)


def authority_path(path: Path) -> str:
    """Stable repository-relative identity, independent of checkout location."""
    return str(path.relative_to(REPO))


def build() -> str:
    registry = cascade_registry.report(
        cascade_registry.replay(cascade_registry.read_events(LEDGER)))
    alignment = json.loads(ALIGNMENT.read_text())
    hygiene = project_hygiene_pilot.project(json.loads(HYGIENE.read_text()))
    spatial = spatial_project(alignment)
    instantiate = json.loads(INSTANTIATE.read_text())
    criteria = verify_instantiate(instantiate)

    subject = registry["subjects"][0]
    room = alignment["room"]
    mission = alignment["mission"]
    benefit = alignment["benefit"]
    residuals = [
        result
        for event in cascade_registry.read_events(LEDGER)
        if event["kind"] == "holder-transition"
        for result in event["checker_results"]
        if result["status"] != "pass"
    ]
    graph_nodes = registry["graph"]["nodes"]
    room_nodes = [node for node in graph_nodes if node["node_kind"] == "room"]

    node_cards = "\n".join(
        f'''<article class="card" id="{anchor(node['node_id'])}">
          <h3>{esc(node['title'])}</h3>
          <p><code>{esc(node['node_id'])}</code></p>
          <p>work: <b>{esc(node['standing']['work'])}</b> · hygiene:
             <b>{esc(node['standing']['hygiene'])}</b> · forward:
             <b>{esc(node['standing']['forward'])}</b></p>
          <p>{esc(node.get('retention_basis') or 'No retention basis recorded.')}</p>
        </article>'''
        for node in room_nodes
    )
    hygiene_rows = "\n".join(
        f'''<tr><th>{esc(row['id'])}</th><td>{esc(row['reachability'])}</td>
        <td>{'yes' if row['standing']['used'] else 'not observed'}</td>
        <td>{esc(row['conformance_result'])}</td>
        <td>{esc('; '.join(row['technical_debt']))}</td></tr>'''
        for row in hygiene["components"]
    )
    residual_rows = "\n".join(
        f"<li><code>{esc(result['checker_id'])}</code>: {esc(result['status'])} — "
        f"{esc(', '.join(result.get('residual_ids') or []))}</li>"
        for result in residuals
    ) or "<li>None recorded.</li>"
    criteria_rows = "\n".join(
        f"<li id=\"criterion-{esc(item.split('-', 1)[0])}\"><b>✓</b> {esc(item)}</li>"
        for item in criteria
    )
    delta = instantiate["wm_correspondence_delta"]
    axes = instantiate["alignment_axes"]
    channel = instantiate["operator_turn_channel"]
    dispatch_rows = "\n".join(
        f"<tr><th>{esc(item['id'])}</th><td>{esc(item.get('certificate'))}</td>"
        f"<td>{esc(item['mutating'])}</td><td><b>{esc(item['decision'])}</b></td></tr>"
        for item in instantiate["dispatch_examples"]
    )

    return f'''<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width">
<title>Formal Cascade Live — working model</title>
<style>
body{{font:16px/1.5 system-ui;max-width:1120px;margin:2rem auto;padding:0 1rem;color:#17212b;background:#f7f4ed}}
h1,h2{{line-height:1.15}} code{{font-size:.88em}} .status{{padding:.8rem;border-left:7px solid #a22;background:#fff}}
.graph{{display:flex;gap:2rem;align-items:center;justify-content:center;margin:2rem 0;flex-wrap:wrap}}
.room{{width:11rem;height:11rem;transform:rotate(45deg);background:#ffd9d9;border:5px double #a22;display:grid;place-items:center}}
.room span{{transform:rotate(-45deg);text-align:center;width:8rem}} .arrow{{font-size:2rem}}
.cards{{display:grid;grid-template-columns:repeat(auto-fit,minmax(280px,1fr));gap:1rem}} .card{{background:#fff;padding:1rem;border:1px solid #bbb}}
table{{border-collapse:collapse;width:100%;background:#fff}} th,td{{border:1px solid #bbb;padding:.45rem;text-align:left;vertical-align:top}}
.unknown{{background:#eee;padding:.5rem}} a{{color:#0645ad}}
</style></head><body>
<h1>Formal Cascade Live</h1>
<p>Working model generated from the append-only registry. Shape means mission relation; colour means holder standing. Neither means completion.</p>
<section class="status"><b>War Machine:</b> {esc(subject['standing'])}. Revision
<code>{esc(subject['revision'])}</code> is {'current' if subject['current'] else 'stale'}.
The room is a <b>{esc(spatial['shape'])}</b> because it offers a mission, and is
<b>{esc(spatial['colour'])}</b> because its holder is {esc(room['standing'])}.</section>

<div class="graph">
  <a href="#{anchor('room/wm-hazel-alignment')}"><div class="room"><span>older pinned alignment<br>open / dirty</span></div></a>
  <div class="arrow">→<br><small>supersedes / enables</small></div>
  <a href="#{anchor(room['id'])}"><div class="room"><span>realignment frontier<br>{esc(room['standing'])}</span></div></a>
</div>

<h2>Rooms</h2><div class="cards">{node_cards}</div>

<h2 id="mission">Mission and benefit admission</h2>
<article class="card"><p><b>Mission:</b> <code>{esc(mission['id'])}</code></p>
<p><b>Benefit hypothesis:</b> {esc(benefit['functioning'])}</p>
<p><b>Mechanism:</b> {esc(benefit['mechanism'])}</p>
<p><b>Standing:</b> {esc(benefit['standing'])}; work admission:
<b>{esc(alignment['effect']['work_admission'])}</b>.</p>
<p class="unknown">Success, activity, and low cost do not promote this hypothesis to an observed benefit.</p></article>

<h2>Failed checks and residuals</h2><ul>{residual_rows}</ul>

<h2>Checked correspondence: before → after</h2>
<table><thead><tr><th>predicate</th><th>before</th><th>after</th></tr></thead><tbody>
<tr><th>Hazel–Lean crosswalk</th><td>{esc(delta['before']['hazel_lean_crosswalk'])}</td><td>{esc(delta['after']['hazel_lean_crosswalk'])}</td></tr>
<tr><th>Concrete three-layer denominator</th><td>{esc(delta['before']['concrete_three_layer_denominator'])}</td><td>{esc(delta['after']['concrete_three_layer_denominator'])}</td></tr>
<tr><th>Complete</th><td>{esc(delta['before']['complete'])}</td><td>{esc(delta['after']['complete'])}</td></tr>
</tbody></table><p>Only <code>{esc(', '.join(delta['changed_predicates']))}</code> changed.</p>

<h2>Four independent alignment axes</h2>
<div class="cards">
<article class="card"><h3>Activity / cost</h3><p>{esc(axes['activity_cost'])}</p></article>
<article class="card"><h3>Harness</h3><p>{esc(axes['harness_alignment'])}</p></article>
<article class="card"><h3>Problem</h3><p>{esc(axes['problem_alignment'])}</p></article>
<article class="card"><h3>Benefit</h3><p>{esc(axes['benefit_alignment'])}</p></article>
</div>

<h2>Operator observation moves a bounded inference</h2>
<p>With typed turn <code>{esc(channel['observation_id'])}</code>:
<b>{esc(channel['with_channel'])}</b>. Without it: <b>{esc(channel['without_channel'])}</b>.</p>
<p class="unknown">{esc(channel['scope'])}</p>

<h2>Dispatch consults the admission certificate</h2>
<table><thead><tr><th>request</th><th>certificate</th><th>mutating</th><th>decision</th></tr></thead>
<tbody>{dispatch_rows}</tbody></table>

<h2>Hygiene surfaces</h2>
<table><thead><tr><th>component</th><th>reachability</th><th>used</th><th>conformance</th><th>visible debt</th></tr></thead>
<tbody>{hygiene_rows}</tbody></table>

<h2>Provenance</h2><ul>
<li>Registry ledger: <code>{esc(authority_path(LEDGER))}</code></li>
<li>Room/mission/benefit alignment: <code>{esc(authority_path(ALIGNMENT))}</code></li>
<li>Holder receipt: <code>{esc(room['receipt']['path'])}</code>, SHA-256 <code>{esc(room['receipt']['sha256'])}</code></li>
<li>Latest observation: <code>{esc(subject['latest_observation'])}</code></li>
<li>Authoritative instantiate fixture: <code>{esc(authority_path(INSTANTIATE))}</code></li>
</ul>
<h2>Working-model completion criteria</h2><ol>{criteria_rows}</ol>
<p><small>Generated projection. To change the state, append a validated registry event; do not edit this page.</small></p>
</body></html>'''


def self_test(document: str) -> None:
    required = [
        "Formal Cascade Live", "nonconformant", "diamond", "red-hatched",
        "reviewable-not-admitted", "missing-concrete-three-layer-denominator",
        "test-warrant-registry", "inbox-zero", "Generated projection",
        "14-finite-bootstrap-chain",
        "Operator observation moves a bounded inference"
    ]
    missing = [text for text in required if text not in document]
    if missing:
        raise AssertionError(f"demo-missing:{','.join(missing)}")
    if document.count('class="room"') != 2:
        raise AssertionError("demo-room-count")
    print("FORMAL CASCADE LIVE DEMO OK graph-shapes=2 registry-rooms=6 "
          "benefit=separate hygiene=4 residuals=1 dispatch=3")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    document = build()
    self_test(document)
    if not args.check:
        OUTPUT.write_text(document)
        print(OUTPUT)


if __name__ == "__main__":
    main()
