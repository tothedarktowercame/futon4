#!/usr/bin/env python3
"""Compile reviewed mission classifications into Cascade room admissions."""
from __future__ import annotations

import argparse
import json
import re
from pathlib import Path

from cascade_registry import append_event, read_events, replay

SCHEMA = "futon.cascade-live-registry-event/v1"
CAPABILITIES = [
    ("K1a", "Failures that say why"),
    ("K1b", "The plumbing stays up"),
    ("K2", "Capability map built from history"),
    ("K3a", "Session continuity"),
    ("K3b", "Delegation through declared tools and approval hops"),
    ("K4", "Proof before credit"),
    ("K5", "A durable record of requests and outcomes"),
    ("K6", "Choosing, abstaining, and closing out"),
    ("K7", "One connected store with stable IDs"),
    ("K8", "Shared view of drift and open disagreement"),
    ("K9", "Operator-facing reports and surfaces"),
    ("K10", "Learning from past attempts"),
    ("K11", "Designs and unfinished work as typed objects"),
    ("K12", "Measuring the store itself"),
]


def slug(value: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", value.lower()).strip("-")


def event(event_id: str, kind: str, **fields) -> dict:
    return {"schema": SCHEMA, "event_id": event_id, "kind": kind, **fields}


def compile_events(existing: list[dict], readings: list[dict]) -> tuple[list[dict], list[dict]]:
    state = replay(existing)
    pending, refusals = [], []
    nodes, relations, addresses = set(state["nodes"]), set(state["relations"]), state["addresses"]

    def add(row: dict) -> None:
        pending.append(row)
        kind = row["kind"]
        if kind == "node-registered":
            nodes.add(row["node_id"])
        elif kind == "relation-recorded":
            relations.add(row["relation_id"])

    for offset, (card, title) in enumerate(CAPABILITIES, 5):
        room_id = f"room/capability-{card.lower()}"
        if room_id not in nodes:
            add(event(f"node-capability-{card.lower()}", "node-registered", node_id=room_id,
                      node_kind="room", title=title,
                      retention_basis=f"canonical Cascade capability {card}"))
        contains_id = f"relation/futon-contains-capability-{card.lower()}"
        if contains_id not in relations:
            add(event(f"contains-capability-{card.lower()}", "relation-recorded",
                      relation_id=contains_id, relation_type="contains",
                      sources=["hall/futon"], targets=[room_id],
                      rationale=f"{card} is a canonical FUTON capability room"))
        if room_id not in addresses:
            add(event(f"address-capability-{card.lower()}", "spatial-address-assigned",
                      node_id=room_id, hall_id="hall/futon", hall_number=2,
                      room_number=offset, address=f"F 2.{offset}", admission_basis=contains_id))

    accepted = {}
    accepted_evidence = {}
    for row in readings:
        mission = row.get("mission")
        verdict = row.get("verdict")
        card = row.get("card")
        if not mission:
            continue
        if verdict == "QUOTE" and row.get("better-quote"):
            pass
        elif verdict == "CARD" and row.get("better-card") and row.get("better-quote"):
            card = row["better-card"]
        elif verdict != "HOLDS":
            refusals.append({"mission": mission, "reason": "classification-not-holds",
                             "verdict": verdict})
            continue
        if card not in {item[0] for item in CAPABILITIES}:
            refusals.append({"mission": mission, "reason": "classification-not-capability-room",
                             "card": card})
            continue
        if mission in accepted and accepted[mission] != card:
            refusals.append({"mission": mission, "reason": "ambiguous-capability-classification",
                             "cards": sorted({accepted[mission], card})})
            accepted.pop(mission, None)
            continue
        accepted[mission] = card
        accepted_evidence[mission] = row

    for mission, card in sorted(accepted.items()):
        mission_node = f"mission/{mission}"
        if mission_node not in nodes:
            add(event(f"node-mission-{slug(mission)}", "node-registered", node_id=mission_node,
                      node_kind="mission", title=mission,
                      retention_basis="reviewed HOLDS classification in the mission-list second reading"))
        relation_id = f"relation/capability-{card.lower()}-offers-{slug(mission)}"
        if relation_id not in relations:
            evidence = accepted_evidence[mission]
            add(event(f"offers-{card.lower()}-{slug(mission)}", "relation-recorded",
                      relation_id=relation_id, relation_type="offers-mission",
                      sources=[f"room/capability-{card.lower()}"], targets=[mission_node],
                      rationale=evidence.get("note") or "reviewed capability classification holds",
                      evidence={"source": evidence.get("evidence-source", "mission-list/links-prepared-2026-12-04/second-reading.json"),
                                "seat": evidence.get("seat"), "job_id": evidence.get("job-id"),
                                "quote": evidence.get("better-quote") or evidence.get("proposed-quote")}))
    return pending, refusals


def main() -> None:
    here = Path(__file__).resolve().parent
    parser = argparse.ArgumentParser()
    parser.add_argument("--ledger", type=Path, default=here / "registry-ledger-v1.jsonl")
    parser.add_argument("--readings", type=Path, action="append", required=True)
    parser.add_argument("--apply", action="store_true")
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    existing = read_events(args.ledger)
    readings = [row for path in args.readings for row in json.loads(path.read_text())]
    pending, refusals = compile_events(existing, readings)
    if args.apply:
        for row in pending:
            append_event(args.ledger, row)
    final_state = replay(read_events(args.ledger)) if args.apply else replay(existing + pending)
    admitted = sorted({target for relation in final_state["relations"].values()
                       if relation["relation_type"] == "offers-mission"
                       for target in relation["targets"]})
    report = {"schema": "futon.cascade-live/mission-room-admission-report-v1",
              "applied": bool(args.apply), "event_count": len(pending),
              "admitted": admitted, "refusals": refusals}
    rendered = json.dumps(report, indent=2, sort_keys=True) + "\n"
    if args.report:
        args.report.write_text(rendered)
    print(rendered, end="")


if __name__ == "__main__":
    main()
