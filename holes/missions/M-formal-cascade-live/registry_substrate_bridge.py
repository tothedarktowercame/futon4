#!/usr/bin/env python3
"""Project admitted Cascade Live rooms into substrate-2.

The append-only registry remains the address authority.  This bridge only
publishes assignments that have both a containment witness and an explicit
spatial-address-assigned event; it never derives ordinals from file order.
"""
from __future__ import annotations

import argparse
import json
import urllib.request
from pathlib import Path

from cascade_registry import read_events, replay


def project(events: list[dict]) -> list[dict]:
    state = replay(events)
    out = []
    for node_id, assignment in sorted(state["addresses"].items()):
        out.append({
            "hx/id": "hx:cascade-live/v1/room-address:" + node_id,
            "hx/type": "cascade-live/v1/room-address",
            "hx/endpoints": [node_id, assignment["hall_id"]],
            "hx/labels": ["cascade-live", "room-address", "registry-authority"],
            "hx/props": {
                "hazel-room/target-endpoint": node_id,
                "hazel-room/futon-address": assignment["address"],
                "hazel-room/address-source": "cascade-live-registry",
                "cascade-live/address-event": assignment["event_id"],
                "cascade-live/admission-basis": assignment["admission_basis"],
            },
        })
    for relation in sorted(state["relations"].values(), key=lambda row: row["relation_id"]):
        if relation["relation_type"] not in {"offers-mission", "offers-excursion"}:
            continue
        room_id = relation["sources"][0]
        assignment = state["addresses"].get(room_id)
        if not assignment:
            continue
        prefix = "mission/" if relation["relation_type"] == "offers-mission" else "excursion/"
        sigil = "M-" if relation["relation_type"] == "offers-mission" else "E-"
        for work_id in relation["targets"]:
            bare_id = work_id.removeprefix(prefix)
            out.append({
                "hx/id": f"hx:cascade-live/v1/work-item-room:{work_id}:{room_id}",
                "hx/type": "cascade-live/v1/work-item→room",
                "hx/endpoints": [work_id, room_id],
                "hx/labels": ["cascade-live", "work-item-room", "registry-authority"],
                "hx/props": {
                    "work-item/id": bare_id if bare_id.startswith(sigil) else sigil + bare_id,
                    "work-item/source-endpoint": work_id,
                    "hazel-room/target-endpoint": room_id,
                    "hazel-room/futon-address": assignment["address"],
                    "hazel-room/address-source": "cascade-live-registry",
                    "cascade-live/address-event": assignment["event_id"],
                    "cascade-live/admission-basis": relation["relation_id"],
                },
            })
    return out


def post(base: str, rows: list[dict]) -> None:
    body = json.dumps({"hyperedges": rows}).encode()
    request = urllib.request.Request(base.rstrip("/") + "/api/alpha/hyperedges/batch",
                                     data=body, method="POST",
                                     headers={"Content-Type": "application/json",
                                              "Accept": "application/json",
                                              "X-Penholder": "api"})
    with urllib.request.urlopen(request, timeout=30) as response:
        result = json.load(response)
    if not result.get("ok"):
        raise RuntimeError(f"substrate batch refused: {result}")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--ledger", type=Path, default=Path(__file__).with_name("registry-ledger-v1.jsonl"))
    parser.add_argument("--post", metavar="SUBSTRATE_URL")
    args = parser.parse_args()
    rows = project(read_events(args.ledger))
    if args.post:
        post(args.post, rows)
    print(json.dumps({"count": len(rows), "hyperedges": rows}, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
