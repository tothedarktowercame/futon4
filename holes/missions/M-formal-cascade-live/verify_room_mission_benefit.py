#!/usr/bin/env python3
"""Verify the first room -> mission -> benefit alignment without promotion."""

from __future__ import annotations

import copy
import hashlib
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
ALIGNMENT = HERE / "wm-room-mission-benefit-v1.json"


class Refusal(ValueError):
    pass


def digest(path: str) -> str:
    target = Path(path)
    if not target.is_file() or target.is_symlink():
        raise Refusal("supplier-not-regular-file")
    return hashlib.sha256(target.read_bytes()).hexdigest()


def verify(data: dict) -> dict:
    if data.get("schema") != "futon.cascade-live/room-mission-benefit-alignment-v1":
        raise Refusal("schema-invalid")
    room, mission, benefit, holder = (data[key] for key in
                                      ("room", "mission", "benefit", "benefit_holder"))
    suppliers = [
        (room["receipt"]["path"], room["receipt"]["sha256"]),
        (mission["path"], mission["sha256"]),
        (holder["producer_path"], holder["producer_sha256"]),
        (holder["adapter_manifest_path"], holder["adapter_manifest_sha256"]),
    ]
    if any(digest(path) != expected for path, expected in suppliers):
        raise Refusal("supplier-digest-mismatch")
    relations = data.get("relations", [])
    offered = [r for r in relations if r.get("type") == "room/offers-mission"
               and r.get("from") == room["id"]]
    if len(offered) != 1 or offered[0].get("to") != mission["id"]:
        raise Refusal("room-mission-edge-invalid")
    proposed = [r for r in relations if r.get("type") == "mission/proposes-benefit"
                and r.get("from") == mission["id"] and r.get("to") == benefit["id"]]
    if len(proposed) != 1:
        raise Refusal("mission-benefit-edge-invalid")
    holder_edges = [r for r in relations if r.get("type") == "benefit/uses-holder"
                    and r.get("from") == benefit["id"]]
    if len(holder_edges) != 1:
        raise Refusal("benefit-holder-edge-invalid")
    required = ("beneficiary", "functioning", "mechanism", "counterfactual",
                "possible_harms", "standing")
    if any(not benefit.get(key) for key in required):
        raise Refusal("benefit-claim-incomplete")
    if benefit["standing"] != "hypothesised":
        raise Refusal("benefit-standing-overpromoted")
    effect = data.get("effect", {})
    if room["standing"] != "nonconformant" or effect.get("work_admission") != "reviewable-not-admitted":
        raise Refusal("admission-does-not-follow-standing")
    return {"room": room["id"], "mission": mission["id"], "benefit": benefit["id"],
            "benefit_standing": benefit["standing"], "work_admission": effect["work_admission"]}


def self_test() -> None:
    source = json.loads(ALIGNMENT.read_text())
    result = verify(source)
    plants = []
    for name, mutate, reason in [
        ("missing-mission-edge", lambda d: d.update(relations=d["relations"][1:]),
         "room-mission-edge-invalid"),
        ("missing-benefit", lambda d: d["benefit"].update(mechanism=""),
         "benefit-claim-incomplete"),
        ("false-promotion", lambda d: d["benefit"].update(standing="observed"),
         "benefit-standing-overpromoted"),
        ("premature-admission", lambda d: d["effect"].update(work_admission="admitted"),
         "admission-does-not-follow-standing"),
        ("changed-mission", lambda d: d["mission"].update(sha256="0" * 64),
         "supplier-digest-mismatch"),
    ]:
        candidate = copy.deepcopy(source)
        mutate(candidate)
        try:
            verify(candidate)
        except Refusal as exc:
            if str(exc) != reason:
                raise AssertionError(f"{name}: expected {reason}, got {exc}") from exc
            plants.append(name)
        else:
            raise AssertionError(f"{name}: mutation accepted")
    print("ROOM MISSION BENEFIT ALIGNMENT OK "
          f"room={result['room']} mission={result['mission']} "
          f"benefit-standing={result['benefit_standing']} "
          f"admission={result['work_admission']} plants={len(plants)}")


if __name__ == "__main__":
    self_test()
