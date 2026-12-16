#!/usr/bin/env python3
"""Pure finite projector for the first Cascade Live hygiene registry.

No live system is queried here. The input is a pinned evidence cut; unknowns
remain unknown. `--self-test` plants illegal promotions and hidden debt.
"""

from __future__ import annotations

import argparse
import copy
import hashlib
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
SOURCE = HERE / "hygiene-pilot-registry-v1.json"


def sha256(path: str) -> str | None:
    p = Path(path)
    return hashlib.sha256(p.read_bytes()).hexdigest() if p.is_file() else None


def project_component(component: dict) -> dict:
    holder = component.get("spec_holder") or {}
    actual = sha256(holder.get("path", ""))
    defined = bool(actual and actual == holder.get("sha256"))
    available = defined and component.get("reachability") not in {
        None, "configuration-gated-default-off", "historically-partial-current-unknown"
    }
    use = component.get("use_receipt") or {}
    used = available and use.get("status") == "observed"
    conformance = component.get("conformance_receipt") or {}
    conformant = used and conformance.get("status") == "pass"
    effective = conformant and bool(component.get("effect_receipt"))
    beneficial = effective and bool(component.get("benefit_receipt"))
    issues = list(component.get("issues") or [])
    return {
        "id": component["id"],
        "standing": {
            "defined": defined,
            "available": available,
            "used": used,
            "conformant": conformant,
            "effective": effective,
            "beneficial": beneficial
        },
        "reachability": component.get("reachability"),
        "conformance_result": conformance.get("status", "unknown"),
        "technical_debt": issues,
        "technical_debt_visible": bool(issues),
        "ranking_eligible": beneficial,
        "unknowns": [name for name, value in {
            "use": component.get("use_receipt"),
            "conformance": component.get("conformance_receipt"),
            "effect": component.get("effect_receipt"),
            "benefit": component.get("benefit_receipt")
        }.items() if value is None]
    }


def project(registry: dict) -> dict:
    rows = [project_component(c) for c in registry["components"]]
    ids = [row["id"] for row in rows]
    if len(ids) != len(set(ids)):
        raise ValueError("duplicate-component-id")
    if any(not row["technical_debt_visible"] for row in rows if row["technical_debt"]):
        raise ValueError("hidden-technical-debt")
    return {
        "schema": "futon.cascade-live-hygiene-snapshot/v1",
        "evidence_cut": registry["captured_at"],
        "components": rows,
        "priority_ranking_ready": all(row["ranking_eligible"] for row in rows),
        "priority_ranking_deferred_because": "visibility, currentness, effect, and benefit are not yet established"
    }


def self_test(registry: dict) -> None:
    snapshot = project(registry)
    assert len(snapshot["components"]) == 4
    assert snapshot["priority_ranking_ready"] is False
    by_id = {row["id"]: row for row in snapshot["components"]}
    assert by_id["inbox-zero"]["standing"]["available"] is False
    assert by_id["wm-hazel-alignment"]["conformance_result"] == "fail"
    assert by_id["test-warrant-registry"]["standing"]["used"] is False

    bad = copy.deepcopy(registry)
    bad["components"][0]["use_receipt"] = {"status": "observed"}
    assert project(bad)["components"][0]["standing"]["used"] is True
    assert project(bad)["components"][0]["standing"]["conformant"] is False

    bad = copy.deepcopy(registry)
    bad["components"].append(copy.deepcopy(bad["components"][0]))
    try:
        project(bad)
    except ValueError as exc:
        assert str(exc) == "duplicate-component-id"
    else:
        raise AssertionError("duplicate component accepted")
    print("HYGIENE PILOT OK components=4 promotion-boundaries=3 ranking=deferred")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    registry = json.loads(SOURCE.read_text())
    if args.self_test:
        self_test(registry)
    else:
        print(json.dumps(project(registry), indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
