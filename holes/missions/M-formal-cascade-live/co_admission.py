#!/usr/bin/env python3
"""Construct reviewable Cascade Live admission evidence without mutating the graph."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
from typing import Any


SCHEMA = "futon.cascade-live/co-admission-request-v1"
OUTPUT_SCHEMA = "futon.cascade-live/co-admission-evidence-v1"
STANDINGS = {"hypothesised", "prospective", "observed", "estimated", "proved", "contested"}


def canonical_bytes(value: Any) -> bytes:
    return json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()


def source_problem(source: Any, field: str) -> dict[str, Any] | None:
    if not isinstance(source, dict) or not source.get("path") or not source.get("sha256"):
        return {"field": field, "reason": "source-path-and-sha256-required"}
    path = Path(source["path"]).expanduser()
    if not path.is_file():
        return {"field": field, "reason": "source-not-found", "path": str(path)}
    actual = hashlib.sha256(path.read_bytes()).hexdigest()
    if actual != source["sha256"]:
        return {"field": field, "reason": "source-digest-mismatch",
                "expected": source["sha256"], "actual": actual, "path": str(path)}
    return None


def construct(request: dict[str, Any]) -> dict[str, Any]:
    missing: list[str] = []
    if request.get("schema") != SCHEMA:
        missing.append("schema")
    required = {
        "mission.id": request.get("mission", {}).get("id"),
        "hole.id": request.get("hole", {}).get("id"),
        "benefit.id": request.get("benefit", {}).get("id"),
        "benefit.beneficiary": request.get("benefit", {}).get("beneficiary"),
        "benefit.gain": request.get("benefit", {}).get("gain"),
        "benefit.mechanism": request.get("benefit", {}).get("mechanism"),
        "benefit.standing": request.get("benefit", {}).get("standing"),
    }
    missing.extend(key for key, value in required.items() if not value)
    sources = [("mission.source", request.get("mission", {}).get("source")),
               ("hole.source", request.get("hole", {}).get("source")),
               ("benefit.source", request.get("benefit", {}).get("source"))]
    source_problems = [problem for field, source in sources
                       if (problem := source_problem(source, field))]
    standing = request.get("benefit", {}).get("standing")
    if standing and standing not in STANDINGS:
        source_problems.append({"field": "benefit.standing", "reason": "unknown-standing",
                                "value": standing, "allowed": sorted(STANDINGS)})
    if missing or source_problems:
        return {"schema": OUTPUT_SCHEMA, "status": "refused",
                "missing": sorted(set(missing)), "problems": source_problems,
                "decision": "not-ready-for-review"}

    mission, hole, benefit = request["mission"], request["hole"], request["benefit"]
    core = {
        "schema": OUTPUT_SCHEMA,
        "status": "constructed",
        "decision": "ready-for-independent-review",
        "mission": mission["id"],
        "relation_proposals": [
            {"type": "hole/accesses-mission", "from": hole["id"], "to": mission["id"],
             "source": hole["source"]},
            {"type": "mission/serves-benefit", "from": mission["id"], "to": benefit["id"],
             "beneficiary": benefit["beneficiary"], "gain": benefit["gain"],
             "mechanism": benefit["mechanism"], "standing": benefit["standing"],
             "source": benefit["source"]},
        ],
        "admission_evidence": {
            "hole_witness": hole["id"], "benefit_witness": benefit["id"],
            "mission_source": mission["source"],
        },
        "non_claims": ["benefit-realised", "benefit-magnitude-established",
                       "harm-reviewed", "admission-approved"],
    }
    return {**core, "evidence_id": hashlib.sha256(canonical_bytes(core)).hexdigest()}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("request", type=Path)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    result = construct(json.loads(args.request.read_text()))
    rendered = json.dumps(result, indent=2, sort_keys=True) + "\n"
    if args.output:
        args.output.write_text(rendered)
    else:
        print(rendered, end="")
    return 0 if result["status"] == "constructed" else 2


if __name__ == "__main__":
    raise SystemExit(main())
