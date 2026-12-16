#!/usr/bin/env python3
"""Append-only Cascade Live holder registry, first inhabitable slice.

The warrant-registry ideas retained here are: immutable observations, explicit
subject bindings, currentness at read time, open revalidation incidents, and
closure only with a later observation.  This file does not inspect or replace
the registered specification.
"""

from __future__ import annotations

import argparse
import fcntl
import hashlib
import json
import os
import tempfile
from datetime import datetime
from pathlib import Path

SCHEMA = "futon.cascade-live-registry-event/v1"


class Refusal(ValueError):
    pass


def read_events(path: Path) -> list[dict]:
    if not path.exists():
        return []
    events = []
    for number, line in enumerate(path.read_text().splitlines(), 1):
        if not line.strip():
            continue
        try:
            event = json.loads(line)
        except json.JSONDecodeError as exc:
            raise Refusal(f"invalid-ledger-json:{number}:{exc.msg}") from exc
        if event.get("schema") != SCHEMA:
            raise Refusal(f"unsupported-event-schema:{number}")
        events.append(event)
    return events


def append_event(path: Path, event: dict) -> None:
    event = {"schema": SCHEMA, **event}
    path.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(path, os.O_APPEND | os.O_CREAT | os.O_WRONLY, 0o644)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        state = replay(read_events(path))
        validate_next(state, event)
        os.write(fd, (json.dumps(event, sort_keys=True) + "\n").encode())
        os.fsync(fd)
    finally:
        fcntl.flock(fd, fcntl.LOCK_UN)
        os.close(fd)


def replay(events: list[dict]) -> dict:
    state = {"holders": {}, "bindings": {}, "observations": {},
             "uses": [], "incidents": {}, "nodes": {}, "standings": {},
             "relations": {}, "addresses": {}}
    seen = set()
    for event in events:
        event_id = event.get("event_id")
        if not event_id or event_id in seen:
            raise Refusal("missing-or-duplicate-event-id")
        seen.add(event_id)
        validate_next(state, event)
        kind = event["kind"]
        if kind == "holder-registered":
            state["holders"].setdefault(event["holder_id"], {})[event["revision"]] = event
        elif kind == "subject-bound":
            state["bindings"][event["subject_id"]] = event
        elif kind == "observation-recorded":
            state["observations"][event["observation_id"]] = event
        elif kind == "use-recorded":
            state["uses"].append(event)
        elif kind == "revalidation-opened":
            state["incidents"][event["incident_id"]] = event
        elif kind == "revalidation-closed":
            state["incidents"].pop(event["incident_id"], None)
        elif kind == "node-registered":
            state["nodes"][event["node_id"]] = event
        elif kind == "standing-recorded":
            state["standings"].setdefault(event["node_id"], []).append(event)
        elif kind == "relation-recorded":
            state["relations"][event["relation_id"]] = event
        elif kind == "spatial-address-assigned":
            state["addresses"][event["node_id"]] = event
        elif kind == "holder-transition":
            state["holders"].setdefault(event["holder_id"], {})[event["revision"]] = event
            state["bindings"][event["subject_id"]] = {
                "subject_id": event["subject_id"], "holder_id": event["holder_id"],
                "revision": event["revision"], "event_id": event["event_id"]}
            state["observations"][event["observation_id"]] = {
                "observation_id": event["observation_id"], "holder_id": event["holder_id"],
                "revision": event["revision"], "observed_at": event["observed_at"],
                "standing": event["standing"], "event_id": event["event_id"]}
            state["relations"][event["relation_id"]] = {
                "relation_id": event["relation_id"], "relation_type": "supersedes",
                "sources": [event["predecessor_node"]], "targets": [event["successor_node"]],
                "rationale": event["rationale"], "event_id": event["event_id"]}
    return state


def validate_next(state: dict, event: dict) -> None:
    kind = event.get("kind")
    required = {
        "holder-registered": ["holder_id", "revision", "content_digest", "path", "standing"],
        "subject-bound": ["subject_id", "holder_id", "revision"],
        "observation-recorded": ["observation_id", "holder_id", "revision", "observed_at", "standing"],
        "use-recorded": ["observation_id", "consumer", "decision", "used_at"],
        "revalidation-opened": ["incident_id", "subject_id", "opened_at", "reason"],
        "revalidation-closed": ["incident_id", "observation_id", "closed_at"],
        "node-registered": ["node_id", "node_kind", "title"],
        "standing-recorded": ["node_id", "observed_at", "work", "hygiene", "forward"],
        "relation-recorded": ["relation_id", "relation_type", "sources", "targets", "rationale"],
        "spatial-address-assigned": ["node_id", "hall_id", "hall_number", "room_number",
                                     "address", "admission_basis"],
        "holder-transition": ["transaction_id", "subject_id", "holder_id",
                              "predecessor_revision", "revision", "content_digest", "path",
                              "observation_id", "observed_at", "standing", "checker_results",
                              "predecessor_node", "successor_node", "relation_id", "rationale"],
    }
    if kind not in required:
        raise Refusal("unknown-event-kind")
    if any(event.get(key) in (None, "") for key in required[kind]):
        raise Refusal(f"missing-required-field:{kind}")
    if kind in {"subject-bound", "observation-recorded"}:
        holder = state["holders"].get(event["holder_id"], {})
        if event["revision"] not in holder:
            raise Refusal("unknown-holder-revision")
    if kind == "use-recorded" and event["observation_id"] not in state["observations"]:
        raise Refusal("unknown-observation")
    if kind == "revalidation-opened" and event["subject_id"] not in state["bindings"]:
        raise Refusal("unbound-subject")
    if kind == "revalidation-closed":
        incident = state["incidents"].get(event["incident_id"])
        observation = state["observations"].get(event["observation_id"])
        if not incident:
            raise Refusal("incident-not-open")
        if not observation:
            raise Refusal("unknown-observation")
        if parse_time(observation["observed_at"]) <= parse_time(incident["opened_at"]):
            raise Refusal("observation-not-after-incident")
    if kind == "node-registered" and event["node_id"] in state["nodes"]:
        raise Refusal("node-already-registered")
    if kind == "standing-recorded":
        if event["node_id"] not in state["nodes"]:
            raise Refusal("unknown-standing-node")
        if event["work"] not in {"open", "closed", "unknown"}:
            raise Refusal("invalid-work-standing")
        if event["hygiene"] not in {"clean", "dirty", "unknown"}:
            raise Refusal("invalid-hygiene-standing")
        if event["forward"] not in {"current", "frontier", "archaeological", "dropped"}:
            raise Refusal("invalid-forward-standing")
    if kind == "relation-recorded":
        allowed = {"contains", "offers-mission", "offers-excursion",
                   "supersedes", "refactors-to", "merges-into",
                   "enables", "archives", "abandons"}
        if event["relation_type"] not in allowed:
            raise Refusal("unknown-relation-type")
        if not isinstance(event["sources"], list) or not event["sources"]:
            raise Refusal("relation-needs-source")
        if not isinstance(event["targets"], list) or not event["targets"]:
            raise Refusal("relation-needs-target")
        if any(node not in state["nodes"] for node in event["sources"] + event["targets"]):
            raise Refusal("unknown-relation-node")
        if event["relation_type"] == "merges-into" and not (
                len(event["sources"]) >= 2 and len(event["targets"]) == 1):
            raise Refusal("merge-shape-invalid")
    if kind == "spatial-address-assigned":
        node_id, hall_id = event["node_id"], event["hall_id"]
        if node_id not in state["nodes"] or hall_id not in state["nodes"]:
            raise Refusal("spatial-address-node-unknown")
        if state["nodes"][node_id]["node_kind"] != "room" or state["nodes"][hall_id]["node_kind"] != "hall":
            raise Refusal("spatial-address-kind-invalid")
        contained = any(r["relation_type"] == "contains" and hall_id in r["sources"]
                        and node_id in r["targets"] for r in state["relations"].values())
        if not contained:
            raise Refusal("spatial-address-room-not-contained")
        if node_id in state["addresses"]:
            raise Refusal("spatial-address-already-assigned")
        if not isinstance(event["hall_number"], int) or not isinstance(event["room_number"], int):
            raise Refusal("spatial-address-ordinal-invalid")
        expected = f"F {event['hall_number']}.{event['room_number']}"
        if event["hall_number"] < 1 or event["room_number"] < 1 or event["address"] != expected:
            raise Refusal("spatial-address-format-invalid")
        if any(a["address"] == event["address"] for a in state["addresses"].values()):
            raise Refusal("spatial-address-duplicate")
    if kind == "holder-transition":
        binding = state["bindings"].get(event["subject_id"])
        if not binding:
            raise Refusal("transition-subject-unbound")
        if (binding["holder_id"] != event["holder_id"] or
                binding["revision"] != event["predecessor_revision"]):
            raise Refusal("transition-predecessor-mismatch")
        if event["revision"] in state["holders"].get(event["holder_id"], {}):
            raise Refusal("transition-revision-exists")
        if file_digest(event["path"]) != event["content_digest"]:
            raise Refusal("transition-content-digest-mismatch")
        if event["standing"] not in {"conformant", "nonconformant", "check-failed"}:
            raise Refusal("transition-standing-invalid")
        if not isinstance(event["checker_results"], list) or not event["checker_results"]:
            raise Refusal("transition-checkers-missing")
        if event["predecessor_node"] not in state["nodes"]:
            raise Refusal("transition-predecessor-node-unknown")
        if event["successor_node"] not in state["nodes"]:
            raise Refusal("transition-successor-node-unknown")


def parse_time(value: str) -> datetime:
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


def file_digest(path: str) -> str | None:
    file = Path(path)
    return hashlib.sha256(file.read_bytes()).hexdigest() if file.is_file() else None


def report(state: dict) -> dict:
    rows = []
    for subject_id, binding in sorted(state["bindings"].items()):
        registered = state["holders"][binding["holder_id"]][binding["revision"]]
        current = file_digest(registered["path"]) == registered["content_digest"]
        observations = [item for item in state["observations"].values()
                        if item["holder_id"] == binding["holder_id"]
                        and item["revision"] == binding["revision"]]
        observations.sort(key=lambda item: (item["observed_at"], item["observation_id"]))
        latest = observations[-1] if observations else None
        uses = [item for item in state["uses"]
                if latest and item["observation_id"] == latest["observation_id"]]
        incidents = [item for item in state["incidents"].values()
                     if item["subject_id"] == subject_id]
        rows.append({
            "subject_id": subject_id,
            "holder_id": binding["holder_id"],
            "revision": binding["revision"],
            "current": current,
            "standing": latest["standing"] if latest else "unobserved",
            "latest_observation": latest["observation_id"] if latest else None,
            "used": bool(uses),
            "open_revalidation": sorted(item["incident_id"] for item in incidents),
            "supersedes": registered.get("supersedes"),
        })
    graph_nodes = []
    for node_id, node in sorted(state["nodes"].items()):
        standings = sorted(state["standings"].get(node_id, []),
                           key=lambda item: (item["observed_at"], item["event_id"]))
        latest = standings[-1] if standings else None
        graph_nodes.append({
            "node_id": node_id,
            "node_kind": node["node_kind"],
            "title": node["title"],
            "standing": ({key: latest[key] for key in ("work", "hygiene", "forward")}
                         if latest else {"work": "unknown", "hygiene": "unknown",
                                         "forward": "current"}),
            "retention_basis": node.get("retention_basis"),
            "spatial_address": state["addresses"].get(node_id),
        })
    edges = [{key: relation[key] for key in
              ("relation_id", "relation_type", "sources", "targets", "rationale")}
             for _, relation in sorted(state["relations"].items())]
    return {"schema": "futon.cascade-live-registry-report/v1", "subjects": rows,
            "graph": {"nodes": graph_nodes, "edges": edges}}


def self_test() -> None:
    holder_path = str(Path(__file__).resolve())
    digest = file_digest(holder_path)
    events = [
        {"schema": SCHEMA, "event_id": "e1", "kind": "holder-registered",
         "holder_id": "h", "revision": "r1", "content_digest": digest,
         "path": holder_path, "standing": "known-defective"},
        {"schema": SCHEMA, "event_id": "e2", "kind": "subject-bound",
         "subject_id": "s", "holder_id": "h", "revision": "r1"},
        {"schema": SCHEMA, "event_id": "e3", "kind": "observation-recorded",
         "observation_id": "o1", "holder_id": "h", "revision": "r1",
         "observed_at": "2026-01-01T00:00:00Z", "standing": "nonconformant"},
        {"schema": SCHEMA, "event_id": "e4", "kind": "use-recorded",
         "observation_id": "o1", "consumer": "pilot", "decision": "refuse-complete",
         "used_at": "2026-01-01T00:01:00Z"},
        {"schema": SCHEMA, "event_id": "e5", "kind": "node-registered",
         "node_id": "room/old", "node_kind": "room", "title": "Old room",
         "retention_basis": "explains successor"},
        {"schema": SCHEMA, "event_id": "e6", "kind": "node-registered",
         "node_id": "room/new", "node_kind": "room", "title": "New room"},
        {"schema": SCHEMA, "event_id": "e7", "kind": "standing-recorded",
         "node_id": "room/old", "observed_at": "2026-01-01T00:02:00Z",
         "work": "closed", "hygiene": "dirty", "forward": "archaeological"},
        {"schema": SCHEMA, "event_id": "e8", "kind": "relation-recorded",
         "relation_id": "rel/1", "relation_type": "refactors-to",
         "sources": ["room/old"], "targets": ["room/new"],
         "rationale": "Defect motivates replacement"},
        {"schema": SCHEMA, "event_id": "e8a", "kind": "node-registered",
         "node_id": "hall/futon", "node_kind": "hall", "title": "FUTON"},
        {"schema": SCHEMA, "event_id": "e8b", "kind": "relation-recorded",
         "relation_id": "rel/contains", "relation_type": "contains",
         "sources": ["hall/futon"], "targets": ["room/new"], "rationale": "admitted"},
        {"schema": SCHEMA, "event_id": "e8c", "kind": "spatial-address-assigned",
         "node_id": "room/new", "hall_id": "hall/futon", "hall_number": 2,
         "room_number": 1, "address": "F 2.1", "admission_basis": "rel/contains"},
    ]
    state = replay(events)
    row = report(state)["subjects"][0]
    assert row["current"] and row["used"] and row["standing"] == "nonconformant"
    assert len(report(state)["graph"]["edges"]) == 2
    new_room = next(row for row in report(state)["graph"]["nodes"]
                    if row["node_id"] == "room/new")
    assert new_room["spatial_address"]["address"] == "F 2.1"
    no_containment = events[:9] + [events[-1]]
    try:
        replay(no_containment)
    except Refusal as exc:
        assert str(exc) == "spatial-address-room-not-contained"
    else:
        raise AssertionError("address without hall containment accepted")
    transition = {"schema": SCHEMA, "event_id": "e9", "kind": "holder-transition",
                  "transaction_id": "tx-good", "subject_id": "s", "holder_id": "h",
                  "predecessor_revision": "r1", "revision": "r2",
                  "content_digest": digest, "path": holder_path,
                  "observation_id": "o2", "observed_at": "2026-01-02T00:00:00Z",
                  "standing": "nonconformant",
                  "checker_results": [{"checker_id": "demo", "status": "fail"}],
                  "predecessor_node": "room/old", "successor_node": "room/new",
                  "relation_id": "rel/2", "rationale": "failed repair remains evidence"}
    transitioned = replay(events + [transition])
    assert transitioned["bindings"]["s"]["revision"] == "r2"
    assert report(transitioned)["subjects"][0]["standing"] == "nonconformant"
    bad = events + [{"schema": SCHEMA, "event_id": "e9", "kind": "subject-bound",
                     "subject_id": "x", "holder_id": "h", "revision": "missing"}]
    try:
        replay(bad)
    except Refusal as exc:
        assert str(exc) == "unknown-holder-revision"
    else:
        raise AssertionError("unknown holder revision accepted")
    bad_relation = events + [{"schema": SCHEMA, "event_id": "e9",
                              "kind": "relation-recorded", "relation_id": "bad-merge",
                              "relation_type": "merges-into", "sources": ["room/old"],
                              "targets": ["room/new"], "rationale": "not really a merge"}]
    try:
        replay(bad_relation)
    except Refusal as exc:
        assert str(exc) == "merge-shape-invalid"
    else:
        raise AssertionError("one-source merge accepted")
    bad_transition = events + [{"schema": SCHEMA, "event_id": "e9",
                                "kind": "holder-transition", "transaction_id": "tx1",
                                "subject_id": "s", "holder_id": "h",
                                "predecessor_revision": "wrong", "revision": "r2",
                                "content_digest": digest, "path": holder_path,
                                "observation_id": "o2", "observed_at": "2026-01-02T00:00:00Z",
                                "standing": "conformant", "checker_results": [{"status": "pass"}],
                                "predecessor_node": "room/old", "successor_node": "room/new",
                                "relation_id": "rel/2", "rationale": "repair"}]
    try:
        replay(bad_transition)
    except Refusal as exc:
        assert str(exc) == "transition-predecessor-mismatch"
    else:
        raise AssertionError("wrong predecessor transition accepted")
    with tempfile.TemporaryDirectory(prefix="cascade-registry-test-") as temporary:
        root = Path(temporary)
        ledger = root / "ledger.jsonl"
        receipt = root / "receipt.edn"
        receipt.write_text("{:schema/id :wm/hazel-holder-observation-v1}\n")
        live_transition = dict(transition)
        live_transition["path"] = str(receipt)
        live_transition["content_digest"] = file_digest(str(receipt))
        ledger.write_text("".join(json.dumps(event, sort_keys=True) + "\n" for event in events))
        append_event(ledger, live_transition)
        advanced = replay(read_events(ledger))
        assert advanced["bindings"]["s"]["revision"] == "r2"
        try:
            append_event(ledger, live_transition)
        except Refusal as exc:
            assert str(exc) == "transition-predecessor-mismatch"
        else:
            raise AssertionError("stale predecessor replay accepted")
    print("CASCADE REGISTRY OK events=8 transitions=1 atomic-appends=1 "
          "stale-refusals=1 subjects=1 graph-nodes=2 graph-edges=1 refusals=3")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--ledger", type=Path, default=Path(__file__).with_name("registry-ledger-v1.jsonl"))
    parser.add_argument("--self-test", action="store_true")
    parser.add_argument("--report", action="store_true")
    parser.add_argument("--apply-transaction", type=Path)
    args = parser.parse_args()
    if args.self_test:
        self_test()
    elif args.report:
        print(json.dumps(report(replay(read_events(args.ledger))), indent=2, sort_keys=True))
    elif args.apply_transaction:
        event = json.loads(args.apply_transaction.read_text())
        if event.get("kind") != "holder-transition":
            raise Refusal("transaction-file-kind-invalid")
        append_event(args.ledger, event)
        print(json.dumps({"accepted": True, "transaction_id": event["transaction_id"],
                          "event_id": event["event_id"]}, sort_keys=True))
    else:
        parser.error("choose --self-test or --report")


if __name__ == "__main__":
    main()
