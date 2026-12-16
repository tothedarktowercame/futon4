#!/usr/bin/env python3
"""Verify home authority and pinned-import jurisdiction across FUTONs."""

from __future__ import annotations

import copy
import hashlib
import json
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
CONTRACT = HERE / "federated-authority-roots-v1.json"


class Refusal(ValueError):
    pass


def digest(path: str) -> str:
    candidate = Path(path)
    if not candidate.is_file() or candidate.is_symlink():
        raise Refusal("bridge-artifact-invalid")
    return hashlib.sha256(candidate.read_bytes()).hexdigest()


def verify(data: dict) -> dict:
    if data.get("schema") != "futon.cascade-live/federated-authority-roots-v1":
        raise Refusal("schema-invalid")
    local, peer = data["local_installation"], data["peer_example"]
    if local["installation_id"] == peer["installation_id"]:
        raise Refusal("installation-identity-collision")
    if local["authority_root"] == peer["authority_root"]:
        raise Refusal("authority-root-shared-across-installations")
    if local["registry_role"] != "local-currentness-writer":
        raise Refusal("local-writer-missing")
    if peer["registry_role"] != "remote-currentness-writer-at-home":
        raise Refusal("peer-writer-jurisdiction-invalid")
    local_object = data["local_object_example"]
    if local_object["home_installation"] != local["installation_id"]:
        raise Refusal("local-object-home-mismatch")
    binding = local_object.get("current_binding", {})
    if not binding.get("observation_id") or binding.get("registry") != "cascade-live/local":
        raise Refusal("local-current-binding-invalid")
    remote = data["remote_object_example"]
    if remote["home_installation"] != peer["installation_id"]:
        raise Refusal("remote-object-home-mismatch")
    imported = remote.get("import", {})
    if imported.get("mode") != "pinned-observation-only":
        raise Refusal("remote-shadow-authority")
    required = ("content_digest", "home_observation_id", "local_import_observation_id",
                "local_decision")
    if any(not imported.get(key) for key in required):
        raise Refusal("remote-import-incomplete")
    bridges = []
    for row in data.get("source_bridges", []):
        started = time.monotonic_ns()
        actual = digest(row["path"])
        latency = (time.monotonic_ns() - started) / 1_000_000
        if actual != row["sha256"]:
            raise Refusal("bridge-digest-mismatch")
        bridges.append({"bridge": row["bridge"], "status": "pass",
                        "latency_ms": round(latency, 3)})
    return {"local": local["installation_id"], "peer": peer["installation_id"],
            "bridges": bridges}


def self_test() -> None:
    source = json.loads(CONTRACT.read_text())
    result = verify(source)
    plants = [
        ("same-installation", lambda d: d["peer_example"].update(
            installation_id=d["local_installation"]["installation_id"]),
         "installation-identity-collision"),
        ("shared-root", lambda d: d["peer_example"].update(
            authority_root=d["local_installation"]["authority_root"]),
         "authority-root-shared-across-installations"),
        ("peer-local-writer", lambda d: d["peer_example"].update(
            registry_role="local-currentness-writer"),
         "peer-writer-jurisdiction-invalid"),
        ("shadow-authority", lambda d: d["remote_object_example"]["import"].update(
            mode="local-current-binding"), "remote-shadow-authority"),
        ("unbound-import", lambda d: d["remote_object_example"]["import"].update(
            home_observation_id=None), "remote-import-incomplete"),
    ]
    for name, mutate, reason in plants:
        candidate = copy.deepcopy(source)
        mutate(candidate)
        try:
            verify(candidate)
        except Refusal as exc:
            if str(exc) != reason:
                raise AssertionError(f"{name}: expected {reason}, got {exc}") from exc
        else:
            raise AssertionError(f"{name}: accepted")
    print(json.dumps({"status": "FEDERATED AUTHORITY ROOTS OK",
                      "local": result["local"], "peer": result["peer"],
                      "bridges": result["bridges"], "plants": len(plants)},
                     sort_keys=True))


if __name__ == "__main__":
    self_test()
