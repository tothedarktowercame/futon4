#!/usr/bin/env python3
"""Verify service federation under one installation-level authority."""

from __future__ import annotations

import copy
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
CONTRACT = HERE / "native-futon-federation-v1.json"


class Refusal(ValueError):
    pass


def verify(data: dict) -> dict:
    if data.get("schema") != "futon.cascade-live/native-futon-federation-v1":
        raise Refusal("schema-invalid")
    installation = data.get("installation", {})
    if not installation.get("installation_id") or not installation.get("authority_manifest"):
        raise Refusal("installation-authority-missing")
    if installation.get("currentness_registry") != "cascade-live/local":
        raise Refusal("currentness-jurisdiction-invalid")
    delegates = data.get("component_delegations", [])
    ids = [row.get("component_id") for row in delegates]
    if not delegates or None in ids or len(ids) != len(set(ids)):
        raise Refusal("component-delegation-identity-invalid")
    for row in delegates:
        if not row.get("namespaces") or row.get("authority_kind") not in {
                "typed-holder-producer", "typed-event-producer"}:
            raise Refusal("component-delegation-incomplete")
        if row.get("may_set_installation_currentness") is not False:
            raise Refusal("component-shadow-currentness")
    envelope = data.get("federation_envelope", {})
    required = set(envelope.get("required_fields", []))
    needed = {"home-installation-id", "producer-component-id", "object-id", "schema-id",
              "revision", "content-digest", "home-observation-id"}
    if required != needed:
        raise Refusal("federation-envelope-incomplete")
    local_adds = set(envelope.get("local_import_adds", []))
    if local_adds != {"local-import-observation-id", "local-trust-decision"}:
        raise Refusal("local-import-jurisdiction-incomplete")
    example = data.get("example", {})
    if example.get("producer_component_id") not in set(ids):
        raise Refusal("example-producer-undelegated")
    if example.get("home_installation_id") != installation["installation_id"]:
        raise Refusal("example-installation-mismatch")
    if example.get("currentness_decided_by") != installation["currentness_registry"]:
        raise Refusal("example-shadow-currentness")
    return {"installation": installation["installation_id"], "delegates": len(delegates),
            "envelope_fields": len(required)}


def self_test() -> None:
    source = json.loads(CONTRACT.read_text())
    result = verify(source)
    plants = [
        ("duplicate-component", lambda d: d["component_delegations"].append(
            copy.deepcopy(d["component_delegations"][0])),
         "component-delegation-identity-invalid"),
        ("component-currentness", lambda d: d["component_delegations"][0].update(
            may_set_installation_currentness=True), "component-shadow-currentness"),
        ("missing-home-observation", lambda d: d["federation_envelope"]["required_fields"].remove(
            "home-observation-id"), "federation-envelope-incomplete"),
        ("missing-local-trust", lambda d: d["federation_envelope"]["local_import_adds"].remove(
            "local-trust-decision"), "local-import-jurisdiction-incomplete"),
        ("runtime-decides-current", lambda d: d["example"].update(
            currentness_decided_by="futon1b/graph-memory"), "example-shadow-currentness"),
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
    print("NATIVE FUTON FEDERATION OK "
          f"installation={result['installation']} delegates={result['delegates']} "
          f"envelope-fields={result['envelope_fields']} plants={len(plants)}")


if __name__ == "__main__":
    self_test()
