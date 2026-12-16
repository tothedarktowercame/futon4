#!/usr/bin/env python3
"""Verify interpersonal benefit certificates without equating contact with gain."""

from __future__ import annotations

import copy
import hashlib
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
CERTIFICATE = HERE / "tc-exchange-benefit-v1.json"


class Refusal(ValueError):
    pass


def sha256(path: str) -> str:
    candidate = Path(path)
    if not candidate.is_file() or candidate.is_symlink():
        raise Refusal("source-holder-invalid")
    return hashlib.sha256(candidate.read_bytes()).hexdigest()


def verify(data: dict) -> dict:
    if data.get("schema") != "futon.cascade-live/exchange-benefit-certificate-v1":
        raise Refusal("schema-invalid")
    parties = data.get("parties", [])
    if len(parties) < 2 or len({p.get("role") for p in parties}) != len(parties):
        raise Refusal("exchange-needs-distinct-party-roles")
    contract = data.get("exchange_contract", {})
    required_contract = ("contributions", "expected_capability_changes", "required_evidence",
                         "mutuality_rule")
    if any(not contract.get(key) for key in required_contract):
        raise Refusal("exchange-contract-incomplete")
    if contract.get("interaction_is_not_sufficient") is not True:
        raise Refusal("interaction-mistaken-for-benefit")
    formal = data.get("formal_holder", {})
    if sha256(formal.get("benefit_shape_path", "")) != formal.get("benefit_shape_sha256"):
        raise Refusal("formal-holder-digest-mismatch")
    for holder in data.get("source_holders", []):
        if sha256(holder.get("path", "")) != holder.get("sha256"):
            raise Refusal("source-holder-digest-mismatch")
    claim = data.get("claim", {})
    observations = data.get("observations", {})
    standing = claim.get("standing")
    if standing not in {"remote", "proposed", "partly-observed", "observed", "contested"}:
        raise Refusal("standing-invalid")
    filled = [p for p in parties if p.get("holder")]
    gains = observations.get("capability_before_after", [])
    harms = observations.get("harm_assessments", [])
    exchange_id = observations.get("exchange_id")
    if standing == "remote":
        if filled or exchange_id or observations.get("events") or gains or harms:
            raise Refusal("remote-claim-has-observation")
    if standing == "observed":
        if len(filled) != len(parties) or not exchange_id or len(gains) != len(parties):
            raise Refusal("observed-exchange-evidence-incomplete")
        gain_holders = {row.get("holder") for row in gains if row.get("strict_gain") is True}
        if gain_holders != {p["holder"] for p in parties}:
            raise Refusal("mutual-gain-not-evidenced")
        if {row.get("holder") for row in harms} != {p["holder"] for p in parties}:
            raise Refusal("harm-assessment-incomplete")
    projection = data.get("projection", {})
    if projection.get("benefit_badge") != standing:
        raise Refusal("projection-standing-mismatch")
    if standing == "remote" and projection.get("admission") != "not-admitted":
        raise Refusal("remote-exchange-admitted")
    return {"certificate": data["certificate_id"], "standing": standing,
            "party_roles": len(parties), "observed_parties": len(filled)}


def self_test() -> None:
    source = json.loads(CERTIFICATE.read_text())
    result = verify(source)
    plants = [
        ("one-party", lambda d: d.update(parties=d["parties"][:1]),
         "exchange-needs-distinct-party-roles"),
        ("contact-is-benefit", lambda d: d["exchange_contract"].update(interaction_is_not_sufficient=False),
         "interaction-mistaken-for-benefit"),
        ("remote-with-event", lambda d: d["observations"].update(exchange_id="exchange/fake"),
         "remote-claim-has-observation"),
        ("false-observed", lambda d: (d["claim"].update(standing="observed"),
                                      d["projection"].update(benefit_badge="observed")),
         "observed-exchange-evidence-incomplete"),
        ("remote-admitted", lambda d: d["projection"].update(admission="admitted"),
         "remote-exchange-admitted"),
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
    print("EXCHANGE BENEFIT VERIFY OK "
          f"standing={result['standing']} party-roles={result['party_roles']} "
          f"observed-parties={result['observed_parties']} plants={len(plants)}")


if __name__ == "__main__":
    self_test()
