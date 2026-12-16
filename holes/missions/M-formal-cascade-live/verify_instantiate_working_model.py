#!/usr/bin/env python3
"""Verify all 14 declared Formal Cascade Live working-model criteria."""

from __future__ import annotations

import copy
import hashlib
import json
from pathlib import Path

import cascade_registry
from admission_guard import decide as admission_decide

HERE = Path(__file__).resolve().parent
MODEL = HERE / "instantiate-working-model-v1.json"


class Refusal(ValueError):
    pass


def digest(path: str) -> str | None:
    p = Path(path)
    return hashlib.sha256(p.read_bytes()).hexdigest() if p.is_file() else None


def verify(d: dict) -> list[str]:
    satisfied: list[str] = []
    registry = d["registry"]
    halls = registry["halls"]
    rooms = registry["rooms"]
    hall_ids = [x["id"] for x in halls]
    room_ids = [x["id"] for x in rooms]
    if len(hall_ids) != len(set(hall_ids)) or len(room_ids) != len(set(room_ids)):
        raise Refusal("criterion-1-registry-identity")
    admitted = {r for h in halls for r in h["rooms"]}
    if admitted != set(room_ids):
        raise Refusal("criterion-1-registry-enumeration")
    ledger_state = cascade_registry.replay(
        cascade_registry.read_events(HERE / registry["ledger"]))
    ledger_nodes = set(ledger_state["nodes"])
    if not set(hall_ids + room_ids).issubset(ledger_nodes):
        raise Refusal("criterion-1-registry-enumeration")
    satisfied.append("1-versioned-registry")
    if any(not r.get("completion_contract") or not r.get("evidence_holder") for r in rooms):
        raise Refusal("criterion-2-room-contract-holder")
    satisfied.append("2-room-contracts")

    delta = d["wm_correspondence_delta"]
    if delta["before"]["complete"] or delta["after"]["complete"]:
        raise Refusal("criterion-3-wm-false-completion")
    if delta["after"]["concrete_three_layer_denominator"] != "fail":
        raise Refusal("criterion-3-wm-residual-hidden")
    satisfied.append("3-wm-desynchronisation")
    changed = sorted(k for k in delta["before"] if delta["before"][k] != delta["after"][k])
    if changed != sorted(delta["changed_predicates"]) or digest(delta["checked_correspondence"]["receipt_path"]) != delta["checked_correspondence"]["receipt_sha256"]:
        raise Refusal("criterion-4-correspondence-delta")
    satisfied.append("4-checked-correspondence-delta")

    admissions = {x["id"]: x for x in d["admission_fixtures"]}
    unassessed = admissions["admission/unassessed-benefit"]
    if unassessed["decision"] != "refuse" or set(unassessed["reasons"]) != {"missing-beneficiary", "missing-causal-mechanism"}:
        raise Refusal("criterion-5-benefit-admission")
    satisfied.append("5-unassessed-benefit-visible")
    proposal = d["room_proposal"]
    if proposal["requested_state"] != "complete" or proposal["derived_state"] != "proposed" or not proposal.get("refusal"):
        raise Refusal("criterion-6-completion-by-say-so")
    satisfied.append("6-room-proposal-refusal")

    if d["harm_fixture"]["execution"] != "complete" or d["harm_fixture"]["benefit_standing"] not in {"contested", "unwarranted"}:
        raise Refusal("criterion-8-harm-separation")
    satisfied.append("8-completion-benefit-separated")
    axes = d["alignment_axes"]
    if set(axes["cost_counterfactual"]["unchanged"]) != {"harness_alignment", "problem_alignment", "benefit_alignment"}:
        raise Refusal("criterion-9-cost-axis-leak")
    satisfied.append("9-four-alignment-axes")

    hygiene = json.loads((HERE / d["hygiene_projection"]).read_text())
    by_id = {x["id"]: x for x in hygiene["components"]}
    if by_id["inbox-zero"]["use_receipt"] is not None or by_id["test-warrant-registry"]["use_receipt"] is not None:
        raise Refusal("criterion-10-uncovered-consumer-hidden")
    satisfied.append("10-hygiene-inhabitation")
    cadence = d["cadence_fixture"]
    if cadence["heartbeat"] != "fresh" or cadence["effective"] or cadence["beneficial"]:
        raise Refusal("criterion-11-heartbeat-promoted")
    satisfied.append("11-cadence-does-not-imply-effect")

    trace = d["technical_artifact_trace"]
    pins = [trace["design"], *trace["implementation_regions"], trace["validation"], trace["explanation"], trace["downstream_use"]]
    if any(digest(pin["path"]) != pin["sha256"] for pin in pins) or not trace["missing_arrows"]:
        raise Refusal("criterion-12-artifact-trace")
    satisfied.append("12-design-to-explanation-trace")
    transfer = d["transfer_fixture"]
    if transfer["later_unaided_observation"] is not None or transfer["standing"] != "exercise-observed-transfer-unknown" or transfer["population_claim"]:
        raise Refusal("criterion-13-transfer-overclaim")
    satisfied.append("13-exercise-vs-transfer")
    chain = d["bootstrap_chain"]
    if len(chain["steps"]) < 2 or chain["probability"] is not None or chain["general_tipping_point_claim"]:
        raise Refusal("criterion-14-bootstrap-overclaim")
    satisfied.append("14-finite-bootstrap-chain")

    channel = d["operator_turn_channel"]
    if channel["with_channel"] == channel["without_channel"] or "not a claim" not in channel["scope"]:
        raise Refusal("operator-turn-channel-no-movement-or-scope")
    admission_decisions = {k: v["decision"] for k, v in admissions.items()}
    for example in d["dispatch_examples"]:
        decision, _ = admission_decide(
            mutating=example["mutating"], certificate_id=example.get("certificate"),
            admission_decisions=admission_decisions)
        if decision != example["decision"]:
            raise Refusal("dispatch-does-not-consult-certificate")
    satisfied.append("7-render-and-dispatch-provenance")
    return sorted(satisfied, key=lambda x: int(x.split("-", 1)[0]))


def self_test() -> None:
    source = json.loads(MODEL.read_text())
    criteria = verify(source)
    plants = [
        ("duplicate-room", lambda d: d["registry"]["rooms"].append(copy.deepcopy(d["registry"]["rooms"][0])), "criterion-1-registry-identity"),
        ("room-without-contract", lambda d: d["registry"]["rooms"][0].update(completion_contract=""), "criterion-2-room-contract-holder"),
        ("wm-false-complete", lambda d: d["wm_correspondence_delta"]["after"].update(complete=True), "criterion-3-wm-false-completion"),
        ("delta-overreach", lambda d: d["wm_correspondence_delta"]["changed_predicates"].append("complete"), "criterion-4-correspondence-delta"),
        ("benefit-auto-admit", lambda d: d["admission_fixtures"][0].update(decision="allow"), "criterion-5-benefit-admission"),
        ("proposal-completes", lambda d: d["room_proposal"].update(derived_state="complete"), "criterion-6-completion-by-say-so"),
        ("harm-laudered", lambda d: d["harm_fixture"].update(benefit_standing="beneficial"), "criterion-8-harm-separation"),
        ("cost-leaks", lambda d: d["alignment_axes"]["cost_counterfactual"]["unchanged"].remove("benefit_alignment"), "criterion-9-cost-axis-leak"),
        ("heartbeat-effect", lambda d: d["cadence_fixture"].update(effective=True), "criterion-11-heartbeat-promoted"),
        ("trace-pin", lambda d: d["technical_artifact_trace"]["design"].update(sha256="0" * 64), "criterion-12-artifact-trace"),
        ("assisted-is-transfer", lambda d: d["transfer_fixture"].update(standing="transferred"), "criterion-13-transfer-overclaim"),
        ("bootstrap-probability", lambda d: d["bootstrap_chain"].update(probability=0.9), "criterion-14-bootstrap-overclaim"),
        ("turn-no-movement", lambda d: d["operator_turn_channel"].update(with_channel=d["operator_turn_channel"]["without_channel"]), "operator-turn-channel-no-movement-or-scope"),
        ("dispatch-without-cert", lambda d: d["dispatch_examples"][0].update(decision="allow"), "dispatch-does-not-consult-certificate")
    ]
    for name, mutate, reason in plants:
        candidate = copy.deepcopy(source); mutate(candidate)
        try:
            verify(candidate)
        except Refusal as exc:
            if str(exc) != reason:
                raise AssertionError(f"{name}: expected {reason}, got {exc}") from exc
        else:
            raise AssertionError(f"{name}: accepted")
    print(f"INSTANTIATE WORKING MODEL OK criteria={len(criteria)}/14 plants={len(plants)}")
    for item in criteria:
        print(item)


if __name__ == "__main__":
    self_test()
