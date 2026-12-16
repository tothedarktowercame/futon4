#!/usr/bin/env python3
"""Offline falsifiers for the Cascade Live design-language fixture.

Lean remains the authority for `IsCascade`.  This small mutation runner mirrors
its four finite construction obligations and the argument/design closure so a
malformed fixture receives a named refusal before any runtime harness exists.
"""

from __future__ import annotations

import copy
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent


def load(name: str) -> dict:
    return json.loads((HERE / name).read_text())


def violations(argument: dict, design: dict) -> set[str]:
    out: set[str] = set()
    squares = argument["squares"]
    by_id = {square["id"]: square for square in squares}
    if len(by_id) != len(squares):
        out.add("duplicate-square-id")

    makers: dict[str, list[str]] = {}
    for square in squares:
        for particular in square["then"]:
            makers.setdefault(particular, []).append(square["id"])
    if any(len(ids) != 1 for ids in makers.values()):
        out.add("one-maker")

    situation = set(argument["situation"])
    edges: set[tuple[str, str]] = set()
    for square in squares:
        required = set(square["if"] + square["however"] + square["because"])
        for particular in required - situation:
            sources = [source for source in makers.get(particular, [])
                       if source != square["id"]]
            if not sources:
                out.add("supplied-corner")
            edges.update((source, square["id"]) for source in sources)

    visiting: set[str] = set()
    visited: set[str] = set()

    def visit(node: str) -> bool:
        if node in visiting:
            return True
        if node in visited:
            return False
        visiting.add(node)
        cyclic = any(visit(target) for source, target in edges if source == node)
        visiting.remove(node)
        visited.add(node)
        return cyclic

    if any(visit(node) for node in by_id):
        out.add("acyclic")

    if by_id:
        undirected = {(a, b) for a, b in edges} | {(b, a) for a, b in edges}
        reached = {next(iter(by_id))}
        changed = True
        while changed:
            changed = False
            for source, target in undirected:
                if source in reached and target not in reached:
                    reached.add(target)
                    changed = True
        if reached != set(by_id):
            out.add("connected")

    declared_joins = {
        (join["from"], join["to"], join["corner"], join["particular"])
        for join in argument["joins"]
    }
    derived_joins = set()
    for source, target in edges:
        for corner in ("if", "however", "because"):
            for particular in set(by_id[source]["then"]) & set(by_id[target][corner]):
                derived_joins.add((source, target, corner, particular))
    if declared_joins != derived_joins:
        out.add("named-joins")

    contracts = design["contracts"]
    square_refs = [contract["square"] for contract in contracts]
    contract_ids = [contract["design_contract"] for contract in contracts]
    if len(square_refs) != len(set(square_refs)) or set(square_refs) != set(by_id):
        out.add("argument-to-contract")
    if len(contract_ids) != len(set(contract_ids)):
        out.add("contract-to-argument")
    for contract in contracts:
        square = by_id.get(contract["square"])
        if square is None or square["then"] != [contract["argument_yield"]]:
            out.add("yield-contract-binding")
        if not contract.get("live_data_required"):
            out.add("live-data-schema")
    contract_by_id = {contract["design_contract"]: contract for contract in contracts}
    projector = contract_by_id.get("evidence-projector", {})
    if set(projector.get("use_contract", [])) != {
            "subject binding", "currency check", "projection receipt",
            "changed-or-confirmed predicate"}:
        out.add("use-contract")
    observation = contract_by_id.get("inhabitation-observation", {})
    if observation.get("surface_standing") != [
            "stored", "consulted", "decision-relevant", "effective", "beneficial"]:
        out.add("surface-standing")
    if not observation.get("disengagement"):
        out.add("surface-disengagement")
    return out


def expect(label: str, argument: dict, design: dict, named: str) -> None:
    found = violations(argument, design)
    if named not in found:
        raise AssertionError(f"{label}: expected {named}, got {sorted(found)}")


def main() -> None:
    argument = load("argument-cascade-v1.json")
    design = load("design-language-v1.json")
    assert violations(argument, design) == set(), violations(argument, design)

    bad = copy.deepcopy(argument)
    bad["squares"][2]["then"] = ["evidence-boundary"]
    expect("duplicate maker", bad, design, "one-maker")

    bad = copy.deepcopy(argument)
    bad["situation"].remove("fast-execution")
    expect("unsupplied corner", bad, design, "supplied-corner")

    bad = copy.deepcopy(argument)
    bad["squares"][0]["because"] = ["capability-route"]
    expect("cycle", bad, design, "acyclic")

    bad = copy.deepcopy(argument)
    bad["squares"][5]["because"] = ["fast-execution"]
    expect("disconnected bag", bad, design, "connected")

    bad = copy.deepcopy(argument)
    bad["joins"].pop()
    expect("unnamed join", bad, design, "named-joins")

    bad_design = copy.deepcopy(design)
    bad_design["contracts"].pop()
    expect("unused argument yield", argument, bad_design, "argument-to-contract")

    bad_design = copy.deepcopy(design)
    bad_design["contracts"][1]["argument_yield"] = "correspondence-registry"
    expect("misbound yield", argument, bad_design, "yield-contract-binding")

    bad_design = copy.deepcopy(design)
    bad_design["contracts"][0]["live_data_required"] = []
    expect("empty live schema", argument, bad_design, "live-data-schema")

    bad_design = copy.deepcopy(design)
    bad_design["contracts"][1]["use_contract"].remove("projection receipt")
    expect("stored but never consumed", argument, bad_design, "use-contract")

    bad_design = copy.deepcopy(design)
    del bad_design["contracts"][4]["disengagement"]
    expect("surface cannot disengage", argument, bad_design, "surface-disengagement")

    print("DESIGN LANGUAGE VERIFY OK conforming=1 adversarial=10")


if __name__ == "__main__":
    main()
