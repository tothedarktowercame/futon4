#!/usr/bin/env python3
"""Derive room shape and colour on independent dependency axes."""

from __future__ import annotations

import copy
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent


def project(alignment: dict) -> dict:
    room = alignment["room"]
    missions = sorted({
        edge["to"] for edge in alignment.get("relations", [])
        if edge.get("type") == "room/offers-mission" and edge.get("from") == room["id"]
    })
    colours = {"conformant": "green", "nonconformant": "red-hatched",
               "check-failed": "amber", "unknown": "grey"}
    return {"room_id": room["id"], "shape": "diamond" if missions else "square",
            "colour": colours.get(room.get("standing"), "grey"),
            "missions": missions}


def self_test() -> None:
    alignment = json.loads((HERE / "wm-room-mission-benefit-v1.json").read_text())
    live = project(alignment)
    assert live == {
        "room_id": "room/wm-hazel-realignment",
        "shape": "diamond",
        "colour": "red-hatched",
        "missions": ["mission/M-formal-cascade-live@futon4"],
    }
    no_mission = copy.deepcopy(alignment)
    no_mission["relations"] = [edge for edge in no_mission["relations"]
                               if edge["type"] != "room/offers-mission"]
    assert project(no_mission)["shape"] == "square"
    assert project(no_mission)["colour"] == "red-hatched"
    conformant = copy.deepcopy(alignment)
    conformant["room"]["standing"] = "conformant"
    assert project(conformant)["shape"] == "diamond"
    assert project(conformant)["colour"] == "green"
    print("ROOM SPATIAL PROJECTION OK shape=diamond colour=red-hatched "
          "shape-colour-independence=2 drill-down=typed")


if __name__ == "__main__":
    self_test()
