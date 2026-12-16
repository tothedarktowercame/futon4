import unittest

from registry_substrate_bridge import project
from cascade_registry import SCHEMA


class BridgeTest(unittest.TestCase):
    def test_only_admitted_addressed_mission_is_projected(self):
        def event(event_id, kind, **fields):
            return {"schema": SCHEMA, "event_id": event_id, "kind": kind, **fields}
        rows = [
            event("h", "node-registered", node_id="hall/futon", node_kind="hall", title="FUTON"),
            event("r", "node-registered", node_id="room/k5", node_kind="room", title="Durable record"),
            event("m", "node-registered", node_id="mission/M-autoclock-in", node_kind="mission", title="Autoclock"),
            event("c", "relation-recorded", relation_id="rel/contains", relation_type="contains",
                  sources=["hall/futon"], targets=["room/k5"], rationale="admitted"),
            event("o", "relation-recorded", relation_id="rel/offers", relation_type="offers-mission",
                  sources=["room/k5"], targets=["mission/M-autoclock-in"], rationale="benefit K5"),
            event("a", "spatial-address-assigned", node_id="room/k5", hall_id="hall/futon",
                  hall_number=2, room_number=5, address="F 2.5", admission_basis="rel/contains"),
        ]
        projected = project(rows)
        self.assertEqual(2, len(projected))
        mission = next(row for row in projected if row["hx/type"].endswith("work-item→room"))
        self.assertEqual("M-autoclock-in", mission["hx/props"]["work-item/id"])
        self.assertEqual("F 2.5", mission["hx/props"]["hazel-room/futon-address"])
        self.assertEqual("cascade-live-registry", mission["hx/props"]["hazel-room/address-source"])


if __name__ == "__main__":
    unittest.main()
