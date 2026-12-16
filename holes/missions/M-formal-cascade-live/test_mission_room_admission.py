import unittest

from cascade_registry import SCHEMA
from mission_room_admission import compile_events


class AdmissionTest(unittest.TestCase):
    def base(self):
        return [
            {"schema": SCHEMA, "event_id": "h", "kind": "node-registered",
             "node_id": "hall/futon", "node_kind": "hall", "title": "FUTON"},
        ]

    def test_holds_compiles_typed_room_address_and_offer(self):
        events, refusals = compile_events(self.base(), [{"mission": "M-diagramprover", "card": "K4",
                                                         "verdict": "HOLDS", "note": "proof before credit"}])
        self.assertFalse(refusals)
        self.assertTrue(any(row.get("address") == "F 2.10" for row in events))
        offer = next(row for row in events if row.get("relation_type") == "offers-mission")
        self.assertEqual(["room/capability-k4"], offer["sources"])
        self.assertEqual(["mission/M-diagramprover"], offer["targets"])

    def test_non_holds_is_a_typed_refusal(self):
        _events, refusals = compile_events(self.base(), [{"mission": "M-x", "card": "K4",
                                                          "verdict": "PARTIAL"}])
        self.assertEqual("classification-not-holds", refusals[0]["reason"])

    def test_reviewer_corrections_are_admission_inputs(self):
        readings = [
            {"mission": "M-quote", "card": "K4", "verdict": "QUOTE",
             "better-quote": "checked result"},
            {"mission": "M-card", "card": "K10", "verdict": "CARD",
             "better-card": "K1a", "better-quote": "typed failure"},
        ]
        events, refusals = compile_events(self.base(), readings)
        self.assertFalse(refusals)
        offers = {row["targets"][0]: row["sources"][0] for row in events
                  if row.get("relation_type") == "offers-mission"}
        self.assertEqual("room/capability-k4", offers["mission/M-quote"])
        self.assertEqual("room/capability-k1a", offers["mission/M-card"])


if __name__ == "__main__":
    unittest.main()
