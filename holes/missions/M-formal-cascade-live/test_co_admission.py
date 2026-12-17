#!/usr/bin/env python3

import hashlib
import json
import tempfile
import unittest
from pathlib import Path

from co_admission import SCHEMA, construct


class CoAdmissionTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.source = Path(self.tmp.name) / "source.txt"
        self.source.write_text("operator statement\n")
        self.pin = {"path": str(self.source),
                    "sha256": hashlib.sha256(self.source.read_bytes()).hexdigest()}

    def tearDown(self):
        self.tmp.cleanup()

    def request(self):
        return {"schema": SCHEMA,
                "mission": {"id": "mission/M-example", "source": self.pin},
                "hole": {"id": "hole/requested-example", "source": self.pin},
                "benefit": {"id": "benefit/inspectable-work",
                            "beneficiary": "population/collaborators",
                            "gain": "can inspect why the work was admitted",
                            "mechanism": "retain the access and benefit witnesses",
                            "standing": "hypothesised", "source": self.pin}}

    def test_constructs_both_relations_deterministically_without_admitting(self):
        first = construct(self.request())
        second = construct(self.request())
        self.assertEqual(first, second)
        self.assertEqual("constructed", first["status"])
        self.assertEqual("ready-for-independent-review", first["decision"])
        self.assertEqual(["hole/accesses-mission", "mission/serves-benefit"],
                         [r["type"] for r in first["relation_proposals"]])
        self.assertIn("admission-approved", first["non_claims"])

    def test_missing_mechanism_is_a_typed_refusal(self):
        request = self.request()
        request["benefit"]["mechanism"] = ""
        result = construct(request)
        self.assertEqual("refused", result["status"])
        self.assertIn("benefit.mechanism", result["missing"])
        self.assertEqual("not-ready-for-review", result["decision"])

    def test_changed_source_is_refused(self):
        request = self.request()
        self.source.write_text("changed after pin\n")
        result = construct(request)
        self.assertEqual("refused", result["status"])
        self.assertTrue(all(p["reason"] == "source-digest-mismatch" for p in result["problems"]))

    def test_unknown_standing_is_refused(self):
        request = self.request()
        request["benefit"]["standing"] = "definitely-good"
        result = construct(request)
        self.assertEqual("refused", result["status"])
        self.assertEqual("unknown-standing", result["problems"][-1]["reason"])


if __name__ == "__main__":
    unittest.main()
