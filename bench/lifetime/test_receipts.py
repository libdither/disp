"""Regressions for the off-line bill and state checks. No compiler or runner required."""

import unittest
from copy import deepcopy

from audit import EVIDENCE, compare_record, rows, verify_record
from episodes import IMAGES, exam
from measure import read


class ReceiptTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        data = read(EVIDENCE)
        cls.original = data["agent"]
        cls.cases = exam()
        cls.start = {"agent": IMAGES["agent"]}
        cls.cache = {"machine": cls.original["machine"]}
        verify_record(cls.cache, cls.original, cls.cases, cls.start)

    def test_bill(self):
        first = rows(self.original, "change", "agent")[0]["steps"]
        self.assertEqual(len(first), 5 + len(self.cases["change"][0].sizes))
        for index in range(len(first)):
            with self.subTest(index=index):
                bad = deepcopy(self.original)
                rows(bad, "change", "agent")[0]["steps"][index] += 1
                with self.assertRaises(ValueError):
                    verify_record(self.cache.copy(), bad, self.cases, self.start)

    def test_phase_count(self):
        for i, delta in [(0, -1), (2, 1)]:
            bad = deepcopy(self.original)
            bill = rows(bad, "change", "agent")[i]["steps"]
            bill[:] = bill[:-1] if delta < 0 else bill + [1]
            with self.assertRaises(ValueError):
                verify_record(self.cache.copy(), bad, self.cases, self.start)

    def test_last_successor(self):
        # A valid earlier image can go undetected if checks only inspect the next action.
        bad = deepcopy(self.original)
        rows(bad, "change", "agent")[-1]["state"] = self.start["agent"].hex()
        with self.assertRaisesRegex(ValueError, "successor differs"):
            verify_record({"machine": bad["machine"]}, bad, self.cases, self.start)

    def test_replay(self):
        fresh = deepcopy(self.original)
        reply = rows(fresh, "short", "agent")[-1]
        reply["command_ns"] += 1
        fresh["commands_ns"] += 1
        compare_record(self.original, fresh, "agent")
        reply["steps"][3] += 1
        with self.assertRaisesRegex(ValueError, "different computation"):
            compare_record(self.original, fresh, "agent")


if __name__ == "__main__":
    unittest.main()
