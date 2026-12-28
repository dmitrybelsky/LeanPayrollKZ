"""P73/P74. Public rules and signed package, synthetic data only."""

from copy import deepcopy
from primary_evidence import add_primary, set_mapping
import unittest
from test_p45_p57 import rule
from test_p58_p71 import control_pair
from test_p59_p66 import YEARS, review, inventory


class Mandatory(unittest.TestCase):
    def test_even_identical_execution_and_policy_must_use_the_catalogue(self):
        for y in YEARS:
            for change in [
                dict(code="NONEXISTENT"),
                dict(version="retired"),
                dict(stage="P57"),
                dict(thresholdKZT=1),
            ]:
                q = control_pair(y)
                for r in [q["policy"]["required"][0], q["controls"]["executions"][0]]:
                    r.update(change)
                q["manifest"]["inputs"]["P57"] = "e" * 64
                with self.subTest(y=y, change=change):
                    self.assertIn("V001", rule("runReadiness", **q)["issues"])
            q = review(y)
            q["plan"]["checks"][0].update(version="future")
            with self.assertRaises(ValueError):
                rule("controlReview", **q)

    def test_non_cash_threshold_is_immutable_in_execution(self):
        q = control_pair(2027)
        r = q["policy"]["required"][0]
        r.update(code="C043", stage="P57", thresholdBps=500)
        q["manifest"]["inputs"]["P57"] = "e" * 64
        run = q["controls"]["executions"][0]
        run.update(r)
        self.assertTrue(rule("runReadiness", **q)["ready"])
        run.update(thresholdBps=501)
        self.assertFalse(rule("runReadiness", **q)["ready"])

    def test_missing_zero_and_debt_are_different(self):
        for y in YEARS:
            q = review(y)
            x = q["plan"]["checks"][0]
            x.update(rule="C028")
            for kind, money in [
                ("noNet", {}),
                ("unexplainedNet", {"net": 0}),
                (
                    "unexplainedNet",
                    dict(gross=10, net=0, advance=11, withheld=0, reason="advance"),
                ),
                (
                    "unexplainedNet",
                    dict(gross=10, net=0, advance=0, withheld=10, reason="advance"),
                ),
            ]:
                x.update(fact=dict(money=money))
                out = rule("controlReview", **q)
                self.assertFalse(out["matched"])
                self.assertEqual(out["signals"][0]["finding"]["kind"], kind)
            for gross, advance, withheld, reason in [
                (0, 0, 0, "noAccrual"),
                (10, 10, 0, "advance"),
                (10, 0, 10, "withholding"),
                (10, 5, 5, "combined"),
            ]:
                x.update(
                    fact=dict(
                        money=dict(
                            gross=gross,
                            net=0,
                            advance=advance,
                            withheld=withheld,
                            reason=reason,
                        )
                    )
                )
                self.assertTrue(rule("controlReview", **q)["matched"])
            q["runs"][0]["owner"] = "other"
            self.assertFalse(rule("controlReview", **q)["matched"])

    def test_each_change_has_monthly_source_and_result_even_if_total_zero(self):
        for y in YEARS:
            q = review(y)
            x = q["plan"]["checks"][0]
            x.update(rule="V009", entry=dict(first=(y - 1) * 100 + 12))
            effects = [
                dict(
                    month=m,
                    change="L",
                    document="M",
                    result=str(m),
                    before=10,
                    after=a,
                    expectedDelta=a - 10,
                )
                for m, a in [
                    ((y - 1) * 100 + 12, 15),
                    (y * 100 + 1, 10),
                    (y * 100 + 2, 5),
                ]
            ]
            effects[1]["reason"] = "no hours"
            x["fact"] = dict(delta=0, effects=effects, reason="offset")
            x["entry"]["results"] = [
                dict(id=e["result"], person="P", contract="C", department="D", **e)
                for e in effects
            ]
            self.assertTrue(rule("controlReview", **q)["matched"])
            for edit in [
                lambda f: f["effects"][0].update(result="fake"),
                lambda f: f["effects"][0].update(contract="wrong"),
                lambda f: f.update(delta=1),
                lambda f: f["effects"].pop(1),
                lambda f: f["effects"][1].pop("reason"),
                lambda f: f["effects"][2].update(expectedDelta=5),
                lambda f: f["effects"][0].update(change="other"),
                lambda f: f["effects"][1].update(month=y * 100 + 2),
                lambda f: f["effects"][0].pop("result"),
                lambda f: f.update(delta=1, effects=[]),
            ]:
                bad = deepcopy(q)
                edit(bad["plan"]["checks"][0]["fact"])
                self.assertFalse(rule("controlReview", **bad)["matched"])

    def test_warning_priority_cannot_hide_absent_evidence(self):
        for code, fact in [("C028", dict(money={})), ("V009", dict(delta=1))]:
            q = review(2026)
            q["plan"]["checks"][0].update(rule=code, fact=fact, priority="P3")
            q["runs"][0].update(result="signal")
            self.assertFalse(rule("controlReview", **q)["matched"])


class Inventory(unittest.TestCase):
    def test_agreement_of_copies_does_not_verify_total(self):
        for y in YEARS:
            q = inventory(y)
            for side in q.values():
                side["payroll"][0]["gross"] = 1000000
            out = rule("inventoryCheck", **q)
            self.assertFalse(out["matched"])
            self.assertEqual(out["issues"][0]["code"], "registerMismatch")
            for side in q.values():
                side["payroll"][0]["gross"] = 10
                side["registers"].append(dict(side["registers"][0], id="R2", value=-5))
                side["registers"].append(dict(side["registers"][0], id="R3", value=5))
            self.assertTrue(rule("inventoryCheck", **q)["matched"])
            for side in q.values():
                side["registers"][-1].update(contract="C2")
            self.assertFalse(rule("inventoryCheck", **q)["matched"])

    def test_cross_release_needs_total_bijective_mapping(self):
        for y in YEARS:
            q = inventory(y)
            c = q["control"]
            prev = c["previous"]
            prev.update(base="old", release="2", mapping="x")
            with self.assertRaisesRegex(ValueError, "mappingRequired"):
                rule("inventoryCheck", **q)
            set_mapping(c)
            self.assertTrue(rule("inventoryCheck", **q)["matched"])
            for edit in [
                lambda m: m.update(toBase="wrong"),
                lambda m: m["links"].clear(),
                lambda m: m["links"].extend(m["links"][:]),
                lambda m: m["links"][0]["old"].update(person="other"),
                lambda m: m["links"][0]["new"].update(id="X"),
            ]:
                bad = deepcopy(q)
                edit(bad["control"]["previous"]["mapping"])
                with self.assertRaises(ValueError):
                    rule("inventoryCheck", **bad)


class Primary(unittest.TestCase):
    def test_january_2023_needs_2022_earnings_and_minutes_for_every_assignment(self):
        q = inventory(2023)
        for inv in q.values():
            inv["month"] = inv["documents"][0]["month"] = 202301
            inv["t13"][0]["date"] = 20230110
            add_primary(inv)
            inv["average"][0].update(
                month=202201, earnings=5000000, minutes=6540, reason="worked"
            )
        q["control"]["previous"]["month"] = 202212
        self.assertTrue(rule("inventoryCheck", **q)["matched"])
        for side in ("source", "target", "repeat"):
            q[side]["average"][0]["earnings"] += 1
        self.assertFalse(rule("inventoryCheck", **q)["matched"])

    def test_twelve_prior_months_explicit_zero_and_signed_order_lines(self):
        for y in YEARS:
            q = inventory(y)
            for inv in q.values():
                add_primary(inv)
            self.assertTrue(rule("inventoryCheck", **q)["matched"])
            bad = deepcopy(q)
            for side in ("source", "target", "repeat"):
                bad[side]["average"].pop(4)
            self.assertFalse(rule("inventoryCheck", **bad)["matched"])
            for change in [
                lambda s: s["average"].pop(),
                lambda s: s["average"][0].pop("reason"),
                lambda s: s["average"][0].update(month=s["month"]),
                lambda s: s["orders"][0].update(value=15),
                lambda s: s["orders"][0].update(contract="C2"),
                lambda s: s["orders"][0].update(date=y * 10000 + 201 + 100),
            ]:
                bad = deepcopy(q)
                for side in bad.values():
                    change(side)
                with self.assertRaises(ValueError):
                    rule("inventoryCheck", **bad)
            q["repeat"]["average"].append(q["repeat"]["average"][0])
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)
