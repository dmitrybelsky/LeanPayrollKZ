"""Independent case expectations in tiyn for payroll events."""
import unittest
from test_payroll import compute, facts


def row(month, gross=20000000, worked=20, norm=20):
    return dict(month=month, gross=gross, excluded=0, worked=worked, norm=norm, salary=20000000)


def request(*events):
    return dict(mode="benefits", week=5, hours=40, basis="day", confirmed=True,
                hired=202611, salary=22000000, indexSalary=0, history=[row(202611)],
                bonuses=[], events=list(events), absences=[], used=[], account=None)


def leave(start=20261214, days=7, granted=0):
    return {"leave": dict(id="L", start=start, days=days, granted=granted)}


def sick(start=20261201, days=3, name="S", missed=None):
    return {"sick": dict(id=name, start=start, days=days, certificate="doc-"+name,
                         injury=False, act="", missed=missed or [])}


def term(date=20261218, unused=7, reason="resignation"):
    return {"termination": dict(id="T", date=date, unused=unused, reason=reason)}


def account(wages=30000000):
    return dict(birthYear=1990, opening=facts()["opening"],
                months=[dict(month=202612, wages=wages, deduction="yes", advances=[])])


def avg():
    return {"average": dict(id="A", date=20261201)}


class Benefits(unittest.TestCase):
    def test_leave_skips_holiday_and_includes_weekend(self):
        r = compute(request(leave()))["events"][0]
        self.assertEqual((r["last"],r["due"],r["gross"]), (20261221,20261209,5000000))
        self.assertEqual(r["lines"][0]["units"],5)
        p = request(leave(granted=20261211))
        self.assertEqual(compute(p)["events"][0]["due"],20261217)

    def test_K32_same_certificate_two_caps(self):
        p = request(sick(20261231,6))
        p["history"] = [row(202611,13000000,1)]
        r = compute(p)["events"][0]
        self.assertEqual([x["amount"] for x in r["lines"]],[10812500,11732500])
        self.assertEqual(r["gross"],22545000)
        p["events"][0]["sick"]["injury"] = True
        self.assertEqual(compute(p),{"error":"missingInjuryAct"})
        p["events"][0]["sick"]["act"] = "injury-confirmed"
        self.assertEqual(compute(p)["events"][0]["gross"],26000000)

    def test_monthly_residual_and_overlap(self):
        p = request(sick(20261201,4),sick(20261207,4,"B"))
        p["used"] = [[202612,5000000]]
        self.assertEqual([e["gross"] for e in compute(p)["events"]],[4000000,1812500])
        p["events"][1]["sick"]["start"] = 20261204
        self.assertEqual(compute(p),{"error":"duplicateAbsence"})

    def test_K04_K05_overlap(self):
        p = request(sick(20261201,3))
        p["absences"]=[20261201,20261202,20261203]
        self.assertEqual(compute(p)["events"][0]["gross"],0)
        p = request(leave(), sick(20261214,3))
        self.assertEqual(compute(p)["events"][1]["gross"],0)

    def test_K16_sick_shift_and_summed_leave(self):
        p = request(sick(missed=[[20261201,720],[20261202,720],[20261203,720]]))
        p.update(basis="summed",history=[row(202611,32000000,9600,9600)])
        self.assertEqual(compute(p)["events"][0]["gross"],7200000)
        p["events"] = [leave()]
        # 1976 hours in the balance, 353 calendar days excluding holidays.
        self.assertEqual(compute(p)["events"][0]["gross"],round(200000*1976*7/353))

    def test_K37_termination(self):
        p = request(term(20260826))
        p.update(history=[row(202607)],hired=202607)
        r = compute(p)["events"][0]
        self.assertEqual((r["due"], r["gross"]),(20260831,5000000))
        p["week"] = 6
        self.assertEqual(compute(p)["events"][0]["due"],20260829)

    def test_K03_no_implicit_cutoff(self):
        self.assertEqual(compute(request(sick(20261217,5),term())),{"error":"postTerminationReview"})

    def test_short_history_and_fallback(self):
        p = request(avg())
        p["history"][0].update(gross=25000000,excluded=5000000)
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1000000)
        p["history"]=[]
        self.assertEqual(compute(p),{"error":"missingHistory"})
        p["hired"]=202612
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1000000)
        p.update(hired=202510,history=[row(202510),row(202511)] +
                 [row(202512,0,0)] + [row(202600+i,0,0) for i in range(1,12)])
        self.assertEqual(compute(p)["events"][0]["average"]["source"],"previous")

    def test_K33_bonus_and_raise(self):
        p=request(avg())
        p.update(hired=202609,history=[row(202609),row(202610),row(202611)],
                 bonuses=[dict(id="Q",kind="quarter",first=202609,paid=202611,amount=9000000)])
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1150000)
        p["indexSalary"]=22000000
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1265000)
        p["bonuses"] *= 2
        self.assertEqual(compute(p),{"error":"invalidBonus"})

    def test_T15_net_advance_retry_conflict_and_overpayment(self):
        p=request(avg())
        p["account"]=account()
        payments=p["account"]["months"][0]["advances"]
        payments.extend([["P1",10000000],["P1",10000000]])
        result=compute(p)["settlements"][0]
        self.assertEqual((result["slip"]["net"],result["due"]), (25057500,15057500))
        payments.append(["P2",20000000])
        result=compute(p)["settlements"][0]
        self.assertEqual((result["due"],result["overpaid"]),(0,4942500))
        payments.append(["P2",1])
        self.assertEqual(compute(p),{"error":"conflictingAdvance"})

    def test_final_pay_with_unused_leave(self):
        p=request(term())
        p["account"]=account(20000000)
        r=compute(p)
        self.assertEqual(r["settlements"][0]["slip"]["gross"],25000000)
        self.assertEqual(r["events"][0]["due"],20261223)

    def test_malformed_sources(self):
        for change, expected in [
            ({"confirmed":False},"unconfirmed"),
            ({"history":[row(202611)]*2},"invalidHistory"),
            ({"events":[sick(),sick()]},"duplicateEvent"),
            ({"events":[term(reason="unknown")]},"terminationReview"),
            ({"events":[leave(20271230,10)]},"calendarExhausted"),
        ]:
            p=request(avg())
            p.update(change)
            self.assertEqual(compute(p),{"error":expected})

    def test_K44_seasonal_specific_amount(self):
        p = request(term(date=20261211, unused=0, reason="seasonalReduction"))
        r = compute(p)["events"][0]
        self.assertEqual(r["severance"],9000000)
        p["events"][0]["termination"]["reason"] = "reduction"
        self.assertEqual(compute(p)["events"][0]["severance"],17000000)
        p["account"] = account()
        self.assertEqual(compute(p),{"error":"specialTaxReview"})

    def test_T16_monthly_split_and_reset(self):
        p=request(leave(20261230,4))
        p["account"]=account(20000000)
        p["account"]["months"].append(dict(month=202701,wages=10000000,deduction="no",advances=[]))
        r=compute(p)
        self.assertEqual(r["events"][0]["last"],20270104)
        self.assertEqual([item["benefits"] for item in r["settlements"]],[2000000,0])
        jan=r["settlements"][1]["slip"]
        self.assertEqual(jan["closing"]["taxable"],jan["taxable"])

    def test_confirmed_advances_cannot_repeat_between_months(self):
        p=request(avg())
        p["account"]=account()
        p["account"]["months"][0]["advances"]=[["a",1000000]]
        p["account"]["months"].append(dict(month=202701,wages=10000000,deduction="no",
                                           advances=[["a",1000000]]))
        self.assertEqual(compute(p),{"error":"conflictingAdvance"})


class CombinedClose(unittest.TestCase):
    def example(self):
        from test_period import period
        p=period()
        p.update(termination=20261218,close=False)
        p["shifts"]=[s for s in p["shifts"] if s["date"]<=p["termination"]]
        p["shifts"][0]["stop"]+=60
        b=request(term())
        b.update(basis="summed",history=[row(202611,32000000,9600,9600)])
        return dict(mode="close",period=p,benefits=b,advances=[[202612,[["P1",5000000]]]])

    def test_T16_early_close_includes_overtime_and_unused_days(self):
        data=self.example()
        r=compute(data)
        self.assertEqual(r["time"]["overtime"],60)
        self.assertTrue(r["time"]["closed"])
        self.assertEqual(r["time"]["months"][0]["overtimePremium"],100000)
        final=r["settlements"][0]
        self.assertEqual(final["slip"]["gross"], 21100000+round(200000*1976*7/353))
        self.assertEqual(final["due"],final["slip"]["net"]-5000000)
        self.assertEqual(final["slip"]["worked_minutes"],13*480+60)

    def test_no_double_pay_for_absence(self):
        data=self.example()
        data["benefits"]["events"].insert(0,leave(20261201,3))
        self.assertEqual(compute(data),{"error":"workedDuringAbsence"})
        data=self.example()
        data["benefits"]["events"][0]["termination"]["date"]-=1
        self.assertEqual(compute(data),{"error":"terminationMismatch"})


class AdvancePlan(unittest.TestCase):
    def test_rule_and_pending_amount(self):
        p = dict(mode="advance", approvedNet=25057500, paid=[["P",2000000],["P",2000000]],
                 confirmed=True, rule=dict(fixed=10000000))
        self.assertEqual(compute(p)["proposed"],8000000)
        p["rule"] = dict(percent=4000)
        self.assertEqual(compute(p)["proposed"],8023000)
        p["rule"] = dict(worked=dict(actual=4800,scheduled=9600))
        self.assertEqual(compute(p)["proposed"],10528750)
        p["paid"] = [["P",15000000]]
        self.assertEqual(compute(p)["proposed"],0)
        self.assertEqual(compute(p)["abovePlan"],2471250)

    def test_invalid_rule(self):
        p = dict(mode="advance", approvedNet=10000000, paid=[], confirmed=True)
        for rule in [dict(percent=10001),dict(fixed=10000001),dict(worked=dict(actual=1,scheduled=0))]:
            self.assertEqual(compute(dict(p,rule=rule)),{"error":"invalidAdvanceRule"})


class Regression(unittest.TestCase):
    def test_separate_sick_documents_share_balance(self):
        dates=[20261200+i for i in range(1,21)]
        p=request(sick(20261201,10,"a",[[d,720] for d in dates[:10]]),
                  sick(20261211,10,"b",[[d,720] for d in dates[10:]]))
        p.update(basis="summed",history=[row(202611,960000,9600,9600)])
        r=compute(p)
        self.assertEqual(sum(e["gross"] for e in r["events"]),1056000)

    def test_annual_payment_cutoff_and_partial_quarter(self):
        p=request(avg())
        p.update(history=[row(202611,10000000,10,20)],
                 bonuses=[dict(id="B",kind="quarter",first=202609,paid=202611,amount=9000000)])
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1150000)
        p["bonuses"]=[dict(id="B",kind="annual",first=202512,paid=202612,amount=12000000)]
        self.assertEqual(compute(p)["events"][0]["average"]["rate"],1000000)

    def test_history_24_months_without_earnings(self):
        p=request(avg())
        p.update(hired=202412,history=[row(y*100+m,0,0)
                 for y in (2024,2025,2026) for m in range(1,13) if 202412<=y*100+m<202612])
        self.assertEqual(compute(p)["events"][0]["average"]["source"],"salary")

    def test_no_implicit_net_or_double_advance(self):
        p=request(term(reason="reduction"))
        self.assertEqual(compute(p)["settlements"],[])
        p["account"]=account()
        self.assertEqual(compute(p),{"error":"specialTaxReview"})

    def test_advance_identifier_whitespace(self):
        p = request(avg())
        p["account"]=account()
        p["account"]["months"][0]["advances"]=[["P1",1000000],[" P1 ",1000000]]
        self.assertEqual(compute(p).get("error"),"invalidAdvance")

    def test_review_monthly_bonus_and_missing_pay(self):
        p=request(avg())
        p["bonuses"]=[dict(id=k,kind="monthly",first=202611,paid=202611,amount=1000000)
                      for k in ("M1","M2")]
        self.assertEqual(compute(p),{"error":"invalidBonus"})
        p.update(history=[row(202611,0)],bonuses=[])
        self.assertEqual(compute(p),{"error":"invalidHistory"})

    def test_review_sickness_splits_before_monthly_limits(self):
        p=request(sick(20261130,2))
        p.update(hired=202610,history=[row(202610,10000000,3,3)])
        e=compute(p)["events"][0]
        self.assertEqual((e["average"]["numerator"],e["average"]["denominator"]),(10000000,3))
        self.assertEqual([r["amount"] for r in e["lines"]],[3333333,3333333])

    def test_review_absence_priority_does_not_depend_on_same_day_order(self):
        for events in [(sick(20261214,3),leave()),(leave(),sick(20261214,3))]:
            r=compute(request(*events))
            self.assertEqual(sum(e["gross"] for e in r["events"]),5000000)

    def test_do_not_invent_time_for_external_wages(self):
        p=request(avg())
        p["account"]=account()
        slip=compute(p)["settlements"][0]["slip"]
        self.assertIsNone(slip["worked_minutes"])
        self.assertIsNone(slip["scheduled_minutes"])
