"""Public payroll JSON and standalone HTML. Money in tiyn."""
import json
import unittest

from test_history import monthly
from test_payroll import compute
from test_report import report


class TaxHistory(unittest.TestCase):
    def test_employee_reduction_ends_after_25_mrp_or_2025(self):
        for year, gross, base, tax in [
            (2023, 8625000, 276000, 27600),
            (2024, 9230000, 295360, 29536),
            (2025, 9830000, 314560, 31456),
            (2025, 9830001, 3145601, 314560),
            (2026, 9830000, 8650400, 865040),
        ]:
            with self.subTest(year=year, gross=gross):
                r = compute(dict(monthly(year), salary=gross,
                                 deduction="no" if year == 2026 else "yes"))
                self.assertEqual((r["taxable"], r["ipn"]), (base, tax))

def row(ym, gross=30000000, **kwargs):
    return dict(dict(month=ym, gross=gross, regime="company", status="ordinary",
                     basic=True, employmentChange=False), **kwargs)


def ledger(*months, birth=1990, **kwargs):
    return dict(mode="taxes", birthYear=birth, months=list(months),
                opening=dict(tax=0, taxable=0, basic=0, unused=0), **kwargs)


class TaxLedger(unittest.TestCase):
    def test_hazard_is_employer_only_even_before_1975(self):
        for ym in (202306, 202307, 202401, 202501, 202601, 202701):
            with self.subTest(month=ym):
                data = ledger(row(ym, hazardous=20000000, evidence="ACT-7"), birth=1974)
                result = compute(data)
                self.assertNotIn("error", result)
                m = result["months"][0]
                old = compute(dict(monthly(ym//100, ym%100), birthYear=1974))
                self.assertEqual(m["oppv"], 1000000)
                self.assertEqual(m["slip"]["net"], old["net"])
                self.assertEqual(m["slip"]["opvr"], 0)
                self.assertEqual(m["slip"]["gross_plus_employer"], old["gross_plus_employer"]+1000000)
                self.assertEqual(m["employer"], old["gross_plus_employer"]-29000000)

    def test_distinct_exemptions(self):
        for status, year, election, opv, opvr, so, sn, oppv in [
            ("retired", 1957, False, 0, 0, 0, 18000, 0),
            ("servicePension", 1979, False, 0, 0, 15000, 18000, 0),
            ("student", 2003, False, 30000, 10500, 13500, 16200, 15000),
            ("permanent12", 1990, False, 0, 0, 15000, 18000, 15000),
            ("permanent12", 1990, True, 30000, 0, 13500, 16200, 15000),
            ("temporary12", 1990, False, 30000, 10500, 13500, 16200, 15000),
            ("group3", 1990, False, 30000, 10500, 13500, 16200, 15000),
        ]:
            with self.subTest(status=status, election=election):
                x = row(202601, status=status, evidence="cert", opvElection=election,
                        hazardous=30000000)
                a = compute(ledger(x, birth=year))["months"][0]
                s = a["slip"]
                self.assertEqual([s[k] for k in ("opv","opvr","so","sn","vosms","oosms")],
                                 [v*100 for v in (opv,opvr,so,sn,0,0)])
                self.assertEqual(a["oppv"], oppv*100)
                self.assertEqual(s["taxable"], (300000-opv-129750)*100)
                self.assertEqual(s["net"]+a["withheld"], s["gross"])

    def test_contract_social_paid_by_contractor(self):
        for ym, basic, so, tax in [
            (202301,False,0,440000), (202401,False,0,440000),
            (202501,False,425000,397500), (202501,True,425000,0),
            (202601,False,225000,417500), (202601,True,225000,0),
        ]:
            with self.subTest(month=ym):
                x = row(ym, 5000000, regime="contract", basic=basic)
                m = compute(ledger(x))["months"][0]
                s = m["slip"]
                self.assertEqual([s[k] for k in ("opv","vosms","ipn","so","sn","opvr","oosms","net")],
                                 [500000,100000,tax,so,0,0,0,4400000-tax-so])
                self.assertEqual(m["employer"], 0)
                self.assertEqual(m["withheld"], 600000+so+tax)
        x = row(202501, 100000, regime="contract")
        self.assertEqual(compute(ledger(x)), {"error":"insufficientContractIncome"})

    def test_social_limits_are_annual_and_personal(self):
        x = dict(status="temporary12", personal=True, evidence="statement-A")
        data = ledger(*(row(ym, 500000000, **x) for ym in (202511,202512,202601,202602)))
        a,b,c,d = compute(data)["months"]
        self.assertEqual([m["personal"] for m in (a,b,c,d)],
                         [346802400,0,444525000,444525000])
        self.assertEqual(d["credits"]["personal"], 889050000)
        self.assertEqual(a["slip"]["taxable"], 105192800)
        self.assertEqual(c["slip"]["ipn"], 0)
        for status in ("permanent12","group3"):
            x.update(status=status)
            m = compute(ledger(row(202601, 2500000000, **x)))["months"][0]
            self.assertEqual(m["personal"], 2162500000 if status=="permanent12" else 381465000)
        x.update(regime="contract")
        s = compute(ledger(row(202601, **x)))["months"][0]["slip"]
        self.assertEqual((s["taxable"], s["basic_deduction"]), (0,0))

    def test_single_payment_shares_replace_standalone_charges(self):
        for ym, shares in [
            (202301, (5400,30000,6000,0,9600,9000)),
            (202401, (5418,29992.5,5998.5,4482.75,9610.5,8997.75)),
            (202501, (5426.4,29988,5997.6,7497,13494.6,8996.4)),
            (202601, (5431.2,29983.2,6026.4,10490.4,13466.4,9002.4)),
            (202701, (5418,30031.2,6037.2,13467.6,13467.6,8978.4)),
        ]:
            with self.subTest(ym=ym):
                m = compute(ledger(row(ym, regime="single", basic=False, evidence="S1",
                                       hazardous=10000000)))["months"][0]
                s = m["slip"]
                values = [round(x*100) for x in shares]
                self.assertEqual([s[k] for k in ("ipn","opv","vosms","opvr","so","oosms")], values)
                self.assertEqual(m["single"]["due"], sum(values))
                self.assertEqual(s["sn"], 0)
                self.assertEqual(s["net"], 30000000-sum(values[:3]))
                self.assertEqual(m["employer"], sum(values[3:])+500000)
                self.assertEqual(m["employer"]+m["withheld"], m["single"]["due"]+m["oppv"])

    def test_single_payment_caps_exemptions_and_tiyn(self):
        def single(gross, year=1990, status="ordinary"):
            return compute(ledger(row(202601,gross,regime="single",basic=False,
                                      evidence="S",status=status),birth=year))["months"][0]
        high = single(100000000)
        self.assertEqual(high["single"], dict(full=24800000,due=22988700,
                                               exempt=0,excess=1811300))
        self.assertEqual(high["slip"]["so"], 2677500)
        self.assertEqual(single(30000000,1974)["single"]["exempt"],1049040)
        self.assertEqual(single(30000000,1959,"retired")["single"]["due"],543120)
        self.assertEqual(single(30000000,status="student")["single"]["exempt"],1502880)
        for amount in (1,40,77,100001,999999999):
            m=single(amount)
            self.assertEqual(m["employer"]+m["withheld"],m["single"]["due"])
            self.assertEqual(m["single"]["due"]+m["single"]["excess"],m["single"]["full"])
        huge = single(999999999)["slip"]
        self.assertEqual([huge[k] for k in ("opv","vosms","oosms","opvr","so")],
                         [42500000,3400000,10200000,14875000,2677500])

    def test_employer_social_tax_regime(self):
        for ym, regime, sn in [
            (202301,"entrepreneur",100000), (202501,"entrepreneur",0),
            (202601,"entrepreneur",432500), (202601,"farm",129750),
            (202601,"agriculture",475200), (202601,"simplified",0),
            (202601,"specialized",0),
        ]:
            with self.subTest(month=ym,regime=regime):
                m = compute(ledger(row(ym,7000000 if ym==202301 else 30000000,
                                       regime=regime, evidence="reg")))["months"][0]
                self.assertEqual(m["slip"]["sn"],sn)
        for ym, sn in [(202501,180528),(202601,105600)]:
            m = compute(ledger(row(ym,2000000,employmentChange=True)))["months"][0]
            self.assertEqual(m["slip"]["sn"],sn)

    def test_claims_in_historical_editions(self):
        for share, extra, ipn in [("split",4620100,747510),("sole",9240200,285500)]:
            item = row(202501,20000000,family=share,evidence="parents")
            m = compute(ledger(item))["months"][0]
            self.assertEqual((m["additional"],m["slip"]["ipn"]), (extra,ipn))
        a,b = compute(ledger(row(202501,0,family="sole",evidence="A"),
                             row(202502,family="sole",evidence="A")))["months"]
        self.assertEqual(a["credits"]["carry"],9240200)
        self.assertEqual(b["additional"],15390400)
        self.assertEqual(b["credits"]["carry"],3090000)
        x = row(202401,100000000,medical=40000000,mortgage=1000000,voluntary=500000,
                evidence="doctor")
        m = compute(ledger(x))["months"][0]
        self.assertEqual(m["additional"],36204800)
        self.assertEqual(m["credits"]["medical"],34704800)
        y = row(202501,200000000,preliminary=110882400,evidence="P")
        self.assertEqual(compute(ledger(y))["months"][0]["additional"],110882400)
        z = row(202601,500000000,dependants=1,evidence="child")
        self.assertEqual(compute(ledger(z))["months"][0]["additional"],381465000)
        for bad in [dict(x,month=202501),dict(y,month=202601),dict(y,preliminary=110882401),
                    dict(y,regime="contract"),dict(y,regime="single",basic=False)]:
            self.assertIn("error",compute(ledger(bad)))

    def test_replay_recomputes_following_month_and_html(self):
        from test_replay import replay
        import subprocess, sys
        from test_payroll import ROOT
        x = dict(status="group3", personal=True, evidence="cert",hazardous=10000000)
        orig = ledger(row(202603,300000000,**x),row(202604,300000000,**x))
        entry = dict(id="r1",month=202603,amount=10000000,reason="Премия")
        data = dict(original=orig,corrections=[entry,entry])
        result = replay(data)
        self.assertEqual(result["duplicates"],["r1"])
        v = result["versions"][-1]
        self.assertEqual(v["quarters"],["2026-Q1","2026-Q2"])
        first,second = v["changes"]
        self.assertEqual((first["ipn"],second["ipn"],first["oppv"]), (0,900000,0))
        self.assertEqual(v["input"]["months"][0]["gross"],310000000)
        page = subprocess.run([sys.executable, ROOT/"app/replay.py","--html"],
                              input=json.dumps(data),text=True,capture_output=True,check=True)
        self.assertIn("ОППВ",page.stdout)
        entry["amount"]=-310000000
        self.assertIn("error",replay(data))

    def test_html_does_not_double_count_single_or_charge_contractor_twice(self):
        cases = [
            (row(202501,9830000),["Уменьшение на 90%", "28 310,40","314,56"]),
            (row(202601,5000000,regime="contract",basic=False),["СО исполнителя","2 250","37 575"]),
            (row(202601,100000000,regime="single",basic=False, evidence="<A>"),
             ["Единый платёж","229 887","18 113","&lt;A&gt;"]),
        ]
        for x,labels in cases:
            page=report(json.dumps(ledger(x)))
            self.assertEqual(page.returncode,0,page.stderr)
            for label in ["ОППВ","К выплате","Расход работодателя",*labels]:
                self.assertIn(label,page.stdout)
            self.assertNotIn("<A>",page.stdout)

    def test_certified_other_employer_uses_only_employee_health_room(self):
        for ym,other,expected in [(202312,70000000,0),(202501,75000000,200000),
                                  (202601,160000000,200000),(202601,170000000,0)]:
            x=row(ym,otherHealthBase=other,evidence="income-certificate")
            s=compute(ledger(x))["months"][0]["slip"]
            self.assertEqual((s["vosms"],s["oosms"],s["opv"]), (expected,900000,3000000))
        for bad in [dict(x,evidence=" "),dict(x,regime="single",basic=False),
                    dict(x,status="student"),dict(x,otherHealthBase=170000001)]:
            self.assertIn("error",compute(ledger(bad)))

    def test_no_unverified_switch_or_ambiguous_status(self):
        jan = row(202601)
        feb = row(202602)
        for data,code in [
            (ledger(jan,jan),"monthMismatch"),
            (ledger(jan,row(202603)),"monthMismatch"),
            (ledger(jan,dict(feb,regime="contract")),"mixedRegimes"),
            (ledger(dict(jan,opvElection=True)),"invalidElection"),
            (ledger(dict(jan,hazardous=1)),"missingEvidence"),
            (ledger(dict(jan,hazardous=30000001,evidence="x")),"invalidHazardousBase"),
            (ledger(dict(jan,personal=True,evidence="x")),"invalidClaim"),
            (ledger(dict(jan,status="retired",evidence="x"),birth=1965),"statusDateRequired"),
            (ledger(dict(jan,status="retired",statusFrom=20260102,evidence="x"),birth=1965),
             "statusDateRequired"),
            (ledger(jan,birth=1965),"retirementReview"),
            (ledger(dict(jan,regime="single",evidence="x")),"singleConflict"),
            (ledger(dict(jan,regime="nonresident",evidence="x")),"unsupportedProfile"),
            (ledger(row(202403,regime="contract")),"invalidContract"),
            (ledger(row(202212)),"unsupportedPeriod"),
            (ledger(row(202713)),"unsupportedPeriod"),
            (ledger(row(202502),openingSource=" "), "invalidOpeningSource"),
        ]:
            with self.subTest(code=code):
                self.assertEqual(compute(data),{"error":code})
        x = dict(jan,status="retired",statusFrom=20260101,evidence="P")
        self.assertEqual(compute(ledger(x,birth=1965))["months"][0]["slip"]["so"],0)
        first = compute(ledger(jan))
        follow = ledger(feb,credits=first["nextCredits"])
        follow["opening"]=first["nextOpening"]
        self.assertEqual(compute(follow),{"error":"invalidOpeningSource"})
        self.assertEqual(compute(dict(follow,openingSource="closed-jan"))["months"],
                         compute(ledger(jan,feb))["months"][1:])

    def test_tax_from_closed_payroll_uses_final_gross_and_advance_once(self):
        from test_payroll import facts
        for name,gross,advance in [("shifts",38800000,0),("final-pay",28936827,5000000),
                                   ("leave",22750000,0)]:
            source=facts(name)
            x=row(202612,employmentChange=name=="final-pay",status="student",evidence="U")
            del x["gross"]
            data=ledger(x,source=source)
            m=compute(data)["months"][0]
            self.assertEqual(m["slip"]["gross"],gross)
            self.assertEqual(m["slip"]["vosms"],0)
            self.assertEqual(m["paid"],advance)
            self.assertEqual(m["balance"],m["slip"]["net"]-advance)
            page=report(json.dumps(data))
            self.assertIn("Остаток после аванса",page.stdout)
            for bad in [dict(x,gross=gross),dict(x,month=202611),dict(x,regime="contract")]:
                self.assertIn("error",compute(ledger(bad,source=source)))
        source=facts("shifts")
        source["close"]=False
        self.assertIn("error",compute(ledger(x,source=source)))
        self.assertIn("error",compute(ledger(x)))
        self.assertIn("error",compute(ledger(x,source=facts("transition"))))

    def test_all_months_and_annual_reset_in_one_run(self):
        months = [row(y*100+i) for y in range(2023,2028) for i in range(1,13)]
        result = compute(ledger(*months))
        self.assertEqual(len(result["months"]),60)
        for a in result["months"]:
            s = a["slip"]
            self.assertEqual(s["net"], {2023:24243000,2024:24276880,2025:24310480,
                                        2026:25057500,2027:25167900}[a["month"]//100])
            self.assertEqual(s["net"]+a["withheld"]+a["employer"],s["gross_plus_employer"])
            self.assertEqual(s["closing"]["tax"],a["month"]%100*s["ipn"])
        jan=compute(ledger(row(202701),openingSource="December",
                           credits=result["nextCredits"]))
        self.assertEqual(jan["months"][0]["slip"]["net"],25167900)
        self.assertEqual(result["nextOpening"],dict(taxable=0,tax=0,basic=0,unused=0))

    def test_review_ambiguous_professional_cap_and_year_of_ip_payment(self):
        a = compute(ledger(row(202601,500000000,hazardous=500000000,evidence="act")))["months"][0]
        self.assertEqual(a["oppv"],25000000)
        self.assertIn("professionalCapReview",a["warnings"])
        self.assertIn("ОППВ свыше", report(json.dumps(ledger(row(
            202601,500000000,hazardous=500000000,evidence="act")))).stdout)
        x = row(202612,regime="entrepreneur",evidence="IP",paymentMonth=202701)
        s=compute(ledger(x))["months"][0]["slip"]
        self.assertEqual((s["sn"],s["opvr"]),(469300,1050000))
        for bad in [dict(x,paymentMonth=202611),dict(x,paymentMonth=202801),
                    dict(x,regime="company")]:
            self.assertIn("error",compute(ledger(bad)))

    def test_retirement_age_alone_does_not_prove_health_exemption(self):
        x=row(202601,status="ageOnly",evidence="age-and-insurance-confirmed")
        s=compute(ledger(x,birth=1955))["months"][0]["slip"]
        self.assertEqual([s[k] for k in ("opv","opvr","so","vosms","oosms","sn")],
                         [0,0,0,600000,900000,1764000])
        self.assertIn("error",compute(ledger(dict(x,status="pensionUnconfirmed"),birth=1955)))
        self.assertIn("error",compute(ledger(dict(x,status="retired"),birth=1990)))
