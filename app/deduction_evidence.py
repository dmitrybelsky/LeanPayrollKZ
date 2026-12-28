"""Compare separate, row-specific records without modifying any video observation."""

from cash import require
from replay import invoke

FIELDS = {
    "payslip": "gross opv vosms basic familyUsed ipn",
    "application": "family first standard minorChildrenJan1 certificates otherParent onlyAgent",
    "register": "months",
}


def reference(value):
    return isinstance(value, str) and value and value.strip() == value


def check_evidence(packet, gross, observed):
    require(
        isinstance(packet, dict) and packet.keys() <= FIELDS.keys(),
        "wrongDeductionEvidence",
    )
    ids = set()
    people = set()
    for kind, doc in packet.items():
        require(
            isinstance(doc, dict)
            and set(doc)
            == set(FIELDS[kind].split())
            | {"video", "person", "row", "period", "document"}
            and doc["video"] == "vVX6H23zkqo"
            and type(doc["row"]) is int
            and doc["row"] == 5
            and type(doc["period"]) is int
            and doc["period"] == 202504
            and reference(doc["person"])
            and reference(doc["document"]),
            "wrongDeductionEvidence",
        )
        ids.add(doc["document"])
        people.add(doc["person"])
    require(len(ids) == len(packet) and len(people) <= 1, "wrongDeductionEvidence")
    missing = [name for name in FIELDS if name not in packet]
    if missing:
        return dict(status="unresolved", missing=missing)
    a = packet["application"]
    p = packet["payslip"]
    rows = packet["register"]["months"]
    conflict = dict(status="conflict", missing=[])
    if not (
        a["family"] in ("sole", "split")
        and type(a["first"]) is int
        and 202501 <= a["first"] <= 202504
        and type(a["minorChildrenJan1"]) is int
        and a["minorChildrenJan1"] >= 4
        and a["otherParent"] == ("noClaim" if a["family"] == "sole" else "split")
        and a["standard"] is True
        and a["onlyAgent"] is True
        and reference(a["certificates"])
    ):
        return conflict
    require(isinstance(rows, list) and len(rows) == 4, "missingDeductionMonth")
    for i, row in enumerate(rows, 1):
        require(
            isinstance(row, dict)
            and set(row) == set("month gross basic familyUsed carry ipn".split())
            and all(type(v) is int and 0 <= v < 10**15 for v in row.values())
            and row["month"] == 202500 + i,
            "missingDeductionMonth",
        )
    comparison = invoke(
        dict(
            mode="deductions",
            months=[
                dict(
                    month=r["month"],
                    gross=r["gross"],
                    basic=True,
                    family=a["family"] if r["month"] >= a["first"] else "none",
                )
                for r in rows
            ],
        )
    )
    require("error" not in comparison, "invalidDeductionHistory")
    for m, line in zip(rows, comparison["months"], strict=True):
        if any(
            m[k] != line["original"][k] for k in ("basic", "familyUsed", "carry", "ipn")
        ):
            return conflict
    last = comparison["months"][-1]
    expected = {**last, **last["original"]}
    if gross != last["gross"] or any(
        type(p[k]) is not int or p[k] != expected[k] for k in FIELDS["payslip"].split()
    ):
        return conflict
    if any(p[k] != observed[k] for k in ("opv", "vosms", "ipn")):
        return conflict
    return dict(status="consistentDocuments", missing=[], restatement=comparison)


def page(title, body):
    return f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>{title} · LeanPayrollKZ</title><style>
body{{max-width:60rem;margin:3rem auto;font:16px/1.5 system-ui;color:#15374b;padding:0 1rem}}
h1{{border-top:4px solid #177364;padding-top:1rem}}h2{{font-size:1.2rem}}
table{{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums}}
th,td{{padding:.55rem;text-align:right;border-bottom:1px solid #d1e3e7}}
th:first-child,td:first-child{{text-align:left}}th{{background:#e2f4ee}}
aside{{padding:1rem;background:#fff1d4;margin:1rem 0}}
</style><h1>{title}</h1>{body}</html>"""


def deduction_page(result, data):
    from report import amount

    out = [
        "<p>Учебная сверка с января. Суммы в тенге. Выплаты и возвраты не создаются.</p>"
    ]
    for edition, name in [
        ("original", "Первоначальная редакция"),
        ("amended", "С учётом изменений"),
    ]:
        out.append(
            f"<h2>{name}</h2><table><tr><th>Месяц</th><th>Начислено</th><th>Основной вычет</th>"
            "<th>Семейный применён</th><th>Остаток семейного</th><th>ИПН</th><th>На руки</th></tr>"
        )
        for m in result["months"]:
            out.append(
                f"<tr><td>{m['month']}</td><td>{amount(m['gross'])}</td>"
                + "".join(
                    f"<td>{amount(m[edition][k])}</td>"
                    for k in ("basic", "familyUsed", "carry", "ipn", "net")
                )
                + "</tr>"
            )
        out.append("</table>")
    out.append(
        f"<p><strong>Изменение ИПН с января {amount(result['deltaIPN'])} ₸</strong></p>"
    )
    if cap := result.get("annualCap"):
        out.append(f"<aside>Предел на обоих родителей {amount(cap['limit'])} ₸. ")
        for key, label in [
            ("original", "До пересчёта"),
            ("amended", "После пересчёта"),
        ]:
            state = cap[key + "Status"]
            if state == "unresolvedOtherParent":
                out.append("Нет данных второго родителя. Общий предел не проверен. ")
                break
            suffix = (
                "превышения нет"
                if state == "withinLimit"
                else f"превышение {amount(cap[key + 'Excess'])} ₸"
            )
            out.append(f"{label} {suffix}. ")
        out.append("</aside>")
        if "familyMinors" in result:
            out.append(
                f"<p>Несовершеннолетних детей на 1 января по данным расчёта · {result['familyMinors']}</p>"
            )
        elif result.get("familyEligibilityReview"):
            out.append(
                "<p>Проверьте свидетельства о рождении и состав семьи на 1 января.</p>"
            )
    return page(
        "Вычеты и ИПН за " + str(result["months"][0]["month"] // 100) + " год",
        "".join(out),
    )


def observation_page(result):
    from report import amount

    require("row5Audit" in result, "unsupportedObservation")
    a = result["row5Audit"]
    actual = result["checks"]["5.ipn"]["actual"]
    status = {
        "unresolved": "Основание не установлено",
        "conflict": "Противоречие в документах",
        "consistentDocuments": "Представленные суммы согласуются. Подлинность документов требует проверки",
    }[a["status"]]
    parts = [
        f"<p>Апрель 2025 · ЗУП КЗ 3.1 · Сверено {result['matched']} из {result['compared']} показателей</p>",
        f"<aside><strong>{status}.</strong> Документ строки 4 не подтверждает право по строке 5.</aside>",
        f"<p>ИПН в кадре <b>{amount(actual)} ₸</b>. Отклонение от расчёта с 14 МРП {amount(a['taxDelta'])} ₸.</p>",
        "<table><tr><th>Сценарий</th><th>ИПН, ₸</th><th>Расчёт минус кадр, ₸</th></tr>",
    ]
    for k, name in [
        ("standard", "14 МРП"),
        ("sole2025Original", "14 + 23 МРП"),
        ("sole2025Amended", "14 + 23,5 МРП"),
        ("split2025Original", "14 + 12 МРП"),
        ("split2025Amended", "14 + 11,75 МРП"),
    ]:
        tax = a["scenarios"][k]
        parts.append(
            f"<tr><td>{name}</td><td>{amount(tax)}</td><td>{amount(tax - actual)}</td></tr>"
        )
    parts.append("</table>")
    if bounds := a["compatibleReduction"]:
        parts.append(
            f"<p>При ставке 10% и округлении до тиына наблюдаемой сумме соответствует уменьшение базы от {amount(bounds[0])} до {amount(bounds[1])} ₸.</p>"
        )
    labels = {
        "payslip": "расчётный листок",
        "application": "заявление и подтверждение права",
        "register": "регистр с января",
    }
    if a["missing"]:
        parts.append(
            "<p>Для проверки нужны "
            + ", ".join(labels[k] for k in a["missing"])
            + ".</p>"
        )
    if r := a.get("restatement"):
        parts.append(
            f"<p>Условное изменение ИПН с января {amount(r['deltaIPN'])} ₸. Общий предел по родителям требует отдельной сверки.</p>"
        )
    parts.append(
        '<a href="https://www.youtube.com/watch?v=vVX6H23zkqo&amp;t=70s">Кадр с налогами</a>'
    )
    return page("Строка 5 · проверка ИПН", "".join(parts))
