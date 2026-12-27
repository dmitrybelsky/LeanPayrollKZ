"""Views of the local accounting register. No calculation or posting to a service."""

import csv
from html import escape
from io import StringIO

from report import amount


def export(report):
    if report["status"] != "ready":
        raise ValueError("inventoryReview")
    buf = StringIO()
    writer = csv.writer(buf)
    writer.writerow(
        "organization period document date person contract department project kind debit credit tiyn".split()
    )
    for j in report["entries"]:
        writer.writerow(
            [
                report["organization"],
                report["period"],
                j["document"],
                j.get("date", ""),
                j["person"],
                j.get("contract", ""),
                j.get("department", ""),
                j.get("project", ""),
                j["kind"],
                j["debit"],
                j["credit"],
                j["amount"],
            ]
        )
    return buf.getvalue()


def table(title, labels, rows):
    head = "".join(f"<th>{escape(v)}</th>" for v in labels.split("|"))
    body = "".join(
        "<tr>" + "".join(f"<td>{escape(str(v))}</td>" for v in row) + "</tr>"
        for row in rows
    )
    return f"<h2>{title}</h2><table><thead><tr>{head}</tr></thead><tbody>{body}</tbody></table>"


def page(r):
    out = [
        """<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Зарплата и резервы</title><style>
body{margin:3%;font:15px system-ui;color:#163344}h2{color:#19695d}table{border-collapse:collapse;width:100%}
th,td{padding:8px;text-align:right;border-bottom:1px solid #ccd}
th{background:#def1ed}th:first-child,td:first-child{text-align:left}strong{color:#9f4617}
</style>""",
        f"<h1>{escape(r['organization'])} · {r['period']}</h1><p>Казахстан · суммы в тенге</p>",
    ]
    if r["status"] != "ready":
        out.append("<strong>Требуется сверка. Проводки заблокированы.</strong>")
    if r["warnings"]:
        out.append("<p>Проверить · " + escape(", ".join(r["warnings"])) + "</p>")
    for inv in r["reserves"]:
        out.append(
            table(
                "Инвентаризация · " + escape(inv["person"]),
                "Договор|Акт|Дни по стажу|Дни по акту|Разница дней|Начало|Использовано|По учёту|Разница с 3430|Переоценка|На конец",
                (
                    [
                        x["contract"],
                        x["document"],
                        x["available"],
                        x["countedDays"],
                        x["daysDifference"],
                        amount(x["opening"]),
                        amount(x["applied"] + x["appliedCharges"]),
                        amount(x["bookBalance"]),
                        amount(x["balanceDifference"]),
                        amount(x["change"]),
                        amount(x["value"] + x["burden"]),
                    ]
                    for x in inv["items"]
                ),
            )
        )
        out.append(
            f"<p>Ожидаемый месяц · {inv['forecast']['month']}. Отпускные {amount(inv['value'])} ₸, "
            f"начисления работодателя {amount(inv['burden'])} ₸. Итого {amount(inv['total'])} ₸.</p>"
        )
    if r["status"] == "ready":
        out.append(
            table(
                "Обороты по расчёту",
                "Счёт|Начало Кт 3430|Дебет|Кредит|Кт − Дт|С учётом начала",
                (
                    [
                        k,
                        amount(a.get("openingCredit", 0)),
                        amount(a["debit"]),
                        amount(a["credit"]),
                        amount(a["creditMovement"]),
                        amount(a["creditBalance"]),
                    ]
                    for k, a in sorted(r["accounts"].items())
                ),
            )
        )
        out.append(
            table(
                "Затраты",
                "Подразделение|Проект|Счёт|Сумма",
                (
                    [x["department"], x["project"], x["account"], amount(x["amount"])]
                    for x in r["costs"]
                ),
            )
        )
        out.append(
            table(
                "Проводки",
                "Документ|Работник|Договор|Подразделение|Проект|Операция|Дт|Кт|Сумма",
                (
                    [
                        j["document"],
                        j["person"],
                        j.get("contract", ""),
                        j.get("department", ""),
                        j.get("project", ""),
                        j["kind"],
                        j["debit"],
                        j["credit"],
                        amount(j["amount"]),
                    ]
                    for j in r["entries"]
                ),
            )
        )
    return "".join(out) + "</html>"
