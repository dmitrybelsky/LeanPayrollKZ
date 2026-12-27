"""Static HTML, exclusively over the authorized response."""

import json
from html import escape

from report import amount
from zup import LABELS, MONEY


def esc(value):
    return escape(str(value)) if value is not None else "—"


def table(headings, rows):
    return (
        "<div><table><thead><tr>"
        + "".join("<th>" + h + "</th>" for h in headings.split("|"))
        + "</tr></thead><tbody>"
        + "".join(
            "<tr>" + "".join("<td>" + esc(c) + "</td>" for c in r) + "</tr>"
            for r in rows
        )
        + "</tbody></table></div>"
    )


def page(r):
    out = [
        """<!doctype html><html lang="ru"><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>Контроль зарплаты · LeanPayrollKZ</title>
<style>body{margin:4vh auto;max-width:1300px;padding:0 3%;font:16px/1.5 system-ui;color:#153844}
small{color:#44596a}h1{font-size:1.7em}h2{font-size:1.2em}b{color:#943b22}
div{overflow:auto}table{font-variant-numeric:tabular-nums;border-collapse:collapse;width:100%}
td,th{padding:9px;text-align:left;border-bottom:1px solid #d6e3e6;white-space:nowrap}
th{background:#e2eff2}pre{white-space:pre-wrap;overflow-wrap:anywhere}</style>
<small>LeanPayrollKZ · P33 / P34</small><h1>Контроль расчёта зарплаты</h1>"""
    ]
    if "population" not in r:
        msg = {
            "unknown": "Неполный охват",
            "headcount": "Ожидается назначений · " + str(r.get("assignments", "")),
        }
        out.append(
            "<p>" + esc(msg.get(r.get("coverage"), r.get("error", "Журнал"))) + "</p>"
        )
    else:
        p = r["population"]
        out.append(
            "<h2>"
            + esc(r["run"])
            + " · "
            + ("Согласовано" if r["ready"] else "<b>Заблокировано</b>")
            + "</h2>"
        )
        out.append(
            f"<p>Работников по организациям {p['people']} · назначений {p['expected']} · строк получено {p['received']} · уникальных {p['distinct']}</p>"
        )
        out.append(
            table(
                "Организация|Месяц|Группа|Начислено по расчёту, ₸|По регистру, ₸|ИПН по расчёту, ₸",
                [
                    (
                        v["organization"],
                        v["month"],
                        v["group"],
                        amount(v["expected"]["gross"]),
                        amount(v["actual"]["gross"])
                        if v["complete"]
                        else "Неполные данные",
                        amount(v["expected"]["ipn"]),
                    )
                    for v in r["totals"]
                ],
            )
        )
        out.append("<h2>Видимость назначений у расчётчика</h2>")
        out.append(
            table(
                "Организация|Месяц|Группа|Расчётчик|Работников|Полный доступ|Неполный доступ",
                [
                    (
                        x["organization"],
                        x["month"],
                        x["group"],
                        x["owner"],
                        x["expected"],
                        x["visible"],
                        x["missing"],
                    )
                    for x in r["ownerCoverage"]
                ],
            )
        )
        counts = []
        for row in r["assignments"]:
            if "ruleCoverage" in row:
                c = row["ruleCoverage"]
                counts.append(
                    (
                        row["organization"],
                        row["month"],
                        row["person"],
                        row["contract"],
                        f"{c['executed']} из {c['required']}",
                        ", ".join(c["missing"]) or "—",
                    )
                )
        if counts:
            out.append(
                table(
                    "Организация|Месяц|Работник|Договор|Выполнено правил|Пропущены",
                    counts,
                )
            )
        if r["policyChanges"]:
            out.append(
                table(
                    "Организация|Месяц|Группа|Прежняя версия порогов|Новая версия",
                    [
                        (
                            x["organization"],
                            x["month"],
                            x["group"],
                            x["before"],
                            x["after"],
                        )
                        for x in r["policyChanges"]
                    ],
                )
            )
        tasks = {t["id"]: t for t in r["tasks"]}
        out.append(f"<h2>Заданий {len(tasks)} · причин {len(r['issues'])}</h2>")
        rows = []
        for i in r["issues"]:
            t = tasks[i["task"]]
            field = i.get("field", "")
            money = (
                field in MONEY
                or field.startswith(("bases.", "closing.", "leave.", "duplicateLeave."))
                or field
                in (
                    "base",
                    "specialPay",
                    "nightPay",
                    "overtimePay",
                    "compensation",
                    "deductions",
                    "supplement",
                    "bonus",
                    "offCycle",
                    "retro",
                )
            )

            def fmt(x):
                return amount(x) if money and type(x) is int else x

            rows.append(
                [
                    i["rule"],
                    t["priority"],
                    i["organization"],
                    i["department"],
                    i["month"],
                    i["person"],
                    i["contract"],
                    LABELS.get(field, field) or i["kind"],
                    i["kind"],
                    fmt(i.get("expected", i.get("base"))),
                    fmt(i.get("actual")),
                    fmt(i.get("delta")),
                    i["document"],
                    t["owner"],
                    t["due"],
                    "Исключение"
                    if t["resolution"] == "exception"
                    else "Просрочено"
                    if t["overdue"]
                    else "Открыто",
                ]
            )
        if rows:
            out.append(
                table(
                    "Код|Уровень|Организация|Отдел|Месяц|Работник|Договор|Поле|Причина|Расчёт / база|Факт|Разница|Документ|Владелец|Срок|Статус",
                    rows,
                )
            )
        out.append(
            "<p>Денежные суммы в таблицах приведены в тенге. Согласование не подтверждает перевод денег.</p>"
        )
    out.append(
        "<details><summary>Детали проверки · исходные суммы в тиынах</summary><pre>"
        + escape(json.dumps(r, ensure_ascii=False, indent=2))
        + "</pre></details></html>"
    )
    return "".join(out)
