"""Presentation only. All monetary values arrive as integer tiyn."""

import csv
import io
from html import escape

from report import amount
from extra_report import breakdown
from zup import HEADER, KEYS, LABELS, MINUTES, MONEY, total_so

STATUS = {
    "calculated": "Без контрольной выгрузки",
    "matched": "Основные суммы совпали",
    "different": "Есть расхождения",
    "partial": "Частичная сверка",
    "review": "Требуется проверка",
}
ERRORS = {"missingZup": "Нет в ЗУП", "missingLean": "Нет в Lean"}


def csv_statement(report):
    stream = io.StringIO(newline="")
    writer = csv.writer(stream, delimiter=";")
    money = list(MONEY)
    if "totalSO" in report["totals"]:
        money.append("totalSO")
    minutes = list(MINUTES)
    if any("tripMinutes" in r for r in report["rows"]):
        money.append("tripBasePay")
        minutes.append("tripMinutes")
    writer.writerow(HEADER + [LABELS[k] for k in money + minutes] + ["Проверка", "Статус"])
    for row in report["rows"]:
        amounts = []
        for k in money:
            if k not in row and k == "tripBasePay":
                amounts.append("")
                continue
            value = total_so(row) if k == "totalSO" else row[k]
            whole, part = divmod(abs(value), 100)
            amounts.append(("-" if value < 0 else "") + f"{whole},{part:02}")
        writer.writerow(
            [row[k] for k in KEYS]
            + amounts
            + [row.get(k) for k in minutes]
            + [", ".join(row["warnings"]), STATUS[report["status"]]]
        )
    return "\ufeff" + stream.getvalue()


def table(header, records):
    head = "".join(f"<th>{escape(x)}</th>" for x in header)
    parts = []
    for values in records:
        cells = "".join(f"<td>{escape(str(x))}</td>" for x in values)
        parts.append(f"<tr>{cells}</tr>")
    return (
        f"<div><table><thead><tr>{head}</tr></thead><tbody>{''.join(parts)}</tbody></table></div>"
    )


def show(key, value):
    if value is None:
        return "—"
    return amount(value) if key in MONEY or key == "tripBasePay" else str(value)


def page(report):
    rows, totals = report["rows"], report["totals"]
    title = escape(" · ".join(sorted({r["organization"] for r in rows})))
    status = STATUS[report["status"]]
    out = [
        f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>Ведомость · {title}</title><style>
body{{font:15px/1.5 system-ui;color:#143344;margin:3%;font-variant-numeric:tabular-nums}}
h1,h2{{letter-spacing:-.035em}}h2{{margin-top:1.6em}}header{{background:#123945;color:white;padding:1em 2em}}
strong{{color:#974319}}div{{overflow:auto;max-height:70vh}}table{{width:100%;border-spacing:0}}
th,td{{padding:.55em .85em;border-bottom:1px solid #dce6ed;text-align:right;white-space:nowrap}}
th{{position:sticky;top:0;background:#e6f4f3}}tr:nth-child(even){{background:#f6f9fa}}
td:first-child,th:first-child{{text-align:left}}tr:hover{{background:#fff4d9}}
@media print{{div{{overflow:visible;max-height:none}}table{{font-size:8pt}}@page{{size:landscape}}}}
</style><header>LeanPayrollKZ　 /　 {title}　 /　 {status}
<h1>Ведомость за {min(r["period"] for r in rows)} — {max(r["period"] for r in rows)}</h1>
<p>Физлиц · {len(set(r["person"] for r in rows))}　 Строк · {len(rows)}　 С предупреждениями · {report["reviewRows"]}</p>
<p>Начислено {amount(totals["gross"])} ₸　 На руки {amount(totals["net"])} ₸　 Затраты {amount(totals["gross_plus_employer"])} ₸</p></header>
<p>Суммы в тенге. «На руки» показано до зачёта выплат. Прочерк означает отсутствие данных.</p>"""
    ]
    if "totalSO" in totals:
        out.append(f'<p>СО всего с учётом ГПХ {amount(totals["totalSO"])} ₸. '
                   'В смешанной строке «СО» отражает только расходы работодателя.</p>')
        rows = [dict(r, totalSO=total_so(r)) for r in rows]
    if "differences" in report:
        if report["snapshot"]:
            out.append(
                f"<p>ЗУП {escape(report['release'])} · срез {escape(report['snapshot'])}</p>"
            )
        diffs = report["differences"]
        out.append(
            f"<h2>Сверка с ЗУП · {len(diffs)} расхождений</h2>"
            f"<p>Строк в файле {report['controlRows']}, сопоставлено {report['compared']}. "
            "Разница равна ЗУП минус Lean. Первая строка каждого ключа показывает самое раннее расхождение в порядке проверки.</p>"
        )
        out.append(
            "<p>Вне сверки · "
            + (", ".join(LABELS[k] for k in report["unchecked"]) or "нет")
            + "</p>"
        )
        if diffs:
            out.append(
                table(
                    HEADER + ["Показатель", "Lean", "ЗУП", "Разница"],
                    (
                        [d[k] for k in KEYS]
                        + [LABELS.get(d["field"], ERRORS.get(d["field"]))]
                        + [show(d["field"], d.get(k)) for k in ("lean", "zup", "delta")]
                        for d in diffs
                    ),
                )
            )
    if report["reviewRows"] or report["status"] != "matched":
        out.append(
            "<p><strong>Контроль не завершён. Не использовать для автоматической выплаты.</strong></p>"
        )
    groups = [("По месяцам", report["byPeriod"])]
    if "byOrganization" in report:
        groups.append(("По работодателям", report["byOrganization"]))
        groups.extend((f"Подразделения · {escape(name)}", units)
                      for name, units in report["byDepartment"].items())
    else:
        groups.append(("По подразделениям", report["byDepartment"]))
    for heading, values in groups:
        fields = ["gross", "withheld", "net", "paid", "balance", "employer", "gross_plus_employer"]
        out.append(
            "<h2>"
            + heading
            + "</h2>"
            + table(
                ["Группа"] + [MONEY[k] for k in fields],
                (
                    [n] + [amount(sums[k]) for k in fields]
                    for n, sums in sorted(values.items())
                ),
            )
        )
    for heading, fields in [
        (
            "Начисления и выплаты",
            [
                "gross",
                "opv",
                "vosms",
                "basic_deduction",
                "taxable",
                "ipn",
                "net",
                "paid",
                "balance",
            ],
        ),
        (
            "Платежи и затраты",
            ["opvr", "oppv", "oosms", "so", "sn", "employer", "gross_plus_employer"],
        ),
        ("Рабочее время", list(MINUTES)),
    ]:
        if "worked_minutes" in fields and any("tripMinutes" in r for r in rows):
            fields.extend(["tripMinutes", "tripBasePay"])
        if "so" in fields and "totalSO" in totals:
            fields.insert(fields.index("so")+1, "totalSO")
        out.append(
            "<h2>"
            + heading
            + "</h2>"
            + table(
                HEADER + [LABELS[k] for k in fields] + ["Проверка"],
                (
                    [r[k] for k in KEYS]
                    + [show(k, r.get(k)) for k in fields]
                    + [", ".join(r["warnings"])]
                    for r in rows
                ),
            )
        )
    if any("allocations" in row for row in rows):
        out.append("<h2>Распределение по договорам</h2>")
        out.append(table(["Организация", "Месяц", "Физлицо", "Договор", "Подразделение", "Начало", "Конец"]
                         + list(MONEY.values()), (
            [r["organization"], r["period"], r["person"], a["contract"], a["department"], a["start"], a["stop"]]
            + [amount(a[k]) for k in MONEY]
            for r in rows for a in r.get("allocations", [])
        )))
    for row in rows:
        if text := breakdown(row, amount):
            out.append(f'<h2>{escape(row["person"])} · {escape(row["period"])}</h2>{text}')
    return "".join(out) + "</html>"
