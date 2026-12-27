"""Personnel orders and the calculation basis returned by Lean."""

from html import escape


def period(ym):
    return f"{ym // 100}-{ym % 100:02d}"


def staff_table(month, amount, date):
    out = [
        "<table><thead><tr><th>Договор и приказ</th><th>Период</th><th>Работа</th>"
        "<th>График</th><th>Оклад</th><th>Ставка</th><th>Начислено</th></tr></thead><tbody>"
    ]
    for t, part in zip(month["terms"], month["contracts"], strict=True):
        out.append(
            f"<tr><td>{escape(part['contract'])} · {escape(t['document'])}</td>"
            f"<td>{date(part['start'])} — {date(part['stop'])}</td>"
            f"<td>{escape(t['department'])} · {escape(t['position'])}</td>"
            f"<td>{t['week']} дн. / {t['hours']} ч</td><td>{amount(t['salary'])}</td>"
            f"<td>{amount(t['loadBP'])}%</td><td>{amount(part['gross'])}</td></tr>"
        )
    out.append("</tbody></table>")
    for a in month["awards"]:
        label = "постоянная доплата" if a["kind"] == "allowance" else "премия"
        out.append(
            f"<p>В том числе {label} · {escape(a['document'])} · "
            f"{date(a['accrued'])} · {amount(a['amount'])} ₸</p>"
        )
    return "".join(out)


def career_page(result, amount, date):
    out = [
        '<!doctype html><html lang="ru"><meta charset="utf-8"><title>История договора</title>'
        "<style>body{font:16px system-ui;margin:4%}table{border-collapse:collapse;width:100%}"
        "th,td{text-align:left;padding:.6em;border-bottom:1px solid #ccc}h2{color:#126354}</style>",
        f"<h1>История договора · {escape(result['contract'])}</h1>",
    ]
    for m in result["months"]:
        out.append(
            f"<h2>{period(m['month'])} · {amount(m['gross'])} ₸</h2>"
            f"<p>Отработано дней · {m['worked']} из {m['norm']}. "
            f"По окладу · {amount(m['wages'])} ₸</p>"
        )
        out.append(staff_table(m, amount, date))
    return "".join(out) + "</html>"


def basis_table(event, data, amount):
    if not (trace := event.get("career")):
        return ""
    reasons = {
        "once": "Разовое поощрение",
        "stateExecutive": "Годовая премия руководителя",
        "budgetSavings": "Экономия бюджетных средств",
        "notPaidAtEvent": "Нет выплаты к событию",
        "outsideAccrual": "Вне периода начисления",
    }
    out = ["<h3>Коэффициенты повышения</h3>"]
    scale = trace["unitScale"]
    for row, (ym, n, d) in zip(trace["history"], trace["factors"], strict=True):
        out.append(
            f"<p>{period(ym)} · {amount(row['gross'] - row['excluded'])} ₸ до премий · "
            f"отработано {row['worked'] / scale:g} из {row['norm'] / scale:g} · × {n}/{d}</p>"
        )
    docs = {a["id"]: a["document"] for a in data.get("career", {}).get("awards", [])}
    for b in trace["bonuses"]:
        divisor = {"monthly": 1, "quarter": 3, "half": 6, "annual": 12}[b["kind"]]
        out.append(
            f"<p>Премия · {escape(docs.get(b['id'], b['id']))} · {amount(b['amount'])} ₸ · "
            f"доля 1/{divisor} с {period(b['first'])} за месяцы расчётного периода "
            "с учётом отработанного времени</p>"
        )
    for key, why in trace["excluded"]:
        out.append(f"<p>Исключено · {escape(docs.get(key, key))} · {reasons[why]}</p>")
    return "".join(out)
