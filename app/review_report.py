"""Presentation only. Values and review decisions come from Lean."""

from html import escape


def review_page(result, mode, amount):
    def table(labels, rows):
        head = "".join(f"<th>{escape(label)}</th>" for label in labels)
        body = "".join(
            "<tr>" + "".join(f"<td>{escape(str(x))}</td>" for x in row) + "</tr>"
            for row in rows
        )
        return f"<table><thead><tr>{head}</tr></thead><tbody>{body}</tbody></table>"

    def status(blocked):
        return "Требуется проверка" if blocked else "Контроль пройден"

    if mode == "taxProfiles":
        title = "Сверка налоговых профилей"
        body = table(
            ["Профиль", "Состояние", "Основание"],
            [
                (p["id"], status(p["blocked"]), p.get("error", ""))
                for p in result["results"]
            ],
        )
        body += table(
            [
                "Профиль",
                "Месяц",
                "Начислено, ₸",
                "ИПН, ₸",
                "ОПВ, ₸",
                "ВОСМС, ₸",
                "К выдаче, ₸",
            ],
            [
                (
                    p["id"],
                    m["month"],
                    *(
                        amount(m["slip"][k])
                        for k in ("gross", "ipn", "opv", "vosms", "net")
                    ),
                )
                for p in result["results"]
                for m in p.get("calculation", {}).get("months", [])
            ],
        )
        body += table(
            ["Профиль", "Месяц", "Проверка", "Разница, ₸"],
            [
                (
                    p["id"],
                    item["month"],
                    item.get("field", item.get("warning")),
                    amount(item["delta"]) if "delta" in item else "",
                )
                for p in result["results"]
                for item in p.get("differences", []) + p.get("pending", [])
            ],
        )
    elif mode == "benefitRevisions":
        title = f"Перерасчёт отпуска · {result['person']} · {result['order']}"
        body = table(
            [
                "Документ",
                "Дата",
                "Организация",
                "Договор",
                "Месяц",
                "Отпуск, ₸",
                "Больничный, ₸",
                "Компенсация, ₸",
                "Изменение, ₸",
            ],
            [
                (
                    v["id"],
                    v["date"],
                    i["employer"],
                    i["contract"],
                    i["month"],
                    amount(i["leave"]),
                    amount(i["sickness"]),
                    amount(i["compensation"]),
                    amount(i["total"]),
                )
                for v in result["changes"]
                for i in v["items"]
            ],
        )
        body += table(
            [
                "Организация",
                "Договор",
                "Месяц",
                "Начислено, ₸",
                "Зачтено, ₸",
                "Остаток, ₸",
            ],
            [
                (
                    a["employer"],
                    a["contract"],
                    a["month"],
                    amount(a["gross"]),
                    amount(a["paid"]),
                    amount(a["balance"]),
                )
                for a in result["balances"]
            ],
        )
        body += table(
            ["Документ выплаты", "Дата", "Договор", "Месяц", "Зачтено, ₸"],
            [
                (p["id"], p["date"], p["contract"], p["month"], amount(p["amount"]))
                for p in result["payments"]
            ],
        )
        body += "<p>" + escape(", ".join(result["current"]["warnings"])) + "</p>"
    else:
        title = "Проверка пособий"
        body = f"<p>{status(result['blocked'])}</p><p>Разовое пособие по документам · {amount(result['grant'])} ₸</p>"
        body += table(
            [
                "Месяц",
                "Дата выплаты",
                "Расчётный минимум до ОПВ, ₸",
                "Разница до минимума, ₸",
                "Изменение ОПВ, ₸",
                "Изменение к выплате, ₸",
                "Состояние",
            ],
            [
                (
                    a["source"]["month"],
                    a["source"]["paidOn"],
                    amount(a["floor"]),
                    amount(a["gap"]),
                    amount(a["opvDelta"]),
                    amount(a["netDelta"]),
                    status(a["blocked"]),
                )
                for a in result["months"]
            ],
        )
    return (
        '<!doctype html><html lang="ru"><meta charset="utf-8">'
        f"<title>{escape(title)}</title><style>body{{font:16px system-ui;margin:3%}}"
        "table{border-collapse:collapse;margin-bottom:2em}td,th{padding:.5em;border:1px solid #bbb}"
        "th{background:#eef4fa}</style>"
        f"<h1>{escape(title)}</h1>{body}</html>"
    )
