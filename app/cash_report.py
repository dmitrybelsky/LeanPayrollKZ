from html import escape

from report import amount
from statement import STATUS, table


def page(report):
    status = report["status"]
    title = "Совпали проверенные ячейки" if status == "matched" else STATUS[status]
    parts = [
        """<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Взаиморасчёты и ФНО 200.00</title><style>
body{color:#15364b;background:#f4f7fa;margin:4vw;font:15px system-ui}
h1{font-size:2rem}h2{font-size:1.16rem;margin-top:2em}
div{overflow:auto}table{border-collapse:collapse;width:100%;background:white}
td,th{padding:.6rem;text-align:right;white-space:nowrap;border-bottom:1px solid #dce6ed}
td:first-child,th:first-child{text-align:left}th{background:#184764;color:white}
strong{display:inline-block;background:#dcf2ed;padding:12px}aside{background:#ffeace;padding:15px}
@media print{body{margin:0;font-size:9px}td,th{padding:4px}div{overflow:visible}h2{break-after:avoid}}
</style><body><h1>Взаиморасчёты и ФНО 200.00</h1>""",
        f"<p>{escape(report['organization'])} · на {report['asOf']} · тенге</p>",
        f"<strong>{title} · сверено ячеек {report.get('controls', 0)}</strong>",
    ]
    if report["warnings"]:
        parts.append("<aside>" + escape(", ".join(report["warnings"])) + "</aside>")

    def block(label, headers, rows):
        parts.extend(["<h2>" + escape(label) + "</h2>", table(headers, rows)])

    if "revision" in report:
        label = report["closedThrough"] or "—"
        parts.append(f"<h2>Версия {report['revision']} · {escape(report['command'])}</h2>"
                     f"<p>Закрыто по {escape(label)}</p>")
        if report["journalDelta"]:
            block("Изменения относительно предыдущей версии",
                  ["Лицо", "Месяц", "Начислено", "ИПН", "На руки", "Выплачено", "Долг", "Переплата"],
                  [[r["person"], r["period"], *[amount(r["delta"][k])
                    for k in ("gross","ipn","net","paid","due","overpaid")]]
                    for r in report["journalDelta"]])
        if report["reversals"]:
            block("Сторно", ["Документ", "Дата", "Исходный документ", "Основание"],
                  [[r[k] for k in ("id","date","target","reason")] for r in report["reversals"]])
    credits = [[r["person"], r["period"], amount(r["claimed"]), amount(r["recovered"])]
               for r in report["accounts"] if "recovered" in r]
    if credits:
        block("Погашение переплаты отпускных",
              ["Лицо", "Месяц выплаты отпускных", "Требование", "Зачтено удержаний"], credits)
    if ledger := report.get("funds"):
        fund_sections(ledger, block)
    labels = ["К выдаче", "Выдано", "Возвраты", "Задолженность", "Переплата", "Сальдо"]

    def amounts(r):
        return [amount(r[k]) for k in ("net", "paid", "returned", "due", "overpaid", "balance")]

    block("Организация", labels, [amounts(report["totals"])])
    block(
        "По сотрудникам",
        ["Лицо", *labels],
        [[p, *amounts(r)] for p, r in report["byPerson"].items()],
    )
    for key, label in [
        ("differences", "Расхождения с декларацией"),
        ("adjustments", "Изменения после перерасчёта"),
    ]:
        rows = report.get(key)
        if rows:
            block(
                label,
                [
                    "Квартал",
                    "Форма / строка",
                    "Лицо",
                    "Кат.",
                    "Графа",
                    "Расчёт",
                    "Контроль" if key == "differences" else "Было",
                    "Δ",
                ],
                [
                    [
                        r[k] if r[k] is not None else "—"
                        for k in (
                            "quarter",
                            "line",
                            "person",
                            "category",
                            "slot",
                            "calculated",
                            "declared",
                            "delta",
                        )
                    ]
                    for r in rows
                ],
            )
    block(
        "По периодам начисления",
        ["Лицо", "Месяц", *labels, "ИПН остаток", "ОПВ остаток"],
        [
            [
                r["person"],
                r["period"],
                *amounts(r),
                amount(r["ipnPending"]),
                amount(r["opvPending"]),
            ]
            for r in report["accounts"]
        ],
    )
    if report.get("recognized"):
        block("ИПН по периодам после исправлений",
            ["Период","Удержано","Перечислено","Остаток","Превышение"],
            [[month,*[amount(row[k]) if row[k] is not None else "—"
              for k in ("ipn","remitted","outstanding","excess")]]
             for month,row in sorted(report["recognized"].items())])
    if report["cash"]:
        block(
            "ИПН по месяцу выплаты",
            ["Месяц", "Удержано", "Перечислено", "Остаток", "Превышение", "25-е без переносов"],
            [
                [
                    p,
                    *[amount(b[k]) for k in ("ipn", "remitted", "outstanding", "excess")],
                    b["nominalDeadline"],
                ]
                for p, b in report["cash"].items()
            ],
        )
        block(
            "Документы",
            ["Дата", "Документ", "Вид", "Лицо", "Период", "Сумма", "Основание"],
            [
                [
                    e["date"],
                    e["id"],
                    e["kind"],
                    e.get("person", ""),
                    e.get("period", e.get("month")),
                    amount(e["amount"]),
                    e.get("reference", ""),
                ]
                for e in report["journal"]
            ],
        )
    if report.get("recognition"):
        block("Даты и периоды признания",
              ["Документ","Часть","Дата поручения","Исполнение","Начисление","Месяц для отчёта","Основание"],
              [[e.get("bankId",e["id"]),e["id"] if "bankId" in e else "",
                t["orderDate"] or "—",t["executionDate"], t["accrual"] or "—",
                t["taxPeriod"] or "—",e.get("basis","")]
               for e,t in zip(report["journal"],report["recognition"],strict=True)])
    if report.get("incomeBalances"):
        block("Остатки по видам дохода",
              ["Лицо","Месяц","Вид","К выплате","Остаток ИПН","Остаток ОПВ"],
              [[x["person"],x["period"],"ГПХ" if x["incomeType"]=="contract" else "Зарплата",
                amount(x["balance"]),amount(x["ipnPending"]),amount(x["opvPending"])]
               for x in report["incomeBalances"]])
    if report.get("revisionAudit"):
        block("История дополнительных деклараций",
              ["Квартал","Версия","Строка","Лицо","Графа","Было","Изменение","Стало"],
              [[x[k] for k in ("quarter","revision","line","person","slot","before","delta","after")]
               for x in report["revisionAudit"]])
    moves = [
        [v["id"], v["person"], c["contract"], c["event"], c["period"],
         len(c["before"]), len(c["after"]), c["releasedDays"],
         *[amount(c[k]) for k in ("leave", "sickness", "compensation", "netLimit")]]
        for v in report["versions"] for c in v.get("leaveChanges", [])
    ]
    if moves:
        block("Движение отпуска по договорам",
              ["Документ", "Лицо", "Договор", "Событие", "Период", "Дней до", "Дней после",
               "Δ освобождено", "Δ отпускные", "Δ пособие", "Δ компенсация", "Предел по событию"], moves)
    if report["versions"]:
        block(
            "Перерасчёты",
            ["Дата", "Документ", "Лицо", "Период", "Причина", "Δ доход", "Δ ИПН", "Δ к выдаче"],
            [
                [
                    v["date"],
                    v["id"],
                    v["person"],
                    c["period"],
                    v["reason"],
                    *[amount(c["delta"][k]) for k in ("gross", "ipn", "net")],
                ]
                for v in report["versions"]
                for c in v["changes"]
            ],
        )
    visits = [
        [v["id"], v["person"], v["presence"]["country"], y["year"],
         y["fromDays"], y["toDays"], "да" if y["thresholdReached"] else "нет"]
        for v in report["versions"] for y in v.get("presence", {}).get("years", [])
    ]
    if visits:
        block("Дни пребывания по внутреннему критерию РК",
              ["Документ", "Лицо", "Страна соглашения", "Год", "Было", "Стало", "183 дня и более"], visits)
    if report.get("taxReplay"):
        block("Изменение налогов и начислений",
              ["Документ", "Лицо", "Записано", "Начислено за", "Доход", "ИПН", "ОПВ",
               "ВОСМС", "ОПВР", "ОППВ", "СО", "СН", "ООСМС", "СО ГПХ", "ЕП", "До взысканий"],
              [[v["document"], v["person"], v["recorded"], v["period"],
                *[amount(v[k]) for k in ("gross","ipn","opv","vosms","opvr","oppv","so","sn",
                                         "oosms","serviceSO","single","netBeforeOrders")]]
               for v in report["taxReplay"]])
    branch_changes = [
        [v["id"], v["person"], c["period"], unit,
         *[amount(values[k]) for k in ("gross", "ipn", "net", "employer")]]
        for v in report["versions"] for c in v["changes"]
        for unit, values in c.get("byDepartment", {}).items()
    ]
    if branch_changes:
        block("Перерасчёт по подразделениям",
              ["Документ", "Лицо", "Период", "Подразделение", "Δ доход", "Δ ИПН",
               "Δ к выдаче", "Δ работодателя"], branch_changes)
    for f in report["forms"]:
        block(
            f"{f['quarter']} · приказ № {f['edition']} · на {f['through']}",
            ["Строка", "I", "II", "III", "IV / значение"],
            [
                [k, *(nums if isinstance(nums, list) else ["", "", "", nums])]
                for k, nums in sorted(f["lines"].items())
            ],
        )
        if f.get("residenceAudit"):
            block(
                "Статус и приложение",
                [
                    "№ лица",
                    "Начисление",
                    "Гражданство",
                    "Резидентство",
                    "Смена с",
                    "Подтверждение",
                    "Форма",
                    "Даты признания",
                    "Освобождение по СИДН",
                    "Отдельное соглашение по ГПХ",
                ],
                [
                    [
                        a["employee"],
                        a["period"],
                        a["citizenship"],
                        a["tax"],
                        a["effective"] or "",
                        a["confirmedOn"] or "",
                        a["form"],
                        ", ".join(map(str, a["recognized"])),
                        a.get("treaty", {}).get("exempt", ""),
                        a.get("serviceTreaty", {}).get("exempt", ""),
                    ]
                    for a in f["residenceAudit"]
                ],
            )
        if f.get("roundingAudit"):
            block(
                "Округление показателей",
                [
                    "Строка",
                    "Графа",
                    "№ записи",
                    "До округления, тиын",
                    "Отражено, ₸",
                    "Разница, тиын",
                ],
                [
                    [
                        a["line"],
                        a["slot"],
                        a.get("row", ""),
                        a["rawTiyn"],
                        a["shown"],
                        a["changeTiyn"],
                    ]
                    for a in f["roundingAudit"]
                ],
            )
        if f["rounding"]:
            block(
                "Разница округления",
                ["Строка", "Сумма трёх округлений минус округление суммы"],
                sorted(f["rounding"].items()),
            )
        if f["persons"]:
            block(
                "Приложения",
                ["Форма", "Лицо", "Категория", "Графа", "Сумма"],
                [
                    [r["form"], r["person"], r["category"], col, n]
                    for r in f["persons"]
                    for col, n in r["columns"].items()
                ],
            )
    return (
        "".join(parts) + "<p>Выборочная сверка. Отчёт не предназначен для подачи.</p></body></html>"
    )


def fund_sections(ledger, block):
    funds = dict(
        opv="ОПВ",
        opvr="ОПВР",
        oppv="ОППВ",
        ipn="ИПН",
        so="СО",
        sn="СН",
        ep="ЕП",
        vosms="ВОСМС",
        oosms="ООСМС",
    )
    columns = [
        "Начислено к уплате",
        "Перечислено",
        "Возвращено",
        "Зачёт +",
        "Зачёт −",
        "Долг",
        "Просрочено",
        "Переплата",
        "Пеня",
        "Оплачено пени",
        "Пеня к уплате",
        "Переплата пени",
    ]

    def position(i):
        return [
            amount(i[k])
            for k in (
                "amount",
                "paid",
                "refunded",
                "offsetIn",
                "offsetOut",
                "debt",
                "overdue",
                "overpaid",
                "penalty",
                "penaltyPaid",
                "penaltyDebt",
                "penaltyCredit",
            )
        ]

    block(
        "Расчёты с бюджетом и фондами",
        ["Платёж"] + columns,
        [[funds[k], *position(i)] for k, i in ledger["byFund"].items()],
    )
    block(
        "По обязательствам",
        ["Лицо", "Платёж", "Начисление", "Месяц основания", "Срок"] + columns,
        [
            [
                i["person"],
                funds[i["fund"]],
                i["period"],
                i["month"],
                f'{i["deadline"]} (номинально, требуется календарь)'
                if i.get("deadlineReview")
                else i["deadline"],
                *position(i),
            ]
            for i in ledger["items"]
        ],
    )
    if ledger["pending"]:
        block(
            "До выплаты дохода",
            ["Лицо", "Начисление", "Вид", "Сумма"],
            [
                [p["person"], p["period"], funds[k], amount(v)]
                for p in ledger["pending"]
                for k, v in p["amounts"].items()
            ],
        )
    block(
        "Периоды начисления пени",
        [
            "Лицо",
            "Вид",
            "Начисление",
            "С",
            "По",
            "Дней",
            "База",
            "Ставка, %",
            "Множитель",
        ],
        [
            [
                i["person"],
                funds[i["fund"]],
                i["period"],
                s["first"],
                s["last"],
                s["days"],
                amount(s["principal"]),
                amount(s["rateBP"]),
                amount(s["multiplierBP"] // 100),
            ]
            for i in ledger["items"]
            for s in i["segments"]
        ],
    )


def fund_page(result, data):
    from funds import summary

    parts = [
        '<!doctype html><html lang="ru"><meta charset="utf-8"><title>Бюджет и фонды</title>',
        "<style>body{margin:3vw;font:15px system-ui;color:#15364b}th{background:#184764;color:white}div{overflow:auto}td,th{padding:.6em;text-align:right;white-space:nowrap}</style>",
        f"<h1>Обязательства на {data['asOf']} · тенге</h1>",
    ]

    def block(title, header, records):
        parts.extend([f"<h2>{title}</h2>", table(header, records)])

    if "extension" in data:
        parts.append("<aside>Ставки из внешнего документа требуют проверки.</aside>")
    fund_sections(dict(pending=[], **summary(result["items"])), block)
    return "".join(parts) + "</html>"
