"""Render one approved data model, using integer tiyn in every locale."""

import argparse
import json
import sys
from html import escape

from cash import day
from lean_bridge import rule
from register import payroll
from report import unique


def book(data):
    reg = data["register"]
    label = day(data["month"] * 100 + 1)
    selected = [r for r in payroll(reg) if r["period"] == label]
    if len(selected) != len(reg["employees"]):
        raise ValueError("incompleteRegister")
    return rule(
        "reportBook",
        dict(
            organization=reg["organization"],
            month=data["month"],
            run=data["run"],
            version=data["version"],
            payroll=selected,
            profiles=data["profiles"],
            **({"memoDate": data["memoDate"]} if "memoDate" in data else {}),
        ),
    )


LABELS = """sheet|Расчётно-платёжная ведомость|Есеп айырысу-төлем ведомосы|Payroll
slip|Расчётный листок|Есеп айырысу парағы|Payslip
person|Работник|Қызметкер|Employee
name|ФИО|Аты-жөні|Name
contract|Договор|Шарт|Contract
department|Подразделение|Бөлімше|Unit
gross|Начислено|Есептелді|Gross
opv|ОПВ удержано|Ұсталған МЗЖ|Pension withheld
opvTransferred|ОПВ перечислено|Аударылған МЗЖ|Pension remitted
opvDifference|Разница ОПВ|МЗЖ айырмасы|Pension difference
ipn|ИПН|ЖТС|Income tax
vosms|Взносы ОСМС|МӘМС жарналары|Health contributions
oosms|Отчисления ОСМС|МӘМС аударымдары|Health employer
opvr|ОПВР|ЖМЗЖ|Employer pension
oppv|ОППВ|МКЗЖ|Occupational pension
so|СО|ӘА|Social insurance
sn|СН|ӘС|Social tax
employer|За счёт работодателя|Жұмыс беруші есебінен|Employer
withheld|Удержано|Ұсталды|Withheld
net|К выплате|Төленуге тиіс|Net
paid|Выплачено|Төленді|Paid
balance|Задолженность|Берешек|Balance
category|Категория|Санат|Category
admin|Администрация|Әкімшілік|Administration
other|Прочее|Өзге|Other
funding|Финансирование|Қаржыландыру|Funding
document|Основание|Негіз|Basis
account|Счёт|Шот|Account
kind|Вид|Түрі|Kind
amount|Сумма|Сома|Amount
base|Основная оплата|Негізгі төлем|Base
additional|Дополнительная оплата|Қосымша төлем|Additional
bonus|Премия|Сыйлықақы|Bonus
supplement|Доплата|Үстеме ақы|Supplement
leave|Отпускные|Демалыс ақысы|Holiday pay
sick|Больничные|Ауруға байланысты төлем|Sick pay
section|Раздел|Бөлім|Section
title|Должность|Лауазымы|Position
hired|Дата приёма|Қабылдау күні|Start
minutes|Минуты|Минуттар|Minutes
totals|Сводная ведомость|Жиынтық ведомосы|Totals
groups|ФОТ по группам|Топтар бойынша ЕТҚ|Payroll groups
debit|Дебет|Дебет|Debit
credit|Кредит|Кредит|Credit
unmapped|Требуется ручная контировка|Қолмен тексеру қажет|Manual review
memo5|Мемориальный ордер № 5 · проект|Мемориалдық ордер № 5 · жоба|Memorandum № 5 · draft
accounts|Своды по счетам|Шоттар бойынша жиынтық|Accounts
cards|Табель и карточки Т-2 · выписка|Табель және Т-2 · үзінді|Time and T-2 extract
military|Военнообязанные|Әскери міндеттілер|Military register
income|Справка о доходе и ИПН|Табыс және ЖТС туралы анықтама|Income and tax
items|Начисления|Есептеулер|Earnings
basis|Удержания по закону|Заң бойынша ұсталымдар|Statutory deductions
tax|Налоговый кодекс|Салық кодексі|Tax Code
pension|Закон о пенсионном обеспечении|Зейнетақымен қамсыздандыру туралы заң|Pension law
social|Социальный кодекс|Әлеуметтік кодекс|Social Code
health|Закон об ОСМС|МӘМС туралы заң|Health insurance law"""
MONEY = "gross opv opvTransferred opvDifference ipn vosms withheld net paid balance opvr oppv oosms so sn employer amount".split()


def money(n):
    return ("-" if n < 0 else "") + f"{abs(n) // 100}.{abs(n) % 100:02}"


def render(report, lang, slip=None, form=None):
    idx = {"ru": 1, "kk": 2, "en": 3}[lang]
    labels = {x[0]: x[idx] for x in (v.split("|") for v in LABELS.splitlines())}
    kind = form["kind"] if form else ("slip" if slip else "sheet")
    title = labels[kind]
    layout = ""
    if form:
        layout = f' data-edition="{form["edition"]}" data-template="{escape(form["template"])}"'
    buf = [
        f'<!doctype html><html lang="{lang}"{layout}><meta charset="utf-8"><title>{title}</title>',
        "<style>body{font:14px system-ui;color:#142938}table{border-collapse:collapse;width:100%}th,td{padding:.45em;border:1px solid #abc;text-align:right}th{background:#e6eff3}tr{break-inside:avoid}h2{break-after:avoid}@page{size:A4 landscape;margin:12mm}</style>",
        f"<h1>{title} · {escape(report['organization'])} · {report['month']} · {escape(report['run'])} v{report['version']} · KZT</h1>",
    ]

    def table(name, keys, entries):
        cols = keys.split()
        buf.append(
            "<h2>"
            + labels[name]
            + "</h2><table><thead><tr>"
            + "".join("<th>" + labels[k] + "</th>" for k in cols)
            + "</tr></thead><tbody>"
        )
        for row in entries:
            buf.append("<tr>")
            for k in cols:
                v = row[k]
                if k in MONEY:
                    v = money(v)
                elif k in ("category", "section", "kind"):
                    v = labels[v]
                buf.append("<td>" + escape(str(v)) + "</td>")
            buf.append("</tr>")
        buf.append("</tbody></table>")

    worker = "person name department contract"
    summary = "gross withheld net paid balance"
    charges = "opv opvTransferred ipn vosms opvr oppv so sn oosms employer"
    if kind == "income":
        table("income", worker + " gross opv vosms ipn withheld net", [slip])
    elif form and kind == "sheet":
        fields = "gross opv vosms ipn withheld net paid balance"
        table("sheet", worker + " " + fields, report["slips"])
        table("totals", fields, [report["totals"]])
    elif slip is not None:
        table("slip", worker + " " + summary, [slip])
        table("items", "kind document amount", slip["items"])
        table("basis", "opv opvTransferred opvDifference vosms ipn", [slip])
        if slip["orders"]:
            table("withheld", "document amount", slip["orders"])
        for code, law in slip["grounds"].items():
            buf.append(f"<p>{labels[code]} — {labels[law]}</p>")
        buf.append(
            f"<p>{labels['opvTransferred']} · {escape(slip['opvTransfer']['document'])}</p>"
        )
    else:
        table("sheet", worker + " " + summary, report["slips"])
        table("totals", summary, [report["totals"]])
        table("totals", charges, [report["totals"]])
        table("groups", "category department funding " + summary, report["groups"])
        table("groups", "category department funding " + charges, report["groups"])
        table("income", "person name gross opv vosms ipn net", report["slips"])
        if "form405" in report:
            draft = report["form405"]
            buf.append(f"<h2>405 · {draft['date']} · № {draft['edition']}</h2>")
            table("memo5", "kind debit credit amount", draft["lines"])
            if draft["unmapped"]:
                table("unmapped", "kind amount", draft["unmapped"])
        for key in ["memo5", "sick"]:
            table(
                key,
                "person department funding document account kind amount",
                report[key],
            )
        table("accounts", "section department account amount", report["accounts"])
        table("cards", worker + " title hired minutes", report["cards"])
        table("military", worker + " title hired", report["military"])
    return "".join(buf) + "</html>"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--html", choices=["ru", "kk", "en"])
    args = parser.parse_args()
    result = book(json.load(sys.stdin, object_pairs_hook=unique))
    print(
        render(result, args.html)
        if args.html
        else json.dumps(result, ensure_ascii=False)
    )
