"""Strict JSON input on stdin, a standalone demonstration slip on stdout."""
import html
import json
from career_report import staff_table, career_page, basis_table
from extra_report import NOTES, breakdown, leave_section, family_section
import subprocess
import sys
from pathlib import Path

BINARY = Path(__file__).resolve().parents[1] / ".lake/build/bin/payroll"


def unique(pairs):
    obj = dict(pairs)
    if len(obj) != len(pairs):
        raise ValueError("duplicate key")
    return obj


def amount(tiyn):
    sign = "−" if tiyn < 0 else ""
    tenge, cents = divmod(abs(tiyn), 100)
    whole = f"{tenge:,}".replace(",", " ")
    return sign + whole + (f",{cents:02d}" if cents else "")


def render(slip, request):
    rows = [
        ("Начислено", "gross", "Оклад пропорционально явке"),
        ("ОПВ", "opv", "СК ст. 249"),
        ("ВОСМС", "vosms", "ОСМС ст. 28–29"),
        ("Базовый вычет", "basic_deduction", "НК ст. 403, 437"),
        ("Облагаемый доход", "taxable", "НК ст. 439"),
        ("ИПН", "ipn", "НК ст. 363, ст. 441"),
        ("К выплате", "net", "Начислено за вычетом ОПВ, ВОСМС и ИПН"),
        ("ОПВР", "opvr", "СК ст. 248, 251"),
        ("ООСМС", "oosms", "ОСМС ст. 27, 29"),
        ("СО", "so", "СК ст. 243–246"),
        ("СН", "sn", "НК ст. 555–558"),
        ("Затраты", "gross_plus_employer", "Начислено и четыре платежа работодателя"),
    ]
    period = slip["period"]
    if period < "2026-01":
        old = {
            "basic_deduction": ("Стандартный вычет", "НК ст. 346"),
            "taxable": ("Облагаемый доход", "НК ст. 353" if period < "2025-01" else "НК ст. 356"),
            "ipn": ("ИПН", "НК ст. 320, 353"),
            "sn": ("СН", "НК ст. 484–486, за вычетом СО"),
        }
        if period < "2024-01":
            old["opvr"] = ("ОПВР", "Начало начисления с января 2024 года")
        if period < "2023-07":
            old["opv"] = ("ОПВ", "Закон о пенсионном обеспечении № 105-V")
            old["so"] = ("СО", "Закон об обязательном социальном страховании № 286-VI")
        rows = [(old[k][0], k, old[k][1]) if k in old else (label, k, basis)
                for label, k, basis in rows]
    body = "".join(
        f"<tr><th>{label}</th><td>{amount(slip[key])}</td><td>{basis}</td></tr>"
        for label, key, basis in rows
    )
    prior, end = request["opening"], slip["closing"]
    return f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Расчёт за {html.escape(slip['period'])}</title>
<style>body{{font:16px system-ui;color:#18334b;margin:3em auto;max-width:52em}}
table{{border-collapse:collapse;width:100%}}th,td{{text-align:left;padding:.6em;border-bottom:1px solid #ccd}}
td:nth-child(2){{text-align:right;white-space:nowrap;font-variant-numeric:tabular-nums}}
tr:nth-child(7),tr:last-child{{background:#dbf6ed;font-weight:bold}}</style>
<h1>Расчёт за {html.escape(slip['period'])}</h1>
<p>Демонстрационный листок · {html.escape(slip['version'])} · суммы в тенге</p>
<p>Оклад {amount(request['salary'])} ₸. Отработано {slip['worked_minutes']} мин
из {slip['scheduled_minutes']} мин ({duration(slip['scheduled_minutes'])} по графику).</p>
<table><thead><tr><th>Статья</th><th>Сумма, ₸</th><th>Основание</th></tr></thead>
<tbody>{body}</tbody></table>
<p>Облагаемый доход с начала года вырос с {amount(prior['taxable'])} до {amount(end['taxable'])} ₸.
ИПН за месяц равен {amount(end['tax'])} − {amount(prior['tax'])} = {amount(slip['ipn'])} ₸.</p>
<p>Выплата и перечисление налогов этим расчётом не подтверждены.</p></html>"""



def duration(n):
    h, minutes = divmod(n, 60)
    return f"{h:02}:{minutes:02}"


def calendar_page(result, data):
    from datetime import date
    names = "Январь Февраль Март Апрель Май Июнь Июль Август Сентябрь Октябрь Ноябрь Декабрь".split()
    parts = [f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Производственный календарь РК · {data['year']}</title>
<style>body{{font:15px system-ui;margin:2em auto;max-width:1100px;color:#153853}}
main{{display:grid;grid-template-columns:repeat(auto-fit,minmax(300px,1fr));gap:1em}}
section{{break-inside:avoid}}table{{width:100%;text-align:center;border-spacing:3px}}
td{{border-radius:4px;background:#eef4f6;padding:3px}}small{{display:block;font-size:10px}}
.off{{background:#e7e5ff}}.holiday{{background:#ffd6c2}}.special{{background:#b8eadc}}
@media print{{body{{font-size:10px;print-color-adjust:exact}}main{{grid-template-columns:repeat(3,1fr)}}td{{padding:0}}}}</style>
<h1>Казахстан · {data['year']}</h1>
<p>{data['week']} рабочих дней в неделю · {data['hours']} ч · за год
{result['workingDays']} рабочих дней · {duration(result['minutes'])} ч:мин</p>
<p><span class="holiday">Праздник</span> · <span class="special">Религиозный выходной</span> ·
<span class="off">Выходной по календарю</span> · под датой указана норма в часах и минутах</p><main>"""]
    for m, name in enumerate(names, 1):
        days = [row for row in result["days"] if row["date"] // 100 % 100 == m]
        count = sum(bool(row["minutes"]) for row in days)
        parts.append(f"<section><h2>{name} · {count} дн. · {duration(result['monthlyMinutes'][m-1])}</h2>"
                     "<table><tr>" + "".join(f"<th>{w}</th>" for w in "Пн Вт Ср Чт Пт Сб Вс".split()) + "</tr>")
        offset = date(data["year"], m, 1).weekday()
        for i, row in enumerate(days):
            if not i:
                parts.append("<tr>" + "<td></td>" * offset)
            elif (i + offset) % 7 == 0:
                parts.append("</tr><tr>")
            cls = ("holiday" if row["holiday"] else "special" if row["mandatoryOff"] else
                   "off" if not row["minutes"] else "work")
            time = duration(row["minutes"]) if row["minutes"] else "—"
            parts.append(f'<td class="{cls}">{i+1}<small>{time}</small></td>')
        parts.append("</tr></table></section>")
    return "".join(parts) + "</main></html>"


def exit_section(result):
    a = result.get("exitAudit")
    if not a:
        return ""
    note = "Согласование требуется" if a["requiresApproval"] else "Основание закрытия учтено"
    doc = html.escape(a["document"] or "баланс недели")
    plan = (f'<p>План вахты {a["planned"]} мин. Вне периода {a["outsidePlan"]} мин.</p>'
            if "planned" in a else "")
    return (f'<h2>Закрытие по {date_text(a["through"])} включительно</h2>'
            f'<p>По календарю {a["calendar"]} мин. Индивидуальная норма {a["individual"]} мин ({doc}). '
            f'Исключено {a["relief"]} мин. Осталось {a["norm"]} мин. Явка {a["actual"]} мин.</p>'
            f'{plan}<p>Сверхурочные {a["overtime"]} мин. Доплата {amount(a["premium"])} ₸. {note}.</p>')


def boundary_section(result):
    rows = []
    for v in result.get("afterNight", []):
        rows.append(f"<h2>После ночной смены · {html.escape(v['id'])}</h2>"
                    f"<p>Смена завершена {date_text(v['date'])} в {duration(v['finish'])}. "
                    f"Обращение в {duration(v['minute'])}. "
                    f"После полуночи отработано {v['worked']} мин.</p>"
                    f"<p>Освобождение по листу {date_text(v['start'])}, "
                    f"по п. {v['rule']} ожидается {date_text(v['expected'])}. "
                    f"Пропущено по графику в пределах листа {v['missed']} мин до ограничений.</p>")
        if v["rule"] == 18:
            rows.append("<p><strong>Госпитализация в день окончания смены. "
                        "Сверьте часы работы и дату поступления в стационар.</strong></p>")
        if v["start"] != v["expected"]:
            rows.append("<p><strong>Сверьте дату освобождения и основание выдачи листа. "
                        "Дата сохранена. Окончательный расчёт приостановлен.</strong></p>")
        if v["afterRelease"]:
            rows.append(f"<p><strong>За пределами листа остаётся {v['afterRelease']} мин "
                        "утренней части смены. Сверьте выход на работу или продолжение листа.</strong></p>")
        if v["uncovered"]:
            rows.append(f"<p><strong>До начала освобождения пропущено {v['uncovered']} мин. "
                        "Для этих минут требуется отдельное основание. Пособие за них не начислено.</strong></p>")
    for shift in result.get("boundaryShifts", []):
        reason = ["граница учётных периодов" if shift["periodEnd"] else "один учётный период"]
        if shift["amendment"]:
            reason.append("вступление в силу п. 10 ст. 75")
        rows.append(f"<h2>Смена через полночь · {date_text(shift['date'])} {duration(shift['start'])}"
                    f" — {date_text(shift['next'])} {duration(shift['stop'])}</h2>"
                    f"<p>{' · '.join(reason)}</p>"
                    "<table><tr><th>Дата</th><th>Перерыв</th><th>Факт</th><th>Ночь</th>"
                    "<th>Праздник или выходной</th><th>Из них ночью</th></tr>")
        for side, d in (("left", shift["date"]), ("right", shift["next"])):
            part = shift[side]
            rows.append(f"<tr><td>{date_text(d)}</td><td>{shift[side+'Break']} мин</td>"
                        + "".join(f"<td>{part[k]} мин</td>" for k in ("actual","night","special","overlap"))
                        + "</tr>")
        rows.append("</table>")
        if shift["repeated"]:
            rows.append(f"<p>В факт до полуночи включено {shift['repeated']} повторных минут.</p>")
    if windows := result.get("windows"):
        rows.append("<h2>Учётные периоды</h2><table><tr><th>Период</th><th>Норма</th><th>Факт</th>"
                    "<th>Исключено</th><th>Сверхурочные</th><th>Доплата</th></tr>")
        for w in windows:
            closed = w["overtime"] is not None
            extra = f"{w['overtime']} мин" if closed else "открыт"
            pay = amount(w["premium"]) + " ₸" if closed else "—"
            rows.append(f"<tr><td>{date_text(w['first'])} — {date_text(w['through'])}</td>"
                        f"<td>{w['norm']} мин</td><td>{w['actual']} мин</td><td>{w['excluded']} мин</td>"
                        f"<td>{extra}</td><td>{pay}</td></tr>")
        rows.append("</table><p>Доплаты включены в начисления соответствующего месяца.</p>")
    return "".join(rows)


def transition_section(result):
    t = result.get("transition")
    if not t:
        if result.get("approval"):
            return "<p>Основание досрочного расчёта · " + html.escape(result["approval"]) + "</p>"
        return ""
    detail = (f"<h2>Сверхурочные на границе 8 июня 2026 года</h2>"
              f"<p>Работа в праздничные и выходные дни. До 8 июня — {t['before']} мин, "
              f"с 8 июня — {t['after']} мин. Норма едина для всех вариантов.</p>"
              "<table><tr><th>Расчёт</th><th>Переработка</th><th>Доплата</th></tr>")
    labels = {"old": "По прежнему правилу", "byDate": "По датам работы",
              "atClose": "По правилу на конец периода"}
    for key, label in labels.items():
        detail += (f"<tr><td>{label}</td><td>{t[key]} мин</td>"
                   f"<td>{amount(t[key+'Premium'])} ₸</td></tr>")
    method = t.get("method", "byDate")
    difference = t[method + "Premium"] - t["atClosePremium"]
    status = "Предварительно" if "overtimeTransitionReview" in result["warnings"] else "Применено"
    detail += (f"</table><p>{status} {labels[method].lower()}. Разница с расчётом на конец периода "
               f"составляет {amount(difference)} ₸ до удержаний.</p>")
    if "pre" in t:
        for label, part in (("До 8 июня", t["pre"]), ("С 8 июня", t["post"])):
            detail += (f"<p>{label} · факт {part['actual']} мин, ночные {part['night']} мин, "
                       f"из ночных в праздники и выходные {part['overlap']} мин.</p>")
        detail += f"<p>Исключено из расчёта сверхурочных {t['excluded']} мин.</p>"
    if t.get("basis"):
        detail += f"<p>Обоснование · {html.escape(t['basis'])}</p>"
    if t["approval"]:
        detail += f"<p>Основание выбора · {html.escape(t['approval'])}</p>"
    elif "overtimeTransitionReview" in result["warnings"]:
        detail += "<p><strong>Итоговое закрытие требует документированного решения.</strong></p>"
    return detail


def trip_section(month):
    if not (trip := month.get("trip")):
        return ""
    method = "по дням" if trip["basis"] == "day" else "по часам"
    days = ", ".join(date_text(d) for d, n in trip["byDate"] if n)
    prior = trip.get("before")
    heading = "Командировка с первого дня" if trip["first"] == trip["hireDate"] else (
        "Командировка в месяце приёма" if prior else "Продолжение командировки")
    detail = ""
    salary = trip["first"] == trip["hireDate"]
    if prior:
        salary = prior["average"]["source"] == "salary"
        status = "Подтверждено" if prior.get("gross") is not None else "Предварительно, требуется подтверждение"
        unit = "день" if trip["basis"] == "day" else "час"
        detail = (
            f"<p>{status} · {html.escape(prior['document'])}. До выезда отработано "
            f"{prior['workedDays']} дн. / {duration(prior['minutes'])}. "
            f"В базе {amount(prior['included'])} ₸, в том числе доплаты {amount(prior['regularExtra'])} ₸. "
            f"Исключено из среднего {amount(prior['excluded'])} ₸. "
            f"Справочный средний за {unit} · {amount(prior['average']['rate'])} ₸.</p>"
        )
    rule = " при отсутствии начислений по п. 12 Правил № 908" if salary else ""
    return (
        f"<h2>{heading} · {html.escape(trip['order'])}</h2>"
        f"<p>{date_text(trip['first'])} — {date_text(trip['last'])} · "
        f"календарных дней {trip['calendarDays']}, рабочих {trip['paidDays']}, "
        f"учтено {duration(trip['minutes'])}. Расчёт {method}.</p>"
        f"<p>Рабочие даты · {days or 'нет'}</p>"
        f"<p>Полная норма месяца · {trip['fullDays']} дн. / {duration(trip['fullMinutes'])}. "
        f"Ставки из оклада{rule} "
        f"составляют {amount(trip['dayRate'])} ₸ за день и {amount(trip['hourRate'])} ₸ за час.</p>{detail}"
        f"<p>Зарплата по ст. 127 ТК РК до доплат · <strong>{amount(trip['basePay'])} ₸</strong>. "
        f"Отдельная доплата за поездку · {amount(trip['supplement'])} ₸. "
        "Обе суммы включены в начисление. Средний повторно не начисляется. Суточные и расходы отдельно.</p>"
    )


def period_page(result, data):
    status = "Период закрыт" if result["closed"] else "Предварительно, период открыт"
    warnings = ", ".join(result["warnings"])
    extra = "ещё не определены" if result["overtime"] is None else duration(result["overtime"])
    daily = data.get("firstTrip", {}).get("basis") == "day"
    title = "Оплата по дням" if daily else "Суммированный учёт"
    intro = f"""<h1>{title} · {status}</h1>
<p>Норма {duration(result['norm'])}, явка {duration(result['actual'])}, сверхурочные {extra}.</p>"""
    if "rotation" in result:
        r = result["rotation"]
        intro += (f"<p>Вахта · график {html.escape(r['document'])} · план {duration(r['planned'])}"
                  f" · пропущено {duration(r['missed'])} · путь отдельно {duration(r['travel'])}.</p>")
    intro += exit_section(result) + boundary_section(result) + transition_section(result)
    if warnings:
        intro += f"<p><strong>Требуется проверка · {html.escape(warnings)}</strong></p>"
    if not result["closed"] or warnings:
        intro += "<p>Не использовать для окончательной выплаты.</p>"
    pages = []
    for m, terms in zip(result["months"], data["months"]):
        page = render(m["slip"], dict(salary=terms["salary"], opening=m["opening"]))
        start = page.index("<h1>")
        if not pages:
            pages.append(page[:start] + intro)
        detail = f"""<p>Ночные {m['night']} мин · Праздничные {m['holiday']} мин ·
Праздники и выходные вместе {m['special']} мин · из них ночных {m['overlap']} мин.</p>
<p>Месячная норма {duration(m['fullNorm'])}. Оплачиваемые минуты с коэффициентами
{m['weightedHalfMinutes']}/2 до сверхурочных. Доплата за сверхурочные
{amount(m['overtimePremium'])} ₸. Поправка {amount(terms['adjustment'])} ₸.</p>"""
        if daily:
            detail = f"<p>Поправка {amount(terms['adjustment'])} ₸.</p>"
        detail = trip_section(m) + detail
        pages.append(page[start:].replace("</html>", "").replace("<table>", detail + "<table>", 1))
    return "".join(pages) + "</html>"



def advance_page(result, data):
    return f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Аванс · LeanPayrollKZ</title>
<style>body{{font:18px system-ui;max-width:44em;margin:4em auto;color:#18334b}}</style>
<h1>Предварительный расчёт аванса</h1>
<p>Согласованная чистая база · {amount(data['approvedNet'])} ₸</p>
<p>По условиям работодателя · {amount(result['target'])} ₸</p>
<p>Уже выплачено · {amount(result['paid'])} ₸</p>
<h2>Предложено к выплате · {amount(result['proposed'])} ₸</h2>
<p>Сверх плана · {amount(result['abovePlan'])} ₸</p>
<p>Перевод денег и автоматическое удержание не выполняются.</p></html>"""


def rounding_note(event):
    return ("<p>Для сверки при округлении среднедневных часов до сотых · "
            f"{amount(event['roundedHoursGross'])} ₸. В начислении используется точное отношение.</p>")


def date_text(date):
    return f"{date%100:02}.{date//100%100:02}.{date//10000}" if date else "—"


def revision_section(event):
    if not (revision := event.get("revision")):
        return ""
    out = ["<h3>Перерасчёт отпуска</h3>",
           f"<p>До изменений {amount(revision['original'])} ₸ · "
           f"разница {amount(revision['delta'])} ₸. Автоматического удержания нет.</p>",
           f"<p>По исходной доле {amount(revision['initial'])} ₸ · "
           f"по долям с дат изменений {amount(revision['effective'])} ₸.</p>"]
    if decision := revision["decision"]:
        method = "исходная доля" if decision["method"] == "initial" else "доля по датам"
        out.append(f"<p>Выбор · {method} · {html.escape(decision['document'])}</p>")
    out.append("<table><tr><th>Период</th><th>Полный оклад</th><th>Доля по договору</th>"
               "<th>Коэф.</th><th>Дни без праздников</th><th>Сумма</th></tr>")
    for part in revision["segments"]:
        change = part["change"]
        ref = "<br>" + html.escape(change["document"]) if change else ""
        n, d = part["index"]
        out.append(f"<tr><td>{date_text(part['first'])} — {date_text(part['last'])}{ref}</td>"
                   f"<td>{amount(part['fullSalary'])}</td><td>{amount(part['loadBP'])}%</td>"
                   f"<td>{n}/{d}</td><td>{part['calendarDays']}</td>"
                   f"<td>{amount(part['amount'])}</td></tr>")
    out.append("</table>")
    for m in revision["months"]:
        out.append(f"<p>{m['month']} · {amount(m['original'])} → {amount(m['amount'])} ₸ "
                   f"· разница {amount(m['delta'])} ₸</p>")
    return "".join(out)


def interruption_section(job):
    rows = []
    if a := job.get("adjustment"):
        order = a["transfer"] or a["recall"]
        title = "Перенос" if a["transfer"] else "Отзыв"
        rows.append(f"<h3>{title} · {html.escape(order['order'])} · {date_text(order['date'])}</h3>"
                    f"<p>По исходному приказу {amount(a['original'])} ₸ · "
                    f"изменение отпускных {amount(a['delta'])} ₸.</p>"
                    "<p>Исключены из отпуска · " + ", ".join(map(date_text, a["released"])) + "</p>"
                    f"<p>Использовано {len(a['dates'])} дн. · назначено заново {a['rebooked']} · "
                    f"осталось перенести {a['deferred']}.</p>")
        if order.get("decision") == "pay":
            rows.append(f"<p>Компенсация за {len(a['released'])} дн. · {amount(a['compensation'])} ₸.</p>")
            if proof := order.get("settlement"):
                rows.append(f"<p>Уже зачтено {amount(proof['credited'])} ₸ · {html.escape(proof['document'])}."
                            f" Осталось зачесть или выплатить · {amount(a['toSettle'])} ₸.</p>")
        if e := job.get("replacement"):
            rows.append(f"<h3>Новый отпуск · {html.escape(a['newOrder'])}</h3>"
                        f"<p>{date_text(e['start'])} — {date_text(e['last'])} · "
                        f"срок оплаты {date_text(e['due'])} · средний {amount(e['average']['rate'])} ₸ · "
                        f"начислено {amount(e['gross'])} ₸.</p>")
            rows.append(revision_section(e))
        rows.append("<p>Удержания рассчитываются отдельно в регистре зарплаты. Зарплата за отработанное время учитывается отдельно.</p>")
    for e in job.get("sickness", []):
        rows.append(f"<h3>Больничный · {html.escape(e['id'])}</h3>"
                    f"<p>{date_text(e['start'])} — {date_text(e['last'])} · "
                    f"пособие {amount(e['gross'])} ₸.</p>")
        if e["excludedDates"]:
            rows.append("<p>Исключены из пособия · " + ", ".join(map(date_text, e["excludedDates"])) + "</p>")
        if trace := e.get("sickIndex"):
            rows.append("<h4>Повышение при расчёте пособия</h4>")
            for part in trace:
                n, d = part["index"]
                rows.append(f"<p>{date_text(part['date'])} · коэффициент {n}/{d} · "
                            f"до лимита {amount(part['beforeLimit'])} ₸.</p>")
        for line in e["lines"]:
            rows.append(f"<p>{line['month']} · до лимита {amount(line['beforeLimit'])} ₸ · "
                        f"после лимита {amount(line['amount'])} ₸.</p>")
    return "".join(rows)


def benefit_page(result, data):
    labels = {"average":"Средний заработок", "leave":"Отпуск", "sick":"Больничный",
              "injury":"Производственная травма", "termination":"Увольнение"}
    rows = ["""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>События и расчёты · LeanPayrollKZ</title><style>
body{font:16px system-ui;max-width:58em;margin:3em auto;color:#16354a}
h2{border-top:2px solid #31796b;padding-top:1em}table{border-collapse:collapse;width:100%}
th,td{text-align:right;padding:.65em;white-space:nowrap;border-bottom:1px solid #ccd}
td:first-child,th:first-child{text-align:left}strong{color:#126354}
</style><h1>События и расчёты</h1><p>Казахстан · суммы в тенге · демонстрационные данные</p>"""]
    if data.get("mode") in ("concurrentLeave", "singleLeave"):
        title = "Внутреннее совместительство" if result["internal"] else "Внешнее совместительство"
        if data["mode"] == "singleLeave":
            title = "Отпуск по одному договору"
        rows.append(f"<h2>{title}</h2><p>Первоначальный основной отпуск по {date_text(result['mainLast'])}</p>")
        for flag in result["warnings"]:
            rows.append(f"<p>Проверить · {NOTES.get(flag, html.escape(flag))}</p>")
        for job in result["jobs"]:
            event = job["event"]
            period = (f"{date_text(event['start'])} — {date_text(event['last'])} · "
                      f"срок оплаты {date_text(event['due'])}" if event["last"] else "Весь отпуск перенесён")
            rows.append(f"<h2>{html.escape(job['employer'])} · {html.escape(job['contract'])}"
                        f" · {amount(job['loadBP'])}% ставки</h2>"
                        f"<p>{period}</p>"
                        f"<p>Средний заработок {amount(event['average']['rate'])} ₸ · "
                        f"отпускные <strong>{amount(event['gross'])} ₸</strong></p>")
            rows.append(basis_table(event,{},amount))
            rows.append(revision_section(event))
            rows.append(interruption_section(job))
            for link in job.get("chain", []):
                e = link["event"]
                dates = (f"{date_text(e['start'])} — {date_text(e['last'])}" if e["last"]
                         else "Весь отпуск перенесён")
                rows.append(f"<h3>Приказ {html.escape(link['order'])} · {html.escape(e['id'])} "
                            f"из {html.escape(link['parent'])}</h3>"
                            f"<p>{dates} · срок оплаты {date_text(e['due'])} · "
                            f"средний {amount(e['average']['rate'])} ₸ · начислено {amount(e['gross'])} ₸.</p>")
                rows.append(revision_section(e))
                rows.append(interruption_section(link))
                if "roundedHoursGross" in e:
                    rows.append(rounding_note(e))
            if "roundedHoursGross" in event:
                rows.append(rounding_note(event))
            balance = job["orderBalance"]
            rows.append(f"<h3>Остаток по приказу · {balance['deferred']} дн.</h3>"
                        f"<p>Из {balance['granted']} дн. использовано {balance['used']}, "
                        f"компенсировано {balance['compensated']}.</p>")
            if "book" in job:
                rows.append(leave_section(job["book"], amount))
        if result["unpaidDates"]:
            rows.append("<p>Без сохранения заработной платы по просьбе работника · "
                        + ", ".join(map(date_text, result["unpaidDates"])) + "</p>")
        elif result["differenceDays"]:
            rows.append(f"<p>Разница {result['differenceDays']} дн. Заявление не указано.</p>")
        if alignment := data.get("alignment"):
            rows.append(f"<p>Проверка дат по договорам · {html.escape(alignment['document'])}</p>")
        rows.append("<h2>Начисления по договорам до удержаний</h2>")
        if result.get("previews"):
            rows.append("<p>Предварительная оценка до проверки основания.</p>")
        for m in result["months"] or result.get("previews", []):
            parts = ", ".join(f"{html.escape(c['contract'])} · {amount(c['gross'])} ₸" for c in m["contracts"])
            rows.append(f"<p>{m['month']} · {amount(m['gross'])} ₸ ({parts})</p>")
        return "".join(rows) + "</html>"
    if data.get("mode") in ("family", "leaveBook") or "leaveBook" in result:
        section = result.get("leaveBook", result)
        renderer = family_section if data.get("mode") == "family" else leave_section
        rows.append(renderer(section, amount))
        rows.extend(f"<p>{NOTES.get(flag, html.escape(flag))}</p>" for flag in section["warnings"])
        if data.get("mode") in ("family", "leaveBook"):
            return "".join(rows) + "</html>"
    warnings = result.get("warnings", result.get("time", {}).get("warnings", []))
    for flag in ("leaveLoadReview", "leaveSalaryReview"):
        if flag in warnings:
            rows.append(f"<p><strong>{NOTES[flag]}</strong></p>")
    if "historicalBenefitReview" in warnings:
        rows.append("<p><strong>Расчёт за 2023 год требует сверки графика и методики "
                    "до вступления в силу приказа № 504.</strong></p>")
    if "time" in result:
        data = data["benefits"]
        summary = result["time"]
        rows.append(exit_section(summary) + boundary_section(summary) + transition_section(summary))
        rows.append(f"<p>Сверхурочные за период · {summary['overtime']} мин</p>")
        if summary["warnings"]:
            rows.append("<strong>Требуется проверка · " +
                        html.escape(", ".join(summary["warnings"])) + "</strong>")
        for m in summary["months"]:
            rows.append(trip_section(m))
            rows.append(f"<p>{m['month']} · по табелю {amount(m['gross'])} ₸, "
                        f"из них доплата за сверхурочные {amount(m['overtimePremium'])} ₸</p>")
    if "loadBP" in data:
        rows.append(f"<p>Доля ставки · {amount(data['loadBP'])}%</p>")
    rate_unit = "день" if data["basis"] == "day" else "час"
    for e in result["events"]:
        avg = e["average"]
        source = {"current":"расчётный период", "previous":"предшествующий период",
                  "salary":"текущий оклад", "beforeTrip":"заработок до выезда"}[avg["source"]]
        rows.append(f"""<h2>{labels[e['kind']]} · {html.escape(e['id'])}</h2>
<p>{date_text(e['start'])} — {date_text(e['last'])} · средний заработок за {rate_unit}
<strong>{amount(avg['rate'])} ₸</strong> ({source})</p>""")
        if e["due"]:
            rows.append(f"<p>Крайний срок оплаты · {date_text(e['due'])}</p>")
        rows.append(basis_table(e,data,amount))
        if e["kind"] == "average":
            continue
        rows.append(revision_section(e))
        if "roundedHoursGross" in e:
            rows.append(rounding_note(e))
        if e.get("sickDocument"):
            rows.append("<p>Сверка часов и суммы по больничному · " +
                        html.escape(e["sickDocument"]) + "</p>")
        if e.get("pendingDates"):
            rows.append("<p><strong>Дни после прекращения договора требуют отдельного решения. "
                        "Они не включены в предварительную сумму.</strong> " +
                        ", ".join(map(date_text, e["pendingDates"])) + "</p>")
        if h := e.get("hourBasis"):
            rows.append(f'<p>Баланс за год · {amount(h["annualMinutes"] * 100 // 60)} ч / {h["annualDays"]} дн. '
                        f'За {h["days"]} дн. примерно {amount(100*h["balanceMinutes"])} мин. '
                        f'По балансу {amount(h["balanceAmount"])} ₸.</p>')
            if "weekMinutes" in h:
                rows.append(f'<p>По рабочим дням недели ({h["week"]} дн.) · {amount(100*h["weekMinutes"])} мин, '
                            f'{amount(h["weekAmount"])} ₸.</p>')
        for x in e.get("sickBasis", []):
            ceiling = "без денежного лимита" if x["limit"] is None else f'предел {amount(x["limit"])} ₸'
            rows.append(f'<p>{x["month"]} · Пропущено по графику {x["rosterMinutes"]} мин. '
                        f'Учтено {x["minutes"]} мин, {ceiling}. Для сравнения по рабочей неделе '
                        f'{x["weekMinutes"]} мин, {amount(x["weekAmount"])} ₸.</p>')
            if x.get("priorMinutes"):
                rows.append(f'<p>Ранее учтено {x["priorMinutes"]} мин. '
                            f'Месячная норма {x["normMinutes"]} мин.</p>')
            if x["month"] >= 202401 and x["windowDelta"]:
                rows.append(f'<p>Проверьте период ограничения часов. Если ограничить пропущенные часы '
                            f'нормой за дни болезни, пособие составит {amount(x["eventCapAmount"])} ₸. '
                            f'Разница с месячным расчётом {amount(x["windowDelta"])} ₸.</p>')
        if e.get("comparison"):
            c = e["comparison"]
            method = {"roster":"по графику", "week":"по рабочим дням недели", "balance":"по годовому балансу"}[c["method"]]
            rows.append(f"<p>График за 2023 год · {c['minutes']} мин, {amount(c['roster'])} ₸. "
                        f"Годовой баланс · {amount(c['balance'])} ₸. "
                        f"График минус баланс · {amount(c['difference'])} ₸.</p>"
                        f"<p>Применён расчёт {method}. Основание · {html.escape(c['document'])}</p>")
        if e["excludedDates"]:
            rows.append("<p>Не оплачены по больничному · " +
                        ", ".join(map(date_text, e["excludedDates"])) + "</p>")
        if e["kind"] == "termination":
            rows.append(f"<p>Неиспользованный отпуск · {amount(e['unusedPay'])} ₸. "
                        f"Потеря работы · {amount(e['severance'])} ₸.</p>")
            if e.get("taxDocument"):
                rows.append("<p>Классификация выплаты работодателя для расчёта платежей · " +
                            html.escape(e["taxDocument"]) + "</p>")
            elif e["severance"]:
                rows.append("<p>Для расчёта удержаний нужна проверка источника и состава выплат.</p>")
        unit = ("Минуты" if (data["basis"] == "hour" and e["kind"] == "leave") or (data["basis"] == "summed" and e["kind"] in ("sick","injury"))
                else "Дни отпуска" if e["kind"] == "termination" else "Дни")
        rows.append(f"<table><tr><th>Месяц</th><th>{unit}</th><th>До лимита</th><th>Начислено</th></tr>")
        for line in e["lines"]:
            ym = line["month"]
            rows.append(f"<tr><td>{ym//100}-{ym%100:02}</td><td>{line['units']}</td>"
                        f"<td>{amount(line['beforeLimit'])}</td><td>{amount(line['amount'])}</td></tr>")
        rows.append(f"</table><p>Всего до удержаний · <strong>{amount(e['gross'])} ₸</strong></p>")
    if result.get("previews"):
        rows.append("<p><strong>Предварительная оценка. Выдача до проверки не подтверждена.</strong></p>")
    for item in result["settlements"] or result.get("previews", []):
        s = item["slip"]
        rows.append(f"<h2>Расчёт за {s['period']}</h2><table>")
        for key, name in [("gross","Начислено"),("opv","ОПВ"),("vosms","ВОСМС"),
                          ("ipn","ИПН"),("net","После удержаний")]:
            rows.append(f"<tr><td>{name}</td><td>{amount(s[key])}</td></tr>")
        for key,name in [("paid","Авансы"),("due","К выдаче"),("overpaid","Переплата к проверке")]:
            rows.append(f"<tr><td>{name}</td><td><strong>{amount(item[key])}</strong></td></tr>")
        rows.append("</table>")
    if not result["settlements"] and not result.get("previews"):
        rows.append("<p>Налоги и авансы не рассчитаны. Показано начисление до удержаний.</p>")
    return "".join(rows) + "<p>Этот расчёт не подтверждает перечисление денег.</p></html>"


def window_comparison(audit):
    labels = dict(opv="ОПВ", opvr="ОПВР", vosms="ВОСМС", oosms="ООСМС", so="СО",
                  sn="СН", ipn="ИПН", employer="Работодатель", net="На руки")
    out = ["<h3>Смена статуса · сравнение за один месяц, ₸</h3>",
           "<table><tr><th>Показатель</th><th>По датам</th>"
           "<th>На конец месяца</th><th>Принято</th></tr>"]
    for field, label in labels.items():
        cells = "".join(f"<td>{amount(audit[k][field])}</td>" for k in ("segments", "end", "selected"))
        out.append(f"<tr><td>{label}</td>{cells}</tr>")
    out.append("</table><p>На следующий месяц переносятся только принятые суммы.</p>")
    if rule := audit["allocation"]:
        name = "По документу" if rule["method"] == "document" else "Пропорционально доходу для ОПВ"
        out.append(f'<p>{name} · {html.escape(rule["evidence"])}</p>')
    out.append("<table><tr><th>Интервал</th><th>Доход для СО</th><th>ОПВ</th><th>ОПВ в базе СО</th></tr>")
    for part in audit["intervals"]:
        out.append(f'<tr><td>{date_text(part["start"])} — {date_text(part["stop"])}</td>'
                   f'<td>{amount(part["bases"]["so"])}</td><td>{amount(part["opv"])}</td>'
                   f'<td>{amount(part["opvForSO"])}</td></tr>')
    out.append(f'</table><p>Из дохода для СО вычтено ОПВ {amount(audit["opvForSO"])} ₸. '
               f'За его пределами {amount(audit["opvOutsideSO"])} ₸. '
               f'База СО после ограничений {amount(audit["socialBase"])} ₸.</p>')
    return "".join(out)


def decision_notes(m, x):
    out = []
    if tax := m.get("foreignAudit"):
        out.append(f'<h3>Нерезидент · календарный год {tax["calendarYear"]}</h3>'
                   f'<p>ИПН с зарплаты {amount(tax["wageTax"])} ₸ с базы {amount(tax["wageBase"])} ₸. '
                   f'ИПН с услуг {amount(tax["serviceTax"])} ₸ с базы {amount(tax["serviceBase"])} ₸.</p>')
        if (alt := tax.get("nonresidentOnlyTax")) is not None and alt != tax["wageTax"]:
            out.append(f'<p>Если учитывать только периоды нерезидентства, ИПН с зарплаты '
                       f'составил бы {amount(alt)} ₸. Проверьте период действия статуса.</p>')
    if decision := m.get("services", {}).get("treaty"):
        note = "Освобождение по услугам" if decision["exempt"] else "ИПН по НК РК"
        proof = x["services"]["treaty"]
        out.append(f'<p>ГПХ · ст. {decision["article"]} · {decision["country"]}. '
                   f'Дней пребывания {decision["days"]}. {note}. '
                   f'Сертификат {html.escape(proof["certificate"])} от {date_text(proof["received"])}. '
                   f'Срок представления {date_text(decision["deadline"])}.</p>')
    if scale := m.get("scale"):
        out.append(f'<h3>ИПН нерезидента</h3><p>Порог {amount(scale["threshold"])} ₸. '
                   f'До месяца учтено {amount(scale["prior"])} ₸. В этом месяце по 10% '
                   f'облагается {amount(scale["lower"])} ₸, по 15% — {amount(scale["upper"])} ₸.</p>'
                   f'<p>Расчёт у одного агента нарастающим итогом с января. ИПН за месяц '
                   f'{amount(scale["annualIPN"])} ₸. Помесячно для сравнения '
                   f'{amount(scale["monthlyIPN"])} ₸. Разница {amount(scale["delta"])} ₸.</p>')
    if timing := m.get("serviceTiming"):
        act = timing["act"]
        source = (f'Акт {html.escape(act["document"])} от {date_text(act["signedOn"])}'
                  if act else "Принят месяц начисления без подтверждённой даты акта")
        so = (f'СО по акту {amount(timing["so"])} ₸' if timing["soTrigger"] == "act"
              else "СО по ГПХ до 2025 года отсутствуют")
        out.append(f'<p>{source}. {so}. ВОСМС по выплате · всего {amount(timing["vosms"])} ₸.</p>')
    if contract := x.get("services"):
        if m["qualification"] == "employment":
            out.append(f'<h3>Переквалификация</h3><p>{amount(contract["fee"])} ₸ включено '
                       'в оплату труда. СО по этой сумме учтены за счёт работодателя.</p>')
        else:
            part = m["services"]
            out.append(f'<h3>Зарплата и ГПХ</h3><p>В том числе ГПХ {amount(part["fee"])} ₸, '
                       f'ИПН {amount(part["ipn"])} ₸.</p>')
            if part["limitApplied"] != "none":
                label = "Общий предел" if part["limitApplied"] == "shared" else "Раздельный предел"
                out.append(f'<p>{label} базы СО · {amount(part["ceiling"])} ₸. '
                           f'На зарплату приходится {amount(part["wageBase"])} ₸ базы, '
                           f'на ГПХ — {amount(part["feeBase"])} ₸.</p>')
                if "mixedLimitReview" in m["warnings"]:
                    out.append(f'<p>База ГПХ за 2025 год при общем пределе {amount(part["sharedBase"])} ₸, '
                               f'при раздельном {amount(part["separateBase"])} ₸. СО исполнителя. Общий предел даёт '
                               f'{amount(part["sharedSO"])} ₸, раздельный — {amount(part["separateSO"])} ₸.</p>')
                    out.append(f'<p>СО с учётом зарплаты за 2025 год при общем пределе и округлении '
                               f'по источникам {amount(part["sharedTotal"])} ₸, '
                               f'при раздельных пределах {amount(part["separateTotal"])} ₸.</p>')
                if part["limitApplied"] == "shared":
                    out.append(f'<p>СО по источникам {amount(part["sharedTotal"])} ₸, '
                               f'при однократном округлении {amount(part["combinedTotal"])} ₸. '
                               f'Принято {amount(part["totalSO"])} ₸.</p>')
                    if choice := contract.get("socialRounding"):
                        out.append(f'<p>Основание округления · {html.escape(choice["evidence"])}</p>')
                if part["roundingGap"]:
                    out.append(f'<p>При раздельном округлении сумма СО выше на '
                               f'{amount(part["roundingGap"])} ₸. Сверьте порядок перечисления.</p>')
            else:
                out.append('<p>До 2025 года СО с ГПХ не удерживаются.</p>')
        out.append(f'<p>Проверка договора · {html.escape(contract["review"])}</p>')
    if facts := x.get("contractFacts") or x.get("services", {}).get("facts"):
        signs = {"jobFunction": "трудовая функция", "personalSubordination": "личное исполнение с подчинением распорядку",
                 "wage": "зарплата за труд"}
        summary = ", ".join(name for key, name in signs.items() if facts[key]) or "признаки не заявлены"
        out.append(f'<p>Договор от {facts["signedOn"]} · {summary}.</p>')
        if "renewedOn" in facts:
            out.append(f'<p>Новое соглашение от {facts["renewedOn"]}.</p>')
    if bases := m.get("eligible"):
        labels = {"pension": "ОПВ", "employerPension": "ОПВР", "health": "ОСМС", "social": "СО"}
        method = {"start": "на начало месяца", "end": "на конец месяца", "segments": "по интервалам"}
        out.append("<h3>Охваченные начисления до вычетов и ограничений</h3>")
        for key, title in labels.items():
            rule = x.get("funds", {}).get(key)
            note = method[rule["window"]] + " · " + html.escape(rule["evidence"]) if rule else "по интервалам"
            out.append(f'<p>{title} · {amount(bases[key])} ₸ · {note}</p>')
        if rule := x.get("funds", {}).get("employerHealth"):
            out.append(f'<p>Отдельно для ООСМС · {method[rule["window"]]} · {html.escape(rule["evidence"])}</p>')
        out.append(window_comparison(m["windowAudit"]))
        if delta := m.get("fundDelta"):
            out.append(f'<p>Разница с расчётом по интервалам за месяц при тех же входящих остатках. '
                       f'ИПН {amount(delta["ipn"])} ₸, на руки {amount(delta["net"])} ₸, '
                       f'платежи работодателя {amount(delta["employer"])} ₸.</p>')
    return "".join(out)


def taxes_page(result, data):
    regimes = {"company":"ТОО", "contract":"ГПХ", "single":"Единый платёж",
               "entrepreneur":"ИП", "agriculture":"Сельхозпроизводитель",
               "farm":"Крестьянское хозяйство", "simplified":"Упрощённая декларация",
               "retail":"Розничный налог", "farmSpecial":"СНР для КФХ",
               "specialized":"Специализированная организация"}
    out = ["""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Налоги и социальные платежи · LeanPayrollKZ</title>
<style>
body{font:16px/1.45 system-ui;color:#12344a;max-width:56rem;margin:3rem auto;padding:0 1rem}
article{break-inside:avoid;margin:2rem 0;border-top:3px solid #197764}
table{border-collapse:collapse;width:100%;font-variant-numeric:tabular-nums}
td,th{padding:.38rem .7rem;text-align:right;border-bottom:1px solid #dae4e7}
th:first-child,td:first-child{text-align:left}tfoot,thead{background:#e2f4ee;font-weight:bold}
p{color:#375568}small{font-weight:400}
</style><h1>Налоги и социальные платежи</h1>
<p>Суммы в тенге за одного человека. Демонстрационный расчёт по месяцу начисления.
Льготы и режим требуют проверки по документам.</p>"""]
    for debt in result.get("leaveDebts", []):
        c = debt["claim"]
        out.append(f"<h2>Долг по отпускным · {html.escape(c['id'])}</h2>"
                   f"<p>Договор {html.escape(c['contract'])} · отпуск {html.escape(c['event'])} · "
                   f"приказ {html.escape(c['order'])} · акт {html.escape(c['act'])} · "
                   f"уведомление {html.escape(c['notice'])} · с {date_text(c['date'])}.</p>"
                   f"<p>Выплачено {amount(c['paidNet'])} ₸ по {html.escape(c['payment'])} · "
                   f"после перерасчёта {amount(c['revisedNet'])} ₸ · возвращено {amount(c['returned'])} ₸ · "
                   f"ранее удержано {amount(c['withheld'])} ₸.</p>"
                   f"<p>К погашению {amount(debt['principal'])} ₸ · удержано {amount(debt['taken'])} ₸ · "
                   f"остаток {amount(debt['outstanding'])} ₸.</p>")
    for m, x in zip(result["months"], data["months"]):
        s, ep = m["slip"], m.get("single")
        contract = x["regime"] == "contract"
        out.append(f'<article><h2>{s["period"]} · {regimes[x["regime"]]}</h2>')
        notes = {"nonresidentScaleReview":"Проверьте применение шкалы свыше 8 500 МРП к нерезиденту.",
                 "lateCertificateReview":"Документ получен после выплаты. Сверьте фактическое удержание и порядок возврата.",
                 "socialRoundingReview":"Сверьте округление СО по двум источникам.",
                 "sectorSplitReview":"Сверьте период права, источники выплат и распределение СН.",
                 "serviceActReview":"Подтвердите месяц подписания акта ГПХ.",
                 "contractFactsReview":"Проверьте признаки трудовых отношений по ст. 27 ТК.",
                 "preliminaryScheduleReview":"Сверьте сумму и график предварительного вычета с заявлением работника.",
                 "familyEligibilityReview":"Сверьте свидетельства о рождении и состав семьи на 1 января.",
                 "mixedLimitReview":"Предел СО по двум договорам требует подтверждения.",
                 "midMonthReview":"Сверьте даты льгот и распределение фактического дохода.",
                 "professionalCapReview":"ОППВ свыше базы 50 МЗП требуют проверки методики.",
                 "singleRoundingReview":"Сверьте распределение долей до тиына с Государственной корпорацией.",
                 "singleExcessReview":"Нужна сверка превышений с распределением Государственной корпорации."}
        notes.update(NOTES)
        for flag in m["warnings"]:
            out.append(f"<p><b>Предварительно.</b> {notes.get(flag, html.escape(flag))}</p>")
        out.append(breakdown(m, amount))
        for staff in m.get("staff", []):
            out.append(staff_table(staff, amount, date_text))
        if w := m.get("sector"):
            title = {"hub":"Astana Hub", "park":"Парк инновационных технологий",
                     "agriculture":"Сельхозпроизводство", "grant":"Оплата труда за счёт гранта"}[w["kind"]]
            out.append(f'<p>{title} · {html.escape(w["document"])} · '
                       f'{date_text(w["start"])} — {date_text(w["stop"])}</p>')
            if audit := m.get("sectorAudit"):
                out.append("<table><tr><th>Источник</th><th>Доход до льготы</th><th>База СН</th><th>СН</th></tr>")
                for k,label in [("ordinary","Обычная деятельность"), ("special","Льготная часть")]:
                    out.append(f'<tr><td>{label}</td><td>{amount(audit[k])}</td>'
                               f'<td>{amount(audit[k+"Base"])}</td><td>{amount(audit[k+"Tax"])}</td></tr>')
                out.append("</table>")
                for part in w["parts"]:
                    out.append(f'<p>{html.escape(part["id"])} · {html.escape(part["document"])} · '
                               f'{date_text(part["start"])} — {date_text(part["stop"])} · '
                               f'{amount(part["amount"])} ₸ · {html.escape(", ".join(part.get("items", [])))}</p>')
                if w["kind"] in ("grant","park") and m["month"] >= 202601:
                    out.append("<p>По данному основанию прежняя льгота СН с 2026 года не применяется.</p>")
        if rule := m.get("agroRule"):
            basis = "уменьшение СН на 70% после СО" if rule == "700" else "ставка СН 1,8%"
            out.append(f"<p>Ст. {rule} НК РК · {basis}</p>")
        if border := x.get("crossBorder"):
            status = "Нерезидент" if border["tax"] == "nonresident" else "Резидент"
            cover = {"permanent":"постоянное проживание", "temporary":"временное пребывание",
                     "eaeu":"ЕАЭС"}[border["social"]]
            out.append(f'<p>{status} · гражданство {html.escape(border["citizenship"])} · '
                       f'{html.escape(border["taxProof"])}. Страхование · {cover} · '
                       f'{html.escape(border["socialProof"])}</p>')
            if decision := m.get("treaty"):
                z = border["treaty"]
                result_text = "освобождение от ИПН" if decision["exempt"] else "ИПН по НК РК"
                out.append(f'<p>Соглашение с {decision["country"]}, ст. {decision["article"]} · '
                           f'дней пребывания {decision["days"]} · {result_text}. '
                           f'Сертификат {html.escape(z["certificate"])} получен {z["received"]}, '
                           f'срок {decision["deadline"]}. Основание · {html.escape(z["review"])}</p>')
        if x.get("segments"):
            out.append("<h3>Смена статуса</h3>")
            for part in x["segments"]:
                out.append(f'<p>{part["start"]}–{part["stop"]} · {html.escape(part["status"])} · '
                           f'{amount(part["gross"])} ₸ · {html.escape(part["evidence"])}</p>')
        for expense, part in zip(x.get("expenses", []), m["expenses"]):
            out.append(f'<p>{expense["date"]} · {html.escape(part["id"])} · '
                       f'{html.escape(expense["evidence"])}. Вне дохода {amount(part["exempt"])} ₸, '
                       f'включено в доход {amount(part["taxable"])} ₸.</p>')
        if x.get("evidence"):
            out.append("<p>Основание · " + html.escape(x["evidence"]) + "</p>")
        out.append(f'<b>Начислено {amount(s["gross"])} ₸</b>')
        if ep:
            out.append(f'<p>Единый платёж {amount(ep["full"])} ₸ до освобождений. '
                       f'Освобождения {amount(ep["exempt"])} ₸. Превышение пределов '
                       f'{amount(ep["excess"])} ₸. Итого по долям <b>{amount(ep["due"])} ₸</b>. '
                       'Доли уже включены в таблицу. ОППВ оплачиваются отдельно.</p>')
        else:
            reduction = m["reduction"]
            out.append(f'<p>Вычет по заявлению {amount(s["basic_deduction"])} ₸. '
                       f'Дополнительные вычеты {amount(m["additional"])} ₸. ')
            if reduction:
                out.append(f'Уменьшение на 90% составляет {amount(reduction)} ₸. ')
            out.append(f'База ИПН {amount(s["taxable"])} ₸, с января '
                       f'{amount(s["closing"]["taxable"])} ₸.</p>')
        rows = [("ИПН",s["ipn"],0), ("ОПВ",s["opv"],0), ("ВОСМС",s["vosms"],0),
                ("ОПВР",0,s["opvr"]), ("ОППВ",0,m["oppv"]), ("ООСМС",0,s["oosms"]),
                ("СО исполнителя",s["so"],0) if contract else ("СО",0,s["so"]),
                ("СН",0,s["sn"])]
        if "collection" in m:
            rows.append(("По документам", m["collection"]["total"], 0))
        out.append(decision_notes(m, x))
        if part := m.get("services"):
            rows.append(("СО исполнителя",part["so"],0))
        out.append("<table><thead><tr><th>Платёж</th><th>Удержано</th>"
                   "<th>За счёт работодателя</th></tr></thead><tbody>")
        for name, held, cost in rows:
            out.append(f"<tr><td>{name}</td><td>{amount(held)}</td><td>{amount(cost)}</td></tr>")
        out.append(f'</tbody><tfoot><tr><td>Итого</td><td>{amount(m["withheld"])}</td>'
                   f'<td>{amount(m["employer"])}</td></tr></tfoot></table>'
                   f'<p><b>К выплате до аванса {amount(s["net"])} ₸</b> · Расход работодателя '
                   f'{amount(s["gross_plus_employer"])} ₸</p>'
                   f'<p>Аванс {amount(m["paid"])} ₸ · Остаток после аванса '
                   f'<b>{amount(m["balance"])} ₸</b></p></article>')
    return "".join(out) + "</html>"


def main():
    try:
        data = json.load(sys.stdin, object_pairs_hook=unique)
        encoded = json.dumps(data, allow_nan=False)
    except (ValueError, RecursionError):
        sys.exit("invalidInput")
    if not BINARY.is_file():
        sys.exit("Сначала выполните lake build")
    result = subprocess.run([BINARY], input=encoded, text=True, capture_output=True,
                            check=True, timeout=10)
    slip = json.loads(result.stdout)
    if "error" in slip:
        sys.exit(json.dumps(slip, ensure_ascii=False))
    if data.get("mode") in ("taxProfiles", "benefitRevisions", "familyReview"):
        from review_report import review_page
        print(review_page(slip, data["mode"], amount))
        return
    if data.get("mode") == "deductions":
        from deduction_evidence import deduction_page
        print(deduction_page(slip, data))
        return
    if data.get("mode") == "career":
        print(career_page(slip, amount, date_text))
        return
    if data.get("mode") == "funds":
        from cash_report import fund_page
        print(fund_page(slip, data))
        return
    renderer = {"singleLeave":benefit_page, "concurrentLeave":benefit_page, "leaveBook":benefit_page, "family":benefit_page, "taxes": taxes_page, "advance": advance_page, "calendar": calendar_page, "period": period_page, "benefits": benefit_page, "close": benefit_page}.get(data.get("mode"), render)
    print(renderer(slip, data))


if __name__ == "__main__":
    main()
