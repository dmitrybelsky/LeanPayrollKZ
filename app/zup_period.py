"""Read-only local ZUP period replay. The control stream never supplies calculation inputs."""

import argparse
import csv
import io
import json
import re
import subprocess
from hashlib import sha256
from pathlib import Path

from lean_bridge import run
from report import amount, unique
from statement import ERRORS, STATUS
from zup import (
    HEADER,
    KEYS,
    LABELS,
    MINUTES,
    control_text,
    identifier,
    number,
    read_control,
)


def flat(text, schedule):
    stream = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    labels = ["Оклад", "Норма мин", "Приказ"] if schedule else ["Факт мин", "Документ"]
    if next(stream, []) != HEADER + labels:
        raise ValueError("invalidHeader")
    for n, row in enumerate(stream, 2):
        try:
            if len(row) != len(HEADER) + len(labels):
                raise ValueError("invalidWidth")
            key = dict(zip(KEYS, map(identifier, row[:5])))
            if not re.fullmatch(r"202[3-7]-(0[1-9]|1[0-2])", key["period"]):
                raise ValueError("invalidMonth")
            if schedule:
                yield dict(
                    key,
                    salary=number(row[5], False),
                    norm=number(row[6], True),
                    order=identifier(row[7]),
                )
            else:
                yield dict(
                    key, worked=number(row[5], True), document=identifier(row[6])
                )
        except ValueError as exc:
            raise ValueError(f"{exc} row {n}") from exc


def components(text):
    stream = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    header = HEADER + ["Документ", "Версия", "Вид", "Сумма"]
    if next(stream, []) != header:
        raise ValueError("invalidHeader")
    for n, row in enumerate(stream, 2):
        try:
            if len(row) != len(header):
                raise ValueError("invalidWidth")
            key = dict(
                zip(KEYS + ("document", "version", "kind"), map(identifier, row[:-1]))
            )
            if not re.fullmatch(r"202[3-7]-(0[1-9]|1[0-2])", key["period"]):
                raise ValueError("invalidMonth")
            yield dict(key, value=number(row[-1], False))
        except ValueError as exc:
            raise ValueError(f"{exc} row {n}") from exc


def register_rows(text):
    stream = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    header = [
        "Физлицо",
        "Договор",
        "Месяц",
        "Регистр",
        "Регистратор",
        "Строка",
        "Дата записи",
        "Начислено",
        "Исключено",
        "Отработано",
        "Норма",
        "Единица",
        "Оклад",
        "Премия JSON",
    ]
    actual = next(stream, [])
    timed = actual == header + ["Минута", "Порядок"]
    if timed:
        header = actual
    elif actual != header:
        raise ValueError("invalidHeader")
    fields = (
        "person",
        "contract",
        "month",
        "source",
        "document",
        "line",
        "postedOn",
        "gross",
        "excluded",
        "worked",
        "norm",
        "unit",
        "salary",
        "bonus",
    )
    if timed:
        fields += ("minute", "sequence")
    for n, row in enumerate(stream, 2):
        try:
            if len(row) != len(header):
                raise ValueError("invalidWidth")
            item = {}
            for key, raw in zip(fields, row):
                if raw == "":
                    continue
                if key in ("month", "line", "postedOn", "minute", "sequence"):
                    item[key] = number(raw, True)
                elif key in ("norm", "worked"):
                    if not re.fullmatch(r"[+-]?[0-9]{1,10}", raw):
                        raise ValueError("invalidTime")
                    item[key] = int(raw)
                elif key in ("gross", "excluded", "salary"):
                    item[key] = number(raw, False)
                elif key == "bonus":
                    item[key] = json.loads(raw, object_pairs_hook=unique)
                else:
                    item[key] = identifier(raw)
            yield item
        except ValueError as exc:
            raise ValueError(f"{exc} row {n}") from exc


def bank_rows(text):
    stream = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    header = "Операция;Перевод;Физлицо;Месяц;Взыскание;Документ;Получатель;Счет;Валюта;Дата;Минута;Статус;Сумма;Исходная операция".split(
        ";"
    )
    keys = "id transferRef person month order document recipient account currency date minute status amount original".split()
    if next(stream, []) != header:
        raise ValueError("invalidHeader")
    for n, row in enumerate(stream, 2):
        try:
            if len(row) != len(keys):
                raise ValueError("invalidWidth")
            item = {}
            for key, value in zip(keys, row):
                if key == "original" and value == "":
                    continue
                if key in ("month", "date", "minute", "amount"):
                    item[key] = number(value, key != "amount")
                else:
                    item[key] = identifier(value)
            yield item
        except ValueError as exc:
            raise ValueError(f"{exc} row {n}") from exc


def load(folder, first, last, pin, last_month=12):
    raw = {}
    roles = ["scope", "profiles", "events", "schedule", "t13", "control"]
    present = {p.stem for p in folder.iterdir()}
    unified = bool(present & {"flows", "components"})
    if unified:
        roles.extend(["flows", "components"])
    registers = bool(present & {"registers", "movements"})
    if registers:
        roles.append("registers")
    if "movements" in present:
        roles.append("movements")
    if present & {"bank", "receipts"}:
        roles.append("bank")
    if "receipts" in present:
        roles.append("receipts")
    for role in roles:
        choices = (
            ("json",)
            if role in {"scope", "profiles", "events", "flows", "registers", "bank"}
            else ("csv", "xlsx")
        )
        candidates = [folder / f"{role}.{ext}" for ext in choices]
        found = [p for p in candidates if p.is_file()]
        if len(found) != 1 or found[0].is_symlink():
            raise ValueError(f"expectedOneFile {role}")
        p = found[0]
        raw[role] = (p, p.read_bytes())
    inventory = dict(
        format="ZUP-period-v4"
        if "bank" in raw
        else "ZUP-period-v3"
        if registers
        else "ZUP-period-v2"
        if unified
        else "ZUP-period-v1",
        first=first,
        last=last,
        lastMonth=last_month,
        files={p.name: sha256(data).hexdigest() for p, data in raw.values()},
    )
    digest = sha256(
        json.dumps(inventory, sort_keys=True, separators=(",", ":")).encode()
    ).hexdigest()
    inventory["sha256"] = digest
    if pin is None:
        return inventory
    if pin != digest:
        raise ValueError("pinMismatch")
    data = dict(first=first, last=last, lastMonth=last_month)
    for role, (p, body) in raw.items():
        try:
            if p.suffix == ".json":
                data[role] = json.loads(
                    body.decode("utf-8-sig"), object_pairs_hook=unique
                )
            else:
                text = control_text(
                    p,
                    raw=body,
                    extra_keys=(
                        "Документ",
                        "Версия",
                        "Вид",
                        "Приказ",
                        "Регистр",
                        "Регистратор",
                        "Операция",
                        "Перевод",
                        "Взыскание",
                        "Получатель",
                        "Счет",
                    ),
                )
                if role == "control":
                    external, data["fields"] = read_control(text)
                    data["external"] = [
                        dict(zip(KEYS, k), **v) for k, v in external.items()
                    ]
                elif role == "receipts":
                    if "rows" in data["bank"]:
                        raise ValueError("ambiguousBankRows")
                    data["bank"]["rows"] = list(bank_rows(text))
                elif role == "movements":
                    if "movements" in data["registers"]:
                        raise ValueError("ambiguousMovements")
                    data["registers"]["movements"] = list(register_rows(text))
                elif role == "components":
                    data[role] = list(components(text))
                else:
                    data[role] = list(flat(text, role == "schedule"))
        except (csv.Error, ValueError) as exc:
            raise ValueError(f"{role} {exc}") from exc
    return data


def quarter(path, pin):
    from chain200 import audit

    bridge = {}
    report, scope, _ = audit(Path(path), pin, bridge=bridge)
    return dict(
        scope=scope,
        quarter=scope["quarter"],
        contracts=bridge["contracts"],
        accounts=bridge["accounts"],
        warnings=report["warnings"],
        coverage=report["declaration"].get("coverage", {}),
        status=report["status"],
        manifestSHA256=pin,
    )


def annual_details(writer, result):
    metrics = {
        "gross": "Начислено",
        "taxable": "База ИПН",
        "basic_deduction": "Вычет",
        "wageIpn": "ИПН зарплата",
        "serviceIpn": "ИПН ГПХ",
        "ipn": "ИПН всего",
        "opv": "ОПВ",
        "opvr": "ОПВР",
        "oppv": "ОППВ",
        "vosms": "ВОСМС",
        "oosms": "ООСМС",
        "so": "СО по зарплате",
        "serviceSo": "СО по ГПХ",
        "sn": "СН",
        "employeeSocial": "За счёт физлица",
        "employer": "За счёт работодателя",
    }
    records = [x for x in result.get("annualResidence", []) if "payroll" in x]
    if records:
        writer.writerow(
            [
                "Перерасчёт зарплаты и социальных платежей",
                "Период",
                "Страхование",
                "Основание",
                "Показатель",
                "ЗУП, тг",
                "Lean исходно, тг",
                "После пересчёта, тг",
                "Изменение, тг",
                "После пересчёта минус ЗУП, тг",
            ]
        )
        for x in records:
            p = x["payroll"]
            for m in [*p["months"], p]:
                for k, label in metrics.items():
                    writer.writerow(
                        [
                            identifier(x["person"]),
                            m.get("month", x["year"]),
                            m.get("social") or "",
                            identifier(m["socialProof"])
                            if m.get("socialProof")
                            else "",
                            label,
                            *[
                                amount(m[source][k])
                                for source in (
                                    "zup",
                                    "original",
                                    "target",
                                    "delta",
                                    "againstZup",
                                )
                            ],
                        ]
                    )
    segments = [
        (x["person"], part)
        for x in records
        for m in x["payroll"]["months"]
        for part in m.get("coverageSlices", [])
    ]
    if segments:
        writer.writerow(
            [
                "Интервалы страхования",
                "С",
                "По",
                "Статус",
                "Основание",
                "Подтверждено",
                "Покрытие",
                "Зарплата, тг",
                "В том числе вредные условия, тг",
                "ГПХ, тг",
                "Акты",
            ]
        )
        for person, part in segments:
            writer.writerow(
                [
                    identifier(person),
                    part["first"],
                    part["last"],
                    part["social"],
                    identifier(part["document"]),
                    part["confirmedOn"],
                    "Да" if part["covered"] else "Нет",
                    amount(part["wage"]),
                    amount(part.get("hazardous", 0)),
                    amount(part["services"]),
                    ", ".join(map(identifier, part["acts"])),
                ]
            )
    if result.get("advanceIncome"):
        writer.writerow(
            [
                "Признание дохода по авансу",
                "Договор",
                "Аванс",
                "Дата",
                "Валюта",
                "Масштаб",
                "Единиц на дату срока",
                "Курс выдачи, код",
                "Доход, тг",
                "Возвращено после, тг",
                "Зачтено после, тг",
                "Осталось, тг",
                "Последующие операции",
                "Основание",
            ]
        )
        for entry in result["advanceIncome"]:
            writer.writerow(
                [
                    *[identifier(entry[k]) for k in ("person", "contract", "advance")],
                    entry["date"],
                    entry["currency"],
                    entry["scale"],
                    entry["foreignNet"],
                    identifier(entry["rate"]),
                    *[
                        amount(entry[k])
                        for k in ("income", "returnedAfter", "offsetAfter", "openBook")
                    ],
                    ", ".join(map(identifier, entry["subsequent"])),
                    identifier(entry["evidence"]),
                ]
            )
    if result.get("advanceTax"):
        writer.writerow(
            [
                "Налоговая оценка аванса",
                "Договор",
                "Аванс",
                "Дата дохода",
                "Основание",
                "Дата курса",
                "Курс, код",
                "Историческая оценка, тг",
                "Доход, тг",
                "ИПН, тг",
                "Удержано, тг",
                "Доход после пересчёта, тг",
                "ИПН после пересчёта, тг",
                "Излишне удержано, тг",
                "Не удержано, тг",
                "Нужно решение",
            ]
        )
        for x in result["advanceTax"]:
            writer.writerow(
                [
                    *[identifier(x[k]) for k in ("person", "contract", "advance")],
                    x["date"],
                    identifier(x["document"]),
                    x["quote"]["date"],
                    identifier(x["rate"]),
                    *[
                        amount(x[k])
                        for k in (
                            "book",
                            "income",
                            "ipn",
                            "withheld",
                            "correctedIncome",
                            "correctedIpn",
                            "overWithheld",
                            "shortfall",
                        )
                    ],
                    "Да" if x["pending"] else "Нет",
                ]
            )
        writer.writerow(
            [
                "Изменение ИПН",
                "Аванс",
                "Дата операции",
                "Операция",
                "Решение",
                "Документ",
                "Изменение дохода, тг",
                "Изменение ИПН, тг",
                "Акт",
                "ИПН в расчёте акта, тг",
                "Общее изменение с актом, тг",
            ]
        )
        for x in result["advanceTax"]:
            for e in x["changes"]:
                writer.writerow(
                    [
                        identifier(x["person"]),
                        identifier(x["advance"]),
                        e["date"],
                        identifier(e["event"]),
                        e["action"],
                        identifier(e["document"]) if "document" in e else "",
                        amount(e["incomeDelta"]),
                        amount(e["ipnDelta"]),
                        identifier(e["act"]) if "act" in e else "",
                        *[
                            amount(e[k]) if k in e else ""
                            for k in ("actIpn", "netIpnImpact")
                        ],
                    ]
                )
    if result.get("fxAdvances"):
        writer.writerow(
            [
                "Валютные авансы",
                "Договор",
                "Аванс",
                "Операция банка",
                "Дата",
                "Курс на дату",
                "Источник",
                "Контрольная дата",
                "Валюта",
                "Масштаб",
                "Выдано, мал. ед.",
                "Возвращено, мал. ед.",
                "Зачтено, мал. ед.",
                "Остаток, мал. ед.",
                "Выдано, тг",
                "Возвращено, тг",
                "Зачтено, тг",
                "Остаток, тг",
                "Курсовая разница, тг",
                "ИПН при выдаче, тг",
                "Нераспределённый ИПН, тг",
            ]
        )
        for a in result["fxAdvances"]:
            writer.writerow(
                [
                    *[
                        identifier(a[k])
                        for k in ("person", "contract", "id", "operation")
                    ],
                    a["date"],
                    a["rate"]["date"],
                    identifier(a["rate"]["source"]),
                    a["deadline"] or "",
                    a["currency"],
                    a["scale"],
                    *[a[k] for k in ("issued", "returned", "applied", "remaining")],
                    *[
                        amount(a[k])
                        for k in (
                            "paid",
                            "refunded",
                            "settled",
                            "remainingBook",
                            "fxDifference",
                            "ipn",
                            "unallocatedIpn",
                        )
                    ],
                ]
            )
        writer.writerow(
            [
                "Аванс",
                "Движение",
                "Дата",
                "Вид",
                "Акт",
                "Документ",
                "В малых единицах",
                "Эквивалент, тг",
                "По исходному курсу, тг",
                "Ранее удержано, тг",
            ]
        )
        for a in result["fxAdvances"]:
            for e in a["events"]:
                writer.writerow(
                    [
                        identifier(a["id"]),
                        identifier(e["id"]),
                        e["date"],
                        e["kind"],
                        identifier(e["act"]) if "act" in e else "",
                        identifier(e["document"]),
                        e["foreignNet"],
                        amount(e["amount"]),
                        amount(e["historical"]),
                        amount(e.get("prepaidIpn", 0)),
                    ]
                )
        writer.writerow(
            [
                "Месяц зачёта",
                "В том числе зачтено, тг",
                "Выплаты без зачёта, тг",
                "ИПН при выдаче зачтённой части, тг",
            ]
        )
        for m in result.get("treatyCashMonths", []):
            if "advanceApplied" in m:
                writer.writerow(
                    [
                        m["month"],
                        amount(m["advanceApplied"]),
                        amount(m["directPaid"]),
                        amount(m["prepaidIpn"]),
                    ]
                )


def protocol(result):
    output = io.StringIO(newline="")
    writer = csv.writer(output, delimiter=";")
    writer.writerow(
        ["Результат", STATUS[result["status"]], "SHA-256", result["sha256"]]
    )
    writer.writerow(HEADER + ["Показатель", "Lean", "ЗУП", "ЗУП минус Lean", "Ед."])
    for d in result["differences"]:
        k = d["field"]
        label = LABELS.get(k, ERRORS.get(k, k))
        if k == "component":
            label = "Начисление " + " / ".join(
                identifier(d[f]) for f in ("document", "version", "kind")
            )
        unit = "мин" if k in MINUTES else "тг"
        if k.startswith("history."):
            label = "Средний " + " / ".join(
                (identifier(d["order"]), identifier(d["version"]), k)
            )
            unit = {"day": "дн", "minute": "мин", "money": "тг"}[d["unit"]]
        display = amount if unit == "тг" else str
        writer.writerow(
            [identifier(d[name]) for name in KEYS]
            + [label]
            + [
                display(d[name]) if d.get(name) is not None else ""
                for name in ("lean", "zup", "delta")
            ]
            + [unit]
        )
    if result.get("annualResidence"):
        writer.writerow(
            [
                "Годовой перерасчёт ИПН",
                "Год",
                "Статус",
                "Основание",
                "Документ",
                "Дней в окне",
                "База ИПН, тг"
                if any("payroll" in x for x in result["annualResidence"])
                else "База ГПХ, тг",
                "ИПН по итогу, тг",
                "Удержано, тг",
                "Сторно ИПН, тг",
                "Возвращено ИПН, тг",
                "Осталось удержано, тг",
                "Разница, тг",
                "К доплате, тг",
                "К возврату, тг",
                "Не оплачено до удержаний, тг",
            ]
        )
        for year in result["annualResidence"]:
            writer.writerow(
                [
                    identifier(year["person"]),
                    year["year"],
                    year["tax"],
                    year["basis"],
                    identifier(year["document"]),
                    year["days"],
                    *[
                        amount(year[k])
                        for k in (
                            "taxable",
                            "targetIpn",
                            "withheld",
                            "reversed",
                            "refunded",
                            "netWithheld",
                            "delta",
                            "additional",
                            "refund",
                            "remainingGross",
                        )
                    ],
                ]
            )
    annual_details(writer, result)
    if "treatyCash" in result:
        writer.writerow(
            [
                "ИПН по выплатам ГПХ",
                "Договор",
                "Акт",
                "Операция",
                "Дата",
                "Минута",
                "Вид",
                "Связь",
                "Сумма до удержаний, тг",
                "База, тг",
                "ИПН, тг",
                "Другие удержания, тг",
                "Выплачено, тг",
            ]
        )
        for ledger in result["treatyCash"]:
            for e in ledger["entries"]:
                ref = e.get("original") or e.get("refundOf") or e.get("reissueOf")
                writer.writerow(
                    [
                        identifier(ledger["person"]),
                        identifier(ledger["contract"]),
                        identifier(ledger["act"]),
                        identifier(e["id"]),
                        e["date"],
                        e["minute"],
                        e["kind"],
                        identifier(ref) if ref else "",
                        *[
                            amount(e[k])
                            for k in ("gross", "taxable", "ipn", "other", "amount")
                        ],
                    ]
                )
        writer.writerow(
            [
                "Месяц операций ГПХ",
                "Сумма до удержаний, тг",
                "База, тг",
                "ИПН, тг",
                "Другие удержания, тг",
                "Выплачено, тг",
            ]
        )
        for month in result["treatyCashMonths"]:
            writer.writerow(
                [
                    month["month"],
                    *[
                        amount(month[k])
                        for k in ("gross", "taxable", "ipn", "other", "paid")
                    ],
                ]
            )
        evidence = [
            (ledger["act"], entry)
            for ledger in result["treatyCash"]
            for entry in ledger["entries"]
            if any(k in entry for k in ("certificate", "residence", "fx"))
        ]
        if evidence:
            writer.writerow(
                [
                    "Акт",
                    "Операция",
                    "Резидентство",
                    "Основание статуса",
                    "База до выплаты, тг",
                    "Сертификат на дату работы",
                    "Сертификат на дату выплаты",
                    "Получен",
                    "Валюта",
                    "Сумма до удержаний в малых единицах",
                    "Перевод в малых единицах",
                    "Масштаб",
                    "Дата курса",
                    "Вид курса",
                    "Числитель",
                    "Знаменатель",
                    "Номинал",
                    "Источник",
                    "Эквивалент, тг",
                    "Курсовая разница, тг",
                ]
            )
            for doc, e in evidence:
                fx = e.get("fx", {})
                writer.writerow(
                    [
                        identifier(doc),
                        identifier(e["id"]),
                        e.get("residence", ""),
                        identifier(e["residenceProof"])
                        if e.get("residenceProof")
                        else "",
                        amount(e["priorBase"])
                        if "priorBase" in e and e.get("residence") == "resident"
                        else "",
                        identifier(e["workCertificate"])
                        if e.get("workCertificate")
                        else "",
                        identifier(e["certificate"]) if e.get("certificate") else "",
                        e.get("received", ""),
                        *[
                            fx.get(k, "")
                            for k in (
                                "currency",
                                "foreignGross",
                                "foreignNet",
                                "scale",
                                "date",
                                "kind",
                                "numerator",
                                "denominator",
                                "nominal",
                            )
                        ],
                        identifier(fx["source"]) if fx else "",
                        amount(fx["value"]) if fx else "",
                        amount(fx["difference"]) if fx else "",
                    ]
                )
        recognized = [
            (doc, e["id"], e["fx"])
            for doc, e in evidence
            if "recognition" in e.get("fx", {})
        ]
        if recognized:
            writer.writerow(
                [
                    "Акт",
                    "Операция",
                    "Курс признания",
                    "Дата",
                    "Источник",
                    "Числитель",
                    "Знаменатель",
                    "Номинал",
                    "Доход по курсу признания, тг",
                ]
            )
            for doc, key, fx in recognized:
                q = fx["recognition"]
                writer.writerow(
                    [
                        identifier(doc),
                        identifier(key),
                        identifier(q["id"]),
                        q["date"],
                        identifier(q["source"]),
                        q["numerator"],
                        q["denominator"],
                        q["nominal"],
                        amount(fx["taxGross"]),
                    ]
                )
        if result["cashDifferences"]:
            writer.writerow(
                [
                    "Акт",
                    "Операция",
                    "Дата",
                    "Показатель",
                    "Lean, тг",
                    "ЗУП, тг",
                    "Отклонение, тг",
                ]
            )
            for diff in result["cashDifferences"]:
                writer.writerow(
                    [
                        identifier(diff["act"]),
                        identifier(diff["operation"]),
                        diff["date"],
                        diff["field"],
                        *[amount(diff[k]) for k in ("lean", "zup", "delta")],
                    ]
                )
    if "bankCheck" in result:
        info = result["bankCheck"]
        writer.writerow(
            [
                "Выписка",
                identifier(info["statement"]),
                "Исполнено операций",
                info["executed"],
                "Подтверждено, тг",
                amount(info["confirmed"]),
            ]
        )
        writer.writerow(
            [
                "Перевод",
                "Взыскание",
                "План, тг",
                "Исполнено, тг",
                "Возврат, тг",
                "Подтверждено, тг",
                "Отклонение, тг",
                "Итог",
            ]
        )
        for t in info["transfers"]:
            writer.writerow(
                [
                    identifier(t["transferRef"]),
                    identifier(t["order"]),
                    *[
                        amount(t[k])
                        for k in ("expected", "gross", "returned", "confirmed", "delta")
                    ],
                    "Совпало" if t["matched"] else "Проверить",
                ]
            )
        for issue in info["issues"]:
            writer.writerow(
                [
                    "Проверить",
                    identifier(issue["transferRef"]),
                    identifier(issue["operation"]) if "operation" in issue else "",
                    issue["code"],
                ]
            )
    if "averageCheck" in result:
        info = result["averageCheck"]
        writer.writerow(
            [
                "Движения регистров",
                info["movements"],
                "Месяцев по версиям",
                info["months"],
                "История совпала" if info["verified"] else "Проверить историю",
            ]
        )
        if "deferred" in info:
            writer.writerow(["Движений после среза", info["deferred"]])
            for v in info["versions"]:
                writer.writerow(
                    [
                        "Срез",
                        identifier(v["order"]),
                        identifier(v["version"]),
                        v["cutoff"],
                        v["minute"],
                        v["sequence"],
                    ]
                )
    if "componentsCompared" in result:
        for w in result["warnings"]:
            code = str(w["warning"])
            comment = {
                "certificateDeadlineReview": "Пропущен срок сертификата. Проверить порядок возврата через бюджет",
                "lateCertificateReview": "Проверить основание перерасчёта ИПН",
                "overpaidAfterTax": "Разобрать переплату после доначисления ИПН",
                "taxRefundDue": "Проверить доплату по решению об ИПН",
                "returnedPaymentReview": "Уточнить основание возврата выплаты",
                "transferEvidenceReview": "Проверить подтверждение перечисления взыскателю",
                "unallocatedActPayment": "Уточнить распределение платежа по актам",
                "beforeClarification": "Проверить предел СО по нескольким договорам до 08.02.2025",
            }.get(code, "Проверить основание")
            writer.writerow(
                [
                    "Проверка",
                    identifier(w["person"]),
                    identifier(w["period"]) if w.get("period") else w.get("month", ""),
                    "Код " + code,
                    comment,
                ]
            )
    for field in result["unchecked"]:
        writer.writerow(["Без проверки", LABELS.get(field, field)])
    for q in result.get("quarters", []):
        writer.writerow(
            [q["quarter"], q["status"], "Месяцы с расхождениями", len(q["differences"])]
        )
    return "\ufeff" + output.getvalue()


def advance_forms(report, version):
    from form_control import HEADER, cells, template

    identifier(report["organization"])
    for form in report["forms"]:
        for item in form["persons"]:
            identifier(item["person"])
    if version == "effective":
        return template(report)
    start = template(dict(report, forms=report["initial"]))
    if version == "initial":
        return start
    stream = io.StringIO(newline="")
    writer = csv.writer(stream, delimiter=";")
    if version == "history":
        stream.write(start)
    else:
        writer.writerow(HEADER)
    for f in report["additional"]:
        for (quarter, *tail), value in sorted(cells(f).items()):
            if value:
                writer.writerow(
                    [report["organization"], quarter, f["edition"], 1, *tail, value]
                )
    return stream.getvalue()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("folder", type=Path)
    mode = p.add_mutually_exclusive_group(required=True)
    mode.add_argument("--pin")
    mode.add_argument("--inventory", action="store_true")
    p.add_argument("--first", type=int, default=2025)
    p.add_argument("--last", type=int, default=2026)
    p.add_argument("--last-month", type=int, choices=range(1, 13), default=12)
    p.add_argument(
        "--require-registers",
        action="store_true",
        help="Require primary movements for average earnings",
    )
    p.add_argument("--require-bank", action="store_true")
    p.add_argument("--prior", type=Path)
    p.add_argument("--prior-pin")
    p.add_argument(
        "--quarter", action="append", nargs=2, metavar=("MANIFEST", "SHA256")
    )
    p.add_argument("--verify-report", nargs=2, metavar=("REPORT", "SHA256"))
    out = p.add_mutually_exclusive_group()
    out.add_argument("--details", action="store_true")
    out.add_argument("--csv", action="store_true")
    out.add_argument(
        "--advance-200",
        choices=("initial", "effective", "additional", "history"),
        help="Selected FNO cells for overdue advances only",
    )
    p.add_argument("--advance-control", nargs=2, metavar=("CSV_OR_XLSX", "SHA256"))
    args = p.parse_args()
    try:
        data = load(args.folder, args.first, args.last, args.pin, args.last_month)
        if args.inventory:
            print(json.dumps(data, sort_keys=True))
            return 0
        if args.require_bank and "bank" not in data:
            raise ValueError("missingBank")
        if args.require_registers and "registers" not in data:
            raise ValueError("missingRegisters")
        if (args.prior is None) != (args.prior_pin is None):
            raise ValueError("priorPinRequired")
        if args.prior:
            data["prior"] = load(
                args.prior, args.first, args.last, args.prior_pin, args.last_month
            )
        if args.quarter:
            data["quarters"] = [quarter(*pair) for pair in args.quarter]
        reply = run(
            dict(
                mode="rules", op="existingBase", data=dict(data, details=args.details)
            ),
            timeout=300,
        )
        if "error" in reply:
            raise ValueError(reply["error"])
        result = dict(reply["result"], sha256=args.pin, priorSHA256=args.prior_pin)
        if args.advance_200 or args.advance_control:
            form = result.get("advance200")
            if not form or form["blocked"]:
                raise ValueError("advanceDecisionRequired")
        if args.advance_control:
            from form_control import reconcile

            if args.advance_200:
                raise ValueError("separateAdvanceExportAndControl")
            path, digest = args.advance_control
            reconcile(form, Path(path), digest)
            if form["status"] == "different":
                result["status"] = "different"
        if args.verify_report:
            previous, expected = args.verify_report
            raw = Path(previous).read_bytes()
            if sha256(raw).hexdigest() != expected:
                raise ValueError("reportPinMismatch")
            stored = json.loads(raw, object_pairs_hook=unique)
            if json.dumps(stored, sort_keys=True) != json.dumps(result, sort_keys=True):
                raise ValueError("reportMismatch")
            result["restored"] = True
        if args.advance_200:
            print(advance_forms(form, args.advance_200), end="")
        elif args.csv:
            print(protocol(result), end="")
        else:
            print(json.dumps(result, ensure_ascii=False, sort_keys=True))
        return int(result["status"] != "matched")
    except (ValueError, KeyError, TypeError, OSError, subprocess.SubprocessError) as e:
        print(
            json.dumps(
                dict(error=str(e) if isinstance(e, ValueError) else "invalidPackage"),
                ensure_ascii=False,
            )
        )
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
