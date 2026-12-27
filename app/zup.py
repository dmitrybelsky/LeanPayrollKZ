"""Strict read-only control file. No amounts are rounded or sent to the engine."""

import csv
import io
import re

KEYS = ("organization", "department", "person", "contract", "period")
HEADER = ["Организация", "Подразделение", "Физлицо", "Договор", "Месяц"]
MONEY = dict(
    gross="Начислено",
    opv="ОПВ",
    vosms="ВОСМС",
    basic_deduction="Вычет",
    taxable="База ИПН",
    ipn="ИПН",
    net="На руки",
    opvr="ОПВР",
    oppv="ОППВ",
    oosms="ООСМС",
    so="СО",
    sn="СН",
    gross_plus_employer="Затраты",
    paid="Выплачено",
    balance="Остаток",
    withheld="Удержано",
    employer="За счет работодателя",
)
MINUTES = dict(
    scheduled_minutes="Норма мин",
    worked_minutes="Факт мин",
    travel="Путь мин",
    overlap="Ночные особые мин",
    overtime="Сверхурочно мин",
    night="Ночь мин",
    special="Выходные и праздники мин",
    holiday="Праздники мин",
)
TRIP = dict(tripMinutes="Командировка мин", tripBasePay="Оклад за командировку")
LABELS = {**MINUTES, **MONEY, **TRIP, "totalSO": "СО всего"}
CORE = "gross opv vosms ipn net opvr oppv oosms so sn gross_plus_employer".split()


def total_so(row):
    # A pure service slip already carries SO. Only mixed slips have a second source.
    return row["services"]["totalSO"] if "services" in row else row["so"]


def identifier(value):
    if (
        not isinstance(value, str)
        or not value
        or value.strip() != value
        or len(value) > 128
        or not value.isprintable()
        or value[0] in "=+-@"
    ):
        raise ValueError("invalidIdentifier")
    return value


def number(raw, minutes):
    if minutes:
        if not re.fullmatch(r"[0-9]{1,10}", raw):
            raise ValueError("invalidMinutes")
        return int(raw)
    # Group separators cannot be used to splice arbitrary digits.
    if not re.fullmatch(
        r"[+-]?(?:[0-9]{1,18}|[0-9]{1,3}(?:[ \u00a0\u202f][0-9]{3}){1,5})(?:[.,][0-9]{1,2})?", raw
    ):
        raise ValueError("invalidMoney")
    whole, _, fraction = "".join(raw.lstrip("+-").split()).replace(",", ".").partition(".")
    return (-1 if raw.startswith("-") else 1) * (int(whole) * 100 + int(fraction.ljust(2, "0")))


def read_control(text):
    reader = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    labels = next(reader, [])
    names = {v: k for k, v in LABELS.items()}
    if (
        labels[:5] != HEADER
        or len(set(labels)) != len(labels)
        or "Начислено" not in labels
        or any(x not in names for x in labels[5:])
    ):
        raise ValueError("invalidHeader")
    fields = [names[x] for x in labels[5:]]
    external = {}
    for line, values in enumerate(reader, 2):
        if len(values) != len(labels):
            raise ValueError(f"invalidWidth row {line}")
        key = tuple(identifier(x) for x in values[:5])
        if not re.fullmatch(r"202[3-7]-(0[1-9]|1[0-2])", key[-1]):
            raise ValueError(f"invalidPeriod row {line}")
        if key in external:
            raise ValueError(f"duplicateZup row {line}")
        external[key] = {}
        for field, raw in zip(fields, values[5:]):
            try:
                external[key][field] = number(raw, field in MINUTES or field == "tripMinutes")
            except ValueError as exc:
                raise ValueError(f"{exc} row {line} {field}") from exc
    return external, fields


def reconcile(rows, text, layout=None):
    if layout is not None:
        text = mapped_control(text, layout)
    external, fields = read_control(text)
    return compare_rows(rows, external, fields, layout)


def compare_rows(rows, external, fields, layout=None):
    if not rows:
        raise ValueError("emptyReconciliation")
    if layout is not None and (
        len(external) != layout["expectedRows"]
        or sum(r["gross"] for r in external.values()) != number(layout["expectedGross"], False)
    ):
        raise ValueError("controlTotalMismatch")
    lean = {tuple(r[k] for k in KEYS): r for r in rows}
    if len(lean) != len(rows):
        raise ValueError("duplicateLean")
    differences = []
    for key in sorted(lean.keys() | external.keys()):
        identity = dict(zip(KEYS, key))
        if key not in lean or key not in external:
            differences.append(
                dict(identity, field="missingLean" if key not in lean else "missingZup")
            )
            continue
        for field in LABELS:
            if field not in fields:
                continue
            actual, control = lean[key].get(field), external[key].get(field)
            if field == "totalSO":
                actual = total_so(lean[key])
            if actual is not None and type(actual) is not int:
                raise ValueError("invalidLeanAmount")
            if actual != control:
                differences.append(
                    dict(
                        identity,
                        field=field,
                        lean=actual,
                        zup=control,
                        delta=None if actual is None or control is None else control - actual,
                    )
                )
    mixed = any("services" in r for r in rows)
    trips = any("tripMinutes" in r for r in rows)
    unchecked = [f for f in LABELS if f not in fields and (f != "totalSO" or mixed)
                 and (f not in TRIP or trips)]
    return dict(
        differences=differences,
        checked=fields,
        unchecked=unchecked,
        snapshot=layout["snapshot"] if layout else None,
        release=layout["release"] if layout else None,
        compared=len(lean.keys() & external.keys()),
        controlRows=len(external),
        status="different"
        if differences
        else "partial"
        if set(CORE).intersection(unchecked) or "totalSO" in unchecked
        else "matched",
    )


def control_text(path, mapping=None, *, raw=None):
    """A flat 1C report saved as values. Do not trust cached Excel formulas."""
    if path.suffix.lower() == ".csv":
        return (path.read_bytes() if raw is None else raw).decode("utf-8-sig")
    if path.suffix.lower() != ".xlsx":
        raise ValueError("expectedCsvOrXlsx")
    try:
        from openpyxl import load_workbook
    except ImportError as exc:
        raise ValueError("xlsxRequiresOpenpyxl") from exc
    out = io.StringIO(newline="")
    writer = csv.writer(out, delimiter=";")
    try:
        book = load_workbook(path if raw is None else io.BytesIO(raw), read_only=True, data_only=False, keep_links=False)
        try:
            if len(book.worksheets) != 1:
                raise ValueError("expectedOneSheet")
            sheet = book.worksheets[0]
            sheet.reset_dimensions()
            for line, cells in enumerate(sheet, 1):
                if any(c.data_type in ("f", "e", "b") for c in cells):
                    raise ValueError(f"invalidCell row {line}")
                if line == 1:
                    keys = set(
                        i
                        for i, c in enumerate(cells)
                        if (mapping or {}).get(c.value, c.value) in HEADER
                    )
                if any(i >= len(cells) or not isinstance(cells[i].value, str) for i in keys):
                    raise ValueError(f"textKeysRequired row {line}")
                writer.writerow([c.value for c in cells])
        finally:
            book.close()
    except ValueError:
        raise
    except Exception as exc:
        raise ValueError("invalidXlsx") from exc
    return out.getvalue()


def mapped_control(text, layout):
    """Require an exact mapping of the flat list exported for a named snapshot."""
    if not isinstance(layout, dict) or set(layout) != {
        "release",
        "snapshot",
        "expectedRows",
        "expectedGross",
        "columns",
    }:
        raise ValueError("invalidLayout")
    identifier(layout["release"])
    identifier(layout["snapshot"])
    if type(layout["expectedRows"]) is not int or layout["expectedRows"] < 1:
        raise ValueError("invalidExpectedRows")
    mapping = layout["columns"]
    reader = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    header = next(reader, [])
    if (
        not isinstance(mapping, dict)
        or len(header) != len(mapping)
        or set(header) != set(mapping)
        or len(set(mapping.values())) != len(header)
        or not set(HEADER).issubset(mapping.values())
    ):
        raise ValueError("layoutMismatch")
    names = [mapping[k] for k in header]
    fields = HEADER + [v for v in names if v not in HEADER]
    indices = [names.index(k) for k in fields]
    out = io.StringIO(newline="")
    writer = csv.writer(out, delimiter=";")
    writer.writerow(fields)
    for i, values in enumerate(reader, 2):
        if len(values) != len(header):
            raise ValueError(f"invalidWidth row {i}")
        row = [values[j] for j in indices]
        day = re.fullmatch(r"01\.(\d{2})\.(\d{4})", row[4])
        if day:
            row[4] = day[2] + "-" + day[1]
        writer.writerow(row)
    return out.getvalue()
