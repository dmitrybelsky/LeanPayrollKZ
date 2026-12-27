import copy
import html
import json
import subprocess
import sys

from report import BINARY, unique, amount, transition_section


def reject_constant(value):
    raise ValueError(value)


def decode(text):
    return json.loads(text, object_pairs_hook=unique, parse_constant=reject_constant)


def invoke(period):
    completed = subprocess.run(
        [BINARY], input=json.dumps(period), text=True, capture_output=True,
        timeout=20, check=True,
    )
    return decode(completed.stdout)


def validate_correction(entry):
    if not isinstance(entry, dict):
        raise ValueError("correction")
    if not all(isinstance(entry.get(k), str) and entry[k].strip() for k in ("id", "reason")):
        raise ValueError("correction")
    keys = set(entry)
    fields = keys - {"id", "reason"}
    if fields in ({"month", "amount"}, {"month", "serviceAmount"}, {"month", "amount", "segmentStart"}):
        if any(type(entry[k]) is not int or entry[k] == 0 for k in fields):
            raise ValueError("correction")
    elif fields in ({"month", "funds"}, {"month", "serviceDecision"}):
        decision = entry["serviceDecision"] if "serviceDecision" in entry else entry["funds"]
        if type(entry["month"]) is not int or not isinstance(decision, dict) or not decision:
            raise ValueError("decision")
        if "serviceDecision" in entry and (set(decision) - {"facts", "review", "independent", "socialLimit"}
                                           or "facts" not in decision):
            raise ValueError("decision")
    elif keys == {"id", "reason", "shifts"}:
        if not isinstance(entry["shifts"], list):
            raise ValueError("correction")
    else:
        raise ValueError("correction")


def value_delta(before, after):
    result = {}
    for key, new in after.items():
        old = before.get(key)
        if key == "period":
            result[key] = copy.deepcopy(new)
        elif type(old) is int and type(new) is int:
            result[key] = new - old
        elif isinstance(old, dict) and isinstance(new, dict):
            result[key] = value_delta(old, new)
        else:
            result[key] = copy.deepcopy(new)
    return result


def slip_fields(row):
    if "oppv" not in row:
        return row["slip"]
    return dict(row["slip"], oppv=row["oppv"], additional=row["additional"],
                service_so=row.get("services", {}).get("so", 0),
                single_due=row.get("single", {}).get("due", 0))


def make_changes(before, after):
    return [
        value_delta(slip_fields(old), slip_fields(new))
        for old, new in zip(before["months"], after["months"])
    ]


def affected_quarters(before, after):
    quarters = set()
    for old, new in zip(before["months"], after["months"]):
        if slip_fields(old) == slip_fields(new):
            continue
        period = new["slip"]["period"]
        year, month = period.split("-", 1)
        quarters.add(f"{year}-Q{(int(month) - 1) // 3 + 1}")
    return sorted(quarters)


def snapshot(period, result, previous=None, entry=None):
    previous = result if previous is None else previous
    return {
        "input": copy.deepcopy(period),
        "result": result,
        "id": None if entry is None else entry["id"],
        "reason": None if entry is None else entry["reason"],
        "changes": make_changes(previous, result),
        "quarters": affected_quarters(previous, result),
    }


def replay(data):
    if (
        not isinstance(data, dict) or set(data) != {"original", "corrections"}
        or not isinstance(data["original"], dict)
        or data["original"].get("mode") not in ("period", "taxes")
        or not isinstance(data["corrections"], list)
    ):
        raise ValueError("input")

    current = copy.deepcopy(data["original"])
    result = invoke(current)
    if isinstance(result, dict) and "error" in result:
        return result

    versions = [snapshot(current, result)]
    seen = {}
    duplicates = []

    for entry in data["corrections"]:
        validate_correction(entry)
        identifier = entry["id"]
        # Typed comparison: JSON false and 0 compare equal in Python dictionaries.
        canonical = json.dumps(entry, sort_keys=True)
        if identifier in seen:
            if seen[identifier] != canonical:
                return {"error": "conflictingId"}
            duplicates.append(identifier)
            continue
        seen[identifier] = canonical

        candidate = copy.deepcopy(current)
        if "month" in entry:
            if candidate["mode"] != "taxes" and ("amount" not in entry or "segmentStart" in entry):
                return {"error": "invalidCorrection"}
            for month in candidate.get("months", []):
                if isinstance(month, dict) and month.get("month") == entry["month"]:
                    if candidate["mode"] == "taxes":
                        if "funds" in entry:
                            if "segments" not in month:
                                return {"error": "invalidCorrection"}
                            month["funds"] = copy.deepcopy(entry["funds"])
                            break
                        if "serviceDecision" in entry:
                            if "services" not in month:
                                return {"error": "invalidCorrection"}
                            # Replace the entire classification, preserving only the actual fee.
                            month["services"] = dict(copy.deepcopy(entry["serviceDecision"]),
                                                     fee=month["services"]["fee"])
                            break
                        if "serviceAmount" in entry:
                            if "services" not in month:
                                return {"error": "invalidCorrection"}
                            month["services"]["fee"] += entry["serviceAmount"]
                            if month["services"]["fee"] <= 0:
                                return {"error": "invalidCorrection"}
                            break
                        if "source" in candidate:
                            return {"error": "sourceConflict"}
                        if "segments" in month or "segmentStart" in entry:
                            part = next((p for p in month.get("segments", [])
                                         if p["start"] == entry.get("segmentStart")), None)
                            if part is None or part["gross"] + entry["amount"] < 0:
                                return {"error": "invalidCorrection"}
                            part["gross"] += entry["amount"]
                        # Amount-only corrections never reclassify hazardous earnings.
                        month["gross"] += entry["amount"]
                        if month["gross"] < 0:
                            return {"error": "negativeGross"}
                        break
                    adjustment = month.get("adjustment", 0)
                    if type(adjustment) is not int:
                        raise ValueError("adjustment")
                    month["adjustment"] = adjustment + entry["amount"]
                    if entry["amount"] and "snapshot" in candidate.get("overtimeApproval", {}):
                        candidate.pop("overtimeApproval")
                    break
            else:
                raise ValueError("month")
        else:
            if candidate["mode"] == "taxes":
                return {"error": "invalidCorrection"}
            candidate["shifts"] = copy.deepcopy(entry["shifts"])
            if candidate["shifts"] != current["shifts"]:
                candidate.pop("overtimeApproval", None)

        updated = invoke(candidate)
        if isinstance(updated, dict) and "error" in updated:
            return updated
        versions.append(snapshot(candidate, updated, result, entry))
        current, result = candidate, updated

    return {"versions": versions, "duplicates": duplicates}


def difference_page(result):
    fields = {"gross": "Начислено", "opv": "ОПВ", "vosms": "ВОСМС", "ipn": "ИПН",
              "net": "К выплате", "opvr": "ОПВР", "oosms": "ООСМС", "so": "СО",
              "sn": "СН", "gross_plus_employer": "Затраты"}
    if result["versions"][0]["input"]["mode"] == "taxes":
        fields.update(oppv="ОППВ", additional="Доп. вычеты", single_due="ЕП", service_so="СО исполнителя")
    out = ["""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Перерасчёт · LeanPayrollKZ</title><style>
body{max-width:65em;margin:4em auto;font:15px system-ui;color:#18334b}
td,th{padding:.7em;text-align:right;border-bottom:1px solid #c8d6db;white-space:nowrap}
table{width:100%;border-collapse:collapse}td:first-child,th:first-child{text-align:left}
td:nth-child(5),td:nth-child(6){background:#d7f4eb}h2{margin-top:2em}
</style><h1>Журнал перерасчёта</h1><p>Суммы в тенге. Для каждой поправки показано
изменение относительно предыдущей версии. Журнал не подтверждает выплату.</p>"""]
    for i, version in enumerate(result["versions"]):
        if i:
            title = html.escape(version["id"] + " · " + version["reason"])
            rows = version["changes"]
            out.append(f"<h2>Изменение {i} · {title}</h2><p>Проверить кварталы · "
                       + (", ".join(version["quarters"]) or "денежных изменений нет") + "</p>")
        else:
            out.append("<h2>Исходные суммы</h2>")
            rows = [slip_fields(m) for m in version["result"]["months"]]
        out.append(transition_section(version["result"]))
        if (version["result"].get("warnings") or not version["result"].get("closed", True)
                or any(m.get("warnings") for m in version["result"]["months"])):
            out.append("<p>Предварительный расчёт. Требуется проверка.</p>")
        out.append("<table><tr><th>Месяц</th>" +
                   "".join(f"<th>{h}</th>" for h in fields.values()) + "</tr>")
        for row in rows:
            out.append(f'<tr><td>{row["period"]}</td>' +
                       "".join(f"<td>{amount(row[k])}</td>" for k in fields) + "</tr>")
        out.append("</table>")
    if result["duplicates"]:
        out.append("<p>Не применены повторно · " +
                   html.escape(", ".join(result["duplicates"])) + "</p>")
    return "".join(out) + "</html>"


def main():
    if sys.argv[1:] not in ([], ["--html"]):
        sys.exit("Usage: replay.py [--html]")
    try:
        output = replay(decode(sys.stdin.read()))
    except (OSError, subprocess.SubprocessError):
        output = {"error": "engineUnavailable"}
    except (ValueError, TypeError, KeyError, RecursionError):
        output = {"error": "invalidInput"}
    if sys.argv[1:]:
        if "error" in output:
            sys.exit(output["error"])
        print(difference_page(output))
    else:
        print(json.dumps(output, ensure_ascii=False))
    return 0


if __name__ == "__main__":
    sys.exit(main())
