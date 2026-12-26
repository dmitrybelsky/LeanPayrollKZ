import copy
import json
import subprocess
import sys

from report import BINARY, unique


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
    if not all(isinstance(entry.get(k), str) and entry[k] for k in ("id", "reason")):
        raise ValueError("correction")
    keys = set(entry)
    if keys == {"id", "reason", "month", "amount"}:
        if type(entry["month"]) is not int or type(entry["amount"]) is not int:
            raise ValueError("correction")
    elif keys == {"id", "reason", "shifts"}:
        if not isinstance(entry["shifts"], list):
            raise ValueError("correction")
    else:
        raise ValueError("correction")


def value_delta(before, after):
    result = {}
    for key, new in after.items():
        old = before.get(key)
        if key in ("period", "minutes"):
            result[key] = copy.deepcopy(new)
        elif type(old) is int and type(new) is int:
            result[key] = new - old
        elif isinstance(old, dict) and isinstance(new, dict):
            result[key] = value_delta(old, new)
        else:
            result[key] = copy.deepcopy(new)
    return result


def make_changes(before, after):
    return [
        value_delta(old["slip"], new["slip"])
        for old, new in zip(before["months"], after["months"])
    ]


def affected_quarters(before, after):
    quarters = set()
    for old, new in zip(before["months"], after["months"]):
        if old["slip"] == new["slip"]:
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
        or data["original"].get("mode") != "period"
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
        if identifier in seen:
            if seen[identifier] != entry:
                return {"error": "conflictingId"}
            duplicates.append(identifier)
            continue
        seen[identifier] = copy.deepcopy(entry)

        candidate = copy.deepcopy(current)
        if "amount" in entry:
            for month in candidate.get("months", []):
                if isinstance(month, dict) and month.get("month") == entry["month"]:
                    adjustment = month.get("adjustment", 0)
                    if type(adjustment) is not int:
                        raise ValueError("adjustment")
                    month["adjustment"] = adjustment + entry["amount"]
                    break
            else:
                raise ValueError("month")
        else:
            candidate["shifts"] = copy.deepcopy(entry["shifts"])

        updated = invoke(candidate)
        if isinstance(updated, dict) and "error" in updated:
            return updated
        versions.append(snapshot(candidate, updated, result, entry))
        current, result = candidate, updated

    return {"versions": versions, "duplicates": duplicates}


def main():
    try:
        output = replay(decode(sys.stdin.read()))
    except (ValueError, TypeError, KeyError, OSError, subprocess.SubprocessError):
        output = {"error": "invalidInput"}
    sys.stdout.write(json.dumps(output, ensure_ascii=False) + "\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
