"""Effective-dated HR read model. Dates are inclusive, snapshots close after exit."""

from calendar import monthrange
from datetime import timedelta
from collections import defaultdict
import argparse
from pathlib import Path
import json
import sys
from subprocess import SubprocessError

from report import unique
from zup import identifier

from hr_common import (
    require,
    num,
    day,
    key,
    shift,
    index,
    at,
    merge,
    duration,
    render,
    DAY,
)
from hr_leave import leave_report


def report(data):
    identifier(data["organization"])
    cutoff = day(data["asOf"])
    require(2023 <= cutoff.year <= 2027)
    people = index(data["people"])
    posts = data["positions"]
    docs = []
    issues = []
    active = {}
    archive = []
    spans = defaultdict(list)

    def flag(rule, code, row, **detail):
        issues.append(
            dict(
                rule=rule,
                code=code,
                person=row.get("person"),
                contract=row.get("contract"),
                document=row.get("id"),
                **detail,
            )
        )

    orders = sorted(
        index(data["orders"]).values(),
        key=lambda r: (day(r["date"]), num(r.get("sequence", 0))),
    )
    for row in orders:
        when = day(row["date"])
        if when > cutoff:
            continue
        person = identifier(row["person"])
        require(person in people)
        k = person, identifier(row["contract"])
        kind = row["kind"]
        if kind == "hire":
            require(k not in spans)
            start = when
        else:
            require(k in active and kind in ("transfer", "exit"))
            prev = active.pop(k)
            start = day(prev["start"])
            end = when if kind == "exit" else when - DAY
            require(day(prev["date"]) <= end)
            prev["through"] = key(end)
        docs.append(render(data, kind, row))
        if kind == "exit":
            prev["department"] = at(posts, prev["position"], when)["department"]
            prev["exit"] = row["date"]
            archive.append(dict(prev, exit=row["date"], exitOrder=row["id"]))
            continue
        post = at(posts, identifier(row["position"]), when)
        require(0 < num(row["fte"]) <= 10000 and num(row["payFte"]) <= 10000)
        num(row["salary"])
        for field in ("group", "cost", "grade"):
            identifier(row[field])
        item = dict(
            row,
            start=key(start),
            through=key(cutoff),
            department=identifier(post["department"]),
        )
        active[k] = item
        spans[k].append(item)
        docs.append(render(data, "agreement" if kind == "hire" else "amendment", item))
    for civil in index(data.get("civilContracts", [])).values():
        if day(civil["date"]) > cutoff:
            continue
        require(civil["person"] in people and identifier(civil["contract"]))
        signs = [civil[f] for f in ("labourFunction", "personalSubordination", "wage")]
        require(all(type(v) is bool for v in signs))
        if any(signs):
            flag(
                "F135",
                "civilContractReview"
                if civil["date"] >= 20260608
                else "contractClassification",
                civil,
            )
    staff = []
    for p in posts:
        require(day(p["start"]) <= day(p.get("end", 20271231)))
        if not day(p["start"]) <= cutoff <= day(p.get("end", 20271231)):
            continue
        at(posts, p["id"], cutoff)
        used = sum(r["fte"] for r in active.values() if r["position"] == p["id"])
        staff.append(dict(p, occupied=used, vacant=num(p["capacity"]) - used))
    active = {k: dict(v) for k, v in active.items()}
    certificates = []
    for p in staff:
        if p["vacant"] < 0:
            flag("F079", "overCapacity", p, excess=-p["vacant"])
    for (person, contract), row in active.items():
        profile = people[person]
        post = at(posts, row["position"], cutoff)
        row["department"] = identifier(post["department"])
        row["salaryVariance"] = row["salary"] - num(post["salary"])
        if row["fte"] != row["payFte"]:
            flag("C001", "fractionMismatch", row)
        if (
            row["salary"] == 0
            and row.get("otherPay")
            and row.get("piecework") is not True
        ):
            flag("C005", "zeroBaseSalary", row)
        if row["position"] in data.get("technicalPositions", ["99999999"]):
            flag("C013", "technicalPosition", row)
        required = data.get("required", {})
        fields = set(
            required.get("*", [])
            + required.get(row.get("method"), [])
            + required.get(profile.get("status"), [])
        )
        for field in sorted(fields):
            if not profile.get(field):
                flag("C016", "missingField", row, field=field)
        address = profile.get("address")
        if "addresses" in profile:
            address = any(
                day(v["start"]) <= cutoff <= day(v.get("end", 20271231))
                and v.get("address")
                for v in profile["addresses"]
            )
        if data.get("addressRequired") and not address:
            flag("C008", "missingAddress", row, owner=data.get("hrOwner", "hr"))
        if row.get("portal") and not (
            profile.get("externalLogin") or profile.get("login")
        ):
            flag("C014", "missingLogin", row)
        certificates.append(render(data, "certificate", dict(row, date=key(cutoff))))
    if "payments" in data:
        month = key(cutoff) // 100
        expected = {
            (k[0], k[1], r["group"])
            for k, items in spans.items()
            for r in items
            if r["date"] // 100 <= month <= r["through"] // 100
        }
        actual = defaultdict(int)
        for r in data["payments"]:
            if r["month"] == month:
                actual[r["person"], r["contract"], r["group"]] += 1
        for k in sorted(expected | set(actual)):
            if actual[k] != int(k in expected):
                flag(
                    "C002",
                    "groupCoverage",
                    dict(person=k[0], contract=k[1]),
                    group=k[2],
                    received=actual[k],
                    expected=int(k in expected),
                )
    service = {}
    upcoming = []
    for person, profile in people.items():
        ranges = []
        professional = defaultdict(list)
        career = [r for k, items in spans.items() if k[0] == person for r in items]
        for row in career + profile.get("previous", []):
            a = day(row["date"] if "through" in row else row["start"])
            b = min(cutoff, day(row["through"] if "through" in row else row["end"]))
            if a > cutoff:
                continue
            require(a <= b)
            if row.get("civil") is True:
                continue
            ranges.append((a, b))
            if row.get("profession"):
                professional[row["profession"]].append((a, b))
        service[person] = dict(
            total=duration(ranges),
            professional={k: duration(v) for k, v in professional.items()},
        )
        for row in career:
            a = max(day(row["date"]), cutoff.replace(day=1))
            b = day(row["through"])
            if a > b:
                continue
            for allowance in row.get("allowances", []):
                kind = identifier(allowance["kind"])
                certs = merge(
                    [
                        (day(q["start"]), day(q["end"]))
                        for q in profile.get("qualifications", [])
                        if q["kind"] == kind and identifier(q["document"])
                    ]
                )
                start = max(a, day(allowance.get("start", key(a))))
                last = min(b, day(allowance.get("end", key(b))))
                for lo, hi in certs + [(last + DAY, last + DAY)]:
                    if start > last:
                        break
                    if lo > start:
                        flag(
                            "V057",
                            "qualificationGap",
                            row,
                            allowance=kind,
                            start=key(start),
                            end=key(min(last, lo - DAY)),
                        )
                    start = max(start, hi + DAY)
            if not row.get("scale"):
                continue
            base = merge(
                professional[row["profession"]] if row.get("profession") else ranges
            )
            require(base)
            due = []
            for level in row["scale"]:
                years = num(level["years"])
                require(level["when"] in ("nextMonth", "anniversary"))
                # Company scale: full anniversary counted from first day, gaps move it forward.
                threshold = shift(base[0][0], years)
                for (_, end), (new, _) in zip(base, base[1:]):
                    if end + DAY <= threshold:
                        threshold += new - end - DAY
                effective = threshold
                if level["when"] == "nextMonth":
                    effective = threshold.replace(day=1) + timedelta(
                        days=monthrange(threshold.year, threshold.month)[1]
                    )
                if effective <= b:
                    due.append((effective, num(level["bp"])))
                elif threshold <= b and b == cutoff:
                    upcoming.append(
                        dict(
                            person=person,
                            contract=row["contract"],
                            date=key(threshold),
                            effective=key(effective),
                            bp=level["bp"],
                        )
                    )
            if due and max(due)[1] != row.get("appliedBP"):
                effective, bp = max(due)
                flag(
                    "V058",
                    "serviceRate",
                    row,
                    effective=key(effective),
                    expected=bp,
                    actual=row.get("appliedBP"),
                )
    leave = leave_report(data, spans, people, docs, flag)
    return dict(
        **leave,
        ready=not issues,
        organization=data["organization"],
        asOf=data["asOf"],
        active=list(active.values()),
        archive=archive,
        staff=staff,
        certificates=certificates,
        staffHistory=[p for p in posts if day(p["start"]) <= cutoff],
        documents=docs,
        history=[r for items in spans.values() for r in items],
        service=service,
        upcoming=upcoming,
        issues=issues,
    )


def statement(data, args):
    from control_journal import read, principal

    require(args.access and args.credential)
    acl = read(args.access)
    user = principal(acl, args.credential)
    require(
        user
        and acl[user]["role"] == "employee"
        and acl[user]["organization"] == data["organization"]
    )
    person = identifier(acl[user]["person"])
    require(person in index(data["people"]))
    result = report(data)
    out = dict(organization=data["organization"], person=person, asOf=data["asOf"])
    for name, fields in {
        "balances": "contract kind year opening accrued remaining used",
        "notices": "schedule ack start",
        "documents": "kind contract document text draft",
        "certificates": "kind contract document text draft",
    }.items():
        out[name] = [
            {k: row[k] for k in fields.split()}
            for row in result[name]
            if row["person"] == person
        ]
    out["issues"] = [
        dict(rule=i["rule"], code=i["code"], contract=i["contract"])
        for i in result["issues"]
        if i["person"] == person
    ]
    return out


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--access", type=Path)
    parser.add_argument("--credential", type=Path)
    args = parser.parse_args()
    try:
        data = json.load(sys.stdin, object_pairs_hook=unique)
        result = (
            statement(data, args) if args.access or args.credential else report(data)
        )
    except (
        ValueError,
        KeyError,
        IndexError,
        TypeError,
        AttributeError,
        OSError,
        OverflowError,
        SubprocessError,
    ):
        result = dict(error="invalidPersonnel")
    print(json.dumps(result, ensure_ascii=False))
    sys.exit(2 if "error" in result else int(bool(result["issues"])))
