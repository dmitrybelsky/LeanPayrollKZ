"""Effective-dated HR read model. Dates are inclusive, snapshots close after exit."""

from collections import defaultdict
import argparse
import hashlib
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
    index,
    at,
    render,
    DAY,
)
from hr_leave import leave_report
from lean_bridge import rule


def file_digests(folder):
    if folder.is_symlink() or not folder.is_dir():
        return None
    result = {}
    for path in folder.iterdir():
        if path.is_symlink() or not path.is_file() or not path.stat().st_size:
            return None
        with path.open("rb") as stream:
            result[path.name] = hashlib.file_digest(stream, "sha256").hexdigest()
    return result


def report(data, case_files=None):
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
        if kind == "transfer":
            for field in ("main", "material"):
                if field in prev:
                    item.setdefault(field, prev[field])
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
        staff.append(p)
    occupancy = rule("staffing", dict(positions=staff, active=list(active.values())))
    staff = [dict(p, **counts) for p, counts in zip(staff, occupancy, strict=True)]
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
        career = [r for k, items in spans.items() if k[0] == person for r in items]
        quals = profile.get("qualifications", [])
        for row in career:
            for allowance in row.get("allowances", []):
                kind = identifier(allowance["kind"])
                for q in quals:
                    if q["kind"] == kind:
                        identifier(q["document"])
        history = rule(
            "service",
            dict(
                asOf=data["asOf"],
                previous=profile.get("previous", []),
                career=career,
                qualifications=quals,
            ),
        )
        issues.extend(history.pop("issues"))
        upcoming.extend(history.pop("upcoming"))
        service[person] = history
    history = [r for items in spans.values() for r in items]
    issues.extend(
        rule(
            "hrIntegrity",
            dict(
                asOf=data["asOf"],
                people=data["people"],
                history=history,
                positions=posts,
                **(
                    {"observedFiles": file_digests(case_files)}
                    if case_files is not None
                    else {}
                ),
                organization=data["organization"],
                personnelPolicy=data.get("personnelPolicy", {}),
                **{k: data[k] for k in ("handovers", "fileChecks") if k in data},
                countries=data.get("countries", []),
                orders=orders,
                active=list(active.values()),
                archive=archive,
            ),
        )
    )
    leave = leave_report(data, spans, people, docs, flag)
    return dict(
        **leave,
        **(
            {
                "caseFilesVerified": bool(data.get("personnelPolicy", {}).get("files"))
                and not any(i["rule"] == "F081" for i in issues)
            }
            if case_files is not None
            else {}
        ),
        ready=not issues,
        organization=data["organization"],
        asOf=data["asOf"],
        active=list(active.values()),
        archive=archive,
        staff=staff,
        certificates=certificates,
        staffHistory=[p for p in posts if day(p["start"]) <= cutoff],
        documents=docs,
        history=history,
        service=service,
        upcoming=upcoming,
        issues=issues,
    )


def statement(data, args):
    from control_journal import read, principal

    require(args.access and args.credential)
    acl = read(args.access)
    user = principal(acl, args.credential)
    require(user and not args.case_files)
    return rule(
        "personnelView",
        dict(
            report=report(data),
            grant={k: v for k, v in acl[user].items() if k != "digest"},
        ),
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--case-files", type=Path)
    parser.add_argument("--access", type=Path)
    parser.add_argument("--credential", type=Path)
    args = parser.parse_args()
    try:
        data = json.load(sys.stdin, object_pairs_hook=unique)
        result = (
            statement(data, args)
            if args.access or args.credential
            else report(data, args.case_files)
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
