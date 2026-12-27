"""Employer policies: currency in tiyn, ratios in basis points. No defaults for missing limits."""

from datetime import date

from control_journal import fingerprint
from zup import identifier

CODES = set(
    "C026 C027 C030 C035 C039 C041 C042 C043 C044 C048O C049 V010 V011 V012 V032".split()
)


def threshold_checks(g, entry, fact, flag):
    ym = entry["month"]
    configs = [c for c in g.get("thresholds", []) if c["start"] <= ym <= c["end"]]
    needed = set(g.get("required", []))
    if not configs and not needed:
        return
    if len(configs) != 1:
        flag("missingOrAmbiguousPolicy", "V014")
        return
    config = configs[0]
    version = identifier(config["version"])
    money = fact.get("money", {})
    metrics = fact.get("metrics", {})
    prior = entry.get("prior", {})
    for code in sorted(needed | set(config["limits"])):
        limit = config["limits"].get(code)

        def problem(kind, **detail):
            flag(kind, code, policy=version, **detail)

        if code == "V032" and isinstance(limit, dict):
            limit = limit.get(entry.get("position"))
        if code not in CODES or type(limit) is not int or limit < 0:
            flag("missingLimit", "V014", field=code, policy=version)
            continue

        def check(field, x, y, ratio=False, sign=">"):
            if type(x) is not int or type(y) is not int:
                raise ValueError()
            if ratio and y <= 0:
                problem(
                    "zeroBase" if not y else "negativeBase",
                    field=field,
                    base=y,
                    actual=x,
                )
                return
            change = x - y
            if ratio:
                numerator = abs(change) if code not in ("C035", "C049") else abs(x)
                hit = numerator * 10000 > limit * y
            else:
                hit = {
                    "<": x < limit,
                    ">": x > limit,
                    "abs": abs(change) > limit,
                    "inclusive": abs(change) >= limit,
                }[sign]
            if hit:
                problem(
                    "threshold",
                    field=field,
                    actual=x,
                    base=y,
                    limit=limit,
                    unit="bp" if ratio else "absolute",
                    delta=change
                    if sign in ("abs", "inclusive") or ratio
                    else x - limit,
                )

        try:
            if code == "C026":
                check("gross", money["gross"], 0)
            if code == "C030":
                check("net", money["net"], 0)
            if code == "C039":
                check("net", money["net"], 0, sign="<")
            if code == "C027":
                check("retro", metrics["retro"], 0, sign="abs")
            if code == "C035":
                check("overtimePay", metrics["overtimePay"], money["gross"], True)
            if code == "C041":
                check("overtimePay", metrics["overtimePay"], 0)
            if code in ("C042", "C043"):
                check("net", money["net"], prior["net"], code == "C043", "abs")
            if code == "C044":
                check(
                    "depth",
                    (
                        date.fromisoformat(g["close"])
                        - date.fromisoformat(metrics["retroFrom"])
                    ).days,
                    0,
                )
            if code == "C048O":
                check("offCycle", metrics["offCycle"], entry["offCycleBase"], True)
            if code == "C049":
                check("offCycle", metrics["offCycle"], entry["annual"], True)
            if code == "V010":
                check("gross", money["gross"], prior["gross"], True)
            if code == "V011":
                history = prior["bonuses"]
                if (
                    len(history) != config.get("months", 3)
                    or not history
                    or any(type(x) is not int for x in history)
                ):
                    problem("shortHistory", field="bonus")
                else:
                    check(
                        "bonusTimesMonths",
                        metrics["bonus"] * len(history),
                        sum(history),
                        True,
                    )
            if code == "V012":
                if "supplement" not in metrics:
                    problem("missingLine", field="supplement")
                else:
                    check(
                        "supplement",
                        metrics["supplement"],
                        prior["supplement"],
                        sign="inclusive",
                    )
            if code == "V032":
                check("bonus", metrics["bonus"], 0)
        except (KeyError, TypeError, ValueError):
            problem("missingMetric", field=code)

    return version


def tasks(issues):
    groups = {}
    for i in issues:
        k = [
            i[f]
            for f in [
                "organization",
                "month",
                "person",
                "contract",
                "department",
                "group",
                "document",
                "revision",
            ]
        ]
        k.extend([i.get("field", i["kind"]), i.get("policy")])
        ref = fingerprint(k)
        i["task"] = ref
        item = groups.setdefault(
            ref,
            dict(
                id=ref,
                due=i["due"],
                owner=i["owner"],
                deputy=i["deputy"],
                rules=[],
                priority="P2",
            ),
        )
        if i["rule"] not in item["rules"]:
            item["rules"].append(i["rule"])
        if i["kind"] != "threshold":
            item["priority"] = "P1"
    return list(groups.values())
