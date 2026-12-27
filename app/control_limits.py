"""Employer policies: currency in tiyn, ratios in basis points. No defaults for missing limits."""

from datetime import date

from control_journal import fingerprint
from zup import identifier

from lean_bridge import rule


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
    query = dict(config=config, required=sorted(needed), entry=entry, fact=fact)
    try:
        query["closeDay"] = date.fromisoformat(g["close"]).toordinal()
        query["retroDay"] = date.fromisoformat(fact["metrics"]["retroFrom"]).toordinal()
    except (KeyError, TypeError, ValueError):
        pass  # The rule reports missingMetric only if depth is required.
    for problem in rule("thresholds", query):
        flag(problem.pop("kind"), problem.pop("rule"), policy=version, **problem)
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
