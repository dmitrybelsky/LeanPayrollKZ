"""Coordinate independent tax agents only on documented concurrent wage months."""

from collections import defaultdict
from copy import deepcopy

from zup import identifier


def coordinated(data):
    if (
        set(data) != {"organizations", "coordination"}
        or not isinstance(data["organizations"], list)
        or len(data["organizations"]) < 2
        or not isinstance(data["coordination"], list)
    ):
        raise ValueError("invalidEmployerGroup")
    orgs = deepcopy(data["organizations"])
    index = defaultdict(dict)
    births = {}
    names = set()
    for org in orgs:
        name = identifier(org["organization"])
        if name in names:
            raise ValueError("duplicateOrganization")
        names.add(name)
        for emp in org["employees"]:
            p = identifier(emp["person"])
            ledger = emp["ledger"]
            if not isinstance(ledger, dict):
                raise ValueError("invalidLedger")
            if births.setdefault(p, ledger["birthYear"]) != ledger["birthYear"]:
                raise ValueError("personMismatch")
            for month in ledger["months"]:
                if not isinstance(month, dict):
                    raise ValueError("invalidMonth")
                key = p, month["month"]
                if name in index[key]:
                    raise ValueError("duplicateAgentMonth")
                index[key][name] = (ledger, month)
    certs = {}
    for item in data["coordination"]:
        if set(item) != {"person", "month", "order", "certificate"} or not isinstance(
            item["order"], list
        ):
            raise ValueError("invalidCertificate")
        k = identifier(item["person"]), item["month"]
        if k in certs or k not in index or len(index[k]) < 2:
            raise ValueError("unexpectedCertificate")
        certs[k] = item
    for key, agents in index.items():
        if len(agents) < 2:
            continue
        if key not in certs:
            raise ValueError("missingCertificate")
        c = certs[key]
        ref = identifier(c["certificate"])
        if sorted(c["order"]) != sorted(agents):
            raise ValueError("certificateScope")
        if sum(bool(m["basic"]) for _, m in agents.values()) > 1:
            raise ValueError("duplicateBasic")
        previous = 0
        for name in c["order"]:
            ledger, m = agents[name]
            if (
                "source" in ledger
                or m.get("regime") != "company"
                or m.get("status") != "ordinary"
                or set(m).intersection(
                    {
                        "otherHealthBase",
                        "healthCertificate",
                        "crossBorder",
                        "services",
                        "segments",
                        "expenses",
                        "earnings",
                        "targetNet",
                        "familyClaim",
                        "personal",
                        "medical",
                        "mortgage",
                        "preliminary",
                        "family",
                        "voluntary",
                        "dependants",
                    }
                )
            ):
                raise ValueError("agentProfileReview")
            m["healthCertificate"] = {"previous": previous, "document": ref}
            previous += (
                m["gross"] if "gross" in m else sum(p["gross"] for p in m["contracts"])
            )
    return orgs
