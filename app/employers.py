"""Coordinate independent tax agents only on documented concurrent wage months."""

from collections import defaultdict
from copy import deepcopy

from zup import identifier
from lean_bridge import rule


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
        months = {
            name: dict(m, source=True) if "source" in ledger else m
            for name, (ledger, m) in agents.items()
        }
        bases = rule("agentBases", dict(order=c["order"], agents=months))
        for name, (_, m) in agents.items():
            m["healthCertificate"] = {"previous": bases[name], "document": ref}
    return orgs
