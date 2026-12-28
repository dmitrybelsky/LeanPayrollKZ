"""Synthetic P47 custodian export, with independent ephemeral keys."""


def set_mapping(c):
    prev = c["previous"]
    prev.update(base="old", release="2")
    links = []
    for row in prev["balances"]:
        new = {k: row[k] for k in ["id", "person", "contract", "department", "account"]}
        row.update(id="old-" + row["id"], contract="old-" + row["contract"])
        links.append(dict(old={k: row[k] for k in new}, new=new))
    prev.update(
        mapping=dict(
            decision="conversion 1",
            fromBase="old",
            fromRelease="2",
            toBase=c["base"],
            toRelease=c["release"],
            links=links,
        )
    )


def add_primary(inv):
    end = inv["month"]
    reg = inv["registers"][0]
    inv["orders"] = [dict(reg, id="order1", register=reg["id"], date=end * 100 + 1)]
    inv["average"] = []
    for row in inv["staff"]:
        for n in range(12):
            m = (end // 100 - 1) * 12 + end % 100 - 1 + n
            avg = {k: row[k] for k in ["person", "department", "contract"]}
            avg.update(
                month=m // 12 * 100 + m % 12 + 1,
                earnings=0,
                minutes=0,
                reason="beforeHire",
            )
            inv["average"].append(avg)


def certify(gate):
    from test_p58_p71 import Ed25519PrivateKey, put

    key = Ed25519PrivateKey.generate()
    folder = gate.r / "inputs"
    digest = put(folder / "P47.key", key.public_key().public_bytes_raw())
    response = dict(
        gate.s,
        signer="custodian",
        purpose="inventory",
        signedOn=gate.day,
        inventory=gate.policy["inventory"],
        profile=gate.m["profile"],
        required=gate.policy["required"],
        checks=gate.policy["reviewPlan"]["checks"],
        window={
            k: gate.m["controls"][k]
            for k in ["start", "end", "version", "timeVersion", "leaveOrders"]
        },
        inputs={k: gate.m["inputs"][k] for k in ("P46", "P48", "P51", "P57")},
    )
    payload = put(folder / "P47.response", response)
    put(folder / "P47.sig", key.sign((folder / "P47.response").read_bytes()))
    gate.others = [
        dict(
            key=digest,
            scope=gate.s,
            payload=payload,
            manifest=gate.m["inputs"]["P47"],
            signedOn=gate.day,
            start=20230101,
            end=20271231,
            purpose="inventory",
            role="custodian",
            signer="custodian",
            revision=1,
        )
    ]
