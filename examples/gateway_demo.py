"""Synthetic local gateway. No remote endpoints, persistent tokens or payroll files."""

import hashlib
from http.client import HTTPConnection
import json
from pathlib import Path
import secrets
import sys
import tempfile
from threading import Thread
from wsgiref.simple_server import make_server, WSGIRequestHandler

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "app"))


class Quiet(WSGIRequestHandler):
    def log_message(self, *args):
        pass


def demo(path):
    from control_journal import fingerprint
    from payroll_api import Gateway
    from payslips import book

    source = json.loads((HERE / "payslips.json").read_text())
    report = book(source)
    access = {}

    def client(actor, scopes, **kwargs):
        token = secrets.token_urlsafe(32)
        access[actor] = dict(
            organization=report["organization"],
            until=20271231,
            digest=hashlib.sha256(token.encode()).hexdigest(),
            scopes=scopes,
            **kwargs,
        )

        def post(op, **data):
            body = json.dumps(
                dict(
                    organization=report["organization"],
                    month=report["month"],
                    op=op,
                    **data,
                )
            )
            conn = HTTPConnection("127.0.0.1", server.server_port, timeout=15)
            try:
                conn.request(
                    "POST",
                    "/v1/payroll",
                    body,
                    headers={
                        "Content-Type": "application/json",
                        "Authorization": "Bearer " + token,
                    },
                )
                response = conn.getresponse()
                if response.status != 200:
                    raise ValueError((op, response.status))
                return json.loads(response.read())
            finally:
                conn.close()

        return post

    staff = client(
        "clerk", ["archive", "generate", "publish", "audit", "send/hcm.time"]
    )
    hcm = client("hcm", ["inbox/hcm.time", "answer/hcm.time"])
    background = client("scheduler", ["send/hcm.time", "status/hcm.time"])
    gateway = Gateway(path, access, clock=lambda: 20260806)
    with make_server("127.0.0.1", 0, gateway, handler_class=Quiet) as server:
        thread = Thread(target=server.serve_forever, kwargs={"poll_interval": 0.05})
        thread.start()
        try:
            key = dict(
                run=report["run"],
                version=report["version"],
                checksum=fingerprint(report),
            )
            staff("archive", source=source, reason="monthly payroll", **key)
            for employee in report["slips"]:
                person = employee["person"]
                address = dict(key, person=person, channel="fiori")
                staff("generate", **address)
                staff("publish", **address)
                worker = client(person, ["read", "receive"], person=person)
                view = worker("read", lang="kk", **address)
                worker(
                    "receive", digest=view["digest"], receipt="ack-" + person, **address
                )
            audit = staff("audit", **key)
            batch = dict(
                route="hcm.time",
                rows=[
                    dict(
                        id=p,
                        version=1,
                        payload=dict(person=p, minutes=480, date=20260701),
                    )
                    for p in ("A", "B")
                ],
            )
            staff("send", **batch)
            inbox = hcm("inbox", route="hcm.time", ids=["A", "B"])
            answers = [
                dict(
                    row["state"],
                    status=status,
                    code="temporary" if status == "rejected" else "",
                    receipt="H-" + row["state"]["id"],
                )
                for row, status in zip(
                    inbox["messages"], ["accepted", "rejected"], strict=True
                )
            ]
            hcm("answer", route="hcm.time", answers=answers)
            # The scheduler has the same source rows but lost the sender IDs.
            for row in batch["rows"]:
                row["id"] = "new-" + row["id"]
            observed = background("status", **batch)
            retry = background("send", **batch)
            repeat = staff("send", **batch)
            pending = hcm("inbox", route="hcm.time", ids=["A", "B"])
            hcm(
                "answer",
                route="hcm.time",
                answers=[
                    dict(
                        msg["state"],
                        status="accepted",
                        receipt="final-" + msg["state"]["id"],
                    )
                    for msg in pending["messages"]
                ],
            )
            settled = background("status", **batch)
            return dict(
                balance=report["totals"]["balance"],
                edition=report["form405"]["edition"],
                issued=audit["ready"] and not audit["awaitingReceipt"],
                resend=retry["send"],
                observed=[s["status"] for s in observed["rows"]],
                backgroundRepeat=repeat["send"],
                settled=[s["status"] for s in settled["rows"]],
            )
        finally:
            server.shutdown()
            thread.join()


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as temp:
        print(json.dumps(demo(Path(temp) / "demo.db")))
