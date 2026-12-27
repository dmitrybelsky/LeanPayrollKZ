"""Synchronous JSON transport. One stateless Lean process per client."""

import atexit
import json
import subprocess
from concurrent.futures import ThreadPoolExecutor, TimeoutError as FutureTimeout
from pathlib import Path
from contextlib import suppress
from threading import Lock

BINARY = Path(__file__).resolve().parents[1] / ".lake/build/bin/payroll"
_lock = Lock()
_child = None
_io = ThreadPoolExecutor(max_workers=1)


def _exchange(child, payload):
    child.stdin.write(payload + "\n")
    child.stdin.flush()
    line = child.stdout.readline()
    if not line:
        raise ValueError("leanUnavailable")
    return json.loads(line)


def _discard():
    global _child
    child, _child = _child, None
    if child is None:
        return
    if child.poll() is None:
        child.kill()
    child.wait()
    with suppress(BrokenPipeError):
        child.stdin.close()
    child.stdout.close()


@atexit.register
def close():
    with _lock:
        if _child is None:
            return
        with suppress(BrokenPipeError, subprocess.TimeoutExpired):
            _child.stdin.close()
            _child.wait(timeout=2)
        _discard()


def run(request, timeout=40):
    """Keep a request and its response together. Discard a timed-out stream."""
    global _child
    payload = json.dumps(
        request, ensure_ascii=False, allow_nan=False, separators=(",", ":")
    )
    with _lock:
        if timeout <= 0:
            raise subprocess.TimeoutExpired(str(BINARY), timeout)
        if _child is None:
            _child = subprocess.Popen(
                [BINARY, "--lines"],
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                text=True,
                encoding="utf-8",
            )
        try:
            return _io.submit(_exchange, _child, payload).result(timeout=timeout)
        except FutureTimeout as exc:
            _discard()
            raise subprocess.TimeoutExpired(str(BINARY), timeout) from exc
        except BaseException:
            _discard()
            raise


def rule(op, data):
    reply = run(dict(mode="rules", op=op, data=data))
    if "error" in reply:
        raise ValueError(reply["error"])
    return reply["result"]


def contract_tax(base, rate):
    return rule(
        "contractRate", dict(base=base.as_integer_ratio(), rate=rate.as_integer_ratio())
    )


def decimal_round(value, scale):
    n, d = value.as_integer_ratio()
    return type(value)(rule("round", [n * 10**scale, d])).scaleb(-scale)
