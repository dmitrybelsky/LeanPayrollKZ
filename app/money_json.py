"""Serialize exact decimal values as JSON numbers."""

import json
from decimal import Decimal


def encode(x):
    # Only validated finite decimal cells reach this point. Avoid a float round trip.
    if isinstance(x, Decimal):
        return format(x, "f")
    if isinstance(x, list):
        return "[" + ",".join(map(encode, x)) + "]"
    if isinstance(x, dict):
        return (
            "{" + ",".join(json.dumps(k) + ":" + encode(v) for k, v in x.items()) + "}"
        )
    return json.dumps(x, allow_nan=False)
