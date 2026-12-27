"""GET-only Standard OData. No credentials in the URL or in diagnostics."""

import json
import os
import re
from base64 import b64encode
from datetime import date
from http.client import HTTPException
from urllib.error import HTTPError
from urllib.parse import quote, unquote, urlencode, urljoin, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener
from xml.etree import ElementTree as ET

from report import unique


class ImportFault(ValueError):
    """Safe diagnostic codes. Never print source data, URLs or credentials."""


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        raise ImportFault("redirectRefused")


def envelope(page):
    data = page.get("d", page)
    rows = data.get("results" if "d" in page else "value")
    links = [
        data[k] for k in ("__next", "odata.nextLink", "@odata.nextLink") if k in data
    ]
    if not isinstance(rows, list) or len(links) > 1 or (links and not links[0]):
        raise ImportFault("invalidPage")
    counts = []
    for name in ("__count", "odata.count", "@odata.count"):
        if name in data:
            if not re.fullmatch(r"[0-9]+", str(data[name])):
                raise ImportFault("invalidCount")
            counts.append(int(data[name]))
    return rows, links[0] if links else None, counts


def scope(spec, config):
    # Header predicates are only safe when both fields are on the header.
    if spec.get("scope") == "lines":
        return None
    fields = spec["fields"]
    org, month = fields["org"], fields["month"]
    if not all(re.fullmatch(r"\w+", x) for x in (org, month)):
        raise ImportFault("invalidField")
    ref = config["organizationRef"].replace("'", "''")
    literal = (
        "guid"
        if re.fullmatch(r"[a-fA-F0-9]{8}(?:-[a-fA-F0-9]{4}){3}-[a-fA-F0-9]{12}", ref)
        else ""
    )
    y, m = divmod(config["start"], 100)
    start = date(y, m, 1)
    y, m = divmod(config["stop"], 100)
    end = date(y + m // 12, m % 12 + 1, 1)
    return (
        f"{org} eq {literal}'{ref}' and {month} ge datetime'{start}T00:00:00' "
        f"and {month} lt datetime'{end}T00:00:00'"
    )


class Publication:
    def __init__(self):
        self.base = os.environ["ZUP_ODATA_URL"].rstrip("/") + "/"
        u = urlsplit(self.base)
        if (
            u.scheme not in {"http", "https"}
            or not u.hostname
            or u.username is not None
            or u.fragment
            or u.query
            or (
                u.scheme == "http"
                and u.hostname not in {"127.0.0.1", "::1", "localhost"}
            )
        ):
            raise ImportFault("unsafeURL")
        self.opener = build_opener(NoRedirect())
        self.headers = {}
        user = os.environ.get("ZUP_ODATA_USER")
        password = os.environ.get("ZUP_ODATA_PASSWORD")
        if user or password:
            if not user or not password or ":" in user or u.scheme != "https":
                raise ImportFault("invalidAuth")
            self.headers["Authorization"] = (
                "Basic " + b64encode(f"{user}:{password}".encode()).decode()
            )

    def get(self, url, mime):
        try:
            request = Request(
                url, headers={**self.headers, "Accept": mime}, method="GET"
            )
            with self.opener.open(request, timeout=30) as response:
                raw = response.read(32 * 1024 * 1024 + 1)
                if len(raw) > 32 * 1024 * 1024:
                    raise ImportFault("pageTooLarge")
                return raw
        except HTTPError as exc:
            raise ImportFault(f"http{exc.code}") from None
        except (OSError, HTTPException):
            raise ImportFault("transportFailure") from None

    def discover(self):
        raw = self.get(self.base + "$metadata", "application/xml")
        if b"<!DOCTYPE" in raw.upper():
            raise ImportFault("unsafeMetadata")
        try:
            root = ET.fromstring(raw)
        except ET.ParseError:
            raise ImportFault("invalidMetadata") from None
        types = {
            t.get("Name"): [p.get("Name") for p in t.findall("{*}Property")]
            for t in root.iterfind(".//{*}EntityType")
        }
        return {
            e.get("Name"): types.get(e.attrib["EntityType"].split(".")[-1], [])
            for e in root.iterfind(".//{*}EntitySet")
        }

    def fetch(self, spec, config):
        endpoint = self.base + quote(spec["entity"], safe="")
        params = {"$format": "json", "$orderby": ",".join(spec["order"]), "$top": 500}
        predicate = scope(spec, config)
        if predicate:
            params["$filter"] = predicate
        rows, seen, keys, counts = [], set(), set(), set()
        url = None
        cursor = False
        for _ in range(10000):
            if not url:
                url = (
                    endpoint
                    + "?"
                    + urlencode(
                        {**params, "$skip": len(rows)}, safe="$,", quote_via=quote
                    )
                )
            if url in seen:
                raise ImportFault("paginationLoop")
            seen.add(url)
            data = json.loads(
                self.get(url, "application/json").decode("utf-8-sig"),
                parse_float=str,
                object_pairs_hook=unique,
            )
            chunk, nxt, totals = envelope(data)
            counts.update(totals)
            for item in chunk:
                key = tuple(str(item[field]) for field in spec["order"])
                if key in keys:
                    raise ImportFault("duplicateSourceKey")
                keys.add(key)
            rows.extend(chunk)
            if nxt:
                url = urljoin(url, nxt)
                target, origin = urlsplit(url), urlsplit(endpoint)
                if (
                    target.scheme != origin.scheme
                    or target.netloc != origin.netloc
                    or unquote(target.path) != unquote(origin.path)
                    or target.fragment
                ):
                    raise ImportFault("unsafeCursor")
                url = endpoint + "?" + quote(target.query, safe="&=$,:%'()+-")
                cursor = True
            elif cursor or not chunk:
                if counts and counts != {len(rows)}:
                    raise ImportFault("sourceCountMismatch")
                return {"value": rows}
            else:
                url = None
        raise ImportFault("pageLimit")

    def snapshot(self, config):
        catalog = self.discover()
        if any(s["entity"] not in catalog for s in config["sources"]):
            raise ImportFault("missingEntity")
        return {s["entity"]: self.fetch(s, config) for s in config["sources"]}
