"""Retrieve only public, byte-pinned reference files. Never use payroll imports."""
import hashlib
import json
import os
import time
from pathlib import Path
from urllib.error import HTTPError
from urllib.parse import quote, urlsplit
from urllib.request import HTTPRedirectHandler, build_opener

DIRECTORY = Path("imports/ci-samples")
SONO = "https://disk.yandex.com/d/ZQz58yZZZq0BaA"
KGD = "https://drive.usercontent.google.com/download?id=14kQ8CT3Aoo6Zzi67sBzze1L37AFMAmIR&export=download&confirm=t"
ZUP = ("https://technobiz.kz/images/news/vypushchen-reliz-3-1-2-21-dlya-konfiguratsii-"
       "zarplata-i-upravlenie-personalom-dlya-kazakhstana-redak/"
       + quote("Изменения и дополнения к документации.pdf"))
SAMPLES = {
    "SONO_200_PACKAGE": ("form_200_00_v33_r142.tar.bz2", SONO, "41bec613764e2c72d0882f4d8a0500f7e6692f3bac6642d1cdca884ea54362ea"),
    "KGD_200_JSON": ("kgd-200-2026.json", KGD, "ce41838fe323496cf1f5282a75706c2f0198a0da77f80823bc13622ee38cb336"),
    "ZUP_KZ_31221_PDF": ("zup-3.1.2.21.pdf", ZUP, "02a9ccb27b1341b7dc9957fe18f2757e15760ba38671797c84caee7c6c0a8006"),
}


class HTTPSOnly(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        if urlsplit(newurl).scheme != "https":
            raise ValueError("insecure redirect")
        return super().redirect_request(req, fp, code, msg, headers, newurl)


def download(url):
    client = build_opener(HTTPSOnly)
    if url == SONO:
        api = "https://cloud-api.yandex.net/v1/disk/public/resources/download?public_key="
        with client.open(api + quote(SONO, safe=""), timeout=30) as response:
            url = json.loads(response.read(32768))["href"]
        target = urlsplit(url)
        if target.scheme != "https" or target.hostname != "downloader.disk.yandex.ru":
            raise ValueError("unexpected download origin")
    with client.open(url, timeout=60) as response:
        return response.read(2 * 1024 * 1024)


def prepare():
    DIRECTORY.mkdir(parents=True, exist_ok=True)
    for key, (filename, url, digest) in SAMPLES.items():
        path = DIRECTORY / filename
        if path.is_file():
            data = path.read_bytes()
        else:
            for attempt in range(3):
                try:
                    data = download(url)
                    break
                except (OSError, KeyError, ValueError) as exc:
                    reason = f"HTTP {exc.code}" if isinstance(exc, HTTPError) else type(exc).__name__
                    print(f"{filename}: attempt {attempt + 1}: {reason}", flush=True)
                    if attempt == 2:
                        raise SystemExit(f"{filename}: download failed") from None
                    time.sleep(2 ** attempt)
        if hashlib.sha256(data).hexdigest() != digest:
            raise SystemExit(f"{filename}: unexpected SHA-256")
        if not path.exists():
            path.write_bytes(data)
        os.environ[key] = str(path.resolve())
        print(f"{filename}: SHA-256 verified", flush=True)


if __name__ == "__main__":
    prepare()
