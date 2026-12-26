"""Reproduce the five visible numeric rows, only for the documented public PDF."""

from datetime import datetime
from hashlib import sha256
from io import BytesIO
import json
from pathlib import Path
import subprocess
import sys

import fitz
from PIL import Image, ImageOps

PDF_SHA256 = "02a9ccb27b1341b7dc9957fe18f2757e15760ba38671797c84caee7c6c0a8006"


def read_cell(image, box):
    crop = image.crop(box)
    crop = ImageOps.expand(crop.resize((crop.width * 3, crop.height * 3)), border=18, fill=255)
    buffer = BytesIO()
    crop.save(buffer, format="PNG")
    return (
        subprocess.run(
            [
                "tesseract",
                "stdin",
                "stdout",
                "--psm",
                "7",
                "-l",
                "eng",
                "-c",
                "tessedit_char_whitelist=0123456789.",
            ],
            input=buffer.getvalue(),
            capture_output=True,
            timeout=5,
            check=True,
        )
        .stdout.decode()
        .strip()
    )


def extract(raw):
    if sha256(raw).hexdigest() != PDF_SHA256:
        raise ValueError("unexpected edition of public document")
    with fitz.open(stream=raw, filetype="pdf") as pdf:
        (ref,) = [x[0] for x in pdf[15].get_images() if x[2:4] == (892, 873)]
        image = Image.open(BytesIO(pdf.extract_image(ref)["image"])).convert("L")
    # Page 16, embedded screenshot at native resolution. Only the four
    # numeric columns below the header, excluding names and receipt number.
    rows = []
    for y in range(734, 869, 27):
        kbc, due, amount, ogd = [
            read_cell(image, (a, y + 2, b, y + 26))
            for a, b in [(14, 170), (174, 320), (325, 584), (587, 709)]
        ]
        rows.append(
            dict(
                kbc=kbc,
                due=datetime.strptime(due, "%d.%m.%Y").date().isoformat(),
                amount=int(amount),
                ogd=ogd,
            )
        )
    return rows


if __name__ == "__main__":
    print(json.dumps(extract(Path(sys.argv[1]).read_bytes())))
