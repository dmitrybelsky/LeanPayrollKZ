"""Strict JSON input on stdin, a standalone demonstration slip on stdout."""
import html
import json
import subprocess
import sys
from pathlib import Path

BINARY = Path(__file__).resolve().parents[1] / ".lake/build/bin/payroll"


def unique(pairs):
    obj = dict(pairs)
    if len(obj) != len(pairs):
        raise ValueError("duplicate key")
    return obj


def amount(tiyn):
    sign = "−" if tiyn < 0 else ""
    tenge, cents = divmod(abs(tiyn), 100)
    whole = f"{tenge:,}".replace(",", " ")
    return sign + whole + (f",{cents:02d}" if cents else "")


def render(slip, request):
    rows = [
        ("Начислено", "gross", "Оклад пропорционально явке"),
        ("ОПВ", "opv", "СК ст. 249"),
        ("ВОСМС", "vosms", "ОСМС ст. 28–29"),
        ("Базовый вычет", "basic_deduction", "НК ст. 403, 437"),
        ("Облагаемый доход", "taxable", "НК ст. 439"),
        ("ИПН", "ipn", "НК ст. 363, ст. 441"),
        ("К выплате", "net", "Начислено за вычетом ОПВ, ВОСМС и ИПН"),
        ("ОПВР", "opvr", "СК ст. 248, 251"),
        ("ООСМС", "oosms", "ОСМС ст. 27, 29"),
        ("СО", "so", "СК ст. 243–246"),
        ("СН", "sn", "НК ст. 555–558"),
        ("Затраты", "gross_plus_employer", "Начислено и четыре платежа работодателя"),
    ]
    body = "".join(
        f"<tr><th>{label}</th><td>{amount(slip[key])}</td><td>{basis}</td></tr>"
        for label, key, basis in rows
    )
    prior, end = request["opening"], slip["closing"]
    return f"""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Расчёт за {html.escape(slip['period'])}</title>
<style>body{{font:16px system-ui;color:#18334b;margin:3em auto;max-width:52em}}
table{{border-collapse:collapse;width:100%}}th,td{{text-align:left;padding:.6em;border-bottom:1px solid #ccd}}
td:nth-child(2){{text-align:right;white-space:nowrap;font-variant-numeric:tabular-nums}}
tr:nth-child(7),tr:last-child{{background:#dbf6ed;font-weight:bold}}</style>
<h1>Расчёт за {html.escape(slip['period'])}</h1>
<p>Демонстрационный листок · {html.escape(slip['version'])} · суммы в тенге</p>
<p>Оклад {amount(request['salary'])} ₸. Отработано {slip['worked_minutes']} мин
из {slip['scheduled_minutes']} мин ({slip['scheduled_minutes'] // 60} ч по графику).</p>
<table><thead><tr><th>Статья</th><th>Сумма, ₸</th><th>Основание</th></tr></thead>
<tbody>{body}</tbody></table>
<p>Облагаемый доход с начала года вырос с {amount(prior['taxable'])} до {amount(end['taxable'])} ₸.
ИПН за месяц равен {amount(end['tax'])} − {amount(prior['tax'])} = {amount(slip['ipn'])} ₸.</p>
<p>Выплата и перечисление налогов этим расчётом не подтверждены.</p></html>"""


def main():
    try:
        data = json.load(sys.stdin, object_pairs_hook=unique)
        encoded = json.dumps(data, allow_nan=False)
    except (ValueError, RecursionError):
        sys.exit("invalidInput")
    if not BINARY.is_file():
        sys.exit("Сначала выполните lake build")
    result = subprocess.run([BINARY], input=encoded, text=True, capture_output=True,
                            check=True, timeout=10)
    slip = json.loads(result.stdout)
    if "error" in slip:
        sys.exit(json.dumps(slip, ensure_ascii=False))
    print(render(slip, data))


if __name__ == "__main__":
    main()
