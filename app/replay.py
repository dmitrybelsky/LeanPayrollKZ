import html
import json
import subprocess
import sys

from report import BINARY, unique, amount, transition_section


def reject_constant(value):
    raise ValueError(value)


def decode(text):
    return json.loads(text, object_pairs_hook=unique, parse_constant=reject_constant)


def invoke(period):
    completed = subprocess.run(
        [BINARY], input=json.dumps(period), text=True, capture_output=True,
        timeout=20, check=True,
    )
    return decode(completed.stdout)


def replay(data):
    if not isinstance(data, dict) or set(data) != {"original", "corrections"}:
        raise ValueError("input")
    return invoke(dict(mode="replay", **data))


def slip_fields(row):
    if "oppv" not in row:
        return row["slip"]
    return dict(row["slip"], oppv=row["oppv"], additional=row["additional"],
                service_so=row.get("services", {}).get("so", 0),
                single_due=row.get("single", {}).get("due", 0))


def difference_page(result):
    fields = {"gross": "Начислено", "opv": "ОПВ", "vosms": "ВОСМС", "ipn": "ИПН",
              "net": "К выплате", "opvr": "ОПВР", "oosms": "ООСМС", "so": "СО",
              "sn": "СН", "gross_plus_employer": "Затраты"}
    if result["versions"][0]["input"]["mode"] == "taxes":
        fields.update(oppv="ОППВ", additional="Доп. вычеты", single_due="ЕП", service_so="СО исполнителя")
    out = ["""<!doctype html><html lang="ru"><meta charset="utf-8">
<title>Перерасчёт · LeanPayrollKZ</title><style>
body{max-width:65em;margin:4em auto;font:15px system-ui;color:#18334b}
td,th{padding:.7em;text-align:right;border-bottom:1px solid #c8d6db;white-space:nowrap}
table{width:100%;border-collapse:collapse}td:first-child,th:first-child{text-align:left}
td:nth-child(5),td:nth-child(6){background:#d7f4eb}h2{margin-top:2em}
</style><h1>Журнал перерасчёта</h1><p>Суммы в тенге. Для каждой поправки показано
изменение относительно предыдущей версии. Журнал не подтверждает выплату.</p>"""]
    for i, version in enumerate(result["versions"]):
        if i:
            title = html.escape(version["id"] + " · " + version["reason"])
            rows = version["changes"]
            out.append(f"<h2>Изменение {i} · {title}</h2><p>Проверить кварталы · "
                       + (", ".join(version["quarters"]) or "денежных изменений нет") + "</p>")
        else:
            out.append("<h2>Исходные суммы</h2>")
            rows = [slip_fields(m) for m in version["result"]["months"]]
        out.append(transition_section(version["result"]))
        if (version["result"].get("warnings") or not version["result"].get("closed", True)
                or any(m.get("warnings") for m in version["result"]["months"])):
            out.append("<p>Предварительный расчёт. Требуется проверка.</p>")
        out.append("<table><tr><th>Месяц</th>" +
                   "".join(f"<th>{h}</th>" for h in fields.values()) + "</tr>")
        for row in rows:
            out.append(f'<tr><td>{row["period"]}</td>' +
                       "".join(f"<td>{amount(row[k])}</td>" for k in fields) + "</tr>")
        out.append("</table>")
    if result["duplicates"]:
        out.append("<p>Не применены повторно · " +
                   html.escape(", ".join(result["duplicates"])) + "</p>")
    return "".join(out) + "</html>"


def main():
    if sys.argv[1:] not in ([], ["--html"]):
        sys.exit("Usage: replay.py [--html]")
    try:
        output = replay(decode(sys.stdin.read()))
    except (OSError, subprocess.SubprocessError):
        output = {"error": "engineUnavailable"}
    except (ValueError, TypeError, KeyError, RecursionError):
        output = {"error": "invalidInput"}
    if sys.argv[1:]:
        if "error" in output:
            sys.exit(output["error"])
        print(difference_page(output))
    else:
        print(json.dumps(output, ensure_ascii=False))
    return 0


if __name__ == "__main__":
    sys.exit(main())
