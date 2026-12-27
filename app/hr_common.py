from calendar import monthrange
from datetime import date, timedelta
from string import Template

from zup import identifier

DAY = timedelta(days=1)


def require(x):
    if not x:
        raise ValueError("invalidPersonnel")


def num(x):
    require(type(x) is int and x >= 0)
    return x


def day(n):
    return date(num(n) // 10000, n // 100 % 100, n % 100)


def key(d):
    return d.year * 10000 + d.month * 100 + d.day


def shift(d, years):
    y = d.year + years
    return date(y, d.month, min(d.day, monthrange(y, d.month)[1]))


def index(rows):
    people = {identifier(row["id"]): row for row in rows}
    require(len(people) == len(rows))
    return people


def at(rows, code, d):
    matches = [
        r
        for r in rows
        if r["id"] == code and day(r["start"]) <= d <= day(r.get("end", 20271231))
    ]
    require(len(matches) == 1)
    return matches[0]


def merge(ranges):
    merged = []
    for a, b in sorted(ranges):
        require(a <= b)
        if merged and a <= merged[-1][1] + DAY:
            merged[-1] = (merged[-1][0], max(merged[-1][1], b))
        else:
            merged.append((a, b))
    return merged


def duration(ranges):
    return sum((b - a).days + 1 for a, b in merge(ranges))


def render(data, kind, order):
    default = {
        "hire": "Приём",
        "transfer": "Перевод",
        "exit": "Увольнение",
        "agreement": "Трудовой договор",
        "amendment": "Дополнительное соглашение",
        "certificate": "Справка с места работы",
        "request": "Заявление",
        "absence": "Приказ об отсутствии",
        "recall": "Отзыв",
    }
    form = data.get("templates", {}).get(
        kind, default[kind] + " · $organization · $person · $contract · $date · $id"
    )
    fields = dict(order, organization=data["organization"])
    return dict(
        kind=kind,
        person=order["person"],
        contract=order["contract"],
        document=order["id"],
        text=Template(form).substitute(fields),
        draft=True,
    )
