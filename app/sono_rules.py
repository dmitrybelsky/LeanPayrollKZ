"""Interpreter for the small expression language in the pinned SONO packages.

No Python evaluation or dynamic function lookup. A diagnostic keeps the target
and message ID so that it can be looked up in the corresponding localisation.
"""

import operator
import re
from collections import Counter
from datetime import date, datetime
from decimal import ROUND_HALF_UP
from decimal import Decimal as D
from functools import lru_cache

from cash import require
from sono_checks import valid_id
from sono_schema import package, schema
from sono_wire import SCHEMA

TOKEN = re.compile(
    r"\s*(@?[a-zA-Z_]\w*(?:\.\w+)*\.?|'[^']*'|[0-9]+(?:\.[0-9]+)?|<=|>=|<>|[-+*/=(),<>;])"
)
OPS = {
    "=": operator.eq,
    "<>": operator.ne,
    ">": operator.gt,
    "<": operator.lt,
    ">=": operator.ge,
    "<=": operator.le,
    "+": operator.add,
    "-": operator.sub,
    "*": operator.mul,
    "/": operator.truediv,
}
PREC = {k: 3 if k in "*/" else 2 if k in "+-" else 1 for k in OPS}


class Parser:
    def __init__(self, text):
        self.tokens = []
        at = 0
        while at < len(text):
            token = TOKEN.match(text, at)
            require(token, "invalidRuleToken")
            self.tokens.append(token.group(1))
            at = token.end()
        self.tokens.append("")
        self.i = 0

    def take(self, expected=None):
        token = self.tokens[self.i]
        require(
            expected is None or expected == token, "invalidRule " + str(expected) + " got " + token
        )
        self.i += 1
        return token

    def peek(self):
        return self.tokens[self.i]

    def statement(self):
        condition = None
        if self.peek() == "if":
            self.take()
            condition = self.expr()
            self.take("then")
        self.take("res")
        self.take("=")
        yes = self.expr()
        no = None
        if self.peek() == "else":
            self.take()
            self.take("res")
            self.take("=")
            no = self.expr()
        if self.peek() == ";":
            self.take()
        self.take("")
        return condition, yes, no

    def expr(self, minimum=1):
        t = self.take()
        if t == "(":
            x = self.expr()
            self.take(")")
        elif t == "-":
            x = ("-", ("literal", D(0)), self.expr(4))
        elif t.startswith("'"):
            x = ("literal", t[1:-1])
        elif t.startswith("@"):
            if self.peek() == "(":
                self.take()
                args = [self.expr()]
                while self.peek() == ",":
                    self.take()
                    args.append(self.expr())
                self.take(")")
                x = ("call", t.rstrip("."), args)
            else:
                x = ("ref", t[1:])
        else:
            x = ("literal", D(t))
        while PREC.get(self.peek(), 0) >= minimum:
            op = self.take()
            x = (op, x, self.expr(PREC[op] + 1))
        return x


def numeric(x):
    if isinstance(x, str) and re.fullmatch(r"\d{2}\.\d{2}\.\d{4}", x):
        return D(datetime.strptime(x, "%d.%m.%Y").toordinal())
    return D(x or 0)


class Scope:
    def __init__(self, doc, typenp_u):
        self.typenp_u = typenp_u
        self.forms = doc["forms"]
        self.block = self.row = None

    def linked(self, code):
        return [self.block] if code == self.code else self.forms.get(code, [])

    @lru_cache(maxsize=1024)
    def aggregate(self, code, index, field, flag=None):
        blocks = self.forms.get(code, [])
        if index is not None:
            blocks = blocks[index : index + 1]
        return sum(
            (numeric(row.get(field)) if field else D(1))
            for b in blocks
            for row in b["rows"]
            if not flag or row.get(flag) in ("1", "true")
        )

    def ref(self, path):
        if path == "formula.get_cur_date":
            return D(date.today().toordinal())
        if path.startswith("formula.csum."):
            return self.aggregate(self.code, self.index, path.split(".")[-1][13:])
        page, key = path.split(".")
        if page == "row":
            return self.row.get(key[13:], "")
        code = self.code if page == "page" else page[9:11]
        blocks = self.linked(code)
        if not blocks:
            return ""
        if len(blocks) > 1:
            raise LookupError("ambiguousClone")
        b = blocks[0]
        if key in b["fields"]:
            return b["fields"][key]
        if key.startswith("field_") and b["rows"]:
            row = self.row if self.row and self.code == code else b["rows"][0]
            return row.get(key[13:], "")
        return ""

    def call(self, name, args):
        if name == "@formula.checkIin":
            return int(valid_id(str(self.value(args[0]))))
        if name == "@formula.typenp":
            if self.typenp_u:
                return "U"
            raise LookupError("taxpayerDirectory")
        require(name in ("@formula.pagesum", "@formula.pagecount"), "unknownFunction")
        path = args[0][1]
        code = path[9:11]
        flag = path.split(".")[1][13:]
        field = args[1][1].split(".")[1][13:] if name.endswith("pagesum") else None
        return self.aggregate(code, self.index if code == self.code else None, field, flag)

    def value(self, node):
        if node is None:
            return None
        op = node[0]
        if op == "literal":
            return node[1]
        if op == "ref":
            return self.ref(node[1])
        if op == "call":
            return self.call(node[1], node[2])
        a = self.value(node[1])
        if op == "*" and a in (False, 0, "0", ""):
            return D(0)
        b = self.value(node[2])
        if PREC[op] == 1 and (
            ("literal", "") in node[1:]
            or any(x[0] == "literal" and isinstance(x[1], str) for x in node[1:])
        ):
            return int(OPS[op](str(a), str(b)))
        value = OPS[op](numeric(a), numeric(b))
        return int(value) if isinstance(value, bool) else value

    def run(self, ast):
        condition, yes, no = ast
        return self.value(yes if condition is None or numeric(self.value(condition)) else no)


def execute(doc, path, errors, typenp_u):
    root = package(path, doc["revision"])
    require(schema(root) == SCHEMA, "catalogueMismatch")
    rules = root.findall("scriptList/script")
    counts = Counter(x.get("type") for x in rules)
    inventory = dict(
        pages=len(SCHEMA),
        checks=counts["CHECK"],
        calculations=counts["CALC"],
        compiled=0,
        evaluations=0,
        inactive=0,
        radioConflicts=[],
        unbound=[],
        unresolved=[],
    )
    scope = Scope(doc, typenp_u)
    inventory["typeNpUConfirmed"] = typenp_u
    for i, rule in enumerate(rules, 1):
        target = rule.get("field")
        typ = rule.get("type")
        ast = Parser(rule.findtext("script").strip()).statement()
        inventory["compiled"] += 1
        page, key = target.split(".")
        code = page[9:11]
        if page not in SCHEMA or key not in SCHEMA[page]["fields"] | SCHEMA[page]["row"]:
            inventory["unbound"].append(dict(id=i, target=target))
            continue
        # Both legacy expressions independently set mutually exclusive radio
        # buttons to one for ordinary payers. Validate the explicit choice.
        if typ == "CALC" and key in ("Struct1", "Struct2"):
            inventory["radioConflicts"].append(dict(id=i, target=target))
            continue
        if code not in scope.forms:
            inventory["inactive"] += 1
            continue
        scope.code = code
        for index, b in enumerate(scope.forms[code]):
            scope.index, scope.block = index, b
            for row in b["rows"] if key in SCHEMA[page]["row"] else [{}]:
                scope.row = row
                location = dict(id=i, target=target, block=index + 1, row=row.get("A"))
                try:
                    result = scope.run(ast)
                    inventory["evaluations"] += 1
                    if typ == "CHECK" and result:
                        errors.append(dict(rule="SONO", message=str(result), **location))
                    elif typ == "CALC" and key in b["fields"] and result not in ("", None):
                        got = b["fields"][key]
                        if isinstance(result, D):
                            scale = SCHEMA[page]["fields"][key][2]
                            equal = numeric(got) == result.quantize(
                                D(1).scaleb(-scale), rounding=ROUND_HALF_UP
                            )
                        else:
                            equal = got == str(result)
                        if not equal:
                            errors.append(dict(rule="SONO_CALC", **location))
                except (LookupError, ArithmeticError) as exc:
                    inventory["unresolved"].append(
                        dict(
                            reason=str(exc) if isinstance(exc, LookupError) else "numericType",
                            **location,
                        )
                    )
    scope.aggregate.cache_clear()
    return inventory
