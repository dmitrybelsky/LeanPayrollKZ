"""Shape of the public KGD download (client file, not the API request)."""

from decimal import Decimal
from datetime import datetime
from cash import require


def fields(names, kind="text"):
    return dict.fromkeys(names.split(), kind)


def monthly(kind="amount", total=True):
    return fields("I II III total" if total else "I II III", kind)


def lines(n):
    return {f"_{i:03}": monthly() for i in range(1, n + 1)}


def counts(n=6):
    return {f"_{i}": "count" for i in range(1, n + 1)}


MAIN = lines(15)
MAIN["_015"] = monthly("money")
INCOME = lines(21)
INCOME["_001"].update(fields("A B C D E", "amount"))
INCOME.update(fields("_002 _004 _005 _006", "amount"))
INCOME["_013"] = monthly("count", False)
INCOME["_014"] = INCOME["_015"] = monthly("rate", False)

ROW = dict(A="text", B="text", C="text", D="text", index="index")
NONRES = dict(
    ROW,
    **fields("E F H I J K P T"),
    G=dict(G1="text", G2="text", G3="date"),
    L="bool",
    M="bool",
    N="rate",
    **fields("O Q R S U V W X Y Z AA AB AC AD AE AF AG AH AI", "amount"),
)
BRANCH = dict(
    lines(9),
    _009=monthly("money"),
    _5=["text"],
    _6=dict(A="text", B="date"),
    _10=counts(),
    isResponsible="bool",
    **fields("_3 _9 _7 _8 ogdCodeLocation ogdCodeResidence IIN_BIN"),
)
CONTRACT = dict(
    _3=counts(9),
    _4=dict(A="text", B="date"),
    _001=monthly(),
    _002=monthly("rate", False),
    _003=monthly(),
)
RESIDENT = dict(
    ROW,
    E="categories",
    F="bool",
    G="bool",
    I="text",
    M="text",
    AB="text",
    **fields("H J K L N O P Q R S T U V W X Y Z AA", "amount"),
)
for pair in ("IJ", "MN", "OP"):
    RESIDENT[pair] = [
        {pair[0]: "amount" if pair == "OP" else "text", pair[1]: "amount", "index": "index"}
    ]
SINGLE = dict(
    commonInfo=dict(_3="text"),
    table=[dict(ROW, E="amount", N="text", **fields("F G H I J K L M", "money"))],
)

RESPONSIBILITY = dict(
    isResponsible="bool",
    **fields(
        "fullNameOfHead fullNameOfAuthorizedPerson fullNameOfEmployeeWhoAcceptedDeclaration declarationIncomingNumber beneficiaryOfIPNAndSocialTaxCode beneficiaryOfSocialPaymentsCode"
    ),
    **fields("declarationDate declarationReceiptDate postmarkDate", "date"),
)
CONTENT = dict(
    type="text",
    commonInfo=dict(
        _7="bool",
        _9="text",
        _10=counts(),
        _11="bool",
        _13="count",
        _14="count",
        _15="count",
        selectedApplications=["text"],
    ),
    calculatedIndicators=MAIN,
    application_01=INCOME,
    application_02=[NONRES],
    application_03=[BRANCH],
    application_04=[CONTRACT],
    application_05=[RESIDENT],
    application_06=[SINGLE],
    taxpayerResponsibility=RESPONSIBILITY,
)
LAYOUT = dict(
    **fields(
        "taxpayerCode taxpayerNameRu taxpayerNameKk periodType ogdCodeByLocation ogdCodeByResidence taxpayerType revisionUid currencyCode creatorCode creatorType creatorNameRu creatorNameKk noticeNumber headTaxpayerCode taxpayerNameEn taxpayerNameQq creatorNameEn creatorNameQq"
    ),
    noticeDate="date",
    taxpayerRnn="rnn",
    taxpayerCategories=["text"],
    declarationTypes=["text"],
    periodValue="index",
    fnoYear="index",
    fnoContent=CONTENT,
)


def validate(x, spec=LAYOUT, path="root", *, complete=False, negative=False):
    def visit(v, kind, p):
        validate(v, kind, p, complete=complete, negative=negative)

    if isinstance(spec, dict):
        require(isinstance(x, dict), "object " + path)
        require(not x.keys() - spec.keys(), "unknownField " + path)
        for k, kind in spec.items():
            if k not in x and complete:
                if isinstance(kind, dict):
                    x[k] = {}
                elif isinstance(kind, list):
                    x[k] = []
                else:
                    x[k] = "" if kind in ("text", "categories") else None
            if k in x:
                visit(x[k], kind, path + "." + k)
    elif isinstance(spec, list):
        require(isinstance(x, list), "list " + path)
        for i, v in enumerate(x):
            visit(v, spec[0], f"{path}[{i}]")
    elif x is None:
        require(spec != "index", "missingIndex " + path)
    elif spec in ("text", "rnn"):
        require(
            isinstance(x, str) and len(x) <= 1000 and (not x or x.isprintable()), "text " + path
        )
    elif spec == "categories":
        require(
            x == ""
            or (
                isinstance(x, list)
                and all(type(v) is str and v for v in x)
                and len(set(x)) == len(x)
            ),
            "categories " + path,
        )
    elif spec == "date":
        require(
            type(x) is str and datetime.strptime(x, "%d.%m.%Y").strftime("%d.%m.%Y") == x,
            "date " + path,
        )
    elif spec == "bool":
        require(type(x) is bool, "boolean " + path)
    elif spec == "index":
        require(type(x) is int and 0 <= x <= 999999, "index " + path)
    else:
        scale = {"amount": 0, "count": 0, "rate": 1, "money": 2}[spec]
        limit = {"count": 999999, "rate": 100}.get(
            spec, 999999999999 if not scale else Decimal("999999999999.99")
        )
        require(
            type(x) in (int, Decimal)
            and (negative or x >= 0)
            and abs(x) <= limit
            and (type(x) is int or -scale <= x.as_tuple().exponent <= 12),
            "number " + path,
        )
