"""Shared presentation for one employee and the organization register."""

from html import escape


LABELS = {
    "piece": "Сдельно с премией",
    "kpi": "Премия по показателям",
    "bonus": "Премия",
    "combine": "Совмещение",
    "expand": "Расширение зоны обслуживания",
    "substitute": "Замещение",
    "class": "Классность",
    "seniority": "Стаж",
    "hazard": "Вредные условия",
    "region": "Региональная доплата",
    "worker": "Простой по вине работника",
    "employer": "Простой по вине работодателя",
    "neutral": "Простой по независимым причинам",
    "semey": "Семей",
    "aral": "Приаралье",
    "aid": "Матпомощь",
    "birthAid": "Рождение ребёнка",
    "medicalAid": "Лечение",
    "funeral": "Погребение",
    "inKind": "Натуральный доход",
    "employerPaid": "Оплачено за работника",
    "alimony": "Алименты",
    "injury": "Вред здоровью",
    "survivor": "Утрата кормильца",
    "labor": "Трудовые требования",
    "author": "Авторское вознаграждение",
    "property": "Имущественный ущерб",
    "assetRecovery": "Возврат активов государству",
    "secured": "Залог",
    "budget": "Бюджет",
    "entityDamage": "Ущерб организации",
    "other": "Прочие взыскания",
    "tripDebt": "Подотчёт",
    "training": "Обучение",
    "unearnedAdvance": "Неотработанный аванс",
    "recalledLeave": "Перенос отпуска",
    "loan": "Заём",
    "damage": "Ущерб",
    "union": "Профсоюзные взносы",
}

NOTES = {
    "basicShareReview": "Доля основной зарплаты ниже 75% без разовых стимулов.",
    "payMixRequired": "Сверить долю основной зарплаты по статье 107 ТК.",
    "alimonyTransfer3Days": "Сверить перевод алиментов в трёхдневный срок со дня выплаты.",
    "alimonyNotice3Days": "Проверить уведомление исполнителя и получателя в трёхдневный срок.",
    "dismissalReview": "Проверить защищённые суммы и извещение исполнителя в трёхдневный срок.",
    "aidAllocationReview": "Сверить сумму разовой помощи после налогов и исключение из взыскания.",
    "pendingTransfer": "Не все удержанные средства перечислены получателям.",
    "transferEvidenceReview": "Сверить платёжный документ и дату перечисления.",
    "collectionShortfall": "Остался долг по удержаниям. Сверить с документом взыскателя.",
    "internalOrderReview": "Проверить акты, согласия и порядок внутренних удержаний.",
    "funeralSocialTaxReview": "Погребение включено в базу СН. Проверить статьи 436 и 556 НК.",
    "zoneEvidenceReview": "Проверить зону, право на выплату, заявление и базу ОППВ.",
    "idleContractCheck": "Сверить простой с договором, табелем и расчётом среднего.",
    "idleActCheck": "Проверить основание простоя, акт, табель и расчёт среднего.",
    "noncashReview": "Проверить оценку неденежного дохода и наличие денежных средств.",
}


def breakdown(row, amount):
    def name(line):
        return (
            f"{escape(LABELS[line['kind']])} · {escape(line['id'])} · "
            f"{escape(line['document'])}"
        )

    out = []
    if earnings := row.get("earnings"):
        out.append("<h3>Дополнительные начисления</h3>")
        for line in earnings["lines"]:
            out.append(
                f"<p>{name(line)} · {amount(line['amount'])} ₸"
                f" · исключено из дохода для ИПН {amount(line['exempt'])} ₸</p>"
            )
        if earnings["noncash"]:
            out.append(
                f"<p>В том числе неденежный доход {amount(earnings['noncash'])} ₸</p>"
            )
    if "topUp" in row:
        out.append(f"<p>Доплата до заданной суммы на руки {amount(row['topUp'])} ₸</p>")
    if c := row.get("collection"):
        out.append(
            f"<h3>Удержания по документам · {amount(c['total'])} ₸</h3>"
            f"<p>База {amount(c['cash'])} ₸ · защищено {amount(c['excluded'])} ₸</p>"
        )
        for o in c["orders"]:
            out.append(
                f"<p>{name(o)} · долг на начало {amount(o['opening'])} ₸"
                f" · требование {amount(o['current'])} ₸ · удержано {amount(o['taken'])} ₸"
                f" · остаток {amount(o['remaining'])} ₸"
                f" · перечислено {amount(o['transferred'])} ₸"
                f" · к перечислению {amount(o['unremitted'])} ₸</p>"
            )
    return "".join(out)
