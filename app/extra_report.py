"""Shared presentation for one employee and the organization register."""

from html import escape


LABELS = {
    "domestic": "Суточные в РК",
    "abroad": "Суточные за рубежом",
    "field": "Полевое довольствие",
    "itinerant": "Разъездная работа",
    "fare": "Проезд",
    "lodging": "Проживание",
    "visa": "Виза",
    "rotationMeal": "Питание на вахте",
    "rotationHousing": "Жильё на вахте",
    "trainingFare": "Проезд к месту обучения",
    "trainingDomestic": "Обучение в РК",
    "trainingAbroad": "Обучение за рубежом",
    "tuition": "Стоимость обучения",
    "relocationRent": "Жильё при переезде",
    "relocationFare": "Проезд при переезде",
    "relocationFreight": "Провоз имущества",
    "commute": "Доставка на работу",
    "ppe": "Средства защиты",
    "uniform": "Форменная одежда",
    "occupationalBenefit": "Профессиональная выплата",
    "salary": "Заработная плата",
    "night": "Ночные",
    "holiday": "Праздничные",
    "overtime": "Сверхурочные",
    "vacation": "Отпускные",
    "unusedLeave": "Компенсация отпуска",
    "sick": "Больничный",
    "average": "Средний заработок",
    "rotationTravel": "Путь на вахту",
    "severance": "Выплата при потере работы",
    "hubCitizen": "Астана Хаб, гражданин РК",
    "services": "ГПХ",
    "employment": "Трудовой доход",
    "topUp": "До суммы на руки",
    "maternity": "Доплата работодателя",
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
    "recalledLeave": "Перенос отпуска или отзыв",
    "loan": "Заём",
    "damage": "Ущерб",
    "union": "Профсоюзные взносы",
}

NOTES = {
    "duplicateSettlementReview": "Проверьте повтор зачёта по договорам. Укажите отдельные строки документа.",
    "alignmentReview": "Сверьте изменённые даты по договорам и подтверждение основного работодателя.",
    "compensationReview": "Подтвердите компенсацию и зачёт ранее выплаченных отпускных.",
    "leaveLoadReview": "Предварительный расчёт. Подтвердите изменение доли и способ расчёта часов.",
    "leaveSalaryReview": "Предварительный расчёт. Проверьте сопоставимость окладов перед повышением.",
    "accidentCoverReview": "Уточните страхование от несчастных случаев и статус работодателя. Одна выплата может не покрывать все обязательства.",
    "professionalPaymentReview": "Проверьте возраст, 84 месяца ОППВ, прекращение вредной работы и назначение через Госкорпорацию.",
    "hubReview": "Проверьте период участия в Астана Хаб и гражданство работника.",
    "severanceBasisReview": "Подтвердите общую облагаемость выходного пособия и основание выплаты.",
    "agentCertificateReview": "Сверить справки работодателей и использование предела ВОСМС.",
    "familyAwardReview": "Сверить доплату с решением ГФСС и условиями договора.",
    "careBirthReview": "Для контроля срока ухода нужна дата рождения ребёнка.",
    "twoYearReview": "Проверьте остаток за два года и график отпусков.",
    "splitLeaveReview": "Проверьте наличие непрерывной части не менее 14 дней.",
    "leaveInAdvance": "Есть отпуск авансом. Автоматическое удержание не выполняется.",
    "awardDifference": "Сумма по решению ГФСС отличается от расчёта.",
    "lateContributionReview": "Сверить даты поступления отчислений в фонд.",
    "afterApplication": "СО поступили после обращения. Эти поступления исключены из базы.",
    "careTransitionReview": "Рождение до 2027 года. Проверьте дату обращения и наличие назначения на 31 декабря 2026 года.",
    "representativeReview": "Проверить право законного представителя.",
    "minimumReview": "Сверить минимальный размер и округление ОПВ.",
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
    if matrix := row.get("matrix"):
        keys = ("ipn", "opv", "opvr", "oppv", "vosms", "oosms", "so", "sn")
        out.append(
            "<h3>Матрица облагаемости · " + escape(matrix["edition"]) + "</h3>"
            "<p>Суммы включения до вычетов, минимальных баз и пределов, ₸</p>"
            "<div style='overflow:auto'><table><tr><th>Выплата</th><th>ИПН</th><th>ОПВ</th>"
            "<th>ОПВР</th><th>ОППВ</th><th>ВОСМС</th><th>ООСМС</th><th>СО</th><th>СН</th></tr>"
        )
        for x in matrix["lines"] + [dict(kind="Итого", id="", bases=matrix["totals"])]:
            name_text = LABELS.get(x["kind"], x["kind"]) + " " + x["id"]
            out.append(
                "<tr><td>"
                + escape(name_text)
                + "</td>"
                + "".join(f"<td>{amount(x['bases'][k])}</td>" for k in keys)
                + "</tr>"
            )
        out.append("</table></div>")
    if book := row.get("leaveBook"):
        out.append(leave_section(book, amount))
    if claim := row.get("familyClaim"):
        out.append(family_section(claim, amount))
        for flag in claim["warnings"]:
            out.append(f"<p>{NOTES.get(flag, escape(flag))}</p>")
    for part in row.get("allocations", []):
        out.append(
            f"<p>Договор {escape(part['contract'])} · {escape(part['department'])} · "
            f"{part['start']} – {part['stop']} · ИПН {amount(part['ipn'])} ₸ · "
            f"на руки {amount(part['net'])} ₸</p>"
        )
        for reference, value in part["orders"].items():
            out.append(f"<p>Удержано по {escape(reference)} · {amount(value)} ₸</p>")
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


def leave_section(result, amount):
    text = [
        "<h2>Отпускной стаж</h2><table><tr><th>Рабочий год по дату среза</th>"
        "<th>Стаж</th><th>За год</th><th>Списано</th><th>Остаток</th></tr>"
    ]
    for y in result["years"]:
        text.append(
            f"<tr><td>{y['start']} – {y['through']}</td><td>{y['credited']}/{y['norm']}</td>"
            f"<td>{y['entitlement']}</td><td>{y['used']}</td><td>{y['remaining']}</td></tr>"
        )
    text.append(
        f"</table><p>Начислено с входящим остатком {result['earned']} дн. · "
        f"использовано {result['used']} · компенсировано {result['compensated']} · "
        f"перенесено {result['deferred']} · авансом {result['advanced']}</p>"
        f"<p><b>Доступно {result['available']} дн.</b> · из них прошлых лет {result['carry']}</p>"
    )
    if r := result.get("reserve"):
        text.append(
            f"<p>Резерв {amount(r['total'])} ₸, в том числе нагрузка {amount(r['burden'])} ₸. "
            f"Изменение {amount(r['change'])} ₸.</p>"
        )
    return "".join(text)


def family_section(result, amount):
    title = "Пособие из бюджета" if result["source"] == "budget" else "Выплата ГФСС"
    term = "Ежемесячно" if result["months"] == 24 else f"{result['days']} дней"
    if result.get("continued"):
        basis = "Назначение на 31.12.2026 действует. Субсидия на ОПВ прекращена с 01.01.2027."
    else:
        basis = (f"История {result['months']} мес. · "
                 f"среднемесячный доход {amount(result['average'])} ₸")
    if "eligibleFrom" in result:
        d = str(result["eligibleFrom"])
        basis += f" · Право с {d[6:]}.{d[4:6]}.{d[:4]}"
    return (
        f"<h2>{title} · {term}</h2><p>{basis}</p>"
        f"<p>Начислено {amount(result['gross'])} ₸ · ОПВ {amount(result['opv'])} ₸ · "
        f"<b>к выплате {amount(result['net'])} ₸</b></p>"
        f"<p>Отдельно за счёт работодателя {amount(result['supplement'])} ₸.</p>"
    )
