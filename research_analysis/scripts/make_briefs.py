import csv, os, sys, collections
root, key, outdir = sys.argv[1:4]
R = lambda p: list(csv.DictReader(open(os.path.join(root, p), encoding='utf-8')))
OBJ = {
 'TI01': 'Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки',
 'TI02': 'F6 Threat Intelligence — линейка продукта (фиды и платформа) по открытым материалам поставщика',
 'TI03': 'PT Threat Intelligence Feeds — фиды Positive Technologies и их выгрузки (включая выгрузки PT Fusion)',
 'TI04': 'BI.ZONE Threat Intelligence — портал киберразведки, карточки объектов и выгрузки',
 'TI05': 'Recorded Future — сервис STIX/TAXII 2.1 и списки риска (Risk Lists)',
 'TI06': 'VirusTotal — коллекции IoC (Collections) и объекты API, входящие в коллекцию',
 'TI07': 'AlienVault OTX — публикации Pulse и собственный STIX/TAXII-сервер OTX',
 'TI08': 'ThreatFox — Community API',
 'TI09': 'URLhaus Plain-Text URL List — только эта выгрузка (не весь проект URLhaus и не другие его API)',
 'TI10': 'MalwareBazaar — Community API (ответ на запрос об образце)',
 'PUB01': 'Elicit — документированные режимы сервиса (Research Agent, Systematic Review и др.)',
 'PUB02': 'SciSpace — документированные режимы сервиса',
 'PUB03': 'Scite — документированные режимы сервиса (поиск, Smart Citations, Assistant, визуализации)',
 'PUB04': 'Consensus — документированные режимы сервиса',
 'PUB05': 'Semantic Scholar — документированные режимы сервиса',
 'PUB06': 'ResearchRabbit — документированные режимы сервиса',
 'PUB07': 'Litmaps — документированные режимы сервиса',
 'PUB08': 'Iris.ai RSpace — документированные инструменты (Explore, Extract, Chat и др.)',
 'PUB09': 'ORKG ASK — версия системы, описанная в статье 2024 года (arXiv:2412.04977v1)',
 'PUB10': 'Киберграф на HSNMFk-SPLIT — реализация, описанная авторами в статье (arXiv:2403.16222v2)',
 'PUB11': 'AI-security Knowledge Graph — исследовательский граф знаний в описании авторов',
}
crit = {('ti', r['criterion_id']): (r['criterion'], r['definition']) for r in R('data/ti_criteria.csv')}
crit.update({('publications', r['criterion_id']): (r['criterion'], r['definition']) for r in R('data/publications_criteria.csv')})
src = {('ti', r['source_id']): r for r in R('data/ti_sources.csv')}
src.update({('publications', r['source_id']): r for r in R('data/publications_sources.csv')})
docs = collections.defaultdict(list)
for topic, files in [('ti', ['data/ti_assessments.csv']), ('publications', ['data/publications_assessments.csv', 'data/publications_detailed_assessments.csv'])]:
    for f in files:
        for r in R(f):
            for s in r['source_ids'].split(';'):
                s = s.strip(); k = (topic, r['solution_id'])
                if s and s not in docs[k]: docs[k].append(s)
RULES = """Правила оценки (применять строго):
- «Да» — документ из списка прямо описывает возможность для указанного объекта оценки (или в его рамках).
- «Нет» — документ явно устанавливает отсутствие возможности или ограничение, исключающее её для этого объекта (например, полностью описанный состав выгрузки, в котором признака нет; прямое указание, что функция отнесена к планам или не поддерживается).
- «Не установлено» — сведений в документах недостаточно для решения. Отсутствие упоминания само по себе НЕ означает «Нет».
- Не переносите возможности всей платформы на отдельную выгрузку, если объект оценки — выгрузка. Описание импорта чужих данных не считается выдачей собственных.
- Используйте только перечисленные документы (можно открывать их через WebFetch). Не ищите другие источники. Если документ недоступен, отметьте это.
- Для каждой оценки приведите короткую цитату или точный пересказ места документа (до 30 слов), URL и раздел."""
items = collections.defaultdict(list)
for r in R(key) if False else list(csv.DictReader(open(key, encoding='utf-8'))):
    items[r['topic']].append(r)
for topic, rows in items.items():
    lines = [f'# Независимая оценка: {"источники киберразведки" if topic=="ti" else "инструменты работы с научными публикациями"}', '', RULES, '', '## Оцениваемые пары', '']
    sols = []
    for r in rows:
        name, d = crit[(topic, r['criterion_id'])]
        lines += [f"### {r['item_id']}. {r['solution']} — «{name}»", f"Объект оценки: {OBJ[r['solution_id']]}.", f"Определение признака: {d}", '']
        if r['solution_id'] not in sols: sols.append(r['solution_id'])
    lines += ['## Документы по решениям', '']
    for sid in sols:
        lines.append(f"### {OBJ[sid].split(' — ')[0]}")
        for s in docs[(topic, sid)]:
            d = src[(topic, s)]
            lines.append(f"- {d['title']}. URL: {d['url']}. Раздел: {d['locator']}")
        lines.append('')
    open(os.path.join(outdir, f'brief_{topic}.md'), 'w', encoding='utf-8').write('\n'.join(lines))
    print(topic, len(rows), 'items;', sum(len(docs[(topic, s)]) for s in sols), 'doc refs')
