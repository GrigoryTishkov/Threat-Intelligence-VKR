# Независимая оценка: источники киберразведки

Правила оценки (применять строго):
- «Да» — документ из списка прямо описывает возможность для указанного объекта оценки (или в его рамках).
- «Нет» — документ явно устанавливает отсутствие возможности или ограничение, исключающее её для этого объекта (например, полностью описанный состав выгрузки, в котором признака нет; прямое указание, что функция отнесена к планам или не поддерживается).
- «Не установлено» — сведений в документах недостаточно для решения. Отсутствие упоминания само по себе НЕ означает «Нет».
- Не переносите возможности всей платформы на отдельную выгрузку, если объект оценки — выгрузка. Описание импорта чужих данных не считается выдачей собственных.
- Используйте только перечисленные документы (можно открывать их через WebFetch). Не ищите другие источники. Если документ недоступен, отметьте это.
- Для каждой оценки приведите короткую цитату или точный пересказ места документа (до 30 слов), URL и раздел.

## Оцениваемые пары

### B01. BI.ZONE Threat Intelligence — «Собственная выдача TAXII»
Объект оценки: BI.ZONE Threat Intelligence — портал киберразведки, карточки объектов и выгрузки.
Определение признака: Документирован сервис выдачи собственных данных по TAXII; общий термин интеграции недостаточен.

### B02. PT Threat Intelligence Feeds — «Хеш файла»
Объект оценки: PT Threat Intelligence Feeds — фиды Positive Technologies и их выгрузки (включая выгрузки PT Fusion).
Определение признака: Документирован тип хеша файла; конкретные алгоритмы проверяются отдельно.

### B03. BI.ZONE Threat Intelligence — «Хеш файла»
Объект оценки: BI.ZONE Threat Intelligence — портал киберразведки, карточки объектов и выгрузки.
Определение признака: Документирован тип хеша файла; конкретные алгоритмы проверяются отдельно.

### B04. Kaspersky Threat Data Feeds — «Хеш файла»
Объект оценки: Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки.
Определение признака: Документирован тип хеша файла; конкретные алгоритмы проверяются отдельно.

### B05. PT Threat Intelligence Feeds — «Email»
Объект оценки: PT Threat Intelligence Feeds — фиды Positive Technologies и их выгрузки (включая выгрузки PT Fusion).
Определение признака: Документирован адрес электронной почты как объект угрозы.

### B06. AlienVault OTX — «Оценка опасности / достоверности»
Объект оценки: AlienVault OTX — публикации Pulse и собственный STIX/TAXII-сервер OTX.
Определение признака: Явная оценка опасности объекта или достоверности сведений (риск, угроза, доверие), позволяющая расставить приоритеты. Шкалы разных поставщиков не считаются сопоставимыми.

### B07. Recorded Future — «Происхождение / ссылки»
Объект оценки: Recorded Future — сервис STIX/TAXII 2.1 и списки риска (Risk Lists).
Определение признака: Источник, автор сообщения или ссылка на внешний материал в выбранном объекте. Название поставщика вне записи недостаточно.

### B08. URLhaus Plain-Text URL List — «Домен / хост»
Объект оценки: URLhaus Plain-Text URL List — только эта выгрузка (не весь проект URLhaus и не другие его API).
Определение признака: Документирован домен или имя хоста как передаваемый либо анализируемый объект.

### B09. URLhaus Plain-Text URL List — «URL»
Объект оценки: URLhaus Plain-Text URL List — только эта выгрузка (не весь проект URLhaus и не другие его API).
Определение признака: Документирован URL как передаваемый либо анализируемый объект.

### B10. F6 Threat Intelligence Feeds — «Временные метки»
Объект оценки: F6 Threat Intelligence — линейка продукта (фиды и платформа) по открытым материалам поставщика.
Определение признака: Даты наблюдения, создания/изменения или действия записи. Их смысл указан отдельно; наличие метки не доказывает актуальность.

### B11. Kaspersky Threat Data Feeds — «MITRE ATT&CK / TTP»
Объект оценки: Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки.
Определение признака: Документированы TTP либо идентификаторы MITRE ATT&CK; их наличие не означает полное покрытие базы.

### B12. Kaspersky Threat Data Feeds — «Происхождение / ссылки»
Объект оценки: Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки.
Определение признака: Источник, автор сообщения или ссылка на внешний материал в выбранном объекте. Название поставщика вне записи недостаточно.

### B13. MalwareBazaar — «URL»
Объект оценки: MalwareBazaar — Community API (ответ на запрос об образце).
Определение признака: Документирован URL как передаваемый либо анализируемый объект.

### B14. AlienVault OTX — «Группировки»
Объект оценки: AlienVault OTX — публикации Pulse и собственный STIX/TAXII-сервер OTX.
Определение признака: Документированы участники угроз или группировки.

### B15. AlienVault OTX — «URL»
Объект оценки: AlienVault OTX — публикации Pulse и собственный STIX/TAXII-сервер OTX.
Определение признака: Документирован URL как передаваемый либо анализируемый объект.

### B16. Kaspersky Threat Data Feeds — «ВПО / семейства»
Объект оценки: Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки.
Определение признака: Документированы вредоносные программы или их семейства.

### B17. PT Threat Intelligence Feeds — «Выдача STIX»
Объект оценки: PT Threat Intelligence Feeds — фиды Positive Technologies и их выгрузки (включая выгрузки PT Fusion).
Определение признака: Документирована выдача собственных данных в STIX; импорт внешнего STIX не учитывается.

### B18. Recorded Future — «Выдача STIX»
Объект оценки: Recorded Future — сервис STIX/TAXII 2.1 и списки риска (Risk Lists).
Определение признака: Документирована выдача собственных данных в STIX; импорт внешнего STIX не учитывается.

### B19. Kaspersky Threat Data Feeds — «IP-адрес»
Объект оценки: Kaspersky Threat Data Feeds — тематические потоки данных (фиды) Kaspersky, их поля и формат поставки.
Определение признака: Документирован IP-адрес как тип; версия протокола оценивается отдельно.

### B20. URLhaus Plain-Text URL List — «Хеш файла»
Объект оценки: URLhaus Plain-Text URL List — только эта выгрузка (не весь проект URLhaus и не другие его API).
Определение признака: Документирован тип хеша файла; конкретные алгоритмы проверяются отдельно.

## Документы по решениям

### BI.ZONE Threat Intelligence
- BI.ZONE. Платформа киберразведки BI.ZONE Threat Intelligence. Руководство пользователя. С. 23, 26, 31–34; приложения А и Е.. URL: https://bi.zone/upload/iblock/c58/sc6fugunt22hqr7xmy6oacmdxcej6kph/BI_ZONE_Threat_Intelligence_%D0%A0%D1%83%D0%BA%D0%BE%D0%B2%D0%BE%D0%B4%D1%81%D1%82%D0%B2%D0%BE_%D0%BF%D0%BE%D0%BB%D1%8C%D0%B7%D0%BE%D0%B2%D0%B0%D1%82%D0%B5%D0%BB%D1%8F.pdf. Раздел: С. 23, 26, 31–34, 48, 54–55, 65–66; приложения А и Е
- BI.ZONE — Threat Intelligence. URL: https://bi.zone/catalog/products/threat-intelligence/. Раздел: Назначение; интеграция; документы

### PT Threat Intelligence Feeds
- PT — Threat Intelligence Feeds, описание PDF. URL: https://www.ptsecurity.com/upload/corporate/ru-ru/products/pt-threat-intelligence-feeds/ptfeeds_datasheet_ru.pdf. Раздел: Состав и назначение PT Feeds
- Positive Technologies. PT Fusion теперь позволяет интегрировать потоки данных об угрозах напрямую в средства защиты. 18.03.2026.. URL: https://ptsecurity.com/about/news/pt-fusion-now-allows-you-to-integrate-threat-data-streams-directly-into-your-security-solutions/. Раздел: Выгрузки STIX, JSON, CSV
- Anti-Malware.ru. Обзор рынка платформ и сервисов киберразведки (Threat Intelligence) в России и в мире. URL: https://www.anti-malware.ru/analytics/Market_Analysis/Threat-Intelligence. Раздел: Разделы о PT Threat Intelligence Feeds, F6 Threat Intelligence, BI.ZONE Threat Intelligence
- Инфарс. PT Threat Intelligence Feeds: описание продукта. URL: https://infars.ru/software/product/pt-threat-intelligence-feeds/. Раздел: Описание продукта

### Kaspersky Threat Data Feeds
- Kaspersky — About Threat Data Feeds. URL: https://support.kaspersky.com/datafeeds/about/13849. Раздел: Перечень тематических фидов
- Kaspersky Threat Data Feeds — leaflet, © 2024. URL: https://content.kaspersky-labs.com/se/media/en/business-security/enterprise/kaspersky-threat-data-feeds-leaflet.pdf. Раздел: С. 2, What’s in the feeds
- Kaspersky. CyberTrace 5.0. Step 3. Configuring Kaspersky CyberTrace for interaction with ArcSight. Таблицы сопоставления полей фидов.. URL: https://support.kaspersky.com/CyberTrace/5.0/en-US/174019.htm. Раздел: CEF field mapping: Botnet C&C URL / Malicious Hash / IP Reputation
- Kaspersky. Product Terms and Conditions: Kaspersky Threat Data Feeds. 2025. Раздел Description, Product Formats.. URL: https://media.kaspersky.com/documents/msa_terms/Kaspersky_Product_T%26C_Threat_Data_Feeds.pdf. Раздел: Product Formats

### AlienVault OTX
- AlienVault OTX — official SDK IndicatorTypes. URL: https://raw.githubusercontent.com/AlienVault-OTX/OTX-Python-SDK/081f75bef485091b3e5b2c0a20042b800e452eef/IndicatorTypes.py. Раздел: IndicatorTypes.py: определения типов и AllTypes
- AlienVault OTX — official SDK pulse fields. URL: https://raw.githubusercontent.com/AlienVault-OTX/OTX-Python-SDK/081f75bef485091b3e5b2c0a20042b800e452eef/tests/test_client.py. Раздел: tests/test_client.py: TestSearch.test_search_pulses_simple; modified и references
- AlienVault OTX. OTX Python SDK. Модель Pulse и получение индикаторов.. URL: https://raw.githubusercontent.com/AlienVault-OTX/OTX-Python-SDK/081f75bef485091b3e5b2c0a20042b800e452eef/OTXv2.py. Раздел: OTXv2.py: create_pulse; OTXv2Cached.update
- LevelBlue / AlienVault OTX. OTX is a Free STIX/TAXII Feed. 21.11.2019.. URL: https://www.levelblue.com/blogs/levelblue-blog/otx-is-now-a-free-stix-taxii-server. Раздел: Объявление 21.11.2019

### Recorded Future
- Recorded Future — MISP Use Cases, Risk Lists. URL: https://support.recordedfuture.com/hc/en-us/articles/360051605794-MISP-Use-Cases. Раздел: MISP Use Cases
- Recorded Future — Intelligence Cards Overview. URL: https://support.recordedfuture.com/hc/en-us/articles/115001398928-Overview-of-Intelligence-Cards. Раздел: Intelligence Cards
- Recorded Future — Malware entity lookup / ATT&CK. URL: https://docs.recordedfuture.com/reference/malware-lookup. Раздел: Malware lookup
- Recorded Future. STIX TAXII: 2.1 Service. Разделы Collections, STIX 2.1 object structure, Requesting updated objects.. URL: https://docs.recordedfuture.com/reference/stix-taxii-21-service. Раздел: Collections; STIX 2.1 object structure; Requesting updated objects
- Recorded Future. Fetch Vulnerability risk list. Раздел Response data.. URL: https://docs.recordedfuture.com/reference/vulnerability-risk-list. Раздел: Risk list fields; EvidenceDetails

### URLhaus Plain-Text URL List
- URLhaus — Community API, URL and payload exports. URL: https://urlhaus.abuse.ch/api/. Раздел: Plain-Text URL List
- abuse.ch. ThreatFox FAQ. Разделы Do IOCs expire; Why is there no data export in STIX/TAXII available.. URL: https://threatfox.abuse.ch/faq/. Раздел: STIX/TAXII; expiration

### F6 Threat Intelligence
- F6 — Threat Intelligence Feeds. URL: https://www.f6.ru/products/threat-intelligence-feeds/. Раздел: Описание сервиса
- F6. На шаг впереди: как Threat Intelligence раскрывает возможности SIEM, IRP и SOAR. 13.11.2024.. URL: https://www.f6.ru/blog/ti-siem/. Раздел: Интеграция TI с SIEM
- F6. Threat Intelligence: описание платформы. URL: https://www.f6.ru/products/threat-intelligence/. Раздел: Описание возможностей; источники данных

### MalwareBazaar
- MalwareBazaar — Community API response example. URL: https://bazaar.abuse.ch/api/. Раздел: Query malware information / get_info
- abuse.ch. ThreatFox FAQ. Разделы Do IOCs expire; Why is there no data export in STIX/TAXII available.. URL: https://threatfox.abuse.ch/faq/. Раздел: STIX/TAXII; expiration
