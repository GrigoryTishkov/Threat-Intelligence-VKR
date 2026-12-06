# Выпускная квалификационная работа

**«Разработка системы анализа научных публикаций для обогащения материалов киберразведки с использованием больших языковых моделей»**

Прототип arxivcti отбирает публикации arXiv по профилю аналитика, извлекает сведения с подтверждающими фрагментами и предоставляет интерфейс проверки и экспорта в STIX 2.1.

[Сайт ВКР](https://grigorytishkov.github.io/Threat-Intelligence-VKR/)

## Материалы защиты

| Материал | Файл |
| --- | --- |
| Полный текст ВКР | [PDF](artifacts/ВКР.pdf) · [Word](artifacts/ВКР.docx) |
| Презентация на защите | [Презентация PowerPoint](artifacts/Презентация_к_защите_ВКР.pptx) |
| Текст выступления | [Текст по 14 слайдам](artifacts/Текст_выступления_на_защите_ВКР.md) |
| Проверка прототипа | [Протокол проверки](artifacts/Протокол_проверки_прототипа.md) |
| Сравнение существующих решений | [Аналитический отчёт](artifacts/analytical_report.qmd) |

В аналитическом отчёте сопоставлены 10 источников и платформ Threat Intelligence и 11 инструментов поиска и обработки научных публикаций. Отчёт содержит критерии, сравнительные таблицы и основания оценок.

## Исходники

| Каталог | Содержание |
| --- | --- |
| [arxivcti/](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/tree/main/arxivcti) | R-пакет и прототип из главы 3. |
| [research_analysis/](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/tree/main/research_analysis) | Данные, код расчётов и материалы сравнительного исследования. [Готовый отчёт](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/blob/main/research_analysis/output/research_report.md) |

## Запуск интерфейса arxivcti на Windows

### 1. Установите R и пакет arxivcti

Установите R для Windows и откройте PowerShell в корне репозитория. Для проверки локального запуска использовался R 4.6.1. [Загрузка R с CRAN](https://cran.r-project.org/bin/windows/base/)

Если команда `Rscript` не найдена, добавьте каталог `bin` своей установки R в `PATH` текущего окна PowerShell. Замените версию в пути при необходимости.

```powershell
$env:Path = "C:\Program Files\R\R-4.6.1\bin;$env:Path"
```

```powershell
Set-Location .\arxivcti
$env:LC_ALL = 'English_United States.utf8'
Rscript --vanilla -e "dir.create(Sys.getenv('R_LIBS_USER'), recursive = TRUE, showWarnings = FALSE)"
Rscript --vanilla -e "install.packages(c('cli', 'curl', 'httr2', 'jsonlite', 'openssl', 'rlang', 'stringi', 'xml2', 'yaml', 'shiny', 'bslib', 'pdftools'), repos = 'https://cloud.r-project.org')"
Rscript --vanilla -e "install.packages('.', repos = NULL, type = 'source')"
```

### 2. Подготовьте конфигурацию

Оставаясь в `arxivcti/`, скопируйте пример профиля информационных потребностей.

```powershell
Copy-Item .\inst\profile\example_profile.yml .\profile.yml
```

В той же папке создайте `config.yml` в кодировке UTF-8.

```yaml
profile: profile.yml
storage:
  backend: local
  dir: ./arxivcti-data
annotation:
  enabled: true
```

### 3. Откройте интерфейс

```powershell
$env:ARXIVCTI_CONFIG = (Resolve-Path .\config.yml).Path
Rscript --vanilla .\inst\scripts\app.R
```

Когда появится строка `Listening on http://127.0.0.1:3838`, откройте [интерфейс аналитика](http://127.0.0.1:3838/). На вкладке **«Как работать»** описаны проверка записей, поиск и разметка. Для просмотра интерфейса достаточно R. При первом запуске очередь **«Проверка»** пустая. Она заполнится после обработки публикаций или восстановления хранилища с готовыми записями.

Чтобы остановить приложение, нажмите **Ctrl+C** в его окне PowerShell.

## Обработка одной публикации

1. В LM Studio загрузите две модели. Если LM Studio показывает другие идентификаторы, укажите их в `config.yml` в полях `llm.model` и `embeddings.model`.

   | Назначение | Модель | Идентификатор API в настройках проекта |
   | --- | --- | --- |
   | Тематический отбор и извлечение сведений | Qwen3.5 9B, GGUF Q4_K_M, контекст 16 384 токена | `qwen3.5-9b@q4_k_m` |
   | Поиск фрагментов публикации | Nomic Embed Text v1.5, GGUF Q8_0 | `text-embedding-nomic-embed-text-v1.5@q8_0` |

2. Запустите API-сервер LM Studio во вкладке **Developer** на порту `1234`. Проект обращается к `http://127.0.0.1:1234/v1`. [Документация LM Studio](https://lmstudio.ai/docs/developer/core/server)
3. Оставьте интерфейс открытым. В отдельном окне PowerShell перейдите в `arxivcti/` и выполните команды. Если `Rscript` добавлялся в `PATH` вручную, повторите настройку в новом окне. Для загрузки справочников и публикации нужен интернет.

   ```powershell
   $env:LC_ALL = 'English_United States.utf8'
   $env:ARXIVCTI_CONFIG = (Resolve-Path .\config.yml).Path
   Rscript --vanilla -e "print(arxivcti::check_llm())"
   Rscript --vanilla -e "arxivcti::kb_update()"
   Rscript --vanilla .\inst\scripts\process.R 2603.07452v1 --no-screening
   ```

Проверка моделей должна показать `schema_ok = TRUE`, `reasoning_present = FALSE` и размерность эмбеддингов 768. Настройка шаблона Qwen описана в [документации пакета](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/blob/main/arxivcti/README.md#модель-qwen35-9b-в-lm-studio).

Справочники ATT&CK, ATLAS и CWE достаточно загрузить один раз. Пример использует статью из пилотного набора. Флаг `--no-screening` сразу направляет её на извлечение. Для запуска с тематическим отбором уберите этот флаг.

После успешного прогона обновите страницу и найдите запись по arXiv ID в **«Проверка» → «Ожидают»**. Локальное хранилище находится в `arxivcti-data/`, сводка прогона — в `results/runs-*.csv`. При экспорте STIX 2.1 проект по умолчанию проверяет бандл через Python-валидатор. [Настройка валидатора](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/blob/main/arxivcti/README.md#установка)

## Запуск с ClickHouse

Для стенда главы 3 установите и запустите Docker Desktop. [Установка Docker Desktop на Windows](https://docs.docker.com/desktop/setup/install/windows-install/)

1. Из `arxivcti/` скопируйте `.env.example` в `.env` и задайте в нём свои значения `CLICKHOUSE_PASSWORD`, `RABBITMQ_PASSWORD` и `GRAFANA_PASSWORD`. Docker Compose проверяет переменные всех описанных сервисов при чтении конфигурации.
2. В `config.yml` измените `storage.backend` на `clickhouse` и добавьте `env_file: .env` на верхнем уровне файла.
3. Запустите контейнер и дождитесь ответа `Ok.` от ClickHouse.

   ```powershell
   docker compose up -d clickhouse
   docker compose ps clickhouse
   Invoke-RestMethod 'http://127.0.0.1:8123/ping'
   ```

4. Создайте таблицы в новой базе и запустите интерфейс.

   ```powershell
   $env:ARXIVCTI_CONFIG = (Resolve-Path .\config.yml).Path
   Rscript --vanilla -e "cfg <- arxivcti::load_config(); arxivcti::store_init(arxivcti::open_store(cfg), cfg)"
   Rscript --vanilla .\inst\scripts\app.R
   ```

Данные авторского стенда хранятся в томе ClickHouse. Для просмотра готовой очереди ВКР на другом компьютере требуется отдельно восстановить копию базы. Для просмотра готовых записей сервер модели можно оставить выключенным. Порядок запуска RabbitMQ, фоновых сервисов, GROBID и Grafana приведён в [документации пакета](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/blob/main/arxivcti/README.md#рабочий-режим-сервисы-и-rabbitmq).

## Повторный расчёт сравнительных таблиц

Откройте PowerShell в каталоге `research_analysis/`. Включённых CSV и базового R достаточно для проверки данных и обновления табличных результатов.

```powershell
Rscript --vanilla .\R\validate.R
Rscript --vanilla .\R\render.R
```

Результаты расчёта появятся в `output/`. В этой же папке есть готовая копия отчёта `research_report.html`. Чтобы собрать HTML из исходников, установите Quarto и выполните следующие команды из `research_analysis/`. Результат сборки появится в `_rendered/reports/research_report.html`. [Документация исследования](https://github.com/GrigoryTishkov/Threat-Intelligence-VKR/blob/main/research_analysis/README.md#повторный-расчёт)

```powershell
Rscript --vanilla -e "dir.create(Sys.getenv('R_LIBS_USER'), recursive = TRUE, showWarnings = FALSE)"
Rscript --vanilla -e "install.packages(c('knitr', 'rmarkdown'), repos = 'https://cloud.r-project.org')"
quarto render reports/research_report.qmd
```

## Сборка сайта

Установите Quarto, R и пакеты R `knitr` и `rmarkdown`. Выполните команды из корня репозитория.

```powershell
quarto render
quarto preview
```

Quarto сохраняет готовый сайт в `_site/`. При push в ветку `main` GitHub Actions повторяет расчёты в аналитическом отчёте и публикует сайт на GitHub Pages.
