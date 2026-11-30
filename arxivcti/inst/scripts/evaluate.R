#!/usr/bin/env Rscript
# Оценка по эталонной разметке (раздел 3, таблицы 3.2–3.4).
#
# Каталог оценки — eval/<набор>/ (по умолчанию eval/final). Листы сохраняются
# в CSV для Excel (UTF-8, разделитель «;»); заполненные листы можно сохранять
# из Excel как «CSV UTF-8» или «CSV (разделители — точка с запятой)».
#
# 1. Лист разметки отбора (названия и аннотации, без решения системы):
#      Rscript inst/scripts/evaluate.R screening final
#    → eval/final/screening.csv; эксперт заполняет relevant («да»/«нет») и
#    topic (идентификатор темы профиля).
#    Набор для извлечения: Rscript data-raw/sample_sets.R extraction final 15 eval/final/screening.csv
#
# 2. Эталон извлечения — вкладка «Разметка» интерфейса (режим «Эталон»);
#    хронометраж ручного режима — там же (режим «Ручной режим»), с системой —
#    кнопка «Запись проверена» на вкладке «Проверка».
#
# 3. Лист сопоставления элементов записи системы с эталоном:
#      Rscript inst/scripts/evaluate.R match final <эксперт>
#    → eval/final/matching.csv; эксперт проверяет столбец reference_id
#    (пусто — элемент системы в эталоне не найден).
#
# 4. Лист оценки значений:
#      Rscript inst/scripts/evaluate.R grade final <эксперт>
#    → eval/final/grading.csv; эксперт заполняет grade: «верно», «частично»,
#    «неверно» для полей (check = field) и «да»/«нет» для подтверждённости
#    значений (check = supported, часть набора).
#
# 5. Показатели:
#      Rscript inst/scripts/evaluate.R report final <эксперт> [второй эксперт] [δ]
#    → eval/final/report/: report.md, table_3_2_quality.csv,
#    table_3_3_time.csv, table_3_3_daily_flow.csv, table_3_4_labor.csv,
#    by_publication.csv (приложение), confusion_*.csv, agreement.csv.
library(arxivcti)
args <- commandArgs(trailingOnly = TRUE)
cmd <- args[1]
name <- if (length(args) >= 2) args[2] else "final"
expert <- if (length(args) >= 3) args[3] else Sys.getenv("ARXIVCTI_ANALYST", "expert")
dir <- file.path("eval", name)
dir.create(dir, recursive = TRUE, showWarnings = FALSE)
read_set <- function(kind) {
  f <- file.path("inst/extdata/sets", paste0(name, "_", kind, ".csv"))
  if (!file.exists(f)) stop("Нет файла набора ", f)
  # идентификатор читается как текст: иначе «2603.09190» станет числом 2603.0919
  utils::read.csv(f, stringsAsFactors = FALSE, colClasses = c(arxiv_id = "character"))
}
cfg <- load_config()
store <- open_store(cfg)
scr_file <- file.path(dir, "screening.csv")

if (identical(cmd, "screening")) {
  set <- read_set("screening")
  have <- store_select(store, "publications", list(arxiv_id = set$arxiv_id))
  miss <- set[!(paste(set$arxiv_id, set$version) %in% paste(have$arxiv_id, have$version)), , drop = FALSE]
  meta <- if (nrow(miss)) arxiv_get_ids(cfg, paste0(miss$arxiv_id, "v", miss$version)) else NULL
  if (file.exists(scr_file)) stop("Лист уже существует: ", scr_file, " — удалите его, чтобы создать заново")
  eval_screening_sheet(store, set, scr_file, meta)
  message("Лист разметки отбора: ", scr_file)
  quit(save = "no")
}

ext <- read_set("extraction")
scr_set <- tryCatch(read_set("screening"), error = function(e) NULL)
set <- unique(rbind(ext[c("arxiv_id", "version")],
                    if (!is.null(scr_set)) scr_set[c("arxiv_id", "version")]))
d <- eval_data(cfg, store, set, expert, screening = if (file.exists(scr_file)) scr_file)
message(sprintf("Эталон: %d, записи системы: %d, ручной режим: %d, разметка отбора: %d",
                length(d$reference), length(d$system), length(d$manual), nrow(d$screening)))
m_file <- file.path(dir, "matching.csv")
g_file <- file.path(dir, "grading.csv")

if (identical(cmd, "match")) {
  if (file.exists(m_file)) stop("Лист уже существует: ", m_file, " — удалите его, чтобы создать заново")
  eval_matching_sheet(d, m_file)
  message("Лист сопоставления: ", m_file)
} else if (identical(cmd, "grade")) {
  if (file.exists(g_file)) stop("Лист уже существует: ", g_file, " — удалите его, чтобы создать заново")
  eval_grading_sheet(d, eval_read_matching(m_file, d), g_file)
  message("Лист оценки: ", g_file)
} else if (identical(cmd, "report")) {
  matches <- if (file.exists(m_file)) eval_read_matching(m_file, d)
  grades <- if (file.exists(g_file)) eval_read_grades(g_file)
  delta <- if (length(args) >= 5) as.numeric(args[5]) else 0.05
  out <- file.path(dir, "report")
  res <- eval_report(d, matches, grades, out, delta = delta)
  if (length(args) >= 4 && nzchar(args[4])) {
    ag <- reference_agreement(cfg, expert, args[4], ext)
    arxivcti:::write_csv_excel(ag, file.path(out, "agreement.csv"))
    print(ag[c("label", "value", "n", "note")])
  }
  print(res$quality[c("label", "value", "lower", "upper", "n")], digits = 3)
  print(res$labor[c("label", "value", "lower", "upper", "n")], digits = 3)
  message("Отчёт: ", file.path(out, "report.md"))
} else {
  stop("Команда: screening | match | grade | report")
}
