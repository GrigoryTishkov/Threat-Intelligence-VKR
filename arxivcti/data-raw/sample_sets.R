# Формирование наборов публикаций для пилотной и итоговой оценки (раздел 3).
#
# Шаг 1 — наборы для оценки отбора: случайная выборка аннотаций cs.CR за
# период с сохранённым начальным значением генератора; пилотный и итоговый
# наборы не пересекаются, итоговый составляется из работ, опубликованных
# после выхода Qwen3.5. Публикации, использованные в инструкциях и
# примерах, исключаются.
#   Rscript data-raw/sample_sets.R
#
# Шаг 2 — набор для оценки извлечения: после разметки отбора экспертом
# (лист screening.csv, см. inst/scripts/evaluate.R) из работ, которые
# эксперт отнёс к профилю, случайно выбирается n публикаций; на одну тему
# профиля приходится не более MAX_TOPIC_SHARE набора, чтобы в нём были
# представлены разные темы (столбец topic листа разметки отбора).
#   Rscript data-raw/sample_sets.R extraction final 15 eval/final/screening.csv
library(arxivcti)

SEED <- 20261102
EXCLUDE <- c("2404.08144")  # пример в инструкциях (приложение)
MAX_TOPIC_SHARE <- 0.5      # наибольшая доля одной темы в наборе для извлечения
PILOT <- list(from = "202603010000", to = "202604302359", n = 100)
FINAL <- list(from = "202607010000", to = "202609302359", n = 200)  # после выхода Qwen3.5
SETS <- "inst/extdata/sets"

args <- commandArgs(trailingOnly = TRUE)

if (length(args) && args[1] == "extraction") {
  name <- args[2]
  n <- as.integer(args[3])
  lab <- arxivcti:::read_sheet(args[4])
  rel <- lab[arxivcti:::grade_code(lab$relevant) %in% "correct", , drop = FALSE]
  if (nrow(rel) < n) message(sprintf("Работ, отнесённых к профилю: %d (меньше %d) — берутся все", nrow(rel), n))
  topic <- if ("topic" %in% names(rel)) tolower(trimws(rel$topic)) else rep("", nrow(rel))
  topic[!nzchar(topic)] <- "(тема не указана)"
  # опечатка в идентификаторе темы образовала бы отдельную «тему» и обошла ограничение
  known <- tolower(vapply(load_profile(load_config()$profile)$topics, function(t) t$id, ""))
  bad <- setdiff(unique(topic), c(known, "(тема не указана)"))
  if (length(bad)) stop("В столбце topic есть значения, которых нет в профиле: ",
                        paste(bad, collapse = ", "), ". Допустимые: ", paste(known, collapse = ", "))
  set.seed(SEED + 1)
  ord <- sample.int(nrow(rel))            # случайный порядок просмотра
  cap <- max(1L, floor(n * MAX_TOPIC_SHARE))
  take <- logical(nrow(rel))
  for (i in ord) {                        # первый проход: не более cap работ одной темы
    if (sum(take) >= n) break
    if (sum(take & topic == topic[i]) < cap) take[i] <- TRUE
  }
  if (sum(take) < min(n, nrow(rel))) {    # работ других тем не хватило — добор без ограничения
    message(sprintf("С ограничением доли темы набрано %d из %d — остальные добираются без ограничения",
                    sum(take), min(n, nrow(rel))))
    for (i in ord) {
      if (sum(take) >= n) break
      take[i] <- TRUE
    }
  }
  ext <- rel[take, c("arxiv_id", "version"), drop = FALSE]
  utils::write.csv(ext, file.path(SETS, paste0(name, "_extraction.csv")), row.names = FALSE)
  by_topic <- table(topic[take])
  cat(sprintf("%s_extraction: %d публикаций из %d отнесённых к профилю; доля одной темы не более %s; по темам: %s\n",
              name, nrow(ext), nrow(rel), MAX_TOPIC_SHARE,
              paste(sprintf("%s — %d", names(by_topic), as.integer(by_topic)), collapse = ", ")),
      file = file.path(SETS, "sampling.txt"), append = TRUE)
  quit(save = "no")
}

made <- file.path(SETS, c("pilot_screening.csv", "final_screening.csv"))
if (any(file.exists(made))) stop("Наборы уже сформированы: ", paste(made[file.exists(made)], collapse = ", "),
                                 " — удалите файлы, чтобы сформировать их заново")

# Порядок по дате первой версии не меняется между запросами страниц (в отличие
# от порядка по дате обновления), поэтому постраничная выборка не теряет работ.
cfg <- load_config(overrides = list(arxiv = list(sort_by = "submittedDate")))

# Число работ по запросу — для проверки, что список получен целиком.
total_results <- function(q) {
  r <- arxivcti:::arxiv_get(cfg, cfg$arxiv$api_url, list(search_query = q, start = 0, max_results = 1))
  if (r$status >= 400) stop("arXiv API: HTTP ", r$status)
  doc <- xml2::read_xml(httr2::resp_body_string(r$resp))
  as.integer(xml2::xml_text(xml2::xml_find_first(doc, "//*[local-name()='totalResults']")))
}

fetch_period <- function(p) {
  q <- sprintf("cat:cs.CR AND submittedDate:[%s TO %s]", p$from, p$to)
  total <- total_results(q)
  out <- list(); start <- 0; empty <- 0
  while (start < total) {
    page <- tryCatch(arxiv_query(cfg, search_query = q, start = start, max_results = 200),
                     error = function(e) { message(conditionMessage(e)); arxivcti:::empty_meta() })
    if (!nrow(page)) {                    # arXiv API иногда отдаёт пустую страницу — повтор
      empty <- empty + 1
      if (empty > 5) stop(sprintf("arXiv API: пустая страница с позиции %d из %d", start, total))
      Sys.sleep(15)
      next
    }
    empty <- 0
    out[[length(out) + 1]] <- page[c("arxiv_id", "version", "title", "published")]
    start <- start + nrow(page)
    message(sprintf("%s–%s: %d из %d", p$from, p$to, start, total))
  }
  d <- do.call(rbind, out)
  d <- d[!duplicated(d$arxiv_id), , drop = FALSE]
  if (nrow(d) != total) stop(sprintf("Получено %d работ из %d — список неполон, повторите запуск", nrow(d), total))
  d <- d[order(d$arxiv_id), , drop = FALSE]   # выборка не зависит от порядка ответа API
  d[!(d$arxiv_id %in% EXCLUDE), , drop = FALSE]
}

pilot_pool <- fetch_period(PILOT)
final_pool <- fetch_period(FINAL)
final_pool <- final_pool[!(final_pool$arxiv_id %in% pilot_pool$arxiv_id), ]
set.seed(SEED)
pilot <- pilot_pool[sort(sample.int(nrow(pilot_pool), PILOT$n)), ]
final <- final_pool[sort(sample.int(nrow(final_pool), FINAL$n)), ]
dir.create(SETS, recursive = TRUE, showWarnings = FALSE)
# совокупности, из которых сделаны выборки, — чтобы выборку можно было повторить без arXiv API
utils::write.csv(pilot_pool[c("arxiv_id", "version", "published")], file.path(SETS, "pilot_pool.csv"), row.names = FALSE)
utils::write.csv(final_pool[c("arxiv_id", "version", "published")], file.path(SETS, "final_pool.csv"), row.names = FALSE)
utils::write.csv(pilot, made[1], row.names = FALSE)
utils::write.csv(final, made[2], row.names = FALSE)
writeLines(c(sprintf("seed: %d", SEED), sprintf("pilot pool: %d, final pool: %d",
             nrow(pilot_pool), nrow(final_pool)), sprintf("created: %s", Sys.time())),
           file.path(SETS, "sampling.txt"))
