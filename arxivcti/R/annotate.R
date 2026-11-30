# Ручная разметка публикаций (эталон и ручной режим хронометража) --------
#
# Эксперт готовит эталонную запись, а аналитик в ручном режиме — свою запись
# о публикации по тексту статьи, не видя результатов системы (подраздел 2.2,
# раздел 3). Разметка хранится отдельно от записей системы — файлами JSON в
# каталоге annotation$dir, — поэтому не попадает в очередь, поиск и панели и
# не меняет хранилище. Текст для разметки готовится тем же этапом 3
# (prepare_text()), что и в системе, и сохраняется рядом с разметкой.
#
# Цитата берётся выделением в тексте статьи; её местоположение (позиция и
# раздел) находит программа тем же поиском, что и для ответов модели
# (locate_quote()). Время работы учитывается интервалами от открытия до
# сохранения: для ручного режима это T_р в формуле (2.4).

ANNOTATION_FORMAT <- "arxivcti-annotation/1"
ANNOTATION_MODES <- c("reference", "manual")
ANN_FIELDS <- list(
  M = c("name", "method_type", "description", "target", "attacker_requirements",
        "intruder_level", "defenses", "limitations", "validation_type"),
  R = c("metric", "value", "unit", "conditions", "evaluation", "baseline"),
  E = c("type", "text", "role"))

annotation_dir <- function(cfg) {
  d <- cfg$annotation$dir %||% ""
  if (!nzchar(d)) d <- file.path(cfg$storage$dir %||% ".", "annotations")
  normalizePath(d, winslash = "/", mustWork = FALSE)
}

safe_name <- function(x) {
  x <- gsub("[^[:alnum:]._-]+", "_", trimws(x %||% ""))
  if (nzchar(x)) x else "analyst"
}

annotation_text_path <- function(cfg, arxiv_id, version) {
  file.path(annotation_dir(cfg), "texts", paste0(safe_name(arxiv_key(arxiv_id, version)), ".rds"))
}

annotation_path <- function(cfg, annotator, mode, arxiv_id, version) {
  file.path(annotation_dir(cfg), mode, safe_name(annotator),
            paste0(safe_name(arxiv_key(arxiv_id, version)), ".json"))
}

#' Подготовка текстов публикаций для ручной разметки
#'
#' Загружает метаданные и текст (этап 3 рисунка 2.2: HTML arXiv, GROBID, OCR)
#' и сохраняет разделы и абзацы с позициями в каталог разметки. Языковая
#' модель не используется, хранилище записей не меняется.
#'
#' @param ids идентификаторы arXiv (с версией или без).
#' @param cfg конфигурация.
#' @return data.frame: `arxiv_id`, `version`, `title`, `fragments`, `status`.
#' @export
annotation_prepare <- function(ids, cfg = load_config()) {
  ids <- trimws(unlist(strsplit(paste(ids, collapse = " "), "[,;[:space:]]+")))
  ids <- ids[nzchar(ids)]
  meta <- arxiv_get_ids(cfg, ids)
  arxiv_id <- paste(ids, collapse = ", ")
  if (!nrow(meta)) cli::cli_abort(tr("msg.no_metadata"))
  out <- lapply(seq_len(nrow(meta)), function(i) {
    pub <- meta_row(meta, i)
    path <- annotation_text_path(cfg, pub$arxiv_id, pub$version)
    r <- tryCatch({
      if (!file.exists(path)) {
        prep <- prepare_text(cfg, pub)
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        saveRDS(list(pub = pub, fragments = prep$fragments,
                     source = prep$source[intersect(c("type", "sha256", "parser", "parser_version"),
                                                    names(prep$source))]), path)
      }
      nrow(readRDS(path)$fragments)
    }, error = function(e) e)
    data.frame(arxiv_id = pub$arxiv_id, version = as.integer(pub$version), title = pub$title,
               fragments = if (inherits(r, "error")) NA_integer_ else as.integer(r),
               status = if (inherits(r, "error")) conditionMessage(r) else "ok",
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Публикации, подготовленные для разметки
#'
#' @param cfg конфигурация.
#' @return data.frame: `arxiv_id`, `version`, `title`, `fragments`.
#' @export
annotation_texts <- function(cfg) {
  files <- list.files(file.path(annotation_dir(cfg), "texts"), "\\.rds$", full.names = TRUE)
  if (!length(files)) {
    return(data.frame(arxiv_id = character(), version = integer(), title = character(),
                      fragments = integer(), stringsAsFactors = FALSE))
  }
  d <- do.call(rbind, lapply(files, function(f) {
    x <- readRDS(f)
    data.frame(arxiv_id = x$pub$arxiv_id, version = as.integer(x$pub$version),
               title = x$pub$title %||% "", fragments = nrow(x$fragments),
               stringsAsFactors = FALSE)
  }))
  d[order(d$arxiv_id, d$version), , drop = FALSE]
}

annotation_text <- function(cfg, arxiv_id, version) {
  path <- annotation_text_path(cfg, arxiv_id, version)
  if (!file.exists(path)) return(NULL)
  x <- readRDS(path)
  x$index <- build_quote_index(x$fragments, as.integer(version))
  x
}

#' Новая разметка публикации
#'
#' @param pub публикация (`arxiv_id`, `version`, `title`).
#' @param annotator кто размечает.
#' @param mode `reference` (эталон) или `manual` (ручной режим хронометража).
#' @param cfg конфигурация (версия инструкции эксперта).
#' @return список разметки.
#' @export
annotation_new <- function(pub, annotator, mode = c("reference", "manual"), cfg = NULL) {
  mode <- match.arg(mode)
  list(format = ANNOTATION_FORMAT, arxiv_id = pub$arxiv_id, version = as.integer(pub$version),
       title = pub$title %||% "", annotator = annotator, mode = mode,
       instruction_version = cfg$annotation$instruction_version %||% "",
       created_at = now_utc(), finished_at = "", intervals = list(),
       publication = list(relevant = NA, topic = "", note = ""),
       methods = list(), results = list(), entities = list())
}

#' Чтение и сохранение разметки
#'
#' Разметка хранится в `annotation$dir/<mode>/<annotator>/<arxiv_id>v<версия>.json`.
#'
#' @param cfg конфигурация.
#' @param annotator,mode,arxiv_id,version ключ разметки.
#' @param a разметка.
#' @export
annotation_load <- function(cfg, annotator, mode, arxiv_id, version) {
  path <- annotation_path(cfg, annotator, mode, arxiv_id, version)
  if (!file.exists(path)) return(NULL)
  a <- from_json(paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  a$version <- as.integer(a$version)
  a
}

#' @rdname annotation_load
#' @export
annotation_save <- function(a, cfg) {
  path <- annotation_path(cfg, a$annotator, a$mode, a$arxiv_id, a$version)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  writeLines(enc2utf8(to_json(a, pretty = TRUE)), tmp, useBytes = TRUE)
  file.rename(tmp, path)
  invisible(path)
}

#' Список разметок
#'
#' @param cfg конфигурация.
#' @param mode `reference`, `manual` или `NULL` (все).
#' @return data.frame со сводкой по каждой разметке.
#' @export
annotation_list <- function(cfg, mode = NULL) {
  root <- annotation_dir(cfg)
  modes <- if (is.null(mode)) ANNOTATION_MODES else mode
  files <- unlist(lapply(modes, function(m) list.files(file.path(root, m), "\\.json$",
                                                        recursive = TRUE, full.names = TRUE)))
  if (!length(files)) {
    return(data.frame(mode = character(), annotator = character(), arxiv_id = character(),
                      version = integer(), finished = logical(), minutes = numeric(),
                      methods = integer(), results = integer(), entities = integer(),
                      stringsAsFactors = FALSE))
  }
  do.call(rbind, lapply(files, function(f) {
    a <- from_json(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
    data.frame(mode = a$mode, annotator = a$annotator, arxiv_id = a$arxiv_id,
               version = as.integer(a$version), finished = nzchar(a$finished_at %||% ""),
               minutes = annotation_minutes(a), methods = length(a$methods),
               results = length(a$results), entities = length(a$entities),
               stringsAsFactors = FALSE)
  }))
}

# Время работы -----------------------------------------------------------------

parse_utc <- function(x) as.POSIXct(x, tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")

#' Время работы над разметкой, мин
#'
#' Сумма интервалов от открытия разметки до последнего сохранения.
#'
#' @param a разметка.
#' @export
annotation_minutes <- function(a) {
  iv <- a$intervals %||% list()
  if (!length(iv)) return(0)
  s <- sum(vapply(iv, function(x) {
    d <- as.numeric(difftime(parse_utc(x$end %||% x$start), parse_utc(x$start), units = "mins"))
    if (is.na(d) || d < 0) 0 else d
  }, 0))
  round(s, 2)
}

# Открытие разметки начинает новый интервал; каждое сохранение продлевает его.
annotation_open <- function(a, now = now_utc()) {
  if (nzchar(a$finished_at %||% "")) return(a)
  a$intervals[[length(a$intervals) + 1]] <- list(start = now, end = now)
  a
}

annotation_touch <- function(a, now = now_utc()) {
  if (nzchar(a$finished_at %||% "")) return(a)
  n <- length(a$intervals)
  if (!n) return(annotation_open(a, now))
  a$intervals[[n]]$end <- now
  a
}

annotation_finish <- function(a, now = now_utc()) {
  a <- annotation_touch(a, now)
  a$finished_at <- now
  a
}

# Значения и цитаты --------------------------------------------------------------

# Цитата ищется в тексте статьи; найденная получает позицию и раздел.
# Ненайденная тоже сохраняется (found = FALSE), чтобы эксперт её исправил.
ann_evidence <- function(quotes, index, min_chars = 12) {
  quotes <- trimws(unlist(strsplit(paste(quotes %||% "", collapse = "\n"), "\n\\s*\n")))
  quotes <- quotes[nzchar(quotes)]
  ev <- list(); missing <- character()
  for (q in quotes) {
    loc <- if (is.null(index)) list(found = FALSE) else locate_quote(q, index, min_chars)
    ok <- isTRUE(loc$found)
    ev[[length(ev) + 1]] <- list(quote = q, found = ok,
                                 position = if (ok) as.integer(loc$position) else NA_integer_,
                                 section = if (ok) loc$section %||% "" else "")
    if (!ok) missing <- c(missing, q)
  }
  list(evidence = ev, missing = missing)
}

ann_quotes_text <- function(field) {
  paste(vapply(field$evidence %||% list(), function(e) e$quote %||% "", ""), collapse = "\n\n")
}

ann_next_id <- function(items, prefix) {
  ids <- vapply(items, function(x) x$element_id %||% "", "")
  n <- suppressWarnings(as.integer(sub(prefix, "", ids, fixed = TRUE)))
  paste0(prefix, max(c(0L, n), na.rm = TRUE) + 1L)
}

ann_kind_list <- function(kind) switch(EXPR = kind, M = "methods", R = "results", E = "entities")

#' Добавление или изменение элемента разметки
#'
#' @param a разметка.
#' @param kind `M` (метод), `R` (результат) или `E` (сущность).
#' @param values именованный список значений полей; для требований к
#'   нарушителю и уровня нарушителя — вложенные списки.
#' @param quotes именованный список цитат полей (несколько цитат —
#'   через пустую строку).
#' @param index индекс текста ([build_quote_index()]) для поиска цитат.
#' @param element_id изменяемый элемент или `NULL` (новый).
#' @param extra прочие свойства: `method_id` (результат), `method_ids`
#'   (сущность), `techniques` (метод).
#' @param kb справочники (нормализация сущностей и проверка техник) или `NULL`.
#' @return список: `annotation`, `element_id`, `missing` (цитаты, не
#'   найденные в тексте), `problems`.
#' @export
annotation_set_element <- function(a, kind, values, quotes = list(), index = NULL,
                                   element_id = NULL, extra = list(), kb = NULL) {
  kind <- match.arg(kind, names(ANN_FIELDS))
  key <- ann_kind_list(kind)
  items <- a[[key]] %||% list()
  id <- element_id %||% ann_next_id(items, kind)
  fields <- list(); missing <- character(); problems <- character()
  for (f in ANN_FIELDS[[kind]]) {
    v <- values[[f]]
    if (is.null(v) || (is.character(v) && !nzchar(trimws(paste(v, collapse = ""))))) next
    if (is.list(v)) v <- compact(lapply(v, function(x) if (nzchar(trimws(x %||% ""))) trimws(x)))
    if (is.list(v) && !length(v)) next
    ev <- ann_evidence(quotes[[f]], index)
    missing <- c(missing, ev$missing)
    fields[[f]] <- list(value = if (is.character(v)) trimws(v) else v,
                        evidence = ev$evidence, provenance = "reference")
  }
  el <- list(element_id = id, fields = fields)
  if (kind == "M") {
    if (!nzchar(fields$name$value %||% "")) problems <- c(problems, tr("ann.need_name"))
    tech <- toupper(trimws(unlist(strsplit(paste(extra$techniques %||% "", collapse = ","), "[,; ]+"))))
    tech <- unique(tech[nzchar(tech)])
    if (!is.null(kb$techniques)) {
      bad <- setdiff(tech, kb$techniques$external_id)
      if (length(bad)) problems <- c(problems, sprintf(tr("ann.unknown_technique"), paste(bad, collapse = ", ")))
      tech <- setdiff(tech, bad)
    }
    el$techniques <- as.list(tech)
    el$no_match <- !length(tech)
  }
  if (kind == "R") {
    el$method_id <- extra$method_id %||% ""
    if (!nzchar(fields$value$value %||% "")) problems <- c(problems, tr("ann.need_value"))
  }
  if (kind == "E") {
    el$method_ids <- as.list(unlist(extra$method_ids))
    type <- fields$type$value %||% ""
    txt <- fields$text$value %||% ""
    if (!nzchar(type) || !nzchar(txt)) problems <- c(problems, tr("ann.need_entity"))
    el$type <- type
    if (nzchar(type) && nzchar(txt)) {
      n <- normalize_entity(type, txt, kb)
      if (!isTRUE(n$valid)) problems <- c(problems, sprintf(tr("ann.bad_entity"), txt, n$reason %||% ""))
      el$kb_ref <- n$kb_ref %||% ""
      el$fields$normalized <- list(value = if (isTRUE(n$valid)) n$normalized else txt,
                                   evidence = list(), provenance = "reference")
    }
  }
  if (length(problems)) return(list(annotation = a, element_id = id, missing = missing,
                                    problems = problems))
  pos <- which(vapply(items, function(x) identical(x$element_id, id), logical(1)))
  if (length(pos)) items[[pos]] <- el else items[[length(items) + 1]] <- el
  a[[key]] <- items
  list(annotation = a, element_id = id, missing = missing, problems = character())
}

#' Проверка разметки перед завершением
#'
#' @param a разметка.
#' @return вектор сообщений (пустой — разметка завершена корректно).
#' @export
annotation_problems <- function(a) {
  p <- a$publication
  out <- character()
  if (!isTRUE(p$relevant) && !isFALSE(p$relevant)) return(tr("ann.need_relevant"))
  if (isTRUE(p$relevant)) {
    if (!nzchar(p$topic %||% "")) out <- c(out, tr("ann.need_topic"))
    if (!length(a$methods)) out <- c(out, tr("ann.need_method"))
  }
  mids <- vapply(a$methods %||% list(), function(m) m$element_id, "")
  for (r in a$results %||% list()) {
    if (!(r$method_id %||% "") %in% mids) out <- c(out, sprintf(tr("ann.need_result_method"), r$element_id))
  }
  miss <- 0L
  for (x in c(a$methods, a$results, a$entities)) for (f in x$fields) {
    miss <- miss + sum(!vapply(f$evidence %||% list(), function(e) isTRUE(e$found), logical(1)))
  }
  if (miss) out <- c(out, sprintf(tr("ann.quotes_missing"), miss))
  out
}

#' @rdname annotation_set_element
#' @export
annotation_remove_element <- function(a, element_id) {
  key <- ann_kind_list(substr(element_id, 1, 1))
  a[[key]] <- Filter(function(x) !identical(x$element_id, element_id), a[[key]] %||% list())
  if (startsWith(element_id, "M")) {
    a$results <- lapply(a$results, function(r) {
      if (identical(r$method_id, element_id)) r$method_id <- ""
      r
    })
  }
  a
}

#' Разметка в виде записи
#'
#' Приводит разметку к структуре записи системы (публикация, методы с
#' соотнесениями, результаты, сущности), чтобы эталон и записи системы
#' сравнивались одними функциями.
#'
#' @param a разметка.
#' @return запись (список с классом `arxivcti_record`).
#' @export
annotation_to_record <- function(a) {
  methods <- lapply(a$methods %||% list(), function(m) {
    m$mappings <- lapply(unlist(m$techniques), function(t) list(external_id = t,
      kb = if (grepl("^AML\\.", t)) "atlas" else "attack", provenance = "reference"))
    m
  })
  results <- lapply(a$results %||% list(), function(r) {
    r$method_ids <- if (nzchar(r$method_id %||% "")) list(r$method_id) else list()
    r
  })
  rec <- list(record_id = arxiv_key(a$arxiv_id, a$version), run_id = paste0("annotation:", a$annotator),
              publication = list(arxiv_id = a$arxiv_id, version = a$version, title = a$title,
                                 relevant = a$publication$relevant,
                                 topic = list(value = a$publication$topic %||% "")),
              methods = methods, results = results, entities = a$entities %||% list(),
              annotation = list(annotator = a$annotator, mode = a$mode,
                                minutes = annotation_minutes(a), finished_at = a$finished_at))
  class(rec) <- c("arxivcti_record", "list")
  rec
}
