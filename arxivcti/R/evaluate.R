# Оценка по эталонной разметке (подраздел 2.2, раздел 3) ---------------------
#
# Порядок работы (inst/scripts/evaluate.R):
# 1) eval_screening_sheet() — лист для разметки отбора по названиям и
#    аннотациям; эталон извлечения эксперт готовит на вкладке «Разметка»,
#    аналитик там же размечает работы в ручном режиме (хронометраж);
# 2) eval_matching_sheet() — лист сопоставления методов и результатов записи
#    системы с элементами эталона: программа предлагает пары, эксперт
#    подтверждает или исправляет (метод или результат найден, если эксперт
#    признаёт его тем же);
# 3) eval_grading_sheet() — лист оценки текстовых полей по шкале «верно,
#    частично, неверно», контекста результатов и подтверждённости значений
#    (часть набора);
# 4) eval_report() — показатели по таблицам 2.7 и 2.8 с бутстреп-интервалами
#    (таблицы 3.2–3.4) и показатели по публикациям.
# Сущности, идентификаторы, категориальные и числовые поля сравниваются
# автоматически.

EVAL_TEXT_FIELDS <- c("description", "target", "attacker_requirements", "defenses", "limitations")
EVAL_ID_TYPES <- c("vulnerability", "weakness", "file_hash", "attack_technique")
STAGE_ORDER <- c("screening", "text", "extraction", "validation", "retry", "verify", "mapping",
                 "record", "checks")

# Листы для эксперта ----------------------------------------------------------

# Чтение листа, сохранённого в Excel: UTF-8 (с BOM или без) либо Windows-1251;
# разделитель «;», «,» или табуляция.
read_sheet <- function(file) {
  raw <- readBin(file, "raw", file.info(file)$size)
  bom <- length(raw) >= 3 && all(raw[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))
  if (bom) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  if (!bom && !validUTF8(txt)) txt <- iconv(txt, "CP1251", "UTF-8")
  Encoding(txt) <- "UTF-8"
  first <- strsplit(txt, "\n", fixed = TRUE)[[1]][1]
  sep <- c(";", "\t", ",")[which.max(c(lengths(gregexpr(";", first, fixed = TRUE)),
                                        lengths(gregexpr("\t", first, fixed = TRUE)),
                                        lengths(gregexpr(",", first, fixed = TRUE))))]
  d <- utils::read.csv(text = txt, sep = sep, stringsAsFactors = FALSE, colClasses = "character",
                       check.names = FALSE, na.strings = character())
  d[] <- lapply(d, trimws)
  if ("arxiv_id" %in% names(d)) d$arxiv_id <- fix_arxiv_id(d$arxiv_id)
  d
}

# Excel может прочитать идентификатор arXiv как число и сохранить его без
# конечных нулей и с десятичной запятой: «2603.01230» → «2603,0123». Номер в
# идентификаторах с 2015 г. состоит из пяти цифр, поэтому он восстанавливается.
fix_arxiv_id <- function(x) {
  x <- sub(",", ".", x, fixed = TRUE)
  short <- grepl("^(1[5-9]|[2-9][0-9])[0-9]{2}\\.[0-9]{1,4}$", x)
  x[short] <- paste0(x[short], strrep("0", 10 - nchar(x[short])))
  x
}

# Оценка эксперта: «верно», «частично», «неверно» (также в, ч, н, 1, 0.5, 0);
# подтверждённость — «да», «нет».
grade_code <- function(x) {
  x <- tolower(trimws(x))
  out <- rep(NA_character_, length(x))
  out[x %in% c(tolower(tr("eval.correct")), substr(tolower(tr("eval.correct")), 1, 1),
               tolower(tr("eval.yes")), "1", "+", "correct", "yes")] <- "correct"
  out[x %in% c(tolower(tr("eval.partial")), substr(tolower(tr("eval.partial")), 1, 1),
               "0.5", "0,5", "~", "partial")] <- "partial"
  out[x %in% c(tolower(tr("eval.wrong")), substr(tolower(tr("eval.wrong")), 1, 1),
               tolower(tr("eval.no")), "0", "-", "wrong", "no")] <- "wrong"
  out
}

grade_label <- function(code) {
  unname(c(correct = tr("eval.correct"), partial = tr("eval.partial"),
           wrong = tr("eval.wrong"))[code])
}

#' Лист разметки отбора
#'
#' Названия и аннотации публикаций набора для разметки экспертом
#' (столбец `relevant`: «да» или «нет»; `topic` — идентификатор темы
#' профиля). Решение системы в лист не выводится.
#'
#' @param store хранилище.
#' @param set набор: data.frame со столбцами `arxiv_id` и `version`.
#' @param file путь к листу (CSV для Excel).
#' @param meta метаданные публикаций, которых нет в хранилище (`NULL` —
#'   запрос в arXiv не выполняется).
#' @export
eval_screening_sheet <- function(store, set, file, meta = NULL) {
  pubs <- store_select(store, "publications", list(arxiv_id = set$arxiv_id))
  pubs <- pubs[paste(pubs$arxiv_id, pubs$version) %in% paste(set$arxiv_id, set$version), , drop = FALSE]
  d <- data.frame(arxiv_id = pubs$arxiv_id, version = pubs$version, title = pubs$title,
                  abstract = pubs$abstract, stringsAsFactors = FALSE)
  if (!is.null(meta) && nrow(meta)) {
    extra <- meta[!(paste(meta$arxiv_id, meta$version) %in% paste(d$arxiv_id, d$version)), , drop = FALSE]
    if (nrow(extra)) d <- rbind(d, data.frame(arxiv_id = extra$arxiv_id, version = extra$version,
                                              title = extra$title, abstract = extra$abstract,
                                              stringsAsFactors = FALSE))
  }
  d <- d[order(d$arxiv_id), , drop = FALSE]
  d$relevant <- ""
  d$topic <- ""
  d$note <- ""
  write_csv_excel(d, file)
  invisible(d)
}

# Данные оценки -----------------------------------------------------------------

#' Данные для оценки набора
#'
#' Собирает по публикациям набора эталон эксперта, записи системы в
#' исходном виде (без исправлений аналитика) и после проверки, разметку в
#' ручном режиме и разметку отбора.
#'
#' @param cfg конфигурация.
#' @param store хранилище.
#' @param set набор (`arxiv_id`, `version`).
#' @param expert кто готовил эталон (имя на вкладке «Разметка»).
#' @param screening путь к заполненному листу отбора или `NULL`.
#' @return список с классом `arxivcti_eval`.
#' @export
eval_data <- function(cfg, store, set, expert, screening = NULL) {
  set <- data.frame(arxiv_id = as.character(set$arxiv_id), version = as.integer(set$version),
                    stringsAsFactors = FALSE)
  keys <- arxiv_key(set$arxiv_id, set$version)
  ref <- list(); sys <- list(); fin <- list(); man <- list()
  pubs <- store_select(store, "publications", list(arxiv_id = set$arxiv_id))
  for (i in seq_len(nrow(set))) {
    k <- keys[i]
    a <- annotation_load(cfg, expert, "reference", set$arxiv_id[i], set$version[i])
    if (!is.null(a) && nzchar(a$finished_at %||% "")) ref[[k]] <- annotation_to_record(a)
    p <- pubs[pubs$arxiv_id == set$arxiv_id[i] & pubs$version == set$version[i], , drop = FALSE]
    if (nrow(p) && p$relevant[1] == 1 && has_record(store, p$arxiv_id[1], p$run_id[1])) {
      sys[[k]] <- store_get_record(store, p$arxiv_id[1], p$version[1], original = TRUE)
      fin[[k]] <- store_get_record(store, p$arxiv_id[1], p$version[1])
    }
  }
  ml <- annotation_list(cfg, "manual")
  ml <- ml[ml$finished & arxiv_key(ml$arxiv_id, ml$version) %in% keys, , drop = FALSE]
  for (i in seq_len(nrow(ml))) {
    a <- annotation_load(cfg, ml$annotator[i], "manual", ml$arxiv_id[i], ml$version[i])
    man[[length(man) + 1]] <- annotation_to_record(a)
  }
  scr <- data.frame(arxiv_id = character(), version = integer(), relevant = logical(),
                    topic = character(), stringsAsFactors = FALSE)
  if (!is.null(screening)) {
    s <- read_sheet(screening)
    g <- grade_code(s$relevant)
    ok <- !is.na(g)
    scr <- data.frame(arxiv_id = s$arxiv_id[ok], version = as.integer(s$version[ok]),
                      relevant = g[ok] == "correct", topic = s$topic[ok] %||% "",
                      stringsAsFactors = FALSE)
  }
  # отбор по эталону извлечения — для работ, которых нет в листе отбора
  for (k in names(ref)) {
    r <- ref[[k]]$publication
    if (!(k %in% arxiv_key(scr$arxiv_id, scr$version)) && (isTRUE(r$relevant) || isFALSE(r$relevant))) {
      scr <- rbind(scr, data.frame(arxiv_id = r$arxiv_id, version = as.integer(r$version),
                                   relevant = r$relevant, topic = r$topic$value %||% "",
                                   stringsAsFactors = FALSE))
    }
  }
  structure(list(set = set, keys = keys, reference = ref, system = sys, final = fin,
                 manual = man, screening = scr, pubs = pubs, expert = expert,
                 cfg = cfg, store = store), class = "arxivcti_eval")
}

# Сопоставление элементов -------------------------------------------------------

word_set <- function(x) {
  w <- unique(strsplit(tolower(gsub("[^[:alnum:]]+", " ", paste(x, collapse = " "))), " ")[[1]])
  w[nchar(w) >= 3]
}

jaccard <- function(a, b) if (!length(a) && !length(b)) 0 else length(intersect(a, b)) / length(union(a, b))

fval <- function(el, field) {
  v <- el$fields[[field]]$value
  if (is.null(v)) return("")
  if (is.list(v)) return(paste(unlist(v), collapse = "; "))
  paste(v, collapse = "; ")
}

method_techniques <- function(m) {
  ids <- vapply(m$mappings %||% list(), function(x) x$external_id %||% "", "")
  unique(c(ids[nzchar(ids)], unlist(m$techniques)))
}

# Жадное сопоставление по убыванию сходства (предложение для эксперта).
greedy_pairs <- function(score, threshold) {
  pairs <- data.frame(i = integer(), j = integer(), score = numeric())
  if (!length(score)) return(pairs)
  s <- score
  repeat {
    if (!length(s) || all(is.na(s)) || max(s, na.rm = TRUE) < threshold) break
    ij <- which(s == max(s, na.rm = TRUE), arr.ind = TRUE)[1, ]
    pairs <- rbind(pairs, data.frame(i = ij[1], j = ij[2], score = s[ij[1], ij[2]]))
    s[ij[1], ] <- NA
    s[, ij[2]] <- NA
  }
  pairs
}

method_score <- function(s, r) {
  a <- word_set(c(fval(s, "name"), fval(s, "description")))
  b <- word_set(c(fval(r, "name"), fval(r, "description")))
  jaccard(a, b) + 0.3 * (length(intersect(method_techniques(s), method_techniques(r))) > 0)
}

result_score <- function(s, r, method_pairs) {
  same_value <- identical(result_key(fval(s, "value"), fval(s, "unit")),
                          result_key(fval(r, "value"), fval(r, "unit")))
  m <- jaccard(word_set(fval(s, "metric")), word_set(fval(r, "metric")))
  linked <- any(method_pairs$system == (s$method_id %||% "") &
                  method_pairs$reference == (unlist(r$method_ids)[1] %||% ""))
  0.5 * same_value + 0.4 * m + 0.2 * linked
}

#' Лист сопоставления элементов с эталоном
#'
#' Для каждой публикации набора — методы и результаты записи системы с
#' предложенной парой из эталона (столбец `reference_id`) и элементы
#' эталона без пары. Эксперт исправляет `reference_id` (пусто — элемент не
#' найден в эталоне).
#'
#' @param d данные [eval_data()].
#' @param file путь к листу.
#' @export
eval_matching_sheet <- function(d, file) {
  rows <- list()
  for (k in intersect(names(d$system), names(d$reference))) {
    s <- d$system[[k]]; r <- d$reference[[k]]
    p <- s$publication
    add <- function(kind, sid, stext, rid, rtext, score) {
      rows[[length(rows) + 1]] <<- data.frame(arxiv_id = p$arxiv_id, version = p$version,
        kind = kind, system_id = sid, system_text = stext, reference_id = rid,
        reference_text = rtext, score = round(score, 2), stringsAsFactors = FALSE)
    }
    mtext <- function(m) paste0(fval(m, "name"), " \u2014 ", truncate_chars(fval(m, "description"), 200),
                                if (length(method_techniques(m))) paste0(" [", paste(method_techniques(m), collapse = ", "), "]"))
    rtext <- function(x) paste(fval(x, "metric"), fval(x, "value"), fval(x, "unit"),
                               if (nzchar(fval(x, "conditions"))) paste0("(", truncate_chars(fval(x, "conditions"), 120), ")"))
    sm <- s$methods; rm <- r$methods
    sc <- if (length(sm) && length(rm)) {
      outer(seq_along(sm), seq_along(rm), Vectorize(function(i, j) method_score(sm[[i]], rm[[j]])))
    } else numeric()
    mp <- greedy_pairs(sc, 0.15)
    mpairs <- data.frame(system = vapply(sm, `[[`, "", "element_id")[mp$i],
                         reference = vapply(rm, `[[`, "", "element_id")[mp$j])
    for (i in seq_along(sm)) {
      j <- mp$j[mp$i == i]
      add("method", sm[[i]]$element_id, mtext(sm[[i]]),
          if (length(j)) rm[[j]]$element_id else "", if (length(j)) mtext(rm[[j]]) else "",
          if (length(j)) mp$score[mp$i == i] else 0)
    }
    for (j in setdiff(seq_along(rm), mp$j)) add("method", "", "", rm[[j]]$element_id, mtext(rm[[j]]), 0)
    sr <- s$results; rr <- r$results
    sc <- if (length(sr) && length(rr)) {
      outer(seq_along(sr), seq_along(rr), Vectorize(function(i, j) result_score(sr[[i]], rr[[j]], mpairs)))
    } else numeric()
    rp <- greedy_pairs(sc, 0.45)
    for (i in seq_along(sr)) {
      j <- rp$j[rp$i == i]
      add("result", sr[[i]]$element_id, rtext(sr[[i]]),
          if (length(j)) rr[[j]]$element_id else "", if (length(j)) rtext(rr[[j]]) else "",
          if (length(j)) rp$score[rp$i == i] else 0)
    }
    for (j in setdiff(seq_along(rr), rp$j)) add("result", "", "", rr[[j]]$element_id, rtext(rr[[j]]), 0)
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame()
  write_csv_excel(out, file)
  invisible(out)
}

#' Подтверждённые пары элементов
#'
#' @param file заполненный лист [eval_matching_sheet()].
#' @param d данные [eval_data()] (проверка идентификаторов).
#' @return data.frame: `key`, `kind`, `system_id`, `reference_id`.
#' @export
eval_read_matching <- function(file, d = NULL) {
  m <- read_sheet(file)
  m <- m[nzchar(m$system_id) & nzchar(m$reference_id), , drop = FALSE]
  m$key <- arxiv_key(m$arxiv_id, m$version)
  dup <- duplicated(paste(m$key, m$kind, m$reference_id))
  if (any(dup)) {
    cli::cli_warn(sprintf(tr("eval.dup_match"), paste(m$key[dup], m$reference_id[dup], collapse = ", ")))
    m <- m[!dup, , drop = FALSE]
  }
  if (!is.null(d)) {
    ok <- vapply(seq_len(nrow(m)), function(i) {
      r <- d$reference[[m$key[i]]]
      lst <- if (m$kind[i] == "method") r$methods else r$results
      m$reference_id[i] %in% vapply(lst, `[[`, "", "element_id")
    }, logical(1))
    if (any(!ok)) cli::cli_warn(sprintf(tr("eval.bad_match"), paste(m$key[!ok], m$reference_id[!ok], collapse = ", ")))
    m <- m[ok, , drop = FALSE]
  }
  m[c("key", "kind", "system_id", "reference_id")]
}

find_el <- function(lst, id) Find(function(x) identical(x$element_id, id), lst)

# Лист оценки --------------------------------------------------------------------

#' Лист оценки значений
#'
#' Для сопоставленных методов — текстовые поля (таблица 2.8) системы и
#' эталона; для сопоставленных результатов — значение (предварительная
#' оценка по правилу «совпадение значения и единицы»), условия получения и
#' способ оценки; для части публикаций — значения «сообщено авторами» с
#' цитатами для оценки подтверждённости S. Эксперт заполняет столбец `grade`.
#'
#' @param d данные [eval_data()].
#' @param matches пары [eval_read_matching()].
#' @param file путь к листу.
#' @param s_share доля публикаций для оценки S.
#' @param seed начальное значение генератора для выбора этой части.
#' @export
eval_grading_sheet <- function(d, matches, file, s_share = 0.3, seed = 2026) {
  nr <- not_reported_text(d$cfg)
  rows <- list()
  add <- function(...) rows[[length(rows) + 1]] <<- data.frame(..., stringsAsFactors = FALSE)
  hint3 <- paste(tr("eval.correct"), tr("eval.partial"), tr("eval.wrong"), sep = " / ")
  for (i in seq_len(nrow(matches))) {
    k <- matches$key[i]
    s <- d$system[[k]]; r <- d$reference[[k]]
    if (is.null(s) || is.null(r)) next
    p <- s$publication
    if (matches$kind[i] == "method") {
      se <- find_el(s$methods, matches$system_id[i]); re <- find_el(r$methods, matches$reference_id[i])
      for (f in EVAL_TEXT_FIELDS) {
        sv <- fval(se, f); rv <- fval(re, f)
        s_none <- !nzchar(sv) || identical(sv, nr)
        pre <- if (s_none && !nzchar(rv)) tr("eval.correct") else ""
        add(arxiv_id = p$arxiv_id, version = p$version, check = "field", kind = "method",
            system_id = se$element_id, reference_id = re$element_id, field = f,
            system_value = if (nzchar(sv)) sv else nr, reference_value = if (nzchar(rv)) rv else nr,
            quotes = "", grade = pre, hint = hint3)
      }
    } else {
      se <- find_el(s$results, matches$system_id[i]); re <- find_el(r$results, matches$reference_id[i])
      same <- identical(result_key(fval(se, "value"), fval(se, "unit")),
                        result_key(fval(re, "value"), fval(re, "unit")))
      for (f in c("value", "conditions", "evaluation")) {
        sv <- if (f == "value") paste(fval(se, "value"), fval(se, "unit")) else fval(se, f)
        rv <- if (f == "value") paste(fval(re, "value"), fval(re, "unit")) else fval(re, f)
        add(arxiv_id = p$arxiv_id, version = p$version, check = "field", kind = "result",
            system_id = se$element_id, reference_id = re$element_id, field = f,
            system_value = sv, reference_value = rv, quotes = "",
            grade = if (f == "value") if (same) tr("eval.correct") else tr("eval.wrong") else "",
            hint = hint3)
      }
    }
  }
  # подтверждённость значений «сообщено авторами» (S) — на части набора
  ks <- names(d$system)
  set.seed(seed)
  sub <- if (length(ks)) sort(sample(ks, max(1, round(length(ks) * s_share)))) else character()
  for (k in sub) {
    s <- d$system[[k]]
    p <- s$publication
    els <- c(list(list(element_id = "P", fields = list(summary = p$summary))),
             s$methods, s$results, s$entities)
    for (el in els) for (f in names(el$fields)) {
      x <- el$fields[[f]]
      if (!identical(x$provenance, "reported") || !length(x$evidence)) next
      q <- paste(vapply(x$evidence, function(e) e$quote %||% "", ""), collapse = " | ")
      add(arxiv_id = p$arxiv_id, version = p$version, check = "supported",
          kind = substr(el$element_id, 1, 1), system_id = el$element_id, reference_id = "",
          field = f, system_value = fval(el, f), reference_value = "", quotes = q, grade = "",
          hint = paste(tr("eval.yes"), tr("eval.no"), sep = " / "))
    }
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame()
  write_csv_excel(out, file)
  invisible(out)
}

#' Оценки эксперта из листа оценки
#'
#' @param file заполненный лист [eval_grading_sheet()].
#' @return data.frame листа со столбцом `code` (`correct`, `partial`,
#'   `wrong`; пусто — не оценено).
#' @export
eval_read_grades <- function(file) {
  g <- read_sheet(file)
  g$key <- arxiv_key(g$arxiv_id, g$version)
  g$code <- grade_code(g$grade)
  g
}

# Показатели ----------------------------------------------------------------------

# Бутстреп-интервал отношения сумм по публикациям.
boot_ratio <- function(num, den, n_boot = 2000, conf = 0.95, seed = 2026) {
  keep <- den > 0
  num <- num[keep]; den <- den[keep]
  if (!length(den)) return(c(value = NA_real_, lower = NA_real_, upper = NA_real_, n = 0))
  set.seed(seed)
  b <- replicate(n_boot, {
    i <- sample.int(length(den), replace = TRUE)
    sum(num[i]) / sum(den[i])
  })
  a <- (1 - conf) / 2
  c(value = sum(num) / sum(den), lower = stats::quantile(b, a, names = FALSE),
    upper = stats::quantile(b, 1 - a, names = FALSE), n = sum(den))
}

metric_row <- function(group, metric, x, n = NA, note = "") {
  if (is.data.frame(x)) {
    return(data.frame(group = group, metric = trimws(paste(metric, x$metric)), value = x$value,
                      lower = x$lower, upper = x$upper, n = n, note = note, stringsAsFactors = FALSE))
  }
  data.frame(group = group, metric = metric, value = unname(x[["value"]] %||% x[1]),
             lower = unname(x[["lower"]] %||% NA_real_), upper = unname(x[["upper"]] %||% NA_real_),
             n = if (!is.na(n)) n else unname(x[["n"]] %||% NA_real_), note = note,
             stringsAsFactors = FALSE)
}

entity_keys <- function(rec, types = NULL) {
  es <- rec$entities %||% list()
  # Программные продукты, только упомянутые в тексте, в эталон не вносятся
  # (инструкция эксперта, п. 5.2), поэтому не сравниваются и в записи системы.
  es <- Filter(function(e) !(identical(e$type, "software") && identical(fval(e, "role"), "mention")), es)
  if (!is.null(types)) es <- Filter(function(e) (e$type %||% "") %in% types, es)
  unique(vapply(es, function(e) paste(e$type, e$fields$normalized$value %||% fval(e, "text")), ""))
}

record_techniques <- function(rec) unique(unlist(lapply(rec$methods %||% list(), method_techniques)))

# TP, FP, FN по публикациям для множеств, полученных функцией f(record).
set_prf_counts <- function(sys, ref, keys, f) {
  do.call(rbind, lapply(keys, function(k) {
    s <- if (is.null(sys[[k]])) character() else f(sys[[k]])
    r <- if (is.null(ref[[k]])) character() else f(ref[[k]])
    data.frame(key = k, tp = length(intersect(s, r)), fp = length(setdiff(s, r)),
               fn = length(setdiff(r, s)))
  }))
}

# Сопоставимые значения записи для сравнения с эталоном (без темы: тема
# оценивается при отборе).
quality_values <- function(rec) {
  v <- comparable_values(rec)
  v[!startsWith(v, "topic ")]
}

multiset_counts <- function(a, b) {
  ta <- table(a); tb <- table(b)
  keys <- union(names(ta), names(tb))
  ca <- as.numeric(ta[keys]); ca[is.na(ca)] <- 0
  cb <- as.numeric(tb[keys]); cb[is.na(cb)] <- 0
  m <- sum(pmin(ca, cb))
  c(tp = m, fp = sum(ca) - m, fn = sum(cb) - m)
}

#' Прогоны публикации с готовой записью
#'
#' @param store хранилище.
#' @param arxiv_id,version публикация.
#' @return идентификаторы прогонов в порядке завершения.
#' @export
record_runs <- function(store, arxiv_id, version) {
  log <- store_select(store, "processing_log", list(arxiv_id = arxiv_id), final = FALSE)
  log <- log[log$version == version & log$stage == "record" & log$state == "done", , drop = FALSE]
  log <- log[order(log$ts), , drop = FALSE]
  unique(log$run_id)
}

#' Обработка суточного потока (требование Н1)
#'
#' Публикации группируются по дате сбора (UTC); для каждой даты — число
#' собранных и отобранных публикаций и время от первого сбора до последней
#' готовой записи.
#'
#' @param store хранилище.
#' @param ids идентификаторы публикаций (или `NULL` — все).
#' @param interval_h интервал между объявлениями arXiv, ч.
#' @export
daily_flow <- function(store, ids = NULL, interval_h = 24) {
  log <- store_select(store, "processing_log", if (length(ids)) list(arxiv_id = ids) else list(),
                      final = FALSE)
  col <- log[log$stage == "collect" & log$state == "done", , drop = FALSE]
  if (!nrow(col)) return(data.frame())
  rec <- log[log$stage == "record" & log$state == "done", , drop = FALSE]
  scr <- log[log$stage == "screening" & log$state == "done", , drop = FALSE]
  col$day <- substr(col$ts, 1, 10)
  do.call(rbind, lapply(split(col, col$day), function(d) {
    r <- rec[rec$run_id %in% d$run_id, , drop = FALSE]
    start <- parse_utc(min(d$ts))
    end <- if (nrow(r)) parse_utc(max(r$ts)) else start
    span <- as.numeric(difftime(end, start, units = "hours"))
    data.frame(day = d$day[1], collected = length(unique(d$run_id)),
               screened = sum(scr$run_id %in% d$run_id), records = length(unique(r$run_id)),
               hours = round(span, 2), within_interval = span < interval_h,
               stringsAsFactors = FALSE)
  }))
}

# Время проверки записи аналитиком, мин (журнал, событие review).
review_minutes <- function(store, ids) {
  log <- store_select(store, "processing_log", list(arxiv_id = ids), final = FALSE)
  log <- log[log$stage == "review" & log$state == "done", , drop = FALSE]
  if (!nrow(log)) return(data.frame(key = character(), analyst = character(), minutes = numeric()))
  log$key <- arxiv_key(log$arxiv_id, log$version)
  a <- stats::aggregate(duration_ms ~ key + message, data = log, FUN = sum)
  data.frame(key = a$key, analyst = a$message, minutes = a$duration_ms / 60000,
             stringsAsFactors = FALSE)
}

#' Показатели по эталонной разметке (таблицы 3.2–3.4)
#'
#' @param d данные [eval_data()].
#' @param matches пары [eval_read_matching()] или `NULL`.
#' @param grades оценки [eval_read_grades()] или `NULL`.
#' @param out_dir каталог отчёта (`NULL` — не сохранять).
#' @param delta допуск по качеству при проверке гипотезы (доля F1).
#' @param n_boot число бутстреп-выборок.
#' @param seed начальное значение генератора.
#' @return список таблиц: `quality`, `time`, `flow`, `labor`, `by_publication`,
#'   `confusion`, `hypothesis`.
#' @export
eval_report <- function(d, matches = NULL, grades = NULL, out_dir = NULL, delta = 0.05,
                        n_boot = 2000, seed = 2026) {
  keys <- intersect(d$keys, names(d$reference))
  ext <- intersect(keys, names(d$system))         # публикации с записью системы и эталоном
  q <- list()
  # (2.1)-(2.3) отбор: по публикациям, где есть решение системы и эталон
  sc <- d$screening
  sc$key <- arxiv_key(sc$arxiv_id, sc$version)
  pubs <- d$pubs
  pubs$key <- arxiv_key(pubs$arxiv_id, pubs$version)
  pubs$decision <- screening_decision(pubs)   # решение отбора, а не признак «есть запись»
  pending <- pubs$key[startsWith(pubs$screening_rationale, SCREENING_PENDING)]
  sc <- sc[sc$key %in% c(pubs$key[!is.na(pubs$decision)], pending), , drop = FALSE]
  if (nrow(sc)) {
    pred <- pubs$decision[match(sc$key, pubs$key)]
    if (any(sc$key %in% pending)) {
      resolved <- !(sc$key %in% pending)
      q[[length(q) + 1]] <- metric_row("screening", "automatic_coverage",
        boot_ratio(as.numeric(resolved), rep(1, nrow(sc)), n_boot, seed = seed), n = nrow(sc))
      pred[!resolved] <- FALSE  # до экспертной проверки статья не вошла в автоматический список
    }
    cnt <- data.frame(tp = as.integer(pred & sc$relevant), fp = as.integer(pred & !sc$relevant),
                      fn = as.integer(!pred & sc$relevant))
    q[[length(q) + 1]] <- metric_row("screening", "", prf_bootstrap(cnt, n_boot, seed = seed), n = nrow(sc))
    rel <- sc$relevant & pred & nzchar(sc$topic)
    if (any(rel)) {
      st <- pubs$topic_category[match(sc$key[rel], pubs$key)]
      q[[length(q) + 1]] <- metric_row("screening", "topic_accuracy",
        boot_ratio(as.numeric(st == sc$topic[rel]), rep(1, sum(rel)), n_boot, seed = seed))
    }
  }
  # методы и результаты — по парам, подтверждённым экспертом
  conf <- list()
  if (!is.null(matches) && length(ext)) {
    for (kind in c("method", "result")) {
      cnt <- do.call(rbind, lapply(ext, function(k) {
        ns <- length(if (kind == "method") d$system[[k]]$methods else d$system[[k]]$results)
        nr <- length(if (kind == "method") d$reference[[k]]$methods else d$reference[[k]]$results)
        tp <- sum(matches$key == k & matches$kind == kind)
        data.frame(key = k, tp = tp, fp = ns - tp, fn = nr - tp)
      }))
      q[[length(q) + 1]] <- metric_row(paste0(kind, "s"), "", prf_bootstrap(cnt, n_boot, seed = seed),
                                       n = sum(cnt$tp + cnt$fn))
    }
    # категориальные поля сопоставленных методов
    mm <- matches[matches$kind == "method" & matches$key %in% ext, , drop = FALSE]
    for (f in c("method_type", "validation_type")) {
      sv <- vapply(seq_len(nrow(mm)), function(i) fval(find_el(d$system[[mm$key[i]]]$methods, mm$system_id[i]), f), "")
      rv <- vapply(seq_len(nrow(mm)), function(i) fval(find_el(d$reference[[mm$key[i]]]$methods, mm$reference_id[i]), f), "")
      ok <- nzchar(rv)
      if (any(ok)) {
        ca <- categorical_agreement(sv[ok], rv[ok])
        conf[[f]] <- ca$confusion
        q[[length(q) + 1]] <- metric_row("categorical", f, boot_ratio(as.numeric(sv[ok] == rv[ok]),
                                                                      rep(1, sum(ok)), n_boot, seed = seed))
      }
    }
    # «соответствие не установлено»: система не указала техник — верно, если их нет и в эталоне
    nm <- vapply(seq_len(nrow(mm)), function(i) {
      s <- find_el(d$system[[mm$key[i]]]$methods, mm$system_id[i])
      r <- find_el(d$reference[[mm$key[i]]]$methods, mm$reference_id[i])
      if (length(method_techniques(s))) NA else !length(method_techniques(r))
    }, logical(1))
    if (any(!is.na(nm))) {
      q[[length(q) + 1]] <- metric_row("mapping", "no_match_correct",
        boot_ratio(as.numeric(nm[!is.na(nm)]), rep(1, sum(!is.na(nm))), n_boot, seed = seed))
    }
  }
  # сущности (тип и нормализованное значение), идентификаторы, техники
  if (length(ext)) {
    for (g in list(list("entities", NULL), list("identifiers", EVAL_ID_TYPES))) {
      cnt <- set_prf_counts(d$system, d$reference, ext, function(r) entity_keys(r, g[[2]]))
      q[[length(q) + 1]] <- metric_row(g[[1]], "", prf_bootstrap(cnt, n_boot, seed = seed),
                                       n = sum(cnt$tp + cnt$fn))
    }
    cnt <- set_prf_counts(d$system, d$reference, ext, record_techniques)
    q[[length(q) + 1]] <- metric_row("mapping", "", prf_bootstrap(cnt, n_boot, seed = seed),
                                     n = sum(cnt$tp + cnt$fn))
    # роль сопоставленных сущностей
    roles <- do.call(rbind, lapply(ext, function(k) {
      s <- d$system[[k]]$entities; r <- d$reference[[k]]$entities
      rk <- vapply(r, function(e) paste(e$type, e$fields$normalized$value), "")
      do.call(rbind, lapply(s, function(e) {
        j <- match(paste(e$type, e$fields$normalized$value), rk)
        if (is.na(j)) return(NULL)
        data.frame(key = k, system = fval(e, "role"), reference = fval(r[[j]], "role"))
      }))
    }))
    if (!is.null(roles) && nrow(roles)) {
      conf$role <- categorical_agreement(roles$system, roles$reference)$confusion
      q[[length(q) + 1]] <- metric_row("categorical", "role", boot_ratio(
        as.numeric(roles$system == roles$reference), rep(1, nrow(roles)), n_boot, seed = seed))
    }
  }
  # оценки эксперта: числовые значения, K, текстовые поля, S
  if (!is.null(grades) && nrow(grades)) {
    gf <- grades[grades$check == "field" & !is.na(grades$code), , drop = FALSE]
    gr <- gf[gf$kind == "result", , drop = FALSE]
    if (nrow(gr)) {
      w <- stats::reshape(gr[c("key", "system_id", "field", "code")], idvar = c("key", "system_id"),
                          timevar = "field", direction = "wide")
      for (cc in c("code.value", "code.conditions", "code.evaluation")) if (is.null(w[[cc]])) w[[cc]] <- NA
      v_ok <- w$code.value %in% "correct"
      q[[length(q) + 1]] <- metric_row("results", "value_correct", boot_ratio(as.numeric(v_ok),
                                       rep(1, nrow(w)), n_boot, seed = seed))
      full <- v_ok & w$code.conditions %in% "correct" & w$code.evaluation %in% "correct"
      kk <- tapply(full, w$key, sum); kd <- tapply(v_ok, w$key, sum)
      q[[length(q) + 1]] <- metric_row("results", "K", boot_ratio(as.numeric(kk), as.numeric(kd),
                                                                  n_boot, seed = seed))
    }
    gm <- gf[gf$kind == "method", , drop = FALSE]
    for (f in c(EVAL_TEXT_FIELDS, "all")) {
      x <- if (f == "all") gm else gm[gm$field == f, , drop = FALSE]
      if (!nrow(x)) next
      for (cd in c("correct", "partial", "wrong")) {
        q[[length(q) + 1]] <- metric_row("text", paste(f, cd),
          boot_ratio(as.numeric(tapply(x$code == cd, x$key, sum)), as.numeric(table(x$key)),
                     n_boot, seed = seed))
      }
    }
    gs <- grades[grades$check == "supported" & !is.na(grades$code), , drop = FALSE]
    if (nrow(gs)) {
      q[[length(q) + 1]] <- metric_row("support", "S", boot_ratio(
        as.numeric(tapply(gs$code == "correct", gs$key, sum)), as.numeric(table(gs$key)),
        n_boot, seed = seed))
    }
  }
  # C — по журналу проверки цитат текущих прогонов
  ids <- unique(d$set$arxiv_id)
  cpp <- do.call(rbind, lapply(ids, function(id) {
    cp <- citation_precision(d$store, id)
    data.frame(found = cp$found, total = cp$total)
  }))
  q[[length(q) + 1]] <- metric_row("support", "C", boot_ratio(cpp$found, cpp$total, n_boot, seed = seed))
  # U — по двум последним прогонам публикаций, обработанных повторно
  st <- do.call(rbind, lapply(seq_len(nrow(d$set)), function(i) {
    runs <- record_runs(d$store, d$set$arxiv_id[i], d$set$version[i])
    if (length(runs) < 2) return(NULL)
    a <- store_get_record(d$store, d$set$arxiv_id[i], d$set$version[i], runs[length(runs) - 1], original = TRUE)
    b <- store_get_record(d$store, d$set$arxiv_id[i], d$set$version[i], runs[length(runs)], original = TRUE)
    s <- stability(a, b)
    data.frame(key = d$keys[i], matched = s$matched, total = s$total)
  }))
  if (!is.null(st) && nrow(st)) {
    q[[length(q) + 1]] <- metric_row("stability", "U", boot_ratio(st$matched, st$total, n_boot, seed = seed))
  }
  quality <- do.call(rbind, q)
  quality$label <- vapply(trimws(paste(quality$group, quality$metric)), eval_label, "", USE.NAMES = FALSE)

  # Таблица 3.3: время обработки и суточный поток
  time <- processing_time_stats(d$store, ids)
  tok <- processing_tokens(d$store, ids)
  flow <- daily_flow(d$store)

  # Таблица 3.4: трудозатраты и качество итоговых записей
  # Оба режима измеряются на одних и тех же публикациях: время ручного режима —
  # время подготовки эталона (его фиксирует форма разметки), время с системой —
  # время проверки записи (журнал). Записи ручного режима — повторная разметка
  # части набора: по ним считается качество ручной записи (F1_manual).
  man <- d$manual
  mk <- vapply(man, function(r) r$record_id, "")
  tr_min <- data.frame(key = names(d$reference),
                       minutes = vapply(d$reference, function(r) as.numeric(r$annotation$minutes %||% 0), 0),
                       stringsAsFactors = FALSE)
  tr_min <- tr_min[tr_min$minutes > 0, , drop = FALSE]
  ts_min <- review_minutes(d$store, ids)
  ts_min <- ts_min[ts_min$key %in% d$keys, , drop = FALSE]
  both <- intersect(unique(tr_min$key), unique(ts_min$key))
  t_r <- tapply(tr_min$minutes, tr_min$key, mean)[both]
  t_s <- tapply(ts_min$minutes, ts_min$key, mean)[both]
  labor <- list()
  if (length(both)) {
    e <- boot_ratio(as.numeric(t_r - t_s), as.numeric(t_r), n_boot, seed = seed)
    labor[[1]] <- data.frame(metric = c("T_manual_median", "T_system_median", "E_pooled", "E_median"),
      value = c(stats::median(t_r), stats::median(t_s), 100 * e[["value"]],
                stats::median(time_reduction(t_r, t_s))),
      lower = c(NA, NA, 100 * e[["lower"]], NA), upper = c(NA, NA, 100 * e[["upper"]], NA),
      n = length(both), stringsAsFactors = FALSE)
  }
  qual_counts <- function(recs, rk) {
    do.call(rbind, lapply(seq_along(recs), function(i) {
      r <- d$reference[[rk[i]]]
      if (is.null(r)) return(NULL)
      cc <- multiset_counts(quality_values(recs[[i]]), quality_values(r))
      data.frame(key = rk[i], tp = cc[["tp"]], fp = cc[["fp"]], fn = cc[["fn"]])
    }))
  }
  fq <- qual_counts(d$final[ext], ext)
  mq <- qual_counts(man, mk)
  sq <- qual_counts(d$system[ext], ext)
  qrow <- function(x, name) if (!is.null(x) && nrow(x)) {
    b <- prf_bootstrap(x, n_boot, seed = seed)
    data.frame(metric = paste0("F1_", name), value = b$value[3], lower = b$lower[3],
               upper = b$upper[3], n = nrow(x))
  }
  labor <- c(labor, list(qrow(sq, "system_raw"), qrow(fq, "system_reviewed"), qrow(mq, "manual")))
  cs <- corrected_share(d$store, ids)
  labor[[length(labor) + 1]] <- data.frame(metric = "corrected_share", value = cs$share,
                                           lower = NA, upper = NA, n = cs$total)
  labor <- do.call(rbind, Filter(Negate(is.null), labor))
  labor$label <- vapply(labor$metric, function(m) eval_label(paste("labor", m)), "")
  hyp <- NULL
  if (!is.null(fq) && !is.null(mq) && length(both)) {
    f_sys <- labor$value[labor$metric == "F1_system_reviewed"]
    f_man <- labor$value[labor$metric == "F1_manual"]
    hyp <- data.frame(time_lower = stats::median(t_s) < stats::median(t_r),
                      quality_not_lower = f_sys >= f_man - delta, delta = delta,
                      confirmed = stats::median(t_s) < stats::median(t_r) && f_sys >= f_man - delta)
  }

  # Показатели по публикациям (приложение)
  byp <- do.call(rbind, lapply(d$keys, function(k) {
    cnt <- function(f) {
      x <- set_prf_counts(d$system, d$reference, k, f)
      if (is.null(d$system[[k]]) || is.null(d$reference[[k]])) NA_character_
      else sprintf("%d/%d/%d", x$tp, x$fp, x$fn)
    }
    mcount <- function(kind) {
      if (is.null(matches) || is.null(d$system[[k]]) || is.null(d$reference[[k]])) return(NA_character_)
      tp <- sum(matches$key == k & matches$kind == kind)
      ns <- length(if (kind == "method") d$system[[k]]$methods else d$system[[k]]$results)
      nr <- length(if (kind == "method") d$reference[[k]]$methods else d$reference[[k]]$results)
      sprintf("%d/%d/%d", tp, ns - tp, nr - tp)
    }
    p <- pubs[pubs$key == k, , drop = FALSE]
    srow <- sc[sc$key == k, , drop = FALSE]
    data.frame(publication = k,
               relevant_reference = if (nrow(srow)) srow$relevant[1] else NA,
               relevant_system = if (nrow(p)) p$decision[1] else NA,
               methods = mcount("method"), results = mcount("result"),
               entities = cnt(function(r) entity_keys(r)),
               techniques = cnt(record_techniques),
               t_manual = if (k %in% names(t_r)) round(t_r[[k]], 1) else NA,
               t_system = if (k %in% names(t_s)) round(t_s[[k]], 1) else NA,
               E = if (k %in% names(t_r)) round(time_reduction(t_r[[k]], t_s[[k]]), 1) else NA,
               stringsAsFactors = FALSE)
  }))

  res <- list(quality = quality, time = time, tokens = tok, flow = flow, labor = labor,
              by_publication = byp, confusion = conf, hypothesis = hyp)
  if (!is.null(out_dir)) eval_write_report(res, out_dir, d)
  invisible(res)
}

eval_label <- function(key) {
  key <- trimws(key)
  x <- tr_map("eval_metric")
  if (key %in% names(x)) x[[key]] else key
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "\u2014", formatC(x, format = "f", digits = digits, decimal.mark = ","))
}

md_table <- function(d) {
  d[] <- lapply(d, function(x) trimws(as.character(x)))
  hdr <- paste0("| ", paste(names(d), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|")
  rows <- apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  c(hdr, sep, rows)
}

eval_write_report <- function(res, out_dir, d) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv_excel(res$quality, file.path(out_dir, "table_3_2_quality.csv"))
  if (nrow(res$time)) write_csv_excel(res$time, file.path(out_dir, "table_3_3_time.csv"))
  if (nrow(res$flow)) write_csv_excel(res$flow, file.path(out_dir, "table_3_3_daily_flow.csv"))
  if (nrow(res$tokens)) write_csv_excel(res$tokens, file.path(out_dir, "tokens_by_publication.csv"))
  write_csv_excel(res$labor, file.path(out_dir, "table_3_4_labor.csv"))
  write_csv_excel(res$by_publication, file.path(out_dir, "by_publication.csv"))
  for (f in names(res$confusion)) {
    write_csv_excel(as.data.frame.matrix(res$confusion[[f]]), file.path(out_dir, paste0("confusion_", f, ".csv")))
  }
  ci <- function(v, l, u, digits = 2) ifelse(is.na(l), fmt_num(v, digits),
                                              paste0(fmt_num(v, digits), " [", fmt_num(l, digits), "; ",
                                                     fmt_num(u, digits), "]"))
  q <- res$quality
  lines <- c(sprintf(tr("eval.report_title"), d$expert, format(Sys.time(), "%d.%m.%Y %H:%M")), "",
             sprintf(tr("eval.report_sets"), nrow(d$set), length(d$reference), length(d$system),
                     nrow(d$screening), length(d$manual)), "",
             paste("##", tr("eval.t32")), "",
             md_table(data.frame(q$label, ci(q$value, q$lower, q$upper), fmt_num(q$n, 0),
                                 check.names = FALSE) |> stats::setNames(c(tr("eval.col_metric"),
                                 tr("eval.col_value"), tr("eval.col_n")))), "")
  if (nrow(res$time)) {
    t <- res$time
    t <- t[order(match(t$stage, c(STAGE_ORDER, "total per publication"))), , drop = FALSE]
    lines <- c(lines, paste("##", tr("eval.t33")), "",
               md_table(stats::setNames(data.frame(
                 vapply(t$stage, function(s) lab("stage", s), ""), t$n, fmt_num(t$median_s, 1),
                 fmt_num(t$p90_s, 1), t$prompt_tokens, t$completion_tokens),
                 c(tr("eval.col_stage"), tr("eval.col_n"), tr("eval.col_median"), tr("eval.col_p90"),
                   tr("eval.col_prompt"), tr("eval.col_completion")))), "")
  }
  if (nrow(res$flow)) {
    f <- res$flow
    lines <- c(lines, sprintf(tr("eval.flow"), nrow(f), stats::median(f$collected),
                              fmt_num(max(f$hours), 1), sum(f$within_interval), nrow(f)), "")
  }
  l <- res$labor
  lines <- c(lines, paste("##", tr("eval.t34")), "",
             md_table(stats::setNames(data.frame(l$label, ci(l$value, l$lower, l$upper), fmt_num(l$n, 0)),
                                      c(tr("eval.col_metric"), tr("eval.col_value"), tr("eval.col_n")))), "")
  if (!is.null(res$hypothesis)) {
    h <- res$hypothesis
    lines <- c(lines, sprintf(tr("eval.hypothesis"), fmt_num(h$delta, 2),
                              if (h$time_lower) tr("eval.yes") else tr("eval.no"),
                              if (h$quality_not_lower) tr("eval.yes") else tr("eval.no"),
                              if (h$confirmed) tr("eval.confirmed") else tr("eval.not_confirmed")), "")
  }
  writeLines(enc2utf8(lines), file.path(out_dir, "report.md"), useBytes = TRUE)
  invisible(out_dir)
}

#' Согласованность двух экспертов (каппа Коэна)
#'
#' Сравнивает эталонную разметку двух экспертов на общих публикациях (если
#' имена совпадают — эталон и повторную разметку того же эксперта в ручном
#' режиме): отбор
#' и тема (каппа Коэна), роль сущностей, совпавших по типу и
#' нормализованному значению (каппа), множества идентификаторов и техник
#' (F1).
#'
#' @param cfg конфигурация.
#' @param a,b имена экспертов.
#' @param set набор (`arxiv_id`, `version`) или `NULL` — все общие разметки.
#' @export
reference_agreement <- function(cfg, a, b, set = NULL) {
  # один и тот же эксперт: эталон сравнивается с его повторной разметкой (ручной режим)
  mode_b <- if (identical(a, b)) "manual" else "reference"
  la <- annotation_list(cfg, "reference"); la <- la[la$annotator == a & la$finished, , drop = FALSE]
  lb <- annotation_list(cfg, mode_b); lb <- lb[lb$annotator == b & lb$finished, , drop = FALSE]
  common <- intersect(arxiv_key(la$arxiv_id, la$version), arxiv_key(lb$arxiv_id, lb$version))
  if (!is.null(set)) common <- intersect(common, arxiv_key(set$arxiv_id, set$version))
  if (!length(common)) return(data.frame())
  load2 <- function(who, mode) stats::setNames(lapply(common, function(k) {
    id <- sub("v[0-9]+$", "", k); v <- as.integer(sub("^.*v", "", k))
    annotation_to_record(annotation_load(cfg, who, mode, id, v))
  }), common)
  ra <- load2(a, "reference"); rb <- load2(b, mode_b)
  rel <- function(r) if (isTRUE(r$publication$relevant)) "yes" else "no"
  out <- list()
  ka <- cohen_kappa(vapply(ra, rel, ""), vapply(rb, rel, ""))
  out[[1]] <- data.frame(metric = "relevance_kappa", value = ka$kappa, n = length(common),
                         note = ka$interpretation)
  both <- common[vapply(ra, rel, "") == "yes" & vapply(rb, rel, "") == "yes"]
  if (length(both)) {
    kt <- cohen_kappa(vapply(ra[both], function(r) r$publication$topic$value %||% "", ""),
                      vapply(rb[both], function(r) r$publication$topic$value %||% "", ""))
    out[[2]] <- data.frame(metric = "topic_kappa", value = kt$kappa, n = length(both),
                           note = kt$interpretation)
  }
  roles <- do.call(rbind, lapply(common, function(k) {
    ea <- ra[[k]]$entities; eb <- rb[[k]]$entities
    kb <- vapply(eb, function(e) paste(e$type, e$fields$normalized$value), "")
    do.call(rbind, lapply(ea, function(e) {
      j <- match(paste(e$type, e$fields$normalized$value), kb)
      if (is.na(j)) NULL else data.frame(a = fval(e, "role"), b = fval(eb[[j]], "role"))
    }))
  }))
  if (!is.null(roles) && nrow(roles)) {
    kr <- cohen_kappa(roles$a, roles$b)
    out[[3]] <- data.frame(metric = "role_kappa", value = kr$kappa, n = nrow(roles),
                           note = kr$interpretation)
  }
  for (g in list(list("identifiers_f1", function(r) entity_keys(r, EVAL_ID_TYPES)),
                 list("techniques_f1", record_techniques), list("entities_f1", function(r) entity_keys(r)))) {
    cnt <- set_prf_counts(ra, rb, common, g[[2]])
    out[[length(out) + 1]] <- data.frame(metric = g[[1]], value = prf(sum(cnt$tp), sum(cnt$fp), sum(cnt$fn))$F1,
                                         n = sum(cnt$tp + cnt$fn), note = "")
  }
  res <- do.call(rbind, out)
  res$label <- vapply(paste("agreement", res$metric), eval_label, "")
  res
}
