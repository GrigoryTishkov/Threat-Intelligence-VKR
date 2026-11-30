# Этап 5. Программная проверка (подразделы 2.1, 2.2; таблица 2.6) ----------
#
# Проверяются: соответствие ответа JSON-схеме (llm.R), наличие каждой цитаты
# в тексте публикации после нормализации пробелов и переносов, наличие
# извлечённого числа в цитате, формат и существование идентификаторов.
# Значения, не прошедшие проверку, возвращаются модели с указанием причины;
# значение, повторно не прошедшее проверку, в запись не включается.

PROVENANCE <- c(reported = "reported", inferred = "inferred", analyst = "analyst")

#' Нормализация текста для поиска цитат
#'
#' Приводит текст публикации и цитату к общему виду: Unicode NFKC (лигатуры,
#' неразрывные пробелы), удаление мягких переносов и переносов слов в конце
#' строк, единые кавычки, удаление дефисов, разделителей ячеек таблиц `|` и
#' числовых ссылок в квадратных скобках, сжатие пробелов, нижний регистр.
#'
#' @param x символьный вектор.
#' @export
norm_match <- function(x) {
  x <- stringi::stri_trans_nfkc(x)
  x <- gsub("\u00AD", "", x, fixed = TRUE)
  x <- gsub("[\u2010-\u2015\u2212-]\\s*\n\\s*", "", x, perl = TRUE)
  x <- gsub("[\u2018\u2019\u201A\u201B\u2032`]", "'", x, perl = TRUE)
  x <- gsub("[\u201C\u201D\u201E\u201F\u2033\u00AB\u00BB]", "\"", x, perl = TRUE)
  x <- gsub("[\u2010-\u2015\u2212-]", "", x, perl = TRUE)
  # \u0440\u0430\u0437\u0434\u0435\u043b\u0438\u0442\u0435\u043b\u044c \u044f\u0447\u0435\u0435\u043a \u0442\u0430\u0431\u043b\u0438\u0446\u044b: \u043c\u043e\u0434\u0435\u043b\u044c \u0446\u0438\u0442\u0438\u0440\u0443\u0435\u0442 \u0441\u0442\u0440\u043e\u043a\u0443 \u0442\u0430\u0431\u043b\u0438\u0446\u044b \u0438 \u0447\u0435\u0440\u0435\u0437 \u043f\u0440\u043e\u0431\u0435\u043b\u044b
  x <- gsub("|", " ", x, fixed = TRUE)
  x <- gsub("\\[[0-9,;\\s]+\\]", " ", x, perl = TRUE)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  x <- gsub(" ([.,;:)])", "\\1", x, perl = TRUE)
  x <- gsub("\\( ", "(", x, perl = TRUE)
  tolower(trimws(x))
}

strip_quote_edges <- function(q) {
  gsub("^[\\s\"'.,;:]+|[\\s\"'.,;:]+$", "", q, perl = TRUE)
}

#' Индекс текста публикации для поиска цитат
#'
#' @param fragments фрагменты публикации ([prepare_text()]).
#' @param version версия публикации.
#' @export
build_quote_index <- function(fragments, version = NA) {
  keys <- norm_match(fragments$text)
  list(text = paste(keys, collapse = " "),
       starts = cumsum(c(1L, nchar(keys) + 1L))[seq_along(keys)],
       fragments = fragments, version = version)
}

#' Поиск цитаты в тексте публикации
#'
#' Цитата ищется дословно после нормализации [norm_match()]. Многоточие
#' внутри цитаты разделяет её на части, которые должны встречаться в тексте
#' в том же порядке на расстоянии не более 1500 символов.
#'
#' @param quote цитата.
#' @param index индекс [build_quote_index()].
#' @param min_chars минимальная длина цитаты после нормализации.
#' @return список: `found`, `reason`, при успехе — местоположение
#'   (`version`, `position`, `section`, `section_type`, `kind`, `label`,
#'   `offset`) и сама цитата.
#' @export
locate_quote <- function(quote, index, min_chars = 12) {
  q <- quote %||% ""
  if (!nzchar(trimws(q))) return(list(found = FALSE, reason = "quote is empty"))
  parts <- strsplit(stringi::stri_trans_nfkc(q), "\\[?\\.\\.\\.\\]?")[[1]]
  parts <- strip_quote_edges(norm_match(parts))
  parts <- parts[nchar(parts) >= 3]
  if (!length(parts) || sum(nchar(parts)) < min_chars) {
    return(list(found = FALSE, reason = "quote is too short to be checked"))
  }
  from <- 1L
  first <- NA_integer_
  for (p in parts) {
    hay <- substring(index$text, from)
    loc <- stringi::stri_locate_first_fixed(hay, p)[1, 1]
    if (is.na(loc)) {
      return(list(found = FALSE, reason = "quote not found verbatim in the publication text"))
    }
    abs <- from + loc - 1L
    if (is.na(first)) first <- abs
    if (abs - first > 1500) return(list(found = FALSE, reason = "quote parts are too far apart"))
    from <- abs + nchar(p)
  }
  i <- findInterval(first, index$starts)
  f <- index$fragments[i, ]
  list(found = TRUE, reason = NULL, quote = q, version = index$version,
       position = f$position, section = f$section, section_type = f$section_type,
       kind = f$kind, label = f$label, offset = first - index$starts[i],
       match = if (length(parts) > 1) "ellipsis" else "exact")
}

# Числа в строке: разделители тысяч удаляются, дробная часть — точка.
num_tokens <- function(x) {
  x <- stringi::stri_trans_nfkc(paste(x, collapse = " "))
  x <- gsub("(?<=\\d)[,\u2009\u202F](?=\\d{3}(?!\\d))", "", x, perl = TRUE)
  m <- regmatches(x, gregexpr("\\d+(?:\\.\\d+)?", x))[[1]]
  unique(as.numeric(m))
}

#' Проверка наличия числа в цитате
#'
#' @param value извлечённое значение (например "86.7" или "8.80").
#' @param quote цитата.
#' @return `TRUE`, если каждое число значения присутствует в цитате.
#' @export
number_in_quote <- function(value, quote) {
  v <- num_tokens(value)
  if (!length(v)) return(TRUE)
  q <- num_tokens(quote)
  all(vapply(v, function(z) any(abs(q - z) < 1e-9), logical(1)))
}

# Значение поля с происхождением и подтверждением (рисунок 2.1).
fv <- function(value, provenance, evidence = list(), derived_from = character()) {
  list(value = value, provenance = provenance, evidence = evidence,
       derived_from = as.character(derived_from))
}

# Проверка набора цитат; ведётся журнал для показателя точности
# цитирования C (подраздел 2.2).
check_quotes <- function(ctx, quotes, group, field) {
  quotes <- unique(unlist(quotes))
  quotes <- quotes[nzchar(trimws(quotes))]
  found <- list()
  missing <- character()
  for (q in quotes) {
    loc <- locate_quote(q, ctx$qindex, ctx$cfg$validation$min_quote_chars %||% 12)
    ctx$quote_log[[length(ctx$quote_log) + 1]] <- list(
      group = group, field = field, quote = q, found = isTRUE(loc$found),
      reason = loc$reason %||% "")
    if (isTRUE(loc$found)) found[[length(found) + 1]] <- loc[c(
      "quote", "version", "position", "section", "section_type", "kind", "label", "offset")]
    else missing <- c(missing, sprintf("'%s': %s", truncate_chars(q, 80), loc$reason))
  }
  list(evidence = found, missing = missing)
}

not_reported_text <- function(cfg) if (identical(cfg$lang, "en")) "not stated by the authors" else tr("not_reported")

frag_refs <- function(positions) paste0("P", positions)

# Проверка группы "methods" -------------------------------------------------
validate_methods <- function(ctx, items) {
  acc <- list(); rej <- list()
  for (it in items) {
    reasons <- character()
    d <- check_quotes(ctx, it$description$quote, "methods", "description")
    if (!length(d$evidence) || !nzchar(trimws(it$description$value %||% ""))) {
      rej[[length(rej) + 1]] <- list(item = it, reasons = c(
        paste("description.quote", d$missing), if (!length(d$missing)) "description is empty"))
      next
    }
    id <- it$method_id
    fields <- list(
      description = fv(it$description$value, "reported", d$evidence),
      name = fv(it$name, "inferred", derived_from = paste0(id, ".description")))
    t <- check_quotes(ctx, it$target$quote, "methods", "target")
    if (length(t$evidence) && nzchar(it$target$value)) {
      fields$target <- fv(it$target$value, "reported", t$evidence)
    } else if (nzchar(it$target$value %||% "")) {
      reasons <- c(reasons, paste("target.quote", t$missing))
    }
    mt <- check_quotes(ctx, it$method_type$quote, "methods", "method_type")
    fields$method_type <- fv(it$method_type$value, "inferred", mt$evidence,
                             derived_from = paste0(id, ".description"))
    acc[[length(acc) + 1]] <- list(element_id = id, fields = fields)
    if (length(reasons)) rej[[length(rej) + 1]] <- list(item = it, reasons = reasons, partial = TRUE)
  }
  list(accepted = acc, rejected = rej)
}

# Проверка групп "threat" и "limits" (поля методов) -------------------------
validate_method_fields <- function(ctx, items, group, positions) {
  acc <- list(); rej <- list()
  nr <- not_reported_text(ctx$cfg)
  for (it in items) {
    id <- it$method_id
    if (!(id %in% ctx$method_ids)) next
    fields <- list(); reasons <- character()
    if (group == "threat") {
      a <- it$attacker
      txt <- c(access = a$access, knowledge = a$knowledge, resources = a$resources)
      txt <- txt[nzchar(trimws(txt))]
      if (length(txt)) {
        q <- check_quotes(ctx, a$quotes, group, "attacker_requirements")
        if (isTRUE(a$stated_by_authors) && !length(q$evidence)) {
          reasons <- c(reasons, paste("attacker.quotes", q$missing %||% "no quote"))
        } else {
          prov <- if (isTRUE(a$stated_by_authors)) "reported" else "inferred"
          fields$attacker_requirements <- fv(as.list(txt), prov, q$evidence,
            derived_from = if (prov == "inferred") paste0(id, ".description"))
          fields$intruder_level <- fv(list(category = a$intruder_category,
                                           fstec_level = a$fstec_level), "inferred",
                                      derived_from = paste0(id, ".attacker_requirements"))
        }
      }
      blk <- check_reported_block(ctx, it$defenses, "defenses", group, positions, nr)
      fields <- c(fields, blk$fields)
      reasons <- c(reasons, blk$reasons)
    } else {
      blk <- check_reported_block(ctx, it$limitations, "limitations", group, positions, nr)
      fields <- c(fields, blk$fields)
      reasons <- c(reasons, blk$reasons)
      vt <- check_quotes(ctx, it$validation_type$quote, group, "validation_type")
      fields$validation_type <- fv(it$validation_type$value, "inferred", vt$evidence,
                                   derived_from = paste0(id, ".description"))
    }
    acc[[length(acc) + 1]] <- list(element_id = id, fields = fields)
    if (length(reasons)) rej[[length(rej) + 1]] <- list(item = it, reasons = reasons, partial = TRUE)
  }
  list(accepted = acc, rejected = rej)
}

# Блок {reported, value, quotes}: отсутствие сведений фиксируется явно
# (значение «не указаны авторами», выведено системой по просмотренным
# фрагментам), чтобы его нельзя было спутать с пропуском при извлечении.
check_reported_block <- function(ctx, b, field, group, positions, nr) {
  out <- list()
  reasons <- character()
  if (isTRUE(b$reported) && nzchar(trimws(b$value %||% ""))) {
    q <- check_quotes(ctx, b$quotes, group, field)
    if (length(q$evidence)) {
      out[[field]] <- fv(b$value, "reported", q$evidence)
    } else {
      reasons <- paste0(field, ".quotes ", q$missing %||% "no quote")
    }
  } else {
    out[[field]] <- fv(nr, "inferred", derived_from = frag_refs(positions))
    out[[field]]$not_reported <- TRUE
  }
  list(fields = out, reasons = reasons)
}

# Проверка группы "results" -------------------------------------------------
# Для табличного значения ищем обе целые строки в одной таблице.
# Это различает одинаковые строки данных в таблицах с разными заголовками.
table_result_evidence <- function(ctx, row, header, column, value) {
  headings <- trimws(stringi::stri_split_fixed(header, "|")[[1L]])
  cells <- trimws(stringi::stri_split_fixed(row, "|")[[1L]])
  pos <- which(headings == trimws(column))
  if (!nzchar(trimws(column)) || length(pos) != 1L || length(headings) != length(cells) ||
      !nzchar(cells[pos]) || !number_in_quote(value, cells[pos])) return(list())
  fr <- ctx$fragments
  matches <- list()
  for (i in which(fr$kind == "table")) {
    lines <- strsplit(fr$text[i], "\n", fixed = TRUE)[[1]]
    headers <- which(squish(lines) == squish(header))
    rows <- which(squish(lines) == squish(row))
    for (j in rows) {
      above <- headers[headers < j]
      if (!length(above) || identical(squish(header), squish(row))) next
      ev <- lapply(c(j, utils::tail(above, 1L)), function(k) {
        preceding <- paste(utils::head(lines, k - 1L), collapse = " ")
        list(quote = lines[k], version = ctx$qindex$version,
             position = fr$position[i], section = fr$section[i],
             section_type = fr$section_type[i], kind = "table", label = fr$label[i],
             offset = if (k == 1L) 0L else nchar(norm_match(preceding)) + 1L)
      })
      ev[[2L]]$column_header <- column
      matches[[length(matches) + 1L]] <- ev
    }
  }
  if (length(matches) == 1L) matches[[1L]] else list()
}

validate_results <- function(ctx, items) {
  acc <- list(); rej <- list()
  for (it in items) {
    if (!(it$method_id %in% ctx$method_ids)) next
    reasons <- character()
    q <- check_quotes(ctx, it$quote, "results", "value")
    header <- trimws(it$header_quote %||% "")
    if (nzchar(header)) {
      check_quotes(ctx, header, "results", "header_quote")
      q$evidence <- table_result_evidence(ctx, it$quote, header, it$column_header %||% "", it$value)
      if (!length(q$evidence)) {
        rej[[length(rej) + 1L]] <- list(item = it, reasons =
          "Copy the header row, selected column heading and matching data row from one table, or cite explanatory prose.")
        next
      }
    } else if (!is.null(it$header_quote) && length(q$evidence) &&
               identical(q$evidence[[1L]]$kind, "table")) {
      fragment <- ctx$fragments$text[match(q$evidence[[1L]]$position, ctx$fragments$position)]
      lines <- strsplit(fragment, "\n", fixed = TRUE)[[1L]]
      cited_lines <- lines[grepl(norm_match(it$quote), norm_match(lines), fixed = TRUE)]
      multivalue <- function(line) {
        cells <- strsplit(line, "|", fixed = TRUE)[[1L]]
        sum(grepl("[0-9]", cells)) > 1L
      }
      if (any(vapply(cited_lines, multivalue, logical(1)))) {
        rej[[length(rej) + 1L]] <- list(item = it, reasons =
          "A multi-value table row requires its column header or explanatory prose.")
        next
      }
    }
    if (!length(q$evidence)) {
      rej[[length(rej) + 1]] <- list(item = it, reasons = paste("quote", q$missing %||% "no quote"))
      next
    }
    if (!number_in_quote(it$value, it$quote)) {
      rej[[length(rej) + 1]] <- list(item = it, reasons = sprintf(
        "value '%s' does not occur in its quote", it$value))
      next
    }
    fields <- list(metric = fv(it$metric, "reported", q$evidence),
                   value = fv(it$value, "reported", q$evidence),
                   unit = fv(it$unit, "reported", q$evidence))
    for (ctxf in c("conditions", "evaluation", "baseline")) {
      b <- it[[ctxf]]
      if (!nzchar(trimws(b$value %||% ""))) next
      cq <- check_quotes(ctx, b$quote, "results", ctxf)
      if (length(cq$evidence)) fields[[ctxf]] <- fv(b$value, "reported", cq$evidence)
      else reasons <- c(reasons, paste0(ctxf, ".quote ", cq$missing %||% "no quote"))
    }
    complete <- all(c("conditions", "evaluation") %in% names(fields))
    if (!complete && !isFALSE(ctx$cfg$validation$require_result_context)) {
      # значение показателя сохраняется только вместе с условиями получения и
      # способом оценки: без них результат отклоняется и запрашивается повторно
      miss <- setdiff(c("conditions", "evaluation"), names(fields))
      rej[[length(rej) + 1]] <- list(item = it, reasons = unique(c(reasons, sprintf(
        "%s is required: give it with a verbatim quote from the text (e.g. from the experimental setup)",
        miss))))
      next
    }
    el <- list(method_id = it$method_id, fields = fields, context_complete = complete)
    el$doubtful <- q$evidence[[1]]$section_type %in% c("related_work", "background")
    acc[[length(acc) + 1]] <- el
    if (length(reasons)) rej[[length(rej) + 1]] <- list(item = it, reasons = reasons, partial = TRUE)
  }
  list(accepted = acc, rejected = rej)
}

# Проверка группы "entities" ------------------------------------------------
validate_entities <- function(ctx, items) {
  acc <- list(); rej <- list()
  for (it in items) {
    q <- check_quotes(ctx, it$quote, "entities", "text")
    reasons <- character()
    if (!length(q$evidence)) reasons <- paste("quote", q$missing %||% "no quote")
    else if (!grepl(norm_match(it$text), norm_match(it$quote), fixed = TRUE)) {
      reasons <- sprintf("entity '%s' does not occur in its quote", it$text)
    }
    n <- normalize_entity(it$type, it$text, ctx$kb)
    if (!isTRUE(n$valid)) reasons <- c(reasons, n$reason)
    if (length(reasons)) {
      rej[[length(rej) + 1]] <- list(item = it, reasons = reasons)
      next
    }
    mids <- intersect(unlist(it$method_ids), ctx$method_ids)
    acc[[length(acc) + 1]] <- list(
      type = it$type, method_ids = mids, kb_ref = n$kb_ref,
      fields = list(
        text = fv(it$text, "reported", q$evidence),
        type = fv(it$type, "inferred", derived_from = "text"),
        role = fv(it$role, "inferred", derived_from = "text"),
        normalized = fv(n$normalized, "inferred", derived_from = "text")),
      doubtful = identical(it$role, "object") &&
        q$evidence[[1]]$section_type %in% c("related_work", "background"))
  }
  list(accepted = acc, rejected = rej)
}

validate_affiliations <- function(ctx, items) {
  acc <- list()
  for (it in items) {
    q <- check_quotes(ctx, it$quote, "affiliations", "affiliation")
    if (!length(q$evidence)) next
    for (a in unlist(it$affiliations)) {
      acc[[length(acc) + 1]] <- list(name = it$name, affiliation = a,
                                     provenance = "reported", source = "text",
                                     evidence = q$evidence)
    }
  }
  list(accepted = acc, rejected = list())
}

#' Проверка ответа модели по группе полей
#'
#' @param ctx контекст обработки.
#' @param group группа полей.
#' @param items элементы ответа модели.
#' @param positions позиции фрагментов, переданных модели.
#' @return список `accepted` и `rejected` (элементы с причинами отклонения).
#' @export
validate_group <- function(ctx, group, items, positions = integer()) {
  switch(group,
    methods = validate_methods(ctx, items),
    threat = , limits = validate_method_fields(ctx, items, group, positions),
    results = validate_results(ctx, items),
    entities = validate_entities(ctx, items),
    affiliations = validate_affiliations(ctx, items),
    cli::cli_abort(tr("msg.unknown_group")))
}

# Объединение результатов первого и повторного запросов --------------------
merge_validated <- function(group, old, new) {
  if (group %in% c("methods", "threat", "limits")) {
    for (n in new) {
      i <- which(vapply(old, function(o) identical(o$element_id, n$element_id), logical(1)))
      if (length(i)) {
        miss <- setdiff(names(n$fields), names(old[[i[1]]]$fields))
        old[[i[1]]]$fields[miss] <- n$fields[miss]
        # значение "не указаны" заменяется сообщённым авторами
        for (f in intersect(names(n$fields), names(old[[i[1]]]$fields))) {
          if (isTRUE(old[[i[1]]]$fields[[f]]$not_reported) &&
              identical(n$fields[[f]]$provenance, "reported")) {
            old[[i[1]]]$fields[[f]] <- n$fields[[f]]
          }
        }
      } else old[[length(old) + 1]] <- n
    }
    return(old)
  }
  key <- switch(group,
    results = function(e) paste(e$method_id, e$fields$metric$value, e$fields$value$value,
                                e$fields$unit$value, e$fields$value$evidence[[1]]$position,
                                e$fields$value$evidence[[1]]$quote),
    entities = function(e) paste(e$type, e$fields$normalized$value),
    function(e) to_json(e))
  keys <- vapply(old, key, "")
  for (n in new) {
    k <- key(n)
    i <- match(k, keys)
    if (is.na(i)) {
      old[[length(old) + 1]] <- n
      keys <- c(keys, k)
    } else if (length(n$fields) > length(old[[i]]$fields)) {
      old[[i]] <- n
    }
  }
  old
}
