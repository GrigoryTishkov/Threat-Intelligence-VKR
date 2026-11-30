# Этап 7. Формирование записи (требования Ф7, Ф8, Н3) -----------------------

value_text <- function(v) {
  if (is.null(v)) return("")
  x <- v$value
  if (is.list(x)) {
    x <- unlist(x)
    return(paste(paste0(names(x), ": ", x), collapse = "; "))
  }
  as.character(x)
}

# Поля записи для краткого содержания: "M1.description: ...".
record_field_lines <- function(methods, results) {
  lines <- character()
  for (m in methods) {
    for (f in c("method_type", "name", "description", "target", "validation_type",
                "defenses", "limitations")) {
      if (!is.null(m$fields[[f]])) {
        lines[paste0(m$element_id, ".", f)] <- value_text(m$fields[[f]])
      }
    }
  }
  for (r in results) {
    f <- r$fields
    lines[paste0(r$element_id, ".value")] <- sprintf(
      "%s = %s %s (method %s%s)", value_text(f$metric), value_text(f$value), value_text(f$unit),
      r$method_id, if (!is.null(f$conditions)) paste0("; conditions: ", value_text(f$conditions)) else "")
  }
  lines
}

#' Краткое содержание публикации (требование Ф7)
#'
#' Составляется по полям записи и проверяется через них: каждое число
#' краткого содержания должно присутствовать в полях записи или названии.
#'
#' @param ctx контекст обработки.
#' @param methods,results проверенные элементы записи.
#' @export
make_summary <- function(ctx, methods, results) {
  lines <- record_field_lines(methods, results)
  if (!length(lines)) return(NULL)
  schema <- response_schema("summary", refs = names(lines))
  msgs <- build_messages(ctx$cfg, "summary", list(
    title = ctx$pub$title, fields = paste0(names(lines), ": ", lines, collapse = "\n")))
  allowed <- num_tokens(c(lines, ctx$pub$title))
  for (attempt in 1:2) {
    r <- llm_chat(ctx$cfg, msgs, schema, "summary", max_tokens = 1200, ctx = ctx,
                  purpose = if (attempt == 1) "summary" else "summary_retry")
    if (length(r$schema_errors)) next
    extra <- setdiff(num_tokens(r$data$summary), allowed)
    if (!length(extra)) {
      return(fv(r$data$summary, "inferred",
                derived_from = unique(unlist(r$data$based_on))))
    }
    msgs <- c(msgs, list(list(role = "assistant", content = r$text),
                         list(role = "user", content = sprintf(
      "The numbers %s do not occur in the record fields. Rewrite the summary using only numbers from the fields.",
      paste(extra, collapse = ", ")))))
  }
  ctx$quote_log[[length(ctx$quote_log) + 1]] <- list(
    group = "summary", field = "summary", quote = "", found = FALSE,
    reason = "summary rejected: numbers not supported by record fields")
  NULL
}

#' Сборка записи о публикации
#'
#' @param ctx контекст обработки после этапов 2–6.
#' @return объект класса `arxivcti_record`.
#' @export
assemble_record <- function(ctx) {
  p <- ctx$pub
  v <- ctx$validated
  methods <- v$methods
  results <- v$results
  for (i in seq_along(results)) results[[i]]$element_id <- paste0("R", i)
  entities <- v$entities
  for (i in seq_along(entities)) entities[[i]]$element_id <- paste0("E", i)
  summary <- make_summary(ctx, methods, results)
  ql <- ctx$quote_log
  found <- vapply(ql, function(x) isTRUE(x$found), logical(1))
  affs <- record_affiliations(ctx)
  rec <- list(
    schema_version = ctx$cfg$versions$schema,
    record_id = arxiv_key(p$arxiv_id, p$version),
    run_id = ctx$run_id,
    created_at = now_utc(),
    publication = list(
      arxiv_id = p$arxiv_id, version = as.integer(p$version), title = p$title,
      authors = unlist(p$authors), affiliations = affs,
      abstract = p$abstract, categories = unlist(p$categories),
      primary_category = p$primary_category %||% "", published = p$published %||% "",
      updated = p$updated %||% "", doi = p$doi %||% "",
      topic = fv(ctx$screening$topic %||% "unassigned", "inferred",
                 derived_from = "abstract"),
      screening_rationale = ctx$screening$rationale %||% "",
      summary = summary,
      source = ctx$source[c("type", "sha256", "parser", "parser_version")]),
    methods = methods, results = results, entities = entities,
    checks = list(
      quotes_total = length(ql), quotes_found = sum(found),
      citation_precision = if (length(ql)) mean(found) else NA_real_,
      rejected_final = lapply(ctx$final_rejected %||% list(), function(g) {
        lapply(g, function(x) list(partial = isTRUE(x$partial), reasons = x$reasons))
      }),
      rejections = ctx$rejection_log,
      verify = ctx$verify_log, schema = ctx$schema_log),
    conditions = ctx$conditions,
    usage = usage_summary(ctx))
  class(rec) <- c("arxivcti_record", "list")
  rec
}

record_affiliations <- function(ctx) {
  out <- list()
  a <- ctx$authors
  if (!is.null(a) && nrow(a)) {
    for (i in seq_len(nrow(a))) {
      if (is.na(a$affiliation[i])) next
      out[[length(out) + 1]] <- list(name = a$name[i], affiliation = a$affiliation[i],
                                     provenance = "reported", source = ctx$source$type)
    }
  }
  meta <- ctx$pub$author_affiliations
  if (!length(out) && length(meta)) {
    for (nm in names(meta)) for (af in meta[[nm]]) {
      out[[length(out) + 1]] <- list(name = nm, affiliation = af, provenance = "reported",
                                     source = "arxiv-metadata")
    }
  }
  if (!length(out) && length(ctx$validated$affiliations)) out <- ctx$validated$affiliations
  out
}

usage_summary <- function(ctx) {
  calls <- ctx$calls
  pt <- sum(vapply(calls, function(x) x$prompt_tokens, 0))
  ct <- sum(vapply(calls, function(x) x$completion_tokens, 0))
  list(llm_calls = length(calls),
       prompt_tokens = pt, completion_tokens = ct,
       llm_ms = sum(vapply(calls, function(x) x$duration_ms, 0)),
       model_reported = unique(vapply(calls, function(x) x$model %||% "", "")),
       fingerprint = unique(vapply(calls, function(x) x$fingerprint %||% "", "")),
       reasoning_calls = sum(vapply(calls, function(x) isTRUE(x$reasoning), logical(1))),
       stages = ctx$stage_times)
}

# Местоположение фрагмента: «цитата» (P12, разд. «5.3 ...», v2).
format_evidence <- function(ev, max_quote = 160) {
  if (!length(ev)) return("")
  vapply(ev, function(e) {
    q <- truncate_chars(e$quote %||% "", max_quote)
    if (is.null(e$position)) return(paste0("\u00ab", q, "\u00bb"))
    loc <- if (nzchar(e$label %||% "") && isTRUE(e$kind %in% c("table", "caption"))) e$label
           else sprintf(tr("record.section_fmt"), e$section %||% "")
    sprintf(tr("record.evidence_fmt"), q, e$position, loc, e$version %||% "")
  }, "") |> paste(collapse = "; ")
}

prov_ru <- function(v) {
  if (is.null(v)) return("")
  x <- lab("provenance", v$provenance)
  if (!length(v$evidence) && length(v$derived_from)) {
    x <- paste0(x, tr("record.derived_from"), paste(utils::head(v$derived_from, 3), collapse = ", "),
                if (length(v$derived_from) > 3) ", ..." else "", ")")
  }
  x
}

#' Запись в виде таблицы «поле — значение — фрагмент — происхождение»
#'
#' Представление записи для проверки и для отчёта (как таблица Б.1).
#'
#' @param record запись.
#' @return data.frame со столбцами `field`, `value`, `evidence`, `provenance`.
#' @export
record_table <- function(record) {
  rows <- list()
  add <- function(field, value, evidence = "", provenance = "") {
    rows[[length(rows) + 1]] <<- data.frame(field = field, value = value,
      evidence = evidence, provenance = provenance, stringsAsFactors = FALSE)
  }
  p <- record$publication
  add(tr("record.bibliography"),
      sprintf("arXiv:%sv%s; %s; %s", p$arxiv_id, p$version, paste(p$authors, collapse = ", "),
              paste(p$categories, collapse = ", ")), tr("record.arxiv_metadata"),
      lab("provenance", "reported"))
  if (length(p$affiliations)) {
    add(tr("record.affiliations"), paste(unique(vapply(p$affiliations, function(a) a$affiliation, "")),
                                         collapse = "; "),
        paste(tr("record.source"), unique(vapply(p$affiliations, function(a) a$source %||% "", ""))[1]),
        lab("provenance", "reported"))
  }
  add(tr("record.topic"), p$topic$value, p$screening_rationale %||% "", prov_ru(p$topic))
  if (!is.null(p$summary)) add(tr("record.summary"), p$summary$value, "", prov_ru(p$summary))
  for (m in record$methods) {
    f <- m$fields
    pre <- paste0(m$element_id, ". ")
    add(paste0(pre, tr("record.method_type")), lab("method_type", f$method_type$value),
        format_evidence(f$method_type$evidence), prov_ru(f$method_type))
    for (key in c("description", "target", "attacker_requirements", "defenses", "limitations")) {
      if (!is.null(f[[key]])) add(paste0(pre, tr(paste0("record.", key))), value_text(f[[key]]),
                                  format_evidence(f[[key]]$evidence), prov_ru(f[[key]]))
    }
    if (!is.null(f$intruder_level)) {
      il <- f$intruder_level$value
      add(paste0(pre, tr("record.intruder")),
          sprintf(tr("record.intruder_fmt"), lab("intruder", il$category),
                  lab("fstec_level", il$fstec_level)), "", prov_ru(f$intruder_level))
    }
    if (!is.null(f$validation_type)) {
      add(paste0(pre, tr("record.validation_type")), lab("validation_type", f$validation_type$value),
          format_evidence(f$validation_type$evidence), prov_ru(f$validation_type))
    }
    maps <- if (length(m$mappings)) {
      paste(vapply(m$mappings, function(x) paste(x$external_id, x$name), ""), collapse = "; ")
    } else tr("record.no_match")
    mprov <- if (length(m$mappings)) paste(unique(vapply(m$mappings, function(x)
      lab("provenance", x$provenance), "")), collapse = ", ") else lab("provenance", "inferred")
    add(paste0(pre, tr("record.mapping")), maps,
        paste(vapply(m$mappings, function(x) format_evidence(x$evidence), ""), collapse = " "),
        mprov)
  }
  for (r in record$results) {
    f <- r$fields
    val <- sprintf("%s: %s %s", value_text(f$metric), value_text(f$value), value_text(f$unit))
    ctx_parts <- c(
      if (!is.null(f$conditions)) paste(tr("record.conditions"), value_text(f$conditions)),
      if (!is.null(f$evaluation)) paste(tr("record.evaluation"), value_text(f$evaluation)),
      if (!is.null(f$baseline)) paste(tr("record.baseline"), value_text(f$baseline)))
    add(sprintf(tr("record.result_fmt"), r$element_id, r$method_id),
        paste(c(val, ctx_parts, if (!isTRUE(r$context_complete)) tr("record.context_incomplete")),
              collapse = "; "),
        format_evidence(f$value$evidence), prov_ru(f$value))
  }
  if (length(record$entities)) {
    ent <- vapply(record$entities, function(e) sprintf("%s (%s, %s)", e$fields$normalized$value,
      lab("entity_type", e$type), lab("role", e$fields$role$value)), "")
    add(tr("record.entities"), paste(ent, collapse = "; "), "", tr("record.entities_provenance"))
  }
  do.call(rbind, rows)
}

#' @export
print.arxivcti_record <- function(x, ...) {
  p <- x$publication
  cat(sprintf(tr("record.print_header"), x$record_id, p$title))
  cat(sprintf(tr("record.print_counts"),
              p$topic$value, length(x$methods), length(x$results), length(x$entities)))
  cat(sprintf(tr("record.print_checks"),
              x$checks$quotes_total, x$checks$quotes_found, x$usage$llm_calls,
              x$usage$prompt_tokens, x$usage$completion_tokens))
  invisible(x)
}

#' Запись в JSON (требование Ф12)
#' @param record запись.
#' @param path путь к файлу или `NULL` (вернуть строку).
#' @export
record_to_json <- function(record, path = NULL) {
  js <- to_json(unclass(record), pretty = TRUE)
  if (is.null(path)) return(js)
  writeLines(js, path, useBytes = TRUE)
  invisible(path)
}
