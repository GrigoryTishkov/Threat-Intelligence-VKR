# Этап 2. Отбор и тематическая категоризация (требование Ф2) ----------------
#
# Решение принимается по аннотации из метаданных, без загрузки полного
# текста: модель получает описание профиля и аннотацию и возвращает решение
# о соответствии, тематическую категорию и краткое обоснование.

#' Отбор публикации по профилю
#'
#' @param cfg конфигурация.
#' @param pub публикация (строка метаданных arXiv в виде списка).
#' @param profile профиль информационных потребностей.
#' @param ctx контекст обработки (для учёта токенов) или `NULL`.
#' @return список `relevant`, `topic`, `rationale`, `schema_ok`. В структурированном
#'   режиме поле `assessment` содержит оценки. Значение `NA` при `schema_ok = TRUE`
#'   означает, что применимость или подтверждение требуют ручной проверки.
#' @export
screen_publication <- function(cfg, pub, profile, ctx = NULL) {
  topics <- profile_topic_ids(profile)
  schema <- response_schema("screening", topics = topics)
  vars <- list(
    profile = profile_text(profile), title = pub$title,
    categories = paste(unlist(pub$categories), collapse = ", "),
    abstract = pub$abstract)
  structured <- isTRUE(cfg$screening$structured)
  scope <- match.arg(cfg$screening$structured_scope %||% "all", c("all", "after_rejection", "topic_then_scope"))
  if (structured && scope == "all") return(screen_structured(cfg, pub, topics, vars, ctx))
  msgs <- build_messages(cfg, "screening", vars)
  r <- llm_chat(cfg, msgs, schema, "screening", max_tokens = 400, ctx = ctx,
                purpose = "screening")
  if (length(r$schema_errors)) {
    # Повтор с указанием причины; при повторной ошибке публикация не теряется,
    # а передаётся аналитику с пометкой (решение "требует внимания").
    msgs[[length(msgs) + 1]] <- list(role = "assistant", content = r$text)
    msgs[[length(msgs) + 1]] <- list(role = "user", content = paste(
      "The answer does not follow the schema:", paste(r$schema_errors, collapse = "; ")))
    r <- llm_chat(cfg, msgs, schema, "screening", max_tokens = 400, ctx = ctx,
                  purpose = "screening_retry")
  }
  if (length(r$schema_errors)) {
    return(list(relevant = NA, topic = "unassigned",
                rationale = paste("schema errors:", paste(r$schema_errors, collapse = "; ")),
                schema_ok = FALSE))
  }
  d <- r$data
  if (isFALSE(d$relevant) && length(topics) &&
      !isFALSE(cfg$screening$review_negatives)) {
    # Независимый запрос по той же аннотации. Для изменения решения нужны
    # действующая тема и проверяемая выдержка из названия или аннотации.
    review <- llm_chat(cfg, build_messages(cfg, "screening_review", vars),
                       response_schema("screening_review", topics = topics),
                       "screening_review", max_tokens = 500, ctx = ctx,
                       purpose = "screening_review")
    if (length(review$schema_errors)) {
      return(list(relevant = NA, topic = "unassigned", schema_ok = FALSE,
                  rationale = paste("screening review:", paste(review$schema_errors, collapse = "; "))))
    }
    candidate <- review$data
    if (candidate$topic %in% topics) {
      excerpt <- squish(candidate$excerpt)
      source <- squish(c(pub$title, pub$abstract))
      if (nchar(excerpt) >= 12L && any(grepl(excerpt, source, fixed = TRUE))) {
        d <- list(relevant = TRUE, topic = candidate$topic,
                  rationale = paste(candidate$rationale, excerpt, sep = " — "))
      }
    }
  }
  topic <- d$topic
  if (isTRUE(d$relevant) && identical(topic, "none")) topic <- "unassigned"
  if (isFALSE(d$relevant)) topic <- "none"
  if (structured && length(topics) && isFALSE(d$relevant)) {
    extra <- if (scope == "topic_then_scope") screen_topic_scope(cfg, pub, profile, vars, ctx) else
      screen_structured(cfg, pub, topics, vars, ctx, repeat_negative = FALSE)
    extra$assessment <- c(list(previous_screening = d), extra$assessment)
    return(resolve_screening_addition(extra, cfg$screening$review_additions))
  }
  list(relevant = isTRUE(d$relevant), topic = topic, rationale = d$rationale,
       schema_ok = TRUE)
}

resolve_screening_addition <- function(extra, require_review) {
  if (isTRUE(extra$relevant) && isTRUE(require_review)) {
    extra$assessment$proposed_topic <- extra$topic
    extra$relevant <- NA
    extra$topic <- "unassigned"
    extra$rationale <- paste(tr("msg.screening_conflict"), extra$rationale)
  }
  extra
}

screening_excerpt_found <- function(quote, pub) {
  q <- squish(quote)
  nchar(q) >= 12L && any(grepl(q, squish(c(pub$title, pub$abstract)), fixed = TRUE), na.rm = TRUE)
}

screen_topic_scope <- function(cfg, pub, profile, vars, ctx) {
  topics <- profile_topic_ids(profile)
  vars$topics <- paste(profile_topic_lines(profile), collapse = "\n")
  first <- screening_request(cfg, "screening_topic", vars, response_schema("screening_review", topics = topics), ctx)
  assessment <- list(screening_topic = first$data)
  result <- function(value, reason, ok = TRUE, topic = if (isFALSE(value)) "none" else "unassigned") {
    list(relevant = value, rationale = reason, schema_ok = ok, topic = topic, assessment = assessment)
  }
  if (length(first$schema_errors)) return(result(NA, paste(first$schema_errors, collapse = "; "), FALSE))
  candidate <- first$data
  if (candidate$topic == "none") return(result(FALSE, candidate$rationale))
  if (!screening_excerpt_found(candidate$excerpt, pub)) {
    return(result(NA, paste(tr("msg.screening_evidence_unverified"), candidate$rationale)))
  }
  vars$candidate <- candidate$topic
  vars$excerpt <- candidate$excerpt
  schema <- response_schema("screening_scope", assets = as.character(unlist(profile$systems)))
  second <- screening_request(cfg, "screening_scope", vars, schema, ctx)
  assessment$screening_scope <- second$data
  if (length(second$schema_errors)) return(result(NA, paste(second$schema_errors, collapse = "; "), FALSE))
  d <- second$data
  if (d$applicability == "excluded") return(result(FALSE, d$rationale))
  if (d$applicability == "unclear") return(result(NA, d$rationale))
  if (d$profile_asset == "none" || !nzchar(trimws(d$profile_asset)) || !screening_excerpt_found(d$target_quote, pub)) {
    return(result(NA, paste(tr("msg.screening_evidence_unverified"), d$rationale)))
  }
  result(TRUE, d$rationale, topic = candidate$topic)
}

screening_request <- function(cfg, name, vars, schema, ctx, purpose = name) {
  messages <- build_messages(cfg, name, vars)
  r <- llm_chat(cfg, messages, schema, name, max_tokens = 750, ctx = ctx, purpose = purpose)
  if (!length(r$schema_errors)) return(r)
  messages <- c(messages, list(list(role = "assistant", content = r$text),
                               list(role = "user", content = paste(
    "Return the complete JSON object. Fix:", paste(r$schema_errors, collapse = "; ")))))
  llm_chat(cfg, messages, schema, name, max_tokens = 750, ctx = ctx, purpose = paste0(purpose, "_retry"))
}

screen_structured <- function(cfg, pub, topics, vars, ctx,
                              repeat_negative = !isFALSE(cfg$screening$review_negatives)) {
  vars$rubric <- render_template(prompt_template("screening_rubric"), list(language = lang_name(cfg)))
  complete <- function(d) {
    d$topic %in% topics && d$security_contribution != "none" &&
      nzchar(trimws(d$target_system)) && d$applicability %in% c("direct", "transferable") &&
      !nzchar(trimws(d$exclusion)) && screening_excerpt_found(d$contribution_quote, pub) &&
      screening_excerpt_found(d$target_quote, pub)
  }
  passes <- list(screening_structured = "screening")
  if (length(topics) && repeat_negative) {
    passes$screening_structured_review <- "screening_review"
  }
  assessment <- list()
  result <- function(relevant, topic, rationale, schema_ok = TRUE) {
    list(relevant = relevant, topic = topic, rationale = rationale,
         schema_ok = schema_ok, assessment = assessment)
  }
  schema <- response_schema("screening_structured", topics = topics)
  for (name in names(passes)) {
    purpose <- passes[[name]]
    r <- screening_request(cfg, name, vars, schema, ctx, purpose)
    if (length(r$schema_errors)) {
      return(result(NA, "unassigned", paste(r$schema_errors, collapse = "; "), FALSE))
    }
    d <- r$data
    assessment[[name]] <- d
    if (d$decision == "include" && complete(d)) {
      return(result(TRUE, d$topic, d$rationale))
    }
  }
  if (d$decision == "exclude") return(result(FALSE, "none", d$rationale))
  reason <- if (d$decision == "include") {
    paste(tr("msg.screening_evidence_unverified"), d$rationale)
  } else d$rationale
  result(NA, "unassigned", reason)
}
