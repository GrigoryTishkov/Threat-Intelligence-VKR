# Этап 4. Извлечение сведений по JSON-схеме (требование Ф4) -----------------
#
# Извлечение выполняется по группам полей: методы; требования к нарушителю и
# меры защиты; результаты с условиями; ограничения и тип проверки;
# упоминаемые сущности. Для каждой группы модели передаются только
# относящиеся к ней фрагменты (retrieval.R).

EXTRACTION_GROUPS <- c("methods", "threat", "results", "limits", "entities")

group_items <- function(group, data) {
  switch(group,
    methods = data$methods, threat = data$items, results = data$results,
    limits = data$items, entities = data$entities, affiliations = data$authors,
    list()) %||% list()
}

methods_brief <- function(methods) {
  if (!length(methods)) return("(none)")
  vapply(methods, function(m) {
    if (!is.null(m$fields)) {
      sprintf("%s (%s): %s - %s", m$element_id, m$fields$method_type$value %||% "",
              m$fields$name$value %||% "", m$fields$description$value)
    } else {
      sprintf("%s (%s): %s - %s", m$method_id, m$method_type$value %||% "", m$name %||% "",
              m$description$value %||% "")
    }
  }, "") |> paste(collapse = "\n")
}

group_vars <- function(ctx, group, positions) {
  p <- ctx$pub
  vars <- list(arxiv_id = arxiv_key(p$arxiv_id, p$version), title = p$title,
               fragments = format_fragments(ctx$fragments, positions),
               methods = methods_brief(ctx$methods_for_prompt %||% list()))
  if (group == "entities") {
    ids <- ctx$identifiers
    vars$identifiers <- if (!is.null(ids) && nrow(ids)) paste(unique(ids$text), collapse = ", ") else "(none)"
  }
  if (group == "affiliations") vars$authors <- paste(unlist(p$authors), collapse = ", ")
  vars
}

#' Запрос к модели по группе полей
#'
#' @param ctx контекст обработки.
#' @param group группа полей.
#' @param rejected отклонённые элементы для повторного запроса (или `NULL`).
#' @return список: `items`, `text` (ответ модели), `positions`,
#'   `schema_errors`.
#' @export
run_group <- function(ctx, group, rejected = NULL) {
  positions <- ctx$positions[[group]] %||% select_fragments(ctx, group)
  ctx$positions[[group]] <- positions
  schema <- response_schema(group, method_ids = ctx$method_ids)
  msgs <- build_messages(ctx$cfg, group, group_vars(ctx, group, positions))
  purpose <- group
  if (!is.null(rejected)) {
    prev <- ctx$raw[[group]]$text %||% "{}"
    msgs <- c(msgs, list(
      list(role = "assistant", content = prev),
      list(role = "user", content = render_template(prompt_template("retry"), list(
        rejected = format_rejected(rejected))))))
    purpose <- paste0(group, "_retry")
  }
  max_tokens <- GROUP_SPECS[[group]]$max_tokens %||% ctx$cfg$llm$max_tokens
  r <- llm_chat(ctx$cfg, msgs, schema, group, max_tokens = max_tokens, ctx = ctx,
                purpose = purpose)
  if (length(r$schema_errors)) {
    # ответ, не соответствующий схеме, отклоняется; повтор с указанием причины
    fix <- paste("The answer does not conform to the JSON schema:",
                 paste(utils::head(r$schema_errors, 10), collapse = "; "),
                 "Return a corrected JSON object.")
    if (identical(r$finish_reason, "length")) {
      # ответ обрезан по длине: повтор с большим пределом в пределах контекста
      # и просьбой сократить ответ, иначе он обрежется снова
      free <- (ctx$cfg$llm$context_length %||% 16384) - r$usage$prompt - 256
      max_tokens <- max(max_tokens, min(2 * max_tokens, free))
      fix <- paste("Your previous answer was cut off at the length limit and was not valid JSON.",
                   "Return a complete JSON object with fewer items: keep the most important",
                   "ones and quote only the necessary part of each sentence or table row.")
      last <- length(msgs)
      msgs[[last]]$content <- paste0(msgs[[last]]$content, "\n\n", fix)
    } else {
      msgs <- c(msgs, list(list(role = "assistant", content = r$text),
                           list(role = "user", content = fix)))
    }
    r <- llm_chat(ctx$cfg, msgs, schema, group, max_tokens = max_tokens, ctx = ctx,
                  purpose = paste0(purpose, "_schema"))
  }
  ok <- !length(r$schema_errors)
  ctx$schema_log[[length(ctx$schema_log) + 1]] <- list(group = purpose, schema_ok = ok)
  list(items = if (ok) group_items(group, r$data) else list(), text = r$text,
       positions = positions, schema_errors = r$schema_errors)
}

format_rejected <- function(rejected) {
  vapply(rejected, function(x) {
    paste0(to_json(x$item), "\nReasons: ", paste(x$reasons, collapse = "; "))
  }, "") |> paste(collapse = "\n\n")
}

#' Извлечение сведений по всем группам полей (этап 4)
#'
#' @param ctx контекст обработки.
#' @export
extract_all <- function(ctx) {
  ctx$raw <- list()
  ctx$method_ids <- character()
  ctx$identifiers <- find_identifiers(ctx$fragments)
  ctx$raw$methods <- run_group(ctx, "methods")
  ctx$methods_for_prompt <- ctx$raw$methods$items
  ctx$method_ids <- vapply(ctx$raw$methods$items, function(m) m$method_id, "")
  for (g in setdiff(EXTRACTION_GROUPS, "methods")) {
    if (!length(ctx$method_ids) && g != "entities") next
    ctx$raw[[g]] <- run_group(ctx, g)
  }
  if (needs_affiliations(ctx)) ctx$raw$affiliations <- run_group(ctx, "affiliations")
  invisible(ctx$raw)
}

needs_affiliations <- function(ctx) {
  a <- ctx$authors
  is.null(a) || !nrow(a) || all(is.na(a$affiliation))
}

#' Уточняющий запрос для сомнительного значения
#'
#' Модель проверяет, подтверждается ли значение фрагментом (как в методе
#' ChatExtract): используется для результатов и объектов исследования,
#' цитаты которых найдены в обзоре литературы или в разделе предпосылок.
#'
#' @param ctx контекст обработки.
#' @param question вопрос.
#' @param value проверяемое значение.
#' @param evidence местоположение подтверждающего фрагмента.
#' @return `TRUE`, если значение подтверждено.
#' @export
verify_value <- function(ctx, question, value, evidence) {
  f <- ctx$fragments[ctx$fragments$position == evidence$position, , drop = FALSE]
  msgs <- build_messages(ctx$cfg, "verify", list(
    question = question, value = value, section = f$section[1] %||% "",
    fragment = f$text[1] %||% evidence$quote))
  r <- llm_chat(ctx$cfg, msgs, response_schema("verify"), "verify", max_tokens = 400,
                ctx = ctx, purpose = "verify")
  ok <- !length(r$schema_errors) && isTRUE(r$data$supported)
  ctx$verify_log[[length(ctx$verify_log) + 1]] <- list(
    question = question, value = value, supported = ok,
    explanation = r$data$explanation %||% "")
  ok
}
