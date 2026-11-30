# Этап 6. Соотнесение и нормализация (требование Ф6, подраздел 2.2) -----------
#
# Идентификаторы CVE, CWE и хеш-суммы проверяются по формату и
# нормализуются программно (normalize.R). Для метода система находит в
# справочниках ATT&CK и ATLAS наиболее близкие к его описанию техники; модель
# выбирает подходящие только из этих кандидатов (перечисление в JSON-схеме)
# или указывает «соответствие не установлено». Выбранный идентификатор
# проверяется по справочнику. Идентификаторы техник, приведённые авторами,
# сохраняются с происхождением «сообщено авторами».

#' Кандидаты-техники из справочников ATT&CK и ATLAS для метода
#'
#' @param ctx контекст обработки.
#' @param query_text текст запроса (название и цитаты метода).
#' @param k число кандидатов.
#' @param qvec эмбеддинг запроса (если уже вычислен).
#' @export
kb_candidates <- function(ctx, query_text, k = 10, qvec = NULL) {
  kb <- ctx$kb
  d <- kb$techniques
  if (is.null(d) || !nrow(d)) return(NULL)
  score <- if (!is.null(kb$emb) && identical(ctx$cfg$retrieval$method, "embeddings")) {
    as.numeric(kb$emb %*% (qvec %||% llm_embed(ctx$cfg, query_text, "query")[1, ]))
  } else keyword_scores(kb_texts(d), query_text)
  top <- utils::head(order(score, decreasing = TRUE), k)
  top <- top[is.finite(score[top])]
  out <- d[top, c("kb", "kb_version", "external_id", "name", "description", "url")]
  out$score <- score[top]
  out
}

#' @rdname kb_candidates
#' @export
technique_candidates <- function(ctx, query_text, k = ctx$cfg$mapping$candidates %||% 10) {
  kb_candidates(ctx, query_text, k)
}

method_query_text <- function(m) {
  f <- m$fields
  fields <- c("description", "target", "method_type")
  if (identical(f$method_type$value, "defense")) fields <- c(fields, "defenses", "attacker_requirements")
  quotes <- unlist(lapply(fields, function(n) {
    vapply(f[[n]]$evidence %||% list(), function(e) e$quote, "")
  }))
  paste(c(f$name$value, unique(quotes)), collapse = " ")
}

#' Соотнесение метода с техниками ATT&CK и ATLAS
#'
#' Идентификаторы техник, указанные авторами, сохраняются с происхождением
#' «сообщено авторами». Остальные соответствия выбирает модель из кандидатов,
#' найденных по смысловой близости описаний: перечисление кандидатов в
#' JSON-схеме не позволяет указать технику, которой нет в справочнике. Если ни
#' одна техника не описывает метод, фиксируется «соответствие не установлено».
#' Классы CWE в соотнесение не входят: они сохраняются как упоминаемые
#' сущности, если их называют авторы.
#'
#' @param ctx контекст обработки.
#' @param m метод (проверенный элемент записи).
#' @param entities проверенные сущности (для идентификаторов, указанных авторами).
#' @return список `mappings`, `no_match`, `candidates`.
#' @export
map_method <- function(ctx, m, entities = list()) {
  id <- m$element_id
  mappings <- list()
  have <- function(x) any(vapply(mappings, function(y) y$external_id == x, logical(1)))
  linked <- function(e) {
    id %in% e$method_ids
  }
  # техники, указанные авторами
  for (e in entities) {
    if (!identical(e$type, "attack_technique") || !linked(e)) next
    nv <- e$fields$normalized$value
    tab <- ctx$kb$techniques
    hit <- if (!is.null(tab)) tab[tab$external_id == nv, , drop = FALSE] else NULL
    if (is.null(hit) || !nrow(hit) || have(nv)) next
    mappings[[length(mappings) + 1]] <- list(
      kb = hit$kb[1], kb_version = hit$kb_version[1], external_id = nv,
      name = hit$name[1], url = hit$url[1],
      provenance = "reported", rationale = "", evidence = e$fields$text$evidence,
      score = NA_real_)
  }
  if (is.null(ctx$kb)) return(list(mappings = mappings, no_match = !length(mappings)))
  qtext <- method_query_text(m)
  qvec <- if (!is.null(ctx$kb$emb) && identical(ctx$cfg$retrieval$method, "embeddings")) {
    llm_embed(ctx$cfg, qtext, "query")[1, ]
  }
  cand <- kb_candidates(ctx, qtext, ctx$cfg$mapping$candidates %||% 10, qvec)
  if (!NROW(cand)) return(list(mappings = mappings, no_match = !length(mappings),
                                candidates = character()))
  fmt <- function(d, tag) {
    if (is.null(d) || !nrow(d)) return("(not available)")
    paste(sprintf("- %s %s [%s]: %s", d$external_id, d$name, tag(d),
                  substr(clean_kb_text(d$description), 1, 350)), collapse = "\n")
  }
  quotes <- unique(unlist(lapply(m$fields, function(f) vapply(f$evidence %||% list(),
                                                               function(e) e$quote, ""))))
  msgs <- build_messages(ctx$cfg, "mapping", list(
    max_techniques = ctx$cfg$mapping$max_techniques %||% 3,
    method_type = m$fields$method_type$value %||% "",
    method_name = m$fields$name$value %||% "",
    method_description = m$fields$description$value %||% "",
    method_target = m$fields$target$value %||% "",
    method_quotes = paste0("- ", quotes, collapse = "\n"),
    candidates = fmt(cand, function(d) toupper(d$kb))))
  schema <- response_schema("mapping", candidates = cand$external_id,
                            max_items = ctx$cfg$mapping$max_techniques %||% 3)
  r <- llm_chat(ctx$cfg, msgs, schema, "mapping", max_tokens = 1800, ctx = ctx,
                purpose = "mapping")
  add_choice <- function(t, pool, field) {
    hit <- pool[pool$external_id == t$id, , drop = FALSE]
    if (!nrow(hit) || have(t$id)) return(invisible())  # только из числа кандидатов
    q <- check_quotes(ctx, t$quote, "mapping", field)
    cited <- squish(t$quote)
    if (!length(q$evidence) || !nzchar(cited) ||
        !any(grepl(cited, squish(quotes), fixed = TRUE))) return(invisible())
    mappings[[length(mappings) + 1]] <<- list(
      kb = hit$kb, kb_version = hit$kb_version, external_id = hit$external_id,
      name = hit$name, url = hit$url, provenance = "inferred",
      rationale = t$rationale, evidence = q$evidence, score = hit$score,
      derived_from = c(paste0(id, ".description"), paste0(id, ".target")))
  }
  if (!length(r$schema_errors) && !isTRUE(r$data$no_match)) {
    for (t in r$data$techniques) add_choice(t, cand, "technique")
  }
  list(mappings = mappings, no_match = !length(mappings),
       candidates = cand$external_id)
}

# Сущности, найденные шаблонами, но не названные моделью, добавляются с
# ролью "mention": идентификаторы нужны для поиска по объекту.
add_pattern_entities <- function(ctx, entities) {
  ids <- ctx$identifiers
  if (is.null(ids) || !nrow(ids)) return(entities)
  have <- vapply(entities, function(e) paste(e$type, e$fields$normalized$value), "")
  for (i in seq_len(nrow(ids))) {
    n <- normalize_entity(ids$type[i], ids$text[i], ctx$kb)
    if (!isTRUE(n$valid) || paste(ids$type[i], n$normalized) %in% have) next
    q <- check_quotes(ctx, ids$sentence[i], "entities_pattern", "text")
    if (!length(q$evidence)) next
    entities[[length(entities) + 1]] <- list(
      type = ids$type[i], method_ids = character(), kb_ref = n$kb_ref, source = "pattern",
      fields = list(text = fv(ids$text[i], "reported", q$evidence),
                    type = fv(ids$type[i], "inferred", derived_from = "text"),
                    role = fv("mention", "inferred", derived_from = "text"),
                    normalized = fv(n$normalized, "inferred", derived_from = "text")),
      doubtful = FALSE)
    have <- c(have, paste(ids$type[i], n$normalized))
  }
  entities
}

ROLE_RANK <- c(object = 3, instrument = 2, mention = 1)

# Одна сущность — одна запись: при повторах объединяются связи с методами и
# подтверждающие фрагменты, сохраняется наиболее значимая роль.
dedupe_entities <- function(entities) {
  out <- list()
  keys <- character()
  for (e in entities) {
    k <- paste(e$type, e$fields$normalized$value)
    i <- match(k, keys)
    if (is.na(i)) { out[[length(out) + 1]] <- e; keys <- c(keys, k); next }
    o <- out[[i]]
    o$method_ids <- union(o$method_ids, e$method_ids)
    o$fields$text$evidence <- c(o$fields$text$evidence, e$fields$text$evidence)
    if (ROLE_RANK[[e$fields$role$value]] > ROLE_RANK[[o$fields$role$value]]) {
      o$fields$role <- e$fields$role
    }
    out[[i]] <- o
  }
  out
}
