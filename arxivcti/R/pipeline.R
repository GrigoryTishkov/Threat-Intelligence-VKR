# Конвейер обработки публикации (рисунок 2.2) -------------------------------
#
# Функции этапов используются и в локальном режиме (process_paper — все этапы
# в одном процессе: отладка, пилотные прогоны), и сервисами, обменивающимися
# задачами через RabbitMQ (services.R).

#' Контекст обработки публикации
#'
#' @param cfg конфигурация.
#' @param pub публикация (строка метаданных).
#' @param store хранилище или `NULL`.
#' @param kb справочники или `NULL`.
#' @param profile профиль.
#' @param run_id идентификатор прогона.
#' @param conditions условия обработки.
#' @export
new_context <- function(cfg, pub, store = NULL, kb = NULL, profile = NULL,
                        run_id = new_id(), conditions = NULL) {
  ctx <- new.env(parent = emptyenv())
  ctx$cfg <- cfg; ctx$pub <- pub; ctx$store <- store; ctx$kb <- kb
  ctx$profile <- profile; ctx$run_id <- run_id; ctx$conditions <- conditions
  for (f in c("calls", "quote_log", "schema_log", "verify_log", "positions", "raw",
              "qemb", "stage_times", "validated", "final_rejected", "rejection_log")) {
    ctx[[f]] <- list()
  }
  ctx$method_ids <- character()
  ctx
}

# Выполнение этапа с записью событий в журнал обработки (processing_log).
with_stage <- function(ctx, stage, expr) {
  n0 <- length(ctx$calls)
  t0 <- Sys.time()
  log_event(ctx, stage, "started")
  res <- tryCatch(force(expr), error = function(e) {
    log_event(ctx, stage, "failed", conditionMessage(e), n0, t0)
    stop(e)
  })
  if (stage == "screening" && is.na(res$relevant) && isTRUE(res$schema_ok)) {
    log_event(ctx, stage, "needs_attention", res$rationale, n0, t0)
  } else log_event(ctx, stage, "done", "", n0, t0)
  res
}

log_event <- function(ctx, stage, state, message = "", n0 = NULL, t0 = NULL) {
  calls <- if (!is.null(n0) && length(ctx$calls) > n0) ctx$calls[(n0 + 1):length(ctx$calls)] else list()
  dur <- if (!is.null(t0)) as.integer(round(as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000)) else 0L
  if (state %in% c("done", "failed", "needs_attention")) ctx$stage_times[[stage]] <- dur
  conditions <- ctx$conditions
  if (identical(stage, "screening") && length(ctx$screening$assessment)) {
    conditions$screening_assessment <- ctx$screening$assessment
  }
  ev <- list(
    event_id = new_id(), arxiv_id = ctx$pub$arxiv_id, version = as.integer(ctx$pub$version),
    run_id = ctx$run_id, stage = stage, state = state, message = message,
    conditions = if ((state == "done" && stage %in% c("record", "screening")) ||
                     (state %in% c("failed", "needs_attention") && stage == "screening" && length(ctx$screening$assessment)))
      to_json(conditions) else "",
    prompt_tokens = sum(vapply(calls, function(x) x$prompt_tokens, 0)),
    completion_tokens = sum(vapply(calls, function(x) x$completion_tokens, 0)),
    llm_calls = length(calls), duration_ms = dur, ts = now_utc())
  if (!is.null(ctx$store)) store_insert(ctx$store, "processing_log", list(ev))
  if (state != "started") log_info("%s %s: %s %s", arxiv_key(ctx$pub$arxiv_id, ctx$pub$version),
                                   stage, state, message)
  invisible(ev)
}

# Этап 2 -----------------------------------------------------------------------
stage_screen <- function(ctx) {
  with_stage(ctx, "screening", {
    s <- screen_publication(ctx$cfg, ctx$pub, ctx$profile, ctx)
    ctx$screening <- s
    # Модель не дала ответа по схеме: публикация не считается отклонённой и
    # не сохраняется — этап отмечается в журнале как неудачный, а сборщик
    # предложит её снова (сервисы — повторят задачу, затем «требует внимания»).
    if (is.na(s$relevant) && !isTRUE(s$schema_ok)) cli::cli_abort(c(tr("msg.screening_failed"), "x" = s$rationale))
    if (!is.null(ctx$store)) store_put_publication(ctx$store, ctx$pub, list(
      relevant = as_int(isTRUE(s$relevant)), topic_category = s$topic,
      screening_rationale = if (is.na(s$relevant)) paste0(SCREENING_PENDING, s$rationale) else s$rationale,
      run_id = ctx$run_id))
    s
  })
}

# Этап 3 -----------------------------------------------------------------------
stage_prepare <- function(ctx, source = NULL) {
  with_stage(ctx, "text", {
    cfg <- ctx$cfg
    prep <- prepare_text(cfg, ctx$pub, source)
    ctx$fragments <- prep$fragments
    ctx$authors <- prep$authors
    ctx$source <- prep$source
    ctx$emb <- NULL
    if (identical(cfg$retrieval$method, "embeddings")) {
      txt <- paste0(ctx$fragments$section, ": ", ctx$fragments$text)
      ctx$emb <- llm_embed(cfg, txt, "document")
    }
    ctx$conditions$text <- prep$source[c("type", "sha256", "parser", "parser_version")]
    if (!is.null(ctx$store)) {
      store_put_fragments(ctx$store, ctx$pub, ctx$fragments, ctx$emb, prep$source,
                          cfg$embeddings$model)
      affs <- prep$authors[!is.na(prep$authors$affiliation), , drop = FALSE]
      store_put_publication(ctx$store, ctx$pub, list(
        source_type = prep$source$type, source_path = prep$source$path,
        source_sha256 = prep$source$sha256,
        affiliations = unique(affs$affiliation),
        author_affiliations = to_json(affs)))
    }
    ctx$qindex <- build_quote_index(ctx$fragments, ctx$pub$version)
    invisible(ctx$fragments)
  })
}

# Этапы 4 и 5 -----------------------------------------------------------------
stage_extract <- function(ctx) with_stage(ctx, "extraction", extract_all(ctx))

stage_validate <- function(ctx) {
  with_stage(ctx, "validation", validate_and_retry(ctx))
}

#' Проверка, повторный и уточняющий запросы (этап 5)
#'
#' Этап реализован как возобновляемая последовательность шагов, чтобы
#' локальный режим и сервисы работали одинаково: шаги без обращения к модели
#' выполняет сервис проверки, повторный и уточняющий запросы — сервис
#' извлечения (пунктирная стрелка «повторный запрос» на рисунке 2.2).
#' Методы проверяются первыми; элементы, зависящие от отклонённых методов,
#' ожидают повторного запроса и исключаются, если метод так и не принят.
#'
#' @param ctx контекст обработки после [extract_all()].
#' @export
validate_and_retry <- function(ctx) {
  validation_start(ctx)
  repeat {
    step <- validation_next(ctx)
    if (step == "retry") {
      validation_retry_llm(ctx)
      validation_apply_retry(ctx)
    } else if (step == "verify") {
      validation_verify_llm(ctx)
    } else break
  }
  validation_finish(ctx)
}

VALIDATION_GROUPS <- c("methods", "threat", "limits", "results", "entities", "affiliations")

validation_start <- function(ctx) {
  vs <- list(v = list(), pending = list(), attempt = 0L, verified = FALSE)
  r <- validate_group(ctx, "methods", ctx$raw$methods$items %||% list(),
                      ctx$raw$methods$positions)
  vs$v$methods <- r$accepted
  vs$pending$methods <- r$rejected
  # зависимые группы проверяются относительно принятых и ожидающих методов
  ctx$method_ids <- unique(c(vapply(r$accepted, function(m) m$element_id, ""),
                             vapply(Filter(function(x) !isTRUE(x$partial), r$rejected),
                                    function(x) x$item$method_id %||% "", "")))
  ctx$methods_for_prompt <- r$accepted
  for (g in setdiff(VALIDATION_GROUPS, "methods")) {
    if (is.null(ctx$raw[[g]])) next
    rr <- validate_group(ctx, g, ctx$raw[[g]]$items, ctx$raw[[g]]$positions)
    vs$v[[g]] <- rr$accepted
    vs$pending[[g]] <- rr$rejected
  }
  for (g in names(vs$pending)) log_rejections(ctx, g, vs$pending[[g]], 0L)
  ctx$vstate <- vs
  invisible(vs)
}

validation_next <- function(ctx) {
  vs <- ctx$vstate
  max_retries <- ctx$cfg$validation$max_retries %||% 1
  if (vs$attempt < max_retries && any(lengths(vs$pending) > 0)) return("retry")
  if (isTRUE(ctx$cfg$validation$verify_doubtful) && !isTRUE(vs$verified) &&
      any_doubtful(vs$v)) return("verify")
  "done"
}

any_doubtful <- function(v) {
  any(vapply(c(v$results %||% list(), v$entities %||% list()),
             function(e) isTRUE(e$doubtful), logical(1)))
}

# Шаг с обращением к модели: повторный запрос по группам с отклонениями.
validation_retry_llm <- function(ctx) {
  vs <- ctx$vstate
  vs$retry_items <- list()
  for (g in names(vs$pending)) {
    if (!length(vs$pending[[g]])) next
    rr <- run_group(ctx, g, rejected = vs$pending[[g]])
    vs$retry_items[[g]] <- rr$items
  }
  ctx$vstate <- vs
  invisible(vs)
}

validation_apply_retry <- function(ctx) {
  vs <- ctx$vstate
  vs$attempt <- vs$attempt + 1L
  for (g in names(vs$retry_items)) {
    r2 <- validate_group(ctx, g, vs$retry_items[[g]], ctx$raw[[g]]$positions)
    vs$v[[g]] <- merge_validated(g, vs$v[[g]] %||% list(), r2$accepted)
    vs$pending[[g]] <- r2$rejected
    log_rejections(ctx, g, r2$rejected, vs$attempt)
  }
  # группы без ответа на повторный запрос: отклонённое не восстановлено
  for (g in setdiff(names(vs$pending), names(vs$retry_items))) vs$pending[[g]] <- list()
  vs$retry_items <- NULL
  ctx$vstate <- vs
  invisible(vs)
}

# Шаг с обращением к модели: уточняющие запросы для сомнительных значений.
validation_verify_llm <- function(ctx) {
  vs <- ctx$vstate
  mname <- function(id) {
    for (m in vs$v$methods) if (identical(m$element_id, id)) return(m$fields$name$value %||% id)
    id
  }
  for (i in seq_along(vs$v$results)) {
    r <- vs$v$results[[i]]
    if (!isTRUE(r$doubtful)) next
    vs$v$results[[i]]$verified <- verify_value(ctx, sprintf(
      "Does the fragment report a result obtained by this paper's own method '%s' (not a result of other cited work)?",
      mname(r$method_id)),
      sprintf("%s = %s %s", r$fields$metric$value, r$fields$value$value, r$fields$unit$value),
      r$fields$value$evidence[[1]])
  }
  for (i in seq_along(vs$v$entities)) {
    e <- vs$v$entities[[i]]
    if (!isTRUE(e$doubtful)) next
    vs$v$entities[[i]]$verified <- verify_value(ctx, sprintf(
      "Is '%s' studied in this paper itself (attacked, exploited, analysed or protected by the authors), rather than only mentioned as prior work?",
      e$fields$text$value), e$fields$text$value, e$fields$text$evidence[[1]])
  }
  vs$verified <- TRUE
  ctx$vstate <- vs
  invisible(vs)
}

validation_finish <- function(ctx) {
  vs <- ctx$vstate
  methods <- vs$v$methods %||% list()
  ids <- vapply(methods, function(m) m$element_id, "")
  ctx$method_ids <- ids
  for (g in c("threat", "limits")) {
    for (x in vs$v[[g]] %||% list()) {
      i <- match(x$element_id, ids)
      if (is.na(i)) next
      add <- setdiff(names(x$fields), names(methods[[i]]$fields))
      methods[[i]]$fields[add] <- x$fields[add]
    }
  }
  results <- Filter(function(r) r$method_id %in% ids && !isFALSE(r$verified),
                    vs$v$results %||% list())
  entities <- lapply(vs$v$entities %||% list(), function(e) {
    e$method_ids <- intersect(unlist(e$method_ids), ids)
    if (isFALSE(e$verified)) e$fields$role <- fv("mention", "inferred", derived_from = c("text", "verify"))
    e
  })
  ctx$validated <- list(methods = methods, results = results, entities = entities,
                        affiliations = vs$v$affiliations %||% list())
  ctx$final_rejected <- vs$pending
  invisible(ctx$validated)
}

log_rejections <- function(ctx, group, rejected, attempt) {
  for (x in rejected) {
    ctx$rejection_log[[length(ctx$rejection_log) + 1]] <- list(
      group = group, attempt = attempt, partial = isTRUE(x$partial),
      reasons = x$reasons)
  }
}

# Этап 6 -----------------------------------------------------------------------
stage_map <- function(ctx) {
  with_stage(ctx, "mapping", {
    ents <- dedupe_entities(add_pattern_entities(ctx, ctx$validated$entities))
    ctx$validated$entities <- ents
    for (i in seq_along(ctx$validated$methods)) {
      m <- ctx$validated$methods[[i]]
      mm <- map_method(ctx, m, ents)
      m$mappings <- mm$mappings
      m$no_match <- mm$no_match
      m$mapping_status <- if (is.null(ctx$kb)) "kb_unavailable" else "ok"
      m$candidates <- mm$candidates %||% character()
      ctx$validated$methods[[i]] <- m
    }
    invisible(ctx$validated)
  })
}

# Этап 7 -----------------------------------------------------------------------
stage_record <- function(ctx) {
  rec <- with_stage(ctx, "record", {
    rec <- assemble_record(ctx)
    ctx$record <- rec
    if (!is.null(ctx$store)) store_put_record(ctx$store, rec)
    rec
  })
  # итоги проверки цитат — для показателя точности цитирования C
  log_event(ctx, "checks", "done", to_json(rec$checks[c("quotes_total", "quotes_found")]))
  rec
}

#' Обработка публикации в локальном режиме
#'
#' Выполняет этапы 1–7 рисунка 2.2 в одном процессе. Используется для
#' отладки, пилотного сравнения моделей и экспериментов; в рабочем режиме
#' те же функции этапов выполняют сервисы (см. [run_service()]).
#'
#' @param arxiv_id идентификатор с версией (например `"2404.08144v2"`).
#' @param cfg конфигурация.
#' @param store хранилище ([open_store()]) или `NULL`.
#' @param kb справочники ([load_kb()]) или `NULL` (без соотнесения).
#' @param profile профиль.
#' @param screening выполнять ли отбор (для наборов оценки можно отключить).
#' @param screening_only только отбор (набор для оценки отбора, формулы
#'   (2.1)–(2.3)): полный текст не загружается.
#' @param meta метаданные (если уже получены).
#' @param source готовый источник текста `list(type, path)`.
#' @param conditions условия обработки (если уже собраны).
#' @param run_id идентификатор прогона.
#' @return запись (`arxivcti_record`) или результат отбора.
#' @export
process_paper <- function(arxiv_id, cfg = load_config(), store = open_store(cfg),
                          kb = NULL, profile = load_profile(cfg$profile),
                          screening = TRUE, meta = NULL, source = NULL,
                          conditions = NULL, run_id = new_id(), screening_only = FALSE) {
  pub <- if (!is.null(meta)) meta else {
    m <- arxiv_get_ids(cfg, arxiv_id)
    if (!nrow(m)) cli::cli_abort(tr("msg.no_metadata"))
    meta_row(m, 1)
  }
  conditions <- conditions %||% processing_conditions(cfg, profile, kb, llm_server_info(cfg))
  ctx <- new_context(cfg, pub, store, kb, profile, run_id, conditions)
  if (screening) {
    s <- stage_screen(ctx)
    if (!isTRUE(s$relevant) || screening_only) {
      return(invisible(structure(s, class = "arxivcti_screening")))
    }
  } else {
    ctx$screening <- skip_screening(store, pub, run_id)
  }
  stage_prepare(ctx, source)
  stage_extract(ctx)
  stage_validate(ctx)
  stage_map(ctx)
  stage_record(ctx)
}

# Обработка без отбора (набор для оценки извлечения). Решение, уже принятое
# системой по этой версии публикации, не затирается: по нему считаются
# показатели отбора (2.1)–(2.3). Если система отнесла работу к профилю,
# решение и тема сохраняются как есть; если отклонила — публикация помечается
# отобранной, чтобы запись была видна аналитику, а обоснование получает
# пометку SCREENING_OVERRIDDEN, по которой screening_decision() восстанавливает
# исходное решение.
SCREENING_SKIPPED <- "screening skipped"
SCREENING_OVERRIDDEN <- "screening overridden: "
SCREENING_PENDING <- "screening pending review: "

skip_screening <- function(store, pub, run_id) {
  prev <- if (!is.null(store)) store_select(store, "publications",
                                            list(arxiv_id = pub$arxiv_id, version = pub$version))
  has <- !is.null(prev) && nrow(prev) > 0
  rat <- if (has) prev$screening_rationale[1] %||% "" else ""
  decided <- has && nzchar(prev$run_id[1] %||% "") && rat != SCREENING_SKIPPED
  pending <- startsWith(rat, SCREENING_PENDING)
  if (decided && prev$relevant[1] == 1 && !pending && !startsWith(rat, SCREENING_OVERRIDDEN)) {
    store_put_publication(store, pub, list(run_id = run_id))
    return(list(relevant = TRUE, topic = prev$topic_category[1], rationale = rat))
  }
  if (decided && !pending && !startsWith(rat, SCREENING_OVERRIDDEN)) rat <- paste0(SCREENING_OVERRIDDEN, rat)
  if (!decided) rat <- SCREENING_SKIPPED
  if (!is.null(store)) store_put_publication(store, pub, list(
    relevant = 1L, topic_category = "unassigned", screening_rationale = rat, run_id = run_id))
  list(relevant = TRUE, topic = "unassigned", rationale = rat)
}

# Решение системы при отборе по строкам таблицы публикаций: NA — отбор не выполнялся.
screening_decision <- function(pubs) {
  rat <- pubs$screening_rationale
  out <- pubs$relevant == 1 & !startsWith(rat, SCREENING_OVERRIDDEN)
  out[pubs$run_id == "" | rat == SCREENING_SKIPPED | startsWith(rat, SCREENING_PENDING)] <- NA
  out
}

#' Обработка набора публикаций в локальном режиме
#'
#' @param ids идентификаторы с версиями.
#' @param cfg конфигурация.
#' @param store хранилище.
#' @param kb справочники.
#' @param screening выполнять ли отбор.
#' @param repeat_run номер повторной обработки (для показателя стабильности).
#' @param screening_only только отбор.
#' @return data.frame с итогом по каждой публикации.
#' @export
process_batch <- function(ids, cfg = load_config(), store = open_store(cfg),
                          kb = tryCatch(load_kb(cfg), error = function(e) NULL),
                          screening = TRUE, repeat_run = 1L, screening_only = FALSE) {
  profile <- load_profile(cfg$profile)
  cond <- processing_conditions(cfg, profile, kb, llm_server_info(cfg))
  meta <- arxiv_get_ids(cfg, ids)
  out <- lapply(seq_len(nrow(meta)), function(i) {
    pub <- meta_row(meta, i)
    t0 <- Sys.time()
    r <- tryCatch(process_paper(pub$arxiv_id, cfg, store, kb, profile, screening,
                                meta = pub, conditions = cond, screening_only = screening_only),
                  error = function(e) e)
    data.frame(arxiv_id = pub$arxiv_id, version = pub$version, repeat_run = repeat_run,
               status = if (inherits(r, "error")) "failed"
                        else if (inherits(r, "arxivcti_record")) "record"
                        else if (is.na(r$relevant)) "needs_attention"
                        else if (isTRUE(r$relevant)) "relevant" else "not_relevant",
               message = if (inherits(r, "error")) conditionMessage(r)
                         else if (inherits(r, "arxivcti_screening") && is.na(r$relevant)) r$rationale else "",
               seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1),
               run_id = if (inherits(r, "arxivcti_record")) r$run_id else "",
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
