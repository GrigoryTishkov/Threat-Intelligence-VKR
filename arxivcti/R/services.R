# Сервисы и брокер сообщений RabbitMQ (подраздел 2.3, рисунок 2.3) ----
#
# Сервисы выполняют этапы рисунка 2.2 и обмениваются задачами через очереди
# RabbitMQ. Задача подтверждается после успешной обработки, при сбое
# сервиса возвращается в очередь; при ошибке обработки задача повторяется
# ограниченное число раз, после чего публикация помечается как требующая
# внимания и не задерживает обработку остальных. Повторная обработка той же
# версии не создаёт дубликатов: вставки в хранилище выполняются с маркерами
# дедупликации, привязанными к идентификатору прогона.
#
# Клиент RabbitMQ — библиотека pika (Python) через reticulate: R-клиенты
# брокера не поддерживаются. R однопоточен, поэтому во время обращений к
# модели соединение обслуживается явно (keepalive) между запросами, а
# heartbeat задаётся с запасом (см. README).

QUEUE_STAGES <- c("screening", "text", "extraction", "validation", "mapping", "attention")

# Очереди этапов. Префикс задаётся конфигурацией (rabbitmq$queue_prefix), чтобы
# тесты на том же брокере не делили очереди с рабочими сервисами.
mq_queues <- function(cfg) {
  stats::setNames(paste0(cfg$rabbitmq$queue_prefix %||% "arxivcti", ".", QUEUE_STAGES),
                  QUEUE_STAGES)
}

#' Подключение к RabbitMQ
#' @param cfg конфигурация.
#' @export
mq_connect <- function(cfg = load_config()) {
  mod <- py_module(cfg, "pika", "arxivcti_mq")
  r <- cfg$rabbitmq
  q <- mq_queues(cfg)
  h <- mod$connect(r$host, as.integer(r$port), r$vhost, r$user, secret(r$password_env),
                   as.integer(r$heartbeat), reticulate::r_to_py(unname(as.list(q))))
  structure(list(mod = mod, h = h, queues = q), class = "arxivcti_mq")
}

# stage — этап из QUEUE_STAGES; имя очереди берётся из подключения.
mq_publish <- function(mq, stage, msg, attempt = 0L) {
  mq$mod$publish(mq$h, mq$queues[[stage]], to_json(msg), new_id(), as.integer(attempt))
  invisible(TRUE)
}

mq_next <- function(mq, stage, timeout = 2) {
  m <- reticulate::py_to_r(mq$mod$next_message(mq$h, mq$queues[[stage]], timeout))
  if (is.null(m)) return(NULL)
  m$msg <- from_json(m$body)
  m
}

mq_ack <- function(mq, tag) invisible(mq$mod$ack(mq$h, tag))
mq_keepalive <- function(mq) invisible(mq$mod$keepalive(mq$h))
mq_close <- function(mq) invisible(try(mq$mod$close(mq$h), silent = TRUE))
mq_delete_queues <- function(mq) {
  invisible(mq$mod$delete_queues(mq$h, reticulate::r_to_py(unname(as.list(mq$queues)))))
}

# Состояние контекста, передаваемое между сервисами в сообщении -----------
ctx_state <- function(ctx) {
  list(run_id = ctx$run_id, pub = ctx$pub, conditions = ctx$conditions,
       screening = ctx$screening, source = ctx$source,
       authors = if (!is.null(ctx$authors)) lapply(seq_len(nrow(ctx$authors)), function(i)
         as.list(ctx$authors[i, ])) else list(),
       raw = ctx$raw, positions = ctx$positions, vstate = ctx$vstate,
       validated = ctx$validated, final_rejected = ctx$final_rejected,
       calls = ctx$calls, quote_log = ctx$quote_log, schema_log = ctx$schema_log,
       verify_log = ctx$verify_log, rejection_log = ctx$rejection_log,
       stage_times = ctx$stage_times)
}

ctx_restore <- function(env, state, need_text = TRUE) {
  ctx <- new_context(env$cfg, state$pub, env$store, env$kb, env$profile,
                     state$run_id, state$conditions)
  for (f in c("screening", "source", "raw", "positions", "vstate", "validated",
              "final_rejected", "calls", "quote_log", "schema_log", "verify_log",
              "rejection_log", "stage_times")) {
    if (!is.null(state[[f]])) ctx[[f]] <- state[[f]]
  }
  ctx$authors <- if (length(state$authors)) {
    do.call(rbind, lapply(state$authors, function(a) data.frame(
      name = a$name %||% "", affiliation = a$affiliation %||% NA_character_,
      stringsAsFactors = FALSE)))
  } else data.frame(name = character(), affiliation = character())
  if (need_text) {
    fr <- store_get_fragments(env$store, ctx$pub$arxiv_id, ctx$pub$version)
    if (is.null(fr$fragments)) cli::cli_abort(tr("msg.no_fragments"))
    ctx$fragments <- fr$fragments
    ctx$emb <- fr$emb
    ctx$qindex <- build_quote_index(ctx$fragments, ctx$pub$version)
    ctx$identifiers <- find_identifiers(ctx$fragments)
  }
  if (!is.null(ctx$vstate)) {
    ctx$method_ids <- unique(c(
      vapply(ctx$vstate$v$methods %||% list(), function(m) m$element_id, ""),
      vapply(ctx$vstate$pending$methods %||% list(), function(x) x$item$method_id %||% "", "")))
    ctx$methods_for_prompt <- ctx$vstate$v$methods
  } else if (!is.null(ctx$raw$methods)) {
    ctx$method_ids <- vapply(ctx$raw$methods$items, function(m) m$method_id, "")
    ctx$methods_for_prompt <- ctx$raw$methods$items
  }
  ctx
}

# Обработчики сервисов ---------------------------------------------------------
svc_screening <- function(env, m) {
  ctx <- new_context(env$cfg, m$pub, env$store, NULL, env$profile, m$run_id,
                     m$conditions %||% env$conditions)
  s <- stage_screen(ctx)
  if (is.na(s$relevant)) mq_publish(env$mq, "attention", c(m, list(error = s$rationale, service = "screening")))
  if (isTRUE(s$relevant)) mq_publish(env$mq, "text", list(
    type = "text", state = ctx_state(ctx)))
}

svc_text <- function(env, m) {
  ctx <- ctx_restore(env, m$state, need_text = FALSE)
  stage_prepare(ctx)
  mq_publish(env$mq, "extraction", list(type = "extract", state = ctx_state(ctx)))
}

svc_extraction <- function(env, m) {
  ctx <- ctx_restore(env, m$state)
  switch(m$type,
    extract = {
      stage_extract(ctx)
      mq_publish(env$mq, "validation", list(type = "validate", state = ctx_state(ctx)))
    },
    retry = {
      with_stage(ctx, "retry", validation_retry_llm(ctx))
      mq_publish(env$mq, "validation", list(type = "validate_retry", state = ctx_state(ctx)))
    },
    verify = {
      with_stage(ctx, "verify", validation_verify_llm(ctx))
      mq_publish(env$mq, "validation", list(type = "verified", state = ctx_state(ctx)))
    },
    cli::cli_abort(tr("msg.unknown_task")))
}

svc_validation <- function(env, m) {
  ctx <- ctx_restore(env, m$state)
  with_stage(ctx, "validation", {
    if (m$type == "validate") validation_start(ctx)
    if (m$type == "validate_retry") validation_apply_retry(ctx)
  })
  step <- validation_next(ctx)
  if (step == "done") {
    validation_finish(ctx)
    mq_publish(env$mq, "mapping", list(type = "map", state = ctx_state(ctx)))
  } else {
    mq_publish(env$mq, "extraction", list(type = step, state = ctx_state(ctx)))
  }
}

svc_mapping <- function(env, m) {
  ctx <- ctx_restore(env, m$state)
  if (!is.null(env$kb)) ctx$conditions$kb <- env$kb$versions
  stage_map(ctx)
  stage_record(ctx)
}

#' Запуск сервиса
#'
#' Сервис получает задачи из своей очереди по одной, выполняет этап и
#' передаёт задачу следующему сервису.
#'
#' @param name `screening`, `text`, `extraction`, `validation` или `mapping`.
#' @param cfg конфигурация.
#' @param max_messages предел числа задач (для отладки).
#' @param max_idle завершить работу после стольких опросов пустой очереди подряд.
#' @export
run_service <- function(name = c("screening", "text", "extraction", "validation", "mapping"),
                        cfg = load_config(), max_messages = Inf, max_idle = Inf) {
  name <- match.arg(name)
  env <- new.env(parent = emptyenv())
  env$cfg <- cfg
  env$store <- open_store(cfg)
  env$profile <- load_profile(cfg$profile)
  env$kb <- if (name %in% c("validation", "mapping")) {
    tryCatch(load_kb(cfg, embed = name == "mapping" &&
                       identical(cfg$retrieval$method, "embeddings")),
             error = function(e) { cli::cli_warn(conditionMessage(e)); NULL })
  }
  env$conditions <- processing_conditions(cfg, env$profile, env$kb, llm_server_info(cfg))
  env$mq <- mq_connect(cfg)
  on.exit(mq_close(env$mq), add = TRUE)
  options(arxivcti.keepalive = function() mq_keepalive(env$mq))
  on.exit(options(arxivcti.keepalive = NULL), add = TRUE)
  handler <- switch(name, screening = svc_screening, text = svc_text,
                    extraction = svc_extraction, validation = svc_validation,
                    mapping = svc_mapping)
  max_attempts <- cfg$rabbitmq$max_attempts %||% 3
  log_info(tr("msg.service_start"), name, env$mq$queues[[name]])
  n <- 0
  idle <- 0
  while (n < max_messages && idle < max_idle) {
    d <- mq_next(env$mq, name, cfg$rabbitmq$poll_sec %||% 2)
    if (is.null(d)) { idle <- idle + 1; next }
    idle <- 0
    n <- n + 1
    reload_profile_if_changed(env)
    res <- tryCatch({ handler(env, d$msg); "ok" }, error = function(e) e)
    if (inherits(res, "error")) {
      msg <- conditionMessage(res)
      pub <- d$msg$pub %||% d$msg$state$pub
      if (d$attempt + 1 < max_attempts) {
        log_info(tr("msg.service_retry"), name, msg, d$attempt + 1)
        mq_publish(env$mq, name, d$msg, attempt = d$attempt + 1)
      } else {
        log_info(tr("msg.service_attention"), name, msg)
        mq_publish(env$mq, "attention", c(d$msg, list(error = msg, service = name)))
        if (!is.null(pub)) {
          store_insert(env$store, "processing_log", list(list(
            event_id = new_id(), arxiv_id = pub$arxiv_id, version = pub$version,
            run_id = d$msg$run_id %||% d$msg$state$run_id %||% "", stage = name,
            state = "needs_attention", message = msg, ts = now_utc())))
        }
      }
    }
    mq_ack(env$mq, d$tag)
  }
  invisible(n)
}

#' Сборщик: новые публикации arXiv в очередь отбора (этап 1)
#'
#' Запускается по расписанию после каждого объявления arXiv (см. README):
#' запрашивает метаданные новых работ с соблюдением задержки между запросами
#' и передаёт в очередь отбора публикации, отсутствующие в хранилище.
#'
#' @param cfg конфигурация.
#' @return число переданных публикаций.
#' @export
run_collector <- function(cfg = load_config()) {
  store <- open_store(cfg)
  profile <- load_profile(cfg$profile)
  meta <- arxiv_fetch_new(cfg, profile, store)
  if (!nrow(meta)) {
    log_info(tr("msg.no_new"))
    return(invisible(0L))
  }
  n <- enqueue_publications(cfg, store, profile, meta)
  log_info(tr("msg.collected"), n)
  invisible(n)
}

# Публикации — в очередь отбора; событие collect в журнале обработки.
enqueue_publications <- function(cfg, store, profile, meta) {
  cond <- processing_conditions(cfg, profile, NULL, llm_server_info(cfg))
  mq <- mq_connect(cfg)
  on.exit(mq_close(mq))
  for (i in seq_len(nrow(meta))) {
    pub <- meta_row(meta, i)
    run_id <- new_id()
    mq_publish(mq, "screening", list(type = "screen", run_id = run_id,
                                     pub = pub, conditions = cond))
    log_collected(store, pub, run_id)
  }
  nrow(meta)
}

log_collected <- function(store, pub, run_id) {
  store_insert(store, "processing_log", list(list(
    event_id = new_id(), arxiv_id = pub$arxiv_id, version = pub$version, run_id = run_id,
    stage = "collect", state = "done", ts = now_utc())))
}

# Профиль, изменённый в интерфейсе аналитика, подхватывается без перезапуска
# сервиса: перед задачей сверяется хеш-сумма файла.
reload_profile_if_changed <- function(env) {
  path <- env$profile$path
  if (is.null(path) || !file.exists(path)) return(invisible(FALSE))
  if (identical(sha256_file(path), env$profile$sha256)) return(invisible(FALSE))
  env$profile <- load_profile(path)
  env$conditions <- processing_conditions(env$cfg, env$profile, env$kb, llm_server_info(env$cfg))
  log_info(tr("msg.profile_reloaded"), env$profile$version)
  invisible(TRUE)
}

# Запущены ли сервисы: у очереди отбора есть получатели задач.
services_available <- function(cfg) {
  if (!requireNamespace("reticulate", quietly = TRUE)) return(FALSE)
  mq <- tryCatch(mq_connect(cfg), error = function(e) NULL)
  if (is.null(mq)) return(FALSE)
  on.exit(mq_close(mq))
  n <- tryCatch(reticulate::py_to_r(mq$mod$consumers(mq$h, mq$queues[["screening"]])),
                error = function(e) 0L)
  isTRUE(n > 0)
}
