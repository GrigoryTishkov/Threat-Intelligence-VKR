# Клиент языковой модели (подразделы 2.2, 2.3) ----------------------
#
# Сервисы обращаются к модели только через программный интерфейс в формате
# OpenAI (/v1/chat/completions, /v1/embeddings). Его предоставляют LM Studio
# и открытый сервер llama.cpp (llama-server), поэтому модель и сервер
# заменяются изменением конфигурации.

#' Запрос к языковой модели
#'
#' Отправляет сообщения модели; если задана JSON-схема, ответ ограничивается
#' ею (`response_format = json_schema`), разбирается и проверяется
#' [schema_errors()]. Температура, seed и прочие параметры генерации берутся
#' из конфигурации; запросы выполняются последовательно.
#'
#' @param cfg конфигурация.
#' @param messages список сообщений `list(list(role, content), ...)`.
#' @param schema JSON-схема ответа или `NULL`.
#' @param schema_name имя схемы.
#' @param max_tokens предел длины ответа.
#' @param ctx контекст обработки (для учёта токенов) или `NULL`.
#' @param purpose назначение запроса (для журнала).
#' @return список: `data` (разобранный JSON), `text`, `schema_errors`,
#'   `usage`, `model`, `finish_reason`, `duration_ms`, `reasoning`.
#' @export
llm_chat <- function(cfg, messages, schema = NULL, schema_name = "response",
                     max_tokens = NULL, ctx = NULL, purpose = "") {
  keepalive()
  provider <- cfg$llm$provider %||% "openai_compatible"
  t0 <- Sys.time()
  raw <- switch(provider,
    openai_compatible = llm_chat_raw(cfg, openai_body(cfg, messages, schema,
                                                       schema_name, max_tokens)),
    cli::cli_abort(tr("msg.unknown_provider")))
  dur <- as.integer(round(as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000))
  keepalive()
  res <- parse_chat_response(raw, schema)
  res$duration_ms <- dur
  if (!is.null(ctx)) ctx_add_call(ctx, purpose, res)
  res
}

openai_body <- function(cfg, messages, schema, schema_name, max_tokens) {
  l <- cfg$llm
  body <- compact(list(model = l$model, messages = messages,
               temperature = l$temperature, top_p = l$top_p, seed = l$seed,
               repeat_penalty = l$repeat_penalty, presence_penalty = l$presence_penalty,
               frequency_penalty = l$frequency_penalty,
               max_tokens = max_tokens %||% l$max_tokens, stream = FALSE))
  if (!is.null(schema)) {
    body$response_format <- list(type = "json_schema", json_schema = list(
      name = schema_name, strict = TRUE, schema = schema))
  }
  # Рассуждения отключаются в самом запросе: LM Studio (0.4.25) учитывает
  # reasoning_effort = "none" и игнорирует chat_template_kwargs, llama-server
  # передаёт chat_template_kwargs шаблону чата Qwen3.5. Так результат не
  # зависит от настройки шаблона в LM Studio, которая теряется при
  # перезагрузке модели.
  if (isTRUE(l$disable_thinking)) {
    body$reasoning_effort <- "none"
    body$chat_template_kwargs <- list(enable_thinking = FALSE)
  }
  if (length(l$extra_body)) body <- utils::modifyList(body, l$extra_body)
  body
}

# Отдельная функция транспорта: в тестах подменяется имитацией модели.
llm_chat_raw <- function(cfg, body) {
  url <- paste0(sub("/$", "", cfg$llm$base_url), "/chat/completions")
  http_post_json(url, body, timeout = cfg$llm$timeout_sec,
                 token = secret(cfg$llm$api_key_env))
}

http_post_json <- function(url, body, timeout = 600, token = "",
                           headers = list(), tries = 3, options = list()) {
  req <- httr2::request(url) |>
    httr2::req_body_json(body, auto_unbox = TRUE, null = "null", digits = NA) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (nzchar(token)) req <- httr2::req_auth_bearer_token(req, token)
  if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), headers))
  if (length(options)) req <- do.call(httr2::req_options, c(list(req), options))
  last_err <- NULL
  for (i in seq_len(tries)) {
    resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
    if (inherits(resp, "error")) {
      last_err <- conditionMessage(resp)
    } else {
      st <- httr2::resp_status(resp)
      if (st < 400) return(httr2::resp_body_json(resp, simplifyVector = FALSE))
      last_err <- sprintf("HTTP %d: %s", st,
                          truncate_chars(httr2::resp_body_string(resp), 500))
      if (!(st %in% c(408, 429, 500, 502, 503, 504))) break
    }
    if (i < tries) Sys.sleep(5 * i)
    keepalive()
  }
  cli::cli_abort(c(tr("msg.http_error"), "x" = last_err),
                 class = "arxivcti_http_error")
}

parse_chat_response <- function(raw, schema) {
  ch <- raw$choices[[1]]
  msg <- ch$message %||% list()
  text <- msg$content %||% ""
  reasoning <- msg$reasoning_content %||% msg$reasoning %||% ""
  # Рассуждения в тексте ответа (<think>...</think>) отделяются от ответа.
  if (grepl("<think>", text, fixed = TRUE)) {
    reasoning <- paste(reasoning, sub("(?s)^.*?<think>(.*?)</think>.*$", "\\1", text, perl = TRUE))
    text <- sub("(?s)<think>.*?</think>", "", text, perl = TRUE)
  }
  res <- list(
    text = trimws(text), reasoning = trimws(reasoning),
    finish_reason = ch$finish_reason %||% "",
    model = raw$model %||% "",
    fingerprint = raw$system_fingerprint %||% "",
    usage = list(prompt = as_int(raw$usage$prompt_tokens),
                 completion = as_int(raw$usage$completion_tokens)),
    data = NULL, schema_errors = character())
  if (!is.null(schema)) {
    if (!nzchar(res$text)) {
      res$schema_errors <- if (identical(res$finish_reason, "length")) {
        "empty answer: generation stopped by max_tokens (thinking not disabled?)"
      } else "empty answer"
      return(res)
    }
    js <- extract_json(res$text)
    parsed <- tryCatch(from_json(js), error = function(e) e)
    if (inherits(parsed, "error")) {
      res$schema_errors <- paste("invalid JSON:", conditionMessage(parsed))
    } else {
      res$data <- parsed
      res$schema_errors <- schema_errors(parsed, schema)
    }
  }
  res
}

# Ответ без ограничения схемой может быть обёрнут в ```json ... ```.
extract_json <- function(x) {
  x <- sub("^\\s*```(json)?\\s*", "", x)
  x <- sub("\\s*```\\s*$", "", x)
  a <- regexpr("[\\{\\[]", x)
  if (a > 1) x <- substring(x, a)
  x
}

keepalive <- function() {
  f <- getOption("arxivcti.keepalive")
  if (is.function(f)) try(f(), silent = TRUE)
  invisible()
}

#' Эмбеддинги текстов
#'
#' @param cfg конфигурация.
#' @param texts символьный вектор.
#' @param type `document` (фрагменты, описания техник) или `query` (запрос).
#' @return матрица (строка на текст), строки нормированы на единичную длину.
#' @export
llm_embed <- function(cfg, texts, type = c("document", "query")) {
  type <- match.arg(type)
  e <- cfg$embeddings
  if (!length(texts)) return(matrix(numeric(), 0, e$dim %||% 0))
  prefix <- if (type == "query") e$query_prefix else e$document_prefix
  texts <- paste0(prefix %||% "", substr(texts, 1, e$max_chars %||% 2000))
  base <- if (nzchar(e$base_url %||% "")) e$base_url else cfg$llm$base_url
  url <- paste0(sub("/$", "", base), "/embeddings")
  idx <- split(seq_along(texts), ceiling(seq_along(texts) / (e$batch_size %||% 32)))
  rows <- list()
  for (ix in idx) {
    keepalive()
    j <- llm_embed_raw(url, list(model = e$model, input = as.list(texts[ix])),
                       cfg)
    d <- j$data
    ord <- order(vapply(d, function(x) as.numeric(x$index %||% 0), 0))
    rows <- c(rows, lapply(d[ord], function(x) unlist(x$embedding)))
  }
  m <- do.call(rbind, rows)
  m / pmax(sqrt(rowSums(m^2)), 1e-12)
}

llm_embed_raw <- function(url, body, cfg) {
  http_post_json(url, body, timeout = cfg$llm$timeout_sec,
                 token = secret(cfg$llm$api_key_env))
}

#' Сведения о сервере модели
#'
#' Запрашивает у сервера сведения, входящие в условия обработки: для
#' LM Studio — квантование, архитектуру и длину контекста загруженной модели
#' (`/api/v0/models/{model}`), для llama.cpp — сборку и путь к файлу модели
#' (`/props`). Ошибки не прерывают работу: сохраняется то, что удалось
#' получить.
#'
#' @param cfg конфигурация.
#' @export
llm_server_info <- function(cfg) {
  if (!identical(cfg$llm$provider, "openai_compatible")) return(list())
  root <- sub("/v1/?$", "", cfg$llm$base_url)
  get <- function(url) tryCatch({
    httr2::request(url) |> httr2::req_timeout(10) |>
      httr2::req_perform() |> httr2::resp_body_json(simplifyVector = FALSE)
  }, error = function(e) NULL)
  info <- list()
  models <- get(paste0(sub("/$", "", cfg$llm$base_url), "/models"))
  if (!is.null(models)) {
    info$models <- vapply(models$data, function(m) m$id %||% "", "")
  }
  if (identical(cfg$llm$server, "lmstudio")) {
    m <- get(paste0(root, "/api/v0/models/", utils::URLencode(cfg$llm$model, reserved = FALSE)))
    if (!is.null(m)) {
      info$lmstudio <- m[intersect(names(m), c(
        "id", "arch", "compatibility_type", "quantization", "state",
        "max_context_length", "loaded_context_length", "publisher"))]
    }
  } else if (identical(cfg$llm$server, "llamacpp")) {
    p <- get(paste0(root, "/props"))
    if (!is.null(p)) {
      info$llamacpp <- compact(list(
        build_info = p$build_info, model_path = p$model_path,
        n_ctx = p$default_generation_settings$n_ctx,
        chat_template_sha256 = if (!is.null(p$chat_template)) sha256_text(p$chat_template)))
    }
  }
  info
}

#' Проверка подключения к модели
#'
#' Отправляет короткий запрос со схемой и сообщает, разобран ли ответ,
#' появились ли рассуждения (их следует отключить, см. README), время ответа
#' и идентификатор модели, сообщённый сервером.
#'
#' @param cfg конфигурация.
#' @export
check_llm <- function(cfg = load_config()) {
  schema <- s_obj(ok = s_bool(), language = s_str())
  msgs <- list(list(role = "user", content = paste(
    "Return a JSON object with ok = true and language = the name of the",
    "language of this sentence.")))
  r <- llm_chat(cfg, msgs, schema = schema, max_tokens = 256, purpose = "check")
  out <- list(
    schema_ok = length(r$schema_errors) == 0 && isTRUE(r$data$ok),
    schema_errors = r$schema_errors, reasoning_present = nzchar(r$reasoning),
    finish_reason = r$finish_reason, model = r$model,
    duration_ms = r$duration_ms, completion_tokens = r$usage$completion)
  emb <- tryCatch(dim(llm_embed(cfg, "test", "query")), error = function(e) conditionMessage(e))
  out$embedding_dim <- emb
  # модель могла быть загружена с меньшим контекстом, чем задано в конфигурации
  loaded <- llm_server_info(cfg)$lmstudio$loaded_context_length
  out$loaded_context <- loaded %||% NA_integer_
  out$context_ok <- is.null(loaded) || loaded >= (cfg$llm$context_length %||% 0)
  if (out$reasoning_present) {
    cli::cli_warn(c(tr("msg.thinking"), "i" = tr("msg.thinking_hint")))
  }
  if (!out$context_ok) {
    cli::cli_warn(c(sprintf(tr("msg.context_small"), loaded, cfg$llm$context_length),
                    "i" = tr("msg.context_hint")))
  }
  out
}

# Учёт обращений к модели в контексте обработки (время, токены — подраздел 2.2).
ctx_add_call <- function(ctx, purpose, res) {
  ctx$calls[[length(ctx$calls) + 1]] <- list(
    purpose = purpose, prompt_tokens = res$usage$prompt,
    completion_tokens = res$usage$completion, duration_ms = res$duration_ms,
    model = res$model, fingerprint = res$fingerprint,
    schema_ok = length(res$schema_errors) == 0,
    reasoning = nzchar(res$reasoning %||% ""))
  invisible()
}
