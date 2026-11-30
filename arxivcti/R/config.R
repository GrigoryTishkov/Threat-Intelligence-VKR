# Конфигурация и условия обработки (требование Н3, подраздел 2.2) -----------

#' Загрузка конфигурации
#'
#' Читает `inst/config/default.yml` и перекрывает его файлом пользователя и
#' списком `overrides`. Если путь не указан, файл ищется так: переменная
#' окружения `ARXIVCTI_CONFIG`; `config.yml` в рабочей папке; при запуске из
#' папки проекта arxivcti — `config.yml` рядом с ней (рабочая папка стенда).
#' Если файл не найден, используются настройки по умолчанию и выводится
#' предупреждение.
#'
#' @param path путь к YAML-файлу конфигурации; `""` — без файла пользователя.
#' @param overrides список параметров, перекрывающих файл.
#' @return объект класса `arxivcti_config`.
#' @export
load_config <- function(path = NULL, overrides = list()) {
  if (is.null(path)) {
    path <- find_config()
    if (!nzchar(path)) cli::cli_warn(c(tr("msg.config_default"), "i" = tr("msg.config_hint")))
  }
  cfg <- yaml::read_yaml(pkg_file("config", "default.yml"))
  if (nzchar(path)) {
    if (!file.exists(path)) cli::cli_abort(tr("msg.no_config"))
    user <- yaml::read_yaml(path) %||% list()
    cfg <- utils::modifyList(cfg, user)
    cfg$config_file <- normalizePath(path)
    # профиль пользователя: относительный путь — от папки файла конфигурации;
    # если профиль не указан, используется profile.yml рядом с ней
    if (is.null(user$profile) && file.exists(file.path(dirname(path), "profile.yml"))) {
      cfg$profile <- "profile.yml"
    }
    prof <- cfg$profile %||% ""
    near <- file.path(dirname(path), prof)
    if (nzchar(prof) && !grepl("^([A-Za-z]:|/|\\\\|~)", prof) && file.exists(near)) {
      cfg$profile <- normalizePath(near, winslash = "/")
    }
    # файл учётных записей и каталог разметки — тоже от папки файла конфигурации
    rel <- function(x) {
      if (nzchar(x %||% "") && !grepl("^([A-Za-z]:|/|\\\\|~)", x)) {
        normalizePath(file.path(dirname(path), x), winslash = "/", mustWork = FALSE)
      } else x
    }
    cfg$ui$users_file <- rel(cfg$ui$users_file)
    cfg$annotation$dir <- rel(cfg$annotation$dir)
  }
  cfg <- utils::modifyList(cfg, overrides)
  # пароли брокера и хранилища — из того же .env, что и для docker compose
  env_file <- cfg$env_file %||% ""
  if (nzchar(env_file)) {
    if (!file.exists(env_file) && nzchar(path)) env_file <- file.path(dirname(path), env_file)
    if (file.exists(env_file)) readRenviron(env_file) else cli::cli_warn(tr("msg.no_env_file"))
  }
  cfg$storage$dir <- normalizePath(cfg$storage$dir, mustWork = FALSE)
  if (nzchar(cfg$annotation$dir %||% "")) {
    cfg$annotation$dir <- normalizePath(cfg$annotation$dir, mustWork = FALSE)
  }
  cfg$mapping$kb_dir <- normalizePath(cfg$mapping$kb_dir, mustWork = FALSE)
  class(cfg) <- c("arxivcti_config", "list")
  cfg
}

# Файл конфигурации по умолчанию (см. load_config()); "" — не найден.
find_config <- function() {
  env <- Sys.getenv("ARXIVCTI_CONFIG", "")
  if (nzchar(env)) return(env)
  cand <- "config.yml"
  if (in_project_root()) cand <- c(cand, file.path("..", "config.yml"))
  hit <- cand[file.exists(cand)]
  if (length(hit)) normalizePath(hit[1], winslash = "/") else ""
}

# Рабочая папка — папка проекта arxivcti (здесь DESCRIPTION пакета).
in_project_root <- function() {
  file.exists("DESCRIPTION") &&
    any(grepl("^Package:\\s*arxivcti\\s*$", readLines("DESCRIPTION", warn = FALSE)))
}

#' @export
print.arxivcti_config <- function(x, ...) {
  cat("<arxivcti_config>\n")
  cat(tr("config.file"), x$config_file %||% tr("config.no_file"), "\n", sep = "")
  cat(tr("config.storage"), x$storage$backend, " (", x$storage$dir, ")\n", sep = "")
  cat(tr("config.model"), x$llm$model, " @ ", x$llm$base_url, "\n", sep = "")
  cat(tr("config.profile"), x$profile, "\n", sep = "")
  invisible(x)
}

pkg_file <- function(...) {
  p <- system.file(..., package = "arxivcti")
  if (!nzchar(p)) {
    # режим разработки (devtools::load_all) — файлы в inst/
    p <- file.path("inst", ...)
    if (!file.exists(p)) p <- file.path("..", "..", "inst", ...)
  }
  if (!file.exists(p)) cli::cli_abort("Package file not found: {.path {file.path(...)}}")
  p
}

resolve_path <- function(path) {
  if (file.exists(path)) return(normalizePath(path))
  pkg_file(path)
}

secret <- function(env_name) {
  if (is.null(env_name) || !nzchar(env_name)) return("")
  Sys.getenv(env_name, "")
}

lang_name <- function(cfg) switch(cfg$lang %||% "ru", ru = "Russian", en = "English",
                                  cfg$lang)

# Хеш-сумма файла весов кэшируется: файл 9B-модели занимает несколько ГБ.
weights_sha256 <- function(path) {
  if (!nzchar(path %||% "") || !file.exists(path)) return("")
  info <- file.info(path)
  key <- sha256_text(c(normalizePath(path), info$size, as.numeric(info$mtime)))
  cache_dir <- tools::R_user_dir("arxivcti", "cache")
  cache <- file.path(cache_dir, paste0("weights-", key, ".txt"))
  if (file.exists(cache)) return(readLines(cache, warn = FALSE)[1])
  log_info(tr("msg.hashing_weights"), basename(path))
  h <- sha256_file(path)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(h, cache)
  h
}

#' Условия обработки
#'
#' Собирает сведения, от которых зависит запись (подраздел 2.2): версии кода,
#' профиля, инструкций, JSON-схемы, справочников, модели и сервера,
#' параметры генерации, модель эмбеддингов и параметры отбора фрагментов.
#' Сведения о тексте (источник и средство разбора) добавляются на этапе 3.
#'
#' @param cfg конфигурация.
#' @param profile профиль информационных потребностей.
#' @param kb справочники ATT&CK и ATLAS (может быть `NULL`).
#' @param server_info сведения от сервера модели ([llm_server_info()]).
#' @export
processing_conditions <- function(cfg, profile, kb = NULL, server_info = NULL) {
  llm <- cfg$llm
  cond <- list(
    screening = cfg$screening,
    code = list(package = "arxivcti", version = package_version_string(),
                commit = git_commit(), code_sha256 = code_sha256(),
                r = R.version.string),
    profile = list(id = profile$id, version = profile$version,
                   sha256 = profile$sha256),
    prompts = list(version = cfg$versions$prompts, sha256 = prompts_sha256()),
    schema = list(version = cfg$versions$schema, sha256 = schemas_sha256()),
    kb = if (!is.null(kb)) kb$versions else list(),
    llm = list(provider = llm$provider, server = llm$server,
               server_version = llm$server_version,
               engine_version = llm$engine_version %||% "",
               model = llm$model, quantization = llm$quantization,
               weights_sha256 = weights_sha256(llm$weights_file),
               temperature = llm$temperature, seed = llm$seed,
               top_p = llm$top_p, repeat_penalty = llm$repeat_penalty,
               presence_penalty = llm$presence_penalty,
               frequency_penalty = llm$frequency_penalty, max_tokens = llm$max_tokens,
               context_length = llm$context_length,
               disable_thinking = isTRUE(llm$disable_thinking),
               server_info = server_info %||% list()),
    embeddings = list(model = cfg$embeddings$model,
                      query_prefix = cfg$embeddings$query_prefix,
                      document_prefix = cfg$embeddings$document_prefix),
    screening = list(review_negatives = !isFALSE(cfg$screening$review_negatives)),
    retrieval = cfg$retrieval,
    validation = cfg$validation,
    mapping = list(candidates = cfg$mapping$candidates,
                   max_techniques = cfg$mapping$max_techniques),
    lang = cfg$lang
  )
  cond$sha256 <- sha256_text(canonical_json(cond))
  cond
}
