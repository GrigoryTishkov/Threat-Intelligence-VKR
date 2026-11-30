# Загрузка новых публикаций по команде аналитика -----------------------------
#
# Тот же этап 1, что и у сборщика по расписанию (требование Ф1): метаданные
# новых работ arXiv запрашиваются по категориям и запросам профиля
# информационных потребностей, затем каждая работа отбирается по профилю
# (Ф2), и полный текст обрабатывается только для отобранных (этапы 3–7).
# Если сервисы запущены, публикации передаются в очередь отбора (рисунок 2.3);
# иначе обрабатываются здесь же, последовательно. Ход загрузки пишется в файл
# JSON, который читает интерфейс аналитика.

#' Загрузка и обработка новых публикаций по профилю
#'
#' @param cfg конфигурация (профиль — `cfg$profile`, период и пределы — `cfg$arxiv`).
#' @param mode `auto` — через сервисы, если они запущены, иначе в этом процессе;
#'   `queue` — только передать в очередь отбора; `local` — обработать здесь.
#' @param progress путь к файлу хода загрузки (JSON) или `NULL`.
#' @return итоги загрузки (список): `state`, `mode`, `since`, `queries`,
#'   `found`, `checked`, `records`, `rejected`, `failed`.
#' @export
collect_new <- function(cfg = load_config(), mode = c("auto", "queue", "local"),
                        progress = NULL) {
  mode <- match.arg(mode)
  st <- list(state = "running", mode = mode, started = now_utc(), finished = "",
             profile = "", since = "", queries = list(), found = 0L, checked = 0L,
             records = 0L, rejected = 0L, failed = 0L, current = "", message = "")
  put <- function(...) {
    st[names(list(...))] <<- list(...)
    if (!is.null(progress)) {
      # запись через временный файл: интерфейс не прочитает файл наполовину
      tmp <- paste0(progress, ".tmp")
      writeLines(to_json(st), tmp, useBytes = TRUE)
      file.rename(tmp, progress)
    }
  }
  put()
  tryCatch({
    store <- open_store(cfg)
    profile <- load_profile(cfg$profile)
    put(profile = paste(profile$name %||% profile$id, profile$version),
        queries = as.list(profile_queries(profile)),
        since = format(collect_since(cfg, store), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    meta <- arxiv_fetch_new(cfg, profile, store)
    put(found = nrow(meta))
    if (mode == "auto") mode <- if (nrow(meta) && services_available(cfg)) "queue" else "local"
    put(mode = mode)
    if (nrow(meta) && mode == "queue") {
      put(checked = enqueue_publications(cfg, store, profile, meta))
    } else if (nrow(meta)) {
      kb <- tryCatch(load_kb(cfg), error = function(e) NULL)
      cond <- processing_conditions(cfg, profile, kb, llm_server_info(cfg))
      for (i in seq_len(nrow(meta))) {
        pub <- meta_row(meta, i)
        put(current = pub$title)
        run_id <- new_id()
        log_collected(store, pub, run_id)
        r <- tryCatch(process_paper(pub$arxiv_id, cfg, store, kb, profile, screening = TRUE,
                                    meta = pub, conditions = cond, run_id = run_id),
                      error = function(e) e)
        if (inherits(r, "error")) {
          put(failed = st$failed + 1L, message = conditionMessage(r))
        } else if (inherits(r, "arxivcti_record")) {
          put(records = st$records + 1L)
        } else {
          put(rejected = st$rejected + 1L)
        }
        put(checked = st$checked + 1L)
      }
    }
    put(state = "done", current = "", finished = now_utc())
  }, error = function(e) put(state = "failed", current = "", message = conditionMessage(e),
                             finished = now_utc()))
  invisible(st)
}

# Файл хода загрузки, запущенной из интерфейса.
collect_progress_file <- function(cfg) {
  dir <- file.path(cfg$storage$dir, "jobs")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.path(dir, "collect.json")
}

read_collect_progress <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(from_json(paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
           error = function(e) NULL)
}
