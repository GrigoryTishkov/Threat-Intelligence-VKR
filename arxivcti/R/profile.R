# Профиль информационных потребностей (подраздел 2.1) -------------------------
#
# Профиль — входные данные системы: темы, классы систем и программного
# обеспечения, техники атак, значимые для организации, и источники — категории
# arXiv, при необходимости сужаемые ключевыми словами. По источникам
# запрашиваются новые работы (Ф1), по остальному они отбираются и получают
# тему (Ф2). Профиль настраивается в интерфейсе аналитика выбором из каталога
# (inst/profile/catalog.yml); при сохранении увеличивается версия, а прежняя
# версия файла сохраняется в истории: версия и хеш-сумма профиля входят в
# условия обработки каждой записи (подраздел 2.2).

#' Загрузка профиля информационных потребностей
#'
#' Источники arXiv задаются списком `arxiv$sources` (категория и
#' необязательные ключевые слова); прежняя запись `arxiv$categories` (все
#' работы категории) и запросы `arxiv$queries` в синтаксисе arXiv API также
#' принимаются. Тема с `enabled: false` не используется при отборе, но её
#' название сохраняется для прежних записей.
#'
#' @param path путь к YAML-файлу профиля; относительный путь ищется также
#'   среди файлов пакета.
#' @return список с полями профиля и хеш-суммой файла `sha256`.
#' @export
load_profile <- function(path) {
  path <- resolve_path(path)
  p <- yaml::read_yaml(path)
  need <- c("id", "version", "description", "topics")
  miss <- setdiff(need, names(p))
  if (length(miss)) cli::cli_abort(tr("msg.profile_missing"))
  ids <- vapply(p$topics, `[[`, "", "id")
  if (anyDuplicated(ids)) cli::cli_abort(tr("msg.profile_dup_topics"))
  if (any(ids %in% c("none", "unassigned"))) {
    cli::cli_abort(tr("msg.profile_reserved"))
  }
  p$topics <- lapply(p$topics, function(t) {
    t$enabled <- !isFALSE(t$enabled)
    t
  })
  p$arxiv <- normalize_arxiv(p$arxiv %||% list(categories = "cs.CR"))
  p$path <- path
  p$sha256 <- sha256_file(path)
  class(p) <- c("arxivcti_profile", "list")
  p
}

# Источники в единой форме: list(category, keywords); категория без ключевых
# слов — все её работы.
normalize_arxiv <- function(a) {
  src <- lapply(a$sources %||% list(), function(s) list(
    category = s$category, keywords = as.character(unlist(s$keywords %||% list()))))
  for (cat in unlist(a$categories %||% list())) {
    src[[length(src) + 1]] <- list(category = cat, keywords = character())
  }
  list(sources = src, queries = as.character(unlist(a$queries %||% list())))
}

#' @param all `TRUE` — все темы профиля, иначе только отмеченные для отбора.
#' @noRd
profile_topic_ids <- function(profile, all = FALSE) {
  t <- profile$topics %||% list()
  if (!all) t <- Filter(function(x) !isFALSE(x$enabled), t)
  vapply(t, `[[`, "", "id")
}

# Текст профиля для инструкции модели (только отмеченные темы).
profile_topic_lines <- function(profile) {
  vapply(Filter(function(x) !isFALSE(x$enabled), profile$topics), function(t) {
    sprintf("- %s: %s. %s", t$id, t$name, trimws(t$description %||% ""))
  }, "")
}

profile_text <- function(profile) {
  topics <- profile_topic_lines(profile)
  parts <- c(
    paste("Organisation profile:", trimws(profile$description)),
    "Topics of interest (topic id: name. description):", topics,
    if (nzchar(trimws(profile$exclude %||% ""))) paste("Not of interest:", trimws(profile$exclude)),
    if (length(profile$systems)) paste("Systems in use:", paste(unlist(profile$systems), collapse = ", ")),
    if (length(profile$techniques_of_interest))
      paste("Techniques of interest:", paste(unlist(profile$techniques_of_interest), collapse = ", "))
  )
  paste(parts, collapse = "\n")
}

#' Запрос к arXiv API для источника профиля
#'
#' Категория без ключевых слов — все её работы; с ключевыми словами — работы
#' категории, в названии или аннотации которых есть хотя бы одно из слов
#' (фраза ищется целиком).
#'
#' @param category категория arXiv (например `cs.SE`).
#' @param keywords ключевые слова или фразы.
#' @return строка запроса `search_query`.
#' @export
source_query <- function(category, keywords = character()) {
  kw <- unique(trimws(gsub("\"", "", keywords)))
  kw <- kw[nzchar(kw)]
  q <- paste0("cat:", category)
  if (!length(kw)) return(q)
  terms <- unlist(lapply(kw, function(k) c(sprintf("ti:\"%s\"", k), sprintf("abs:\"%s\"", k))))
  sprintf("%s AND (%s)", q, paste(terms, collapse = " OR "))
}

# Поисковые запросы к arXiv API по профилю (требование Ф1).
profile_queries <- function(profile) {
  a <- if (!is.null(profile$arxiv$sources)) profile$arxiv else normalize_arxiv(profile$arxiv)
  q <- c(vapply(a$sources, function(s) source_query(s$category, s$keywords), ""), a$queries)
  unique(q[nzchar(trimws(q))])
}

#' Каталог для настройки профиля: категории arXiv, темы, классы систем
#' @export
profile_catalog <- function() yaml::read_yaml(pkg_file("profile", "catalog.yml"))

# Проверка профиля перед сохранением: сообщения об ошибках (пусто — верно).
profile_problems <- function(p) {
  c(if (!nzchar(trimws(p$name %||% ""))) tr("profile.err_name"),
    if (!nzchar(trimws(p$description %||% ""))) tr("profile.err_description"),
    if (!length(profile_topic_ids(p))) tr("profile.err_topics"),
    if (!length(profile_queries(p))) tr("profile.err_sources"))
}

# Идентификатор новой темы по названию (латиница, без повторов).
topic_slug <- function(name, existing = character()) {
  s <- stringi::stri_trans_general(name, "Russian-Latin/BGN; Latin-ASCII")
  s <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(s)))
  if (!nzchar(s) || grepl("^[0-9]", s)) s <- paste0("topic_", s)
  s <- substr(s, 1, 40)
  base <- s
  i <- 1
  while (s %in% c(existing, "none", "unassigned")) {
    i <- i + 1
    s <- paste0(base, "_", i)
  }
  s
}

bump_version <- function(v) {
  x <- suppressWarnings(as.integer(strsplit(as.character(v %||% "1.0.0"), ".", fixed = TRUE)[[1]]))
  x[is.na(x)] <- 0L
  x <- c(x, 0L, 0L)[1:3]
  paste(x[1], x[2] + 1L, 0L, sep = ".")
}

#' Сохранение профиля
#'
#' Проверяет профиль, увеличивает версию (1.2.0 -> 1.3.0), копирует прежний
#' файл в папку `profile-history` рядом с ним и записывает новый.
#'
#' @param p профиль (список полей).
#' @param path путь к файлу профиля.
#' @return загруженный сохранённый профиль.
#' @export
save_profile <- function(p, path) {
  bad <- profile_problems(p)
  if (length(bad)) cli::cli_abort(c(tr("profile.err_title"), stats::setNames(bad, rep("x", length(bad)))))
  if (file.exists(path)) {
    old <- tryCatch(yaml::read_yaml(path), error = function(e) list())
    hist <- file.path(dirname(path), "profile-history")
    dir.create(hist, showWarnings = FALSE)
    file.copy(path, file.path(hist, sprintf("%s-%s-%s.yml",
      tools::file_path_sans_ext(basename(path)), old$version %||% "0",
      format(Sys.time(), "%Y%m%d-%H%M%S"))))
    p$version <- bump_version(old$version %||% p$version)
  }
  out <- list(
    id = p$id %||% "profile", version = as.character(p$version %||% "1.0.0"), name = p$name,
    description = trimws(p$description),
    arxiv = list(sources = lapply(p$arxiv$sources, function(s) list(
      category = s$category, keywords = as.list(as.character(unlist(s$keywords))))),
      queries = as.list(as.character(unlist(p$arxiv$queries)))),
    topics = lapply(p$topics, function(t) list(id = t$id, name = t$name,
      description = trimws(t$description %||% ""), enabled = !isFALSE(t$enabled))),
    exclude = trimws(p$exclude %||% ""),
    systems = as.list(as.character(unlist(p$systems))),
    techniques_of_interest = as.list(as.character(unlist(p$techniques_of_interest))))
  txt <- c(strsplit(tr("profile.file_header"), "\n", fixed = TRUE)[[1]],
           sprintf(tr("profile.file_saved"), format(Sys.time(), "%Y-%m-%d %H:%M")), "",
           yaml::as.yaml(out, indent.mapping.sequence = TRUE, handlers = list(
             logical = function(x) structure(ifelse(x, "true", "false"), class = "verbatim"))))
  writeLines(enc2utf8(txt), path, useBytes = TRUE)
  load_profile(path)
}
