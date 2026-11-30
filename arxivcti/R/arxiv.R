# Этап 1. Получение публикаций arXiv (требования Ф1, Н5) --------------------
#
# Метаданные запрашиваются через arXiv API (Atom) не чаще одного запроса в
# три секунды и в одном соединении, как требуют правила интерфейса.
# Полный текст загружается только для отобранных работ (этап 3).

.arxiv <- new.env(parent = emptyenv())

arxiv_throttle <- function(cfg) {
  last <- .arxiv$last %||% 0
  wait <- (cfg$arxiv$delay_sec %||% 3) - (as.numeric(Sys.time()) - last)
  if (wait > 0) Sys.sleep(wait)
  .arxiv$last <- as.numeric(Sys.time())
}

arxiv_get <- function(cfg, url, query = list()) {
  arxiv_throttle(cfg)
  req <- httr2::request(url) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_user_agent(cfg$arxiv$user_agent) |>
    httr2::req_timeout(120) |>
    httr2::req_error(is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  list(status = httr2::resp_status(resp), resp = resp)
}

#' Запрос к arXiv API
#'
#' @param cfg конфигурация.
#' @param search_query запрос в синтаксисе arXiv API (например `cat:cs.CR`).
#' @param id_list идентификаторы (с версиями или без).
#' @param start,max_results постраничная выборка.
#' @return таблица метаданных (см. [arxiv_parse_atom()]).
#' @export
arxiv_query <- function(cfg, search_query = NULL, id_list = NULL, start = 0,
                        max_results = cfg$arxiv$page_size) {
  q <- compact(list(
    search_query = search_query,
    id_list = if (length(id_list)) paste(id_list, collapse = ","),
    start = start, max_results = max_results,
    sortBy = if (!is.null(search_query)) cfg$arxiv$sort_by,
    sortOrder = if (!is.null(search_query)) "descending"))
  r <- arxiv_get(cfg, cfg$arxiv$api_url, q)
  if (r$status >= 400) cli::cli_abort("arXiv API: HTTP {r$status}")
  arxiv_parse_atom(httr2::resp_body_string(r$resp))
}

#' Разбор ответа arXiv API в формате Atom
#'
#' @param xml_text текст ответа.
#' @return data.frame: `arxiv_id`, `version`, `title`, `abstract`, `authors`
#'   (список), `author_affiliations` (список), `categories` (список),
#'   `primary_category`, `published`, `updated`, `doi`, `comment`,
#'   `journal_ref`.
#' @export
arxiv_parse_atom <- function(xml_text) {
  doc <- xml2::read_xml(xml_text)
  ns <- c(a = "http://www.w3.org/2005/Atom", arxiv = "http://arxiv.org/schemas/atom")
  entries <- xml2::xml_find_all(doc, "//a:entry", ns)
  txt <- function(node, xp) {
    n <- xml2::xml_find_first(node, xp, ns)
    if (inherits(n, "xml_missing")) "" else squish(xml2::xml_text(n))
  }
  rows <- lapply(entries, function(e) {
    idv <- parse_arxiv_id(txt(e, "a:id"))
    if (is.na(idv$version)) return(NULL)  # сообщение об ошибке API
    authors <- xml2::xml_find_all(e, "a:author", ns)
    names_ <- vapply(authors, function(a) txt(a, "a:name"), "")
    affs <- lapply(authors, function(a) {
      squish(xml2::xml_text(xml2::xml_find_all(a, "arxiv:affiliation", ns)))
    })
    cats <- xml2::xml_attr(xml2::xml_find_all(e, "a:category", ns), "term")
    data.frame(
      arxiv_id = idv$id, version = idv$version,
      title = txt(e, "a:title"), abstract = txt(e, "a:summary"),
      authors = I(list(names_)),
      author_affiliations = I(list(stats::setNames(affs, names_))),
      categories = I(list(cats)),
      primary_category = xml2::xml_attr(
        xml2::xml_find_first(e, "arxiv:primary_category", ns), "term") %||% "",
      published = txt(e, "a:published"), updated = txt(e, "a:updated"),
      doi = txt(e, "arxiv:doi"), comment = txt(e, "arxiv:comment"),
      journal_ref = txt(e, "arxiv:journal_ref"),
      stringsAsFactors = FALSE)
  })
  rows <- compact(rows)
  if (!length(rows)) return(empty_meta())
  out <- do.call(rbind, rows)
  out$primary_category[is.na(out$primary_category)] <- ""
  out
}

empty_meta <- function() {
  data.frame(arxiv_id = character(), version = integer(), title = character(),
             abstract = character(), authors = I(list()),
             author_affiliations = I(list()), categories = I(list()),
             primary_category = character(), published = character(),
             updated = character(), doi = character(), comment = character(),
             journal_ref = character(), stringsAsFactors = FALSE)
}

squish <- function(x) stringi::stri_trim_both(stringi::stri_replace_all_regex(x, "\\s+", " "))

#' Новые публикации по профилю
#'
#' Для каждой категории и запроса профиля (требование Ф1) запрашивает работы,
#' обновлённые с начала периода сбора [collect_since()], постранично и с
#' задержкой между запросами (не более `arxiv$max_results` на запрос), и
#' исключает версии, уже имеющиеся в хранилище.
#'
#' @param cfg конфигурация.
#' @param profile профиль.
#' @param store хранилище или `NULL`.
#' @return таблица метаданных новых версий публикаций.
#' @export
arxiv_fetch_new <- function(cfg, profile, store = NULL) {
  since <- collect_since(cfg, store)
  limit <- cfg$arxiv$max_results %||% 400
  all <- list()
  for (q in profile_queries(profile)) {
    start <- 0
    repeat {
      page <- arxiv_query(cfg, search_query = q, start = start,
                          max_results = min(cfg$arxiv$page_size %||% 100, limit - start))
      if (!nrow(page)) break
      all[[length(all) + 1]] <- page
      upd <- as.POSIXct(page$updated, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      start <- start + nrow(page)
      if (min(upd, na.rm = TRUE) < since || start >= limit) break
    }
    log_info(tr("msg.arxiv_fetched"), q, start)
  }
  if (!length(all)) return(empty_meta())
  meta <- do.call(rbind, all)
  meta <- meta[!duplicated(paste(meta$arxiv_id, meta$version)), , drop = FALSE]
  upd <- as.POSIXct(meta$updated, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  meta <- meta[upd >= since, , drop = FALSE]
  if (!is.null(store) && nrow(meta)) {
    known <- store_known_versions(store, meta$arxiv_id)
    meta <- meta[!(paste(meta$arxiv_id, meta$version) %in% known), , drop = FALSE]
  }
  meta
}

#' Начало периода сбора новых публикаций
#'
#' По умолчанию — `arxiv$lookback_days` дней назад. Если сбор какое-то время
#' не запускался, период начинается от последнего сбора (с запасом в сутки):
#' так не пропускаются объявления arXiv между сборами (требования Ф1, Н1).
#' Повторно полученные версии отсеиваются по хранилищу.
#'
#' @param cfg конфигурация.
#' @param store хранилище или `NULL`.
#' @return время (POSIXct, UTC).
#' @export
collect_since <- function(cfg, store = NULL) {
  since <- Sys.time() - (cfg$arxiv$lookback_days %||% 3) * 86400
  last <- last_collect_time(store)
  if (!is.na(last)) since <- min(since, last - 86400)
  since
}

last_collect_time <- function(store) {
  if (is.null(store)) return(as.POSIXct(NA))
  log <- tryCatch(store_select(store, "processing_log", list(stage = "collect"), final = FALSE),
                  error = function(e) NULL)
  ts <- if (!is.null(log)) log$ts[log$state == "done"] else character()
  if (!length(ts)) return(as.POSIXct(NA))
  as.POSIXct(substr(max(ts), 1, 19), tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
}

#' Метаданные публикаций по идентификаторам
#'
#' Используется для наборов пилотной и итоговой оценки, фиксируемых списками
#' идентификаторов с версиями (подраздел 2.2).
#'
#' @param cfg конфигурация.
#' @param ids идентификаторы, например `"2404.08144v2"`.
#' @export
arxiv_get_ids <- function(cfg, ids) {
  chunks <- split(ids, ceiling(seq_along(ids) / 50))
  out <- lapply(chunks, function(ch) arxiv_query(cfg, id_list = ch,
                                                 max_results = length(ch)))
  do.call(rbind, out)
}

# Публикация как список (строка таблицы метаданных).
meta_row <- function(meta, i = 1) {
  r <- as.list(meta[i, , drop = FALSE])
  r$authors <- meta$authors[[i]]
  r$author_affiliations <- meta$author_affiliations[[i]]
  r$categories <- meta$categories[[i]]
  r
}
