# Поиск (требование Ф9, сценарий «поиск по объекту», подраздел 2.3) ----------

#' Поиск публикаций по сущности
#'
#' Ищет записи по нормализованному значению сущности (CVE, CWE, хеш-сумма,
#' семейство ВПО, продукт, группировка). Работы, исследующие объект,
#' выдаются раньше работ, использующих его как средство или лишь
#' упоминающих.
#'
#' @param store хранилище.
#' @param value значение (например `"CVE-2024-21626"`).
#' @param type тип сущности или `NULL`.
#' @export
search_entity <- function(store, value, type = NULL) {
  n <- if (!is.null(type)) normalize_entity(type, value)$normalized else value
  if (!nzchar(n)) n <- value
  e <- store_select(store, "entities", compact(list(type = type)))
  e <- e[tolower(e$normalized) == tolower(n) | tolower(e$text) == tolower(value), , drop = FALSE]
  if (!nrow(e)) return(e)
  e <- current_runs(store, e)
  e$role_rank <- unname(ROLE_RANK[e$role])
  e <- e[order(-e$role_rank, e$arxiv_id), c("arxiv_id", "version", "entity_id", "type",
                                            "text", "normalized", "role"), drop = FALSE]
  attach_titles(store, e)
}

#' Поиск публикаций по технике ATT&CK или ATLAS
#' @param store хранилище.
#' @param technique идентификатор техники (например `"T1190"`).
#' @param include_sub включать подтехники.
#' @export
search_technique <- function(store, technique, include_sub = TRUE) {
  m <- store_select(store, "mappings")
  m <- m[m$removed == 0, , drop = FALSE]
  hit <- m$external_id == technique |
    (include_sub & startsWith(m$external_id, paste0(technique, ".")))
  m <- current_runs(store, m[hit, , drop = FALSE])
  attach_titles(store, m[c("arxiv_id", "version", "element_id", "external_id", "name",
                           "provenance")])
}

#' Полнотекстовый поиск по фрагментам
#' @param store хранилище.
#' @param query слова запроса (все должны встречаться во фрагменте).
#' @param limit число фрагментов.
#' @export
search_fulltext <- function(store, query, limit = 50) {
  words <- unique(tolower(strsplit(squish(query), " ")[[1]]))
  if (inherits(store, "arxivcti_store_clickhouse")) {
    sql <- sprintf(paste("SELECT arxiv_id, version, position, section, text FROM %s.fragments",
                         "WHERE hasAllTokens(text, {q:String}) LIMIT %d"), store$database, limit)
    return(ch_query(store, sql, list(q = paste(words, collapse = " "))))
  }
  f <- store_select(store, "fragments")
  if (!nrow(f)) return(f)
  lt <- tolower(f$text)
  ok <- Reduce(`&`, lapply(words, function(w) grepl(w, lt, fixed = TRUE)), TRUE)
  f <- f[ok & !duplicated(paste(f$arxiv_id, f$version, f$position)), , drop = FALSE]
  utils::head(f[c("arxiv_id", "version", "position", "section", "text")], limit)
}

#' Смысловой поиск по фрагментам
#'
#' @param store хранилище.
#' @param cfg конфигурация (модель эмбеддингов).
#' @param query запрос на естественном языке.
#' @param k число фрагментов.
#' @export
search_semantic <- function(store, cfg, query, k = 20) {
  q <- llm_embed(cfg, query, "query")[1, ]
  if (inherits(store, "arxivcti_store_clickhouse")) {
    sql <- sprintf(paste(
      "SELECT arxiv_id, version, position, section, text,",
      "cosineDistance(embedding, {q:Array(Float32)}) AS distance FROM %s.fragments",
      "WHERE embed_model = {m:String} ORDER BY distance ASC LIMIT %d"), store$database, as.integer(k))
    return(ch_query(store, sql, list(q = paste0("[", paste(signif(q, 7), collapse = ","), "]"),
                                     m = cfg$embeddings$model)))
  }
  f <- store_select(store, "fragments", list(embed_model = cfg$embeddings$model))
  if (!nrow(f)) return(f)
  f <- f[!duplicated(paste(f$arxiv_id, f$version, f$position)), , drop = FALSE]
  sims <- vapply(f$embedding, function(e) sum(e * q), 0)
  f$distance <- 1 - sims
  utils::head(f[order(f$distance), c("arxiv_id", "version", "position", "section", "text",
                                     "distance")], k)
}

# Только элементы текущего прогона каждой публикации.
current_runs <- function(store, d) {
  if (!nrow(d)) return(d)
  p <- store_select(store, "publications", list(arxiv_id = unique(d$arxiv_id)))
  cur <- paste(p$arxiv_id, p$version, p$run_id)
  d[paste(d$arxiv_id, d$version, d$run_id) %in% cur, , drop = FALSE]
}

attach_titles <- function(store, d) {
  if (!nrow(d)) return(d)
  p <- store_select(store, "publications", list(arxiv_id = unique(d$arxiv_id)))
  d$title <- p$title[match(paste(d$arxiv_id, d$version), paste(p$arxiv_id, p$version))]
  d
}
