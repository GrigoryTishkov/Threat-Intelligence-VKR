# Хранилище (подраздел 2.3, таблица 2.10) --------------------------------------
#
# Состав таблиц задан один раз (TABLES); по нему создаются таблицы ClickHouse
# и ведётся локальное хранилище (файлы NDJSON) для отладки и тестов без
# сервера. Хранилище ориентировано на добавление: исправленное значение не
# заменяет исходное, а добавляется с новым происхождением; для текущего
# состояния используются таблицы ReplacingMergeTree и чтение с FINAL.
# Повторная вставка с тем же маркером дедупликации не создаёт дубликатов
# (требование Н4).

TS <- "DateTime64(3, 'UTC')"
LCS <- "LowCardinality(String)"

TABLES <- list(
  publications = list(
    cols = c(arxiv_id = "String", version = "UInt16", title = "String",
             authors = "Array(String)", affiliations = "Array(String)",
             author_affiliations = "String", abstract = "String",
             categories = "Array(String)", primary_category = LCS,
             published = "DateTime('UTC')", updated = "DateTime('UTC')", doi = "String",
             relevant = "UInt8", topic_category = LCS, screening_rationale = "String",
             summary = "String", source_type = LCS, source_path = "String",
             source_sha256 = "String", run_id = "String", updated_at = TS),
    engine = "ReplacingMergeTree(updated_at)", order = c("arxiv_id", "version"),
    version_col = "updated_at"),
  fragments = list(
    cols = c(arxiv_id = "String", version = "UInt16", embed_model = LCS,
             position = "UInt32", section = "String", section_type = LCS, kind = LCS,
             label = "String", text = "String", char_start = "UInt32",
             source_sha256 = "String", embedding = "Array(Float32)"),
    engine = "MergeTree", order = c("arxiv_id", "version", "embed_model", "position")),
  methods = list(
    cols = c(arxiv_id = "String", version = "UInt16", run_id = "String",
             method_id = "String", name = "String", method_type = LCS,
             description = "String", target = "String", attacker_requirements = "String",
             fstec_level = LCS, defenses = "String", defenses_reported = "UInt8",
             limitations = "String", validation_type = LCS,
             techniques = "Array(String)", no_match = "UInt8", updated_at = TS),
    engine = "ReplacingMergeTree(updated_at)",
    order = c("arxiv_id", "version", "run_id", "method_id"), version_col = "updated_at"),
  results = list(
    cols = c(arxiv_id = "String", version = "UInt16", run_id = "String",
             result_id = "String", method_id = "String", metric = "String",
             value = "String", unit = "String", conditions = "String",
             evaluation = "String", baseline = "String", context_complete = "UInt8",
             updated_at = TS),
    engine = "ReplacingMergeTree(updated_at)",
    order = c("arxiv_id", "version", "run_id", "result_id"), version_col = "updated_at"),
  entities = list(
    cols = c(arxiv_id = "String", version = "UInt16", run_id = "String",
             entity_id = "String", type = LCS, text = "String", normalized = "String",
             role = LCS, method_ids = "Array(String)", kb_ref = "String", updated_at = TS),
    engine = "ReplacingMergeTree(updated_at)",
    order = c("arxiv_id", "version", "run_id", "entity_id"), version_col = "updated_at"),
  field_values = list(
    cols = c(arxiv_id = "String", version = "UInt16", run_id = "String",
             element_type = LCS, element_id = "String", field = LCS, value = "String",
             provenance = LCS, quotes = "Array(String)", quote_sections = "Array(String)",
             quote_positions = "Array(UInt32)", derived_from = "Array(String)",
             previous_value = "String", author = "String", comment = "String",
             added_at = TS),
    engine = "MergeTree",
    order = c("arxiv_id", "version", "element_id", "field", "added_at")),
  mappings = list(
    cols = c(arxiv_id = "String", version = "UInt16", run_id = "String",
             element_id = "String", kb = LCS, kb_version = "String",
             external_id = "String", name = "String", provenance = LCS,
             rationale = "String", quotes = "Array(String)", score = "Float32",
             removed = "UInt8", added_at = TS),
    engine = "ReplacingMergeTree(added_at)",
    order = c("arxiv_id", "version", "run_id", "element_id", "kb", "kb_version", "external_id"),
    version_col = "added_at"),
  techniques = list(
    cols = c(kb = LCS, kb_version = "String", external_id = "String", name = "String",
             description = "String", tactics = "Array(String)", url = "String",
             embed_model = LCS, embedding = "Array(Float32)", updated_at = TS),
    engine = "ReplacingMergeTree(updated_at)", order = c("kb", "kb_version", "external_id"),
    version_col = "updated_at"),
  processing_log = list(
    cols = c(event_id = "String", arxiv_id = "String", version = "UInt16",
             run_id = "String", stage = LCS, state = LCS, message = "String",
             conditions = "String", prompt_tokens = "UInt32",
             completion_tokens = "UInt32", llm_calls = "UInt16", duration_ms = "UInt32",
             ts = TS),
    engine = "MergeTree", order = c("arxiv_id", "ts"))
)

#' DDL таблиц ClickHouse
#'
#' @param database база данных.
#' @param emb_dim размерность эмбеддингов (для индекса векторного сходства).
#' @param vector_index,text_index создавать ли индексы по фрагментам.
#' @return символьный вектор операторов CREATE.
#' @export
clickhouse_ddl <- function(database = "arxivcti", emb_dim = 768, vector_index = TRUE,
                           text_index = TRUE) {
  c(sprintf("CREATE DATABASE IF NOT EXISTS %s", database),
    vapply(names(TABLES), function(t) {
      s <- TABLES[[t]]
      cols <- sprintf("    %s %s", names(s$cols), s$cols)
      idx <- character()
      if (t == "fragments") {
        if (vector_index) idx <- c(idx, sprintf(
          "    INDEX emb_idx embedding TYPE vector_similarity('hnsw', 'cosineDistance', %d)",
          as.integer(emb_dim)))
        if (text_index) idx <- c(idx,
          "    INDEX text_idx text TYPE text(tokenizer = splitByNonAlpha, preprocessor = lowerUTF8(text))")
      }
      sprintf("CREATE TABLE IF NOT EXISTS %s.%s\n(\n%s\n)\nENGINE = %s\nORDER BY (%s)\nSETTINGS non_replicated_deduplication_window = 1000",
              database, t, paste(c(cols, idx), collapse = ",\n"), s$engine,
              paste(s$order, collapse = ", "))
    }, ""))
}

#' Открыть хранилище
#'
#' @param cfg конфигурация (`storage$backend`: `local` или `clickhouse`).
#' @export
open_store <- function(cfg = load_config()) {
  if (identical(cfg$storage$backend, "clickhouse")) {
    ch <- cfg$clickhouse
    s <- structure(list(backend = "clickhouse", url = ch$url, database = ch$database,
                        user = ch$user, password = secret(ch$password_env)),
                   class = c("arxivcti_store_clickhouse", "arxivcti_store"))
  } else {
    dir <- file.path(cfg$storage$dir, "tables")
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    s <- structure(list(backend = "local", dir = dir),
                   class = c("arxivcti_store_local", "arxivcti_store"))
  }
  s
}

#' Создание таблиц хранилища
#' @param store хранилище.
#' @param cfg конфигурация.
#' @export
store_init <- function(store, cfg = load_config()) {
  if (inherits(store, "arxivcti_store_clickhouse")) {
    emb <- identical(cfg$retrieval$method, "embeddings")
    ddl <- clickhouse_ddl(store$database, cfg$embeddings$dim,
                          isTRUE(cfg$clickhouse$vector_index) && emb,
                          isTRUE(cfg$clickhouse$text_index))
    # базы ещё может не быть, поэтому она создаётся вне её контекста
    ch_exec(store, ddl[1], database = NULL)
    for (q in ddl[-1]) ch_exec(store, q)
  }
  invisible(store)
}

# Приведение строк к составу и типам таблицы ----------------------------------
prep_rows <- function(rows, table) {
  spec <- TABLES[[table]]$cols
  if (is.data.frame(rows)) rows <- lapply(seq_len(nrow(rows)), function(i) {
    r <- as.list(rows[i, , drop = FALSE])
    lapply(r, function(x) if (is.list(x)) x[[1]] else x)
  })
  lapply(rows, function(r) {
    out <- list()
    for (nm in names(spec)) {
      tp <- spec[[nm]]
      x <- r[[nm]]
      out[[nm]] <- if (startsWith(tp, "Array(")) {
        x <- unlist(x)
        I(if (grepl("Float", tp)) as.numeric(x %||% numeric())
          else if (grepl("UInt", tp)) as.integer(x %||% integer())
          else as.character(x %||% character()))
      } else if (grepl("^U?Int", tp)) {
        as_int(x %||% 0L)[1]
      } else if (grepl("^Float", tp)) {
        v <- suppressWarnings(as.numeric(x %||% 0))[1]
        if (is.na(v)) 0 else v
      } else if (grepl("^DateTime", tp)) {
        ch_datetime(x)
      } else {
        v <- as.character(x %||% "")[1]
        if (is.na(v)) "" else v
      }
    }
    out
  })
}

ch_datetime <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) return(now_utc())
  x <- sub("Z$", "", sub("T", " ", x[1]))
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", x)) x <- paste(x, "00:00:00")
  x
}

rows_to_ndjson <- function(rows) {
  vapply(rows, function(r) as.character(jsonlite::toJSON(r, auto_unbox = TRUE, digits = 6,
                                                          null = "null")), "")
}

parse_ndjson <- function(lines, table) {
  lines <- lines[nzchar(lines)]
  spec <- TABLES[[table]]$cols
  if (!length(lines)) {
    df <- as.data.frame(lapply(spec, function(tp) {
      if (startsWith(tp, "Array(")) I(list()) else if (grepl("Int|Float", tp)) numeric() else character()
    }), stringsAsFactors = FALSE)
    return(df)
  }
  df <- jsonlite::fromJSON(paste0("[", paste(lines, collapse = ","), "]"), simplifyVector = TRUE)
  for (nm in names(spec)) {
    if (startsWith(spec[[nm]], "Array(") && nm %in% names(df)) {
      df[[nm]] <- lapply(df[[nm]], function(x) unlist(x) %||% (if (grepl("Float", spec[[nm]])) numeric() else character()))
    }
  }
  df
}

#' Добавление строк в таблицу
#'
#' @param store хранилище.
#' @param table имя таблицы из TABLES.
#' @param rows список строк (именованных списков) или data.frame.
#' @param token маркер дедупликации: повторная вставка с тем же маркером не
#'   создаёт дубликатов.
#' @export
store_insert <- function(store, table, rows, token = NULL) UseMethod("store_insert")

#' Чтение строк таблицы
#'
#' @param store хранилище.
#' @param table имя таблицы.
#' @param where список условий равенства (вектор значений — условие IN).
#' @param final для таблиц ReplacingMergeTree — только текущие версии строк.
#' @export
store_select <- function(store, table, where = list(), final = TRUE) UseMethod("store_select")

# Локальное хранилище ---------------------------------------------------------
#' @export
store_insert.arxivcti_store_local <- function(store, table, rows, token = NULL) {
  if (!length(rows) || (is.data.frame(rows) && !nrow(rows))) return(invisible(0L))
  tok_file <- file.path(store$dir, ".dedup_tokens")
  if (!is.null(token)) {
    key <- paste(table, token, sep = "\t")
    if (file.exists(tok_file) && key %in% readLines(tok_file, warn = FALSE)) return(invisible(0L))
  }
  lines <- rows_to_ndjson(prep_rows(rows, table))
  con <- file(file.path(store$dir, paste0(table, ".ndjson")), open = "a", encoding = "UTF-8")
  writeLines(lines, con)
  close(con)
  if (!is.null(token)) cat(key, "\n", file = tok_file, append = TRUE, sep = "")
  invisible(length(lines))
}

#' @export
store_select.arxivcti_store_local <- function(store, table, where = list(), final = TRUE) {
  f <- file.path(store$dir, paste0(table, ".ndjson"))
  lines <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  df <- parse_ndjson(lines, table)
  for (nm in names(where)) {
    if (!nrow(df)) break
    df <- df[as.character(df[[nm]]) %in% as.character(where[[nm]]), , drop = FALSE]
  }
  vc <- TABLES[[table]]$version_col
  if (final && !is.null(vc) && nrow(df)) {
    df <- df[order(df[[vc]]), , drop = FALSE]
    key <- do.call(paste, c(df[TABLES[[table]]$order], sep = "\r"))
    df <- df[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  }
  rownames(df) <- NULL
  df
}

# ClickHouse (HTTP-интерфейс, параметризованные запросы) ---------------------
ch_request <- function(store, body, query = list(), settings = list(), params = list(),
                       database = store$database) {
  if (length(params)) names(params) <- paste0("param_", names(params))
  q <- c(if (!is.null(database)) list(database = database), settings, params)
  httr2::request(store$url) |>
    httr2::req_url_query(!!!q) |>
    httr2::req_headers(`X-ClickHouse-User` = store$user, `X-ClickHouse-Key` = store$password) |>
    httr2::req_body_raw(enc2utf8(body), type = "text/plain; charset=utf-8") |>
    httr2::req_timeout(300) |>
    httr2::req_error(body = function(resp) {
      if (httr2::resp_has_body(resp)) truncate_chars(httr2::resp_body_string(resp), 1000) else ""
    })
}

ch_exec <- function(store, sql, params = list(), settings = list(),
                    database = store$database) {
  httr2::req_perform(ch_request(store, sql, settings = settings, params = params,
                                database = database))
  invisible(TRUE)
}

#' Запрос к ClickHouse
#'
#' @param store хранилище ClickHouse.
#' @param sql запрос SELECT с параметрами вида `{name:Type}`.
#' @param params значения параметров.
#' @param table таблица (для приведения типов массивов) или `NULL`.
#' @export
ch_query <- function(store, sql, params = list(), table = NULL) {
  params <- lapply(params, function(p) {
    if (length(p) > 1 || is.list(p)) paste0("[", paste0("'", gsub("'", "\\\\'", unlist(p)), "'", collapse = ","), "]") else p
  })
  resp <- httr2::req_perform(ch_request(store, paste(sql, "FORMAT JSONEachRow"), params = params))
  txt <- if (httr2::resp_has_body(resp)) httr2::resp_body_string(resp) else ""
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  if (!is.null(table)) return(parse_ndjson(lines %||% character(), table))
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return(data.frame())
  jsonlite::fromJSON(paste0("[", paste(lines, collapse = ","), "]"))
}

#' @export
store_insert.arxivcti_store_clickhouse <- function(store, table, rows, token = NULL) {
  if (!length(rows) || (is.data.frame(rows) && !nrow(rows))) return(invisible(0L))
  lines <- rows_to_ndjson(prep_rows(rows, table))
  settings <- list(async_insert = 0, date_time_input_format = "best_effort")
  if (!is.null(token)) settings$insert_deduplication_token <- substr(sha256_text(c(table, token)), 1, 40)
  q <- sprintf("INSERT INTO %s.%s FORMAT JSONEachRow", store$database, table)
  req <- ch_request(store, paste(lines, collapse = "\n"), query = list(),
                    settings = c(list(query = q), settings))
  httr2::req_perform(req)
  invisible(length(lines))
}

#' @export
store_select.arxivcti_store_clickhouse <- function(store, table, where = list(), final = TRUE) {
  spec <- TABLES[[table]]$cols
  conds <- character(); params <- list()
  for (nm in names(where)) {
    tp <- sub("LowCardinality\\((.*)\\)", "\\1", spec[[nm]])
    if (length(where[[nm]]) > 1) {
      conds <- c(conds, sprintf("%s IN {%s:Array(%s)}", nm, nm, tp))
    } else conds <- c(conds, sprintf("%s = {%s:%s}", nm, nm, tp))
    params[[nm]] <- where[[nm]]
  }
  fin <- if (final && !is.null(TABLES[[table]]$version_col)) " FINAL" else ""
  sql <- sprintf("SELECT * FROM %s.%s%s%s", store$database, table, fin,
                 if (length(conds)) paste(" WHERE", paste(conds, collapse = " AND ")) else "")
  ch_query(store, sql, params, table)
}

# Операции уровня записи -------------------------------------------------------

store_known_versions <- function(store, ids) {
  d <- store_select(store, "publications", list(arxiv_id = unique(ids)))
  if (!nrow(d)) return(character())
  paste(d$arxiv_id, d$version)
}

# Строка публикации обновляется целиком (ReplacingMergeTree).
store_put_publication <- function(store, pub, fields = list()) {
  cur <- store_select(store, "publications", list(arxiv_id = pub$arxiv_id,
                                                  version = pub$version))
  row <- if (nrow(cur)) prep_rows(cur, "publications")[[1]] else list(
    arxiv_id = pub$arxiv_id, version = pub$version, title = pub$title,
    authors = unlist(pub$authors), abstract = pub$abstract,
    categories = unlist(pub$categories), primary_category = pub$primary_category %||% "",
    published = pub$published, updated = pub$updated, doi = pub$doi %||% "")
  row[names(fields)] <- fields
  row$updated_at <- now_utc()
  store_insert(store, "publications", list(row))
}

store_put_fragments <- function(store, pub, fragments, emb, source, model) {
  rows <- lapply(seq_len(nrow(fragments)), function(i) {
    r <- as.list(fragments[i, ])
    r$arxiv_id <- pub$arxiv_id; r$version <- pub$version
    r$embed_model <- if (!is.null(emb)) model else ""
    r$embedding <- if (!is.null(emb)) emb[i, ] else numeric()
    r$source_sha256 <- source$sha256
    r
  })
  store_insert(store, "fragments", rows,
               token = paste(pub$arxiv_id, pub$version, source$sha256, model))
}

#' Фрагменты публикации из хранилища
#' @param store хранилище.
#' @param arxiv_id,version публикация.
#' @export
store_get_fragments <- function(store, arxiv_id, version) {
  d <- store_select(store, "fragments", list(arxiv_id = arxiv_id, version = version))
  if (!nrow(d)) return(list(fragments = NULL, emb = NULL))
  # последняя загрузка (модель эмбеддингов) и без дубликатов позиций
  d <- d[d$embed_model == d$embed_model[nrow(d)], , drop = FALSE]
  d <- d[!duplicated(d$position), , drop = FALSE]
  d <- d[order(d$position), , drop = FALSE]
  emb <- if (length(d$embedding[[1]])) do.call(rbind, d$embedding) else NULL
  fr <- d[c("position", "section", "section_type", "kind", "label", "text", "char_start")]
  list(fragments = fr, emb = emb)
}

fv_row <- function(rec, element_type, element_id, field, v, author = "system") {
  ev <- v$evidence %||% list()
  list(arxiv_id = rec$publication$arxiv_id, version = rec$publication$version,
       run_id = rec$run_id, element_type = element_type, element_id = element_id,
       field = field, value = if (is.list(v$value)) to_json(v$value) else as.character(v$value),
       provenance = v$provenance,
       quotes = vapply(ev, function(e) e$quote, ""),
       quote_sections = vapply(ev, function(e) e$section, ""),
       quote_positions = vapply(ev, function(e) as.integer(e$position), 0L),
       derived_from = v$derived_from %||% character(), author = author,
       added_at = rec$created_at)
}

#' Строки таблиц по записи
#' @param rec запись.
#' @export
record_rows <- function(rec) {
  p <- rec$publication
  base <- list(arxiv_id = p$arxiv_id, version = p$version, run_id = rec$run_id,
               updated_at = rec$created_at)
  fvs <- list(fv_row(rec, "publication", "P", "topic", p$topic))
  if (!is.null(p$summary)) fvs[[length(fvs) + 1]] <- fv_row(rec, "publication", "P", "summary", p$summary)
  methods <- lapply(rec$methods, function(m) {
    f <- m$fields
    for (nm in names(f)) fvs[[length(fvs) + 1]] <<- fv_row(rec, "method", m$element_id, nm, f[[nm]])
    c(base, list(method_id = m$element_id, name = value_text(f$name),
                 method_type = value_text(f$method_type), description = value_text(f$description),
                 target = value_text(f$target),
                 attacker_requirements = value_text(f$attacker_requirements),
                 fstec_level = f$intruder_level$value$fstec_level %||% "",
                 defenses = value_text(f$defenses),
                 defenses_reported = as.integer(!is.null(f$defenses) && !isTRUE(f$defenses$not_reported)),
                 limitations = value_text(f$limitations),
                 validation_type = value_text(f$validation_type),
                 techniques = vapply(m$mappings %||% list(), function(x) x$external_id, ""),
                 no_match = as.integer(isTRUE(m$no_match))))
  })
  results <- lapply(rec$results, function(r) {
    f <- r$fields
    for (nm in names(f)) fvs[[length(fvs) + 1]] <<- fv_row(rec, "result", r$element_id, nm, f[[nm]])
    c(base, list(result_id = r$element_id, method_id = r$method_id,
                 metric = value_text(f$metric), value = value_text(f$value),
                 unit = value_text(f$unit), conditions = value_text(f$conditions),
                 evaluation = value_text(f$evaluation), baseline = value_text(f$baseline),
                 context_complete = as.integer(isTRUE(r$context_complete))))
  })
  entities <- lapply(rec$entities, function(e) {
    f <- e$fields
    for (nm in names(f)) fvs[[length(fvs) + 1]] <<- fv_row(rec, "entity", e$element_id, nm, f[[nm]])
    c(base, list(entity_id = e$element_id, type = e$type, text = value_text(f$text),
                 normalized = value_text(f$normalized), role = value_text(f$role),
                 method_ids = e$method_ids, kb_ref = e$kb_ref %||% ""))
  })
  mappings <- unlist(lapply(rec$methods, function(m) lapply(m$mappings %||% list(), function(x) {
    list(arxiv_id = p$arxiv_id, version = p$version, run_id = rec$run_id,
         element_id = m$element_id, kb = x$kb, kb_version = x$kb_version,
         external_id = x$external_id, name = x$name, provenance = x$provenance,
         rationale = x$rationale %||% "",
         quotes = vapply(x$evidence %||% list(), function(e) e$quote, ""),
         score = x$score %||% 0, removed = 0L, added_at = rec$created_at)
  })), recursive = FALSE)
  list(methods = methods, results = results, entities = entities,
       field_values = fvs, mappings = mappings %||% list())
}

store_put_record <- function(store, rec) {
  rows <- record_rows(rec)
  for (t in names(rows)) store_insert(store, t, rows[[t]], token = paste(t, rec$run_id))
  p <- rec$publication
  store_put_publication(store, list(arxiv_id = p$arxiv_id, version = p$version,
                                    title = p$title, authors = p$authors, abstract = p$abstract,
                                    categories = p$categories, published = p$published,
                                    updated = p$updated, doi = p$doi),
                        list(summary = p$summary$value %||% "", run_id = rec$run_id,
                             topic_category = p$topic$value))
  # полная запись в JSON рядом с исходным файлом — для экспорта и проверки
  invisible(rec)
}

#' Исправление значения аналитиком (требование Ф10)
#'
#' Добавляет значение с происхождением «уточнено аналитиком»; исходное
#' значение сохраняется в истории (поле `previous_value`).
#'
#' @param store хранилище.
#' @param arxiv_id,version,run_id запись.
#' @param element_type `publication`, `method`, `result` или `entity`.
#' @param element_id идентификатор элемента (`P`, `M1`, `R2`, `E3`).
#' @param field поле.
#' @param value новое значение.
#' @param analyst учётная запись аналитика.
#' @param comment комментарий.
#' @param quote подтверждающая цитата (необязательно).
#' @export
store_add_correction <- function(store, arxiv_id, version, run_id, element_type, element_id,
                                 field, value, analyst, comment = "", quote = NULL) {
  cur <- store_select(store, "field_values", list(arxiv_id = arxiv_id, version = version,
                                                  element_id = element_id, field = field),
                      final = FALSE)
  cur <- cur[cur$run_id == run_id, , drop = FALSE]
  prev <- if (nrow(cur)) cur$value[order(cur$added_at)][nrow(cur)] else ""
  ev <- list()
  if (!is.null(quote) && nzchar(quote)) {
    fr <- store_get_fragments(store, arxiv_id, version)$fragments
    loc <- locate_quote(quote, build_quote_index(fr, version))
    if (isTRUE(loc$found)) ev <- list(loc)
  }
  row <- list(arxiv_id = arxiv_id, version = version, run_id = run_id,
              element_type = element_type, element_id = element_id, field = field,
              value = value, provenance = "analyst",
              quotes = vapply(ev, function(e) e$quote, ""),
              quote_sections = vapply(ev, function(e) e$section, ""),
              quote_positions = vapply(ev, function(e) as.integer(e$position), 0L),
              previous_value = prev, author = analyst, comment = comment,
              added_at = now_utc())
  store_insert(store, "field_values", list(row))
  # текущее состояние элемента для поиска и панелей
  tbl <- switch(element_type, method = "methods", result = "results", entity = "entities", NULL)
  key <- switch(element_type, method = "method_id", result = "result_id", entity = "entity_id", NULL)
  if (!is.null(tbl)) {
    w <- list(arxiv_id = arxiv_id, version = version, run_id = run_id)
    w[[key]] <- element_id
    el <- store_select(store, tbl, w)
    if (nrow(el) && field %in% names(el)) {
      r <- prep_rows(el, tbl)[[1]]
      r[[field]] <- value
      r$updated_at <- now_utc()
      store_insert(store, tbl, list(r))
    }
  }
  # тема и краткое содержание — также в таблице публикаций (поиск, панели)
  if (identical(element_type, "publication") && field %in% c("topic", "summary")) {
    col <- if (field == "topic") "topic_category" else "summary"
    store_put_publication(store, list(arxiv_id = arxiv_id, version = version),
                          stats::setNames(list(value), col))
  }
  invisible(row)
}

#' Запись о публикации из хранилища
#'
#' Восстанавливает запись по таблицам (с учётом исправлений аналитика:
#' для каждого поля берётся последнее добавленное значение).
#'
#' @param store хранилище.
#' @param arxiv_id,version публикация.
#' @param run_id прогон (по умолчанию текущий прогон публикации).
#' @param original `TRUE` — запись в том виде, в каком её сформировала
#'   система, без исправлений аналитика (для оценки качества системы).
#' @export
store_get_record <- function(store, arxiv_id, version, run_id = NULL, original = FALSE) {
  pub <- store_select(store, "publications", list(arxiv_id = arxiv_id, version = version))
  if (!nrow(pub)) cli::cli_abort(tr("msg.no_publication"))
  run_id <- run_id %||% pub$run_id[1]
  w <- list(arxiv_id = arxiv_id, version = version, run_id = run_id)
  fvs <- store_select(store, "field_values", list(arxiv_id = arxiv_id, version = version),
                      final = FALSE)
  fvs <- fvs[fvs$run_id == run_id, , drop = FALSE]
  if (original) fvs <- fvs[fvs$provenance != "analyst", , drop = FALSE]
  fvs <- fvs[order(fvs$added_at), , drop = FALSE]
  fvs <- fvs[!duplicated(paste(fvs$element_id, fvs$field), fromLast = TRUE), , drop = FALSE]
  get_fv <- function(el, field) {
    r <- fvs[fvs$element_id == el & fvs$field == field, , drop = FALSE]
    if (!nrow(r)) return(NULL)
    val <- r$value[1]
    if (grepl("^[\\[{]", val)) val <- tryCatch(from_json(val), error = function(e) val)
    ev <- Map(function(q, s, pos) list(quote = q, section = s, position = pos, version = version,
                                       kind = "", label = ""),
              r$quotes[[1]], r$quote_sections[[1]], r$quote_positions[[1]])
    list(value = val, provenance = r$provenance[1], evidence = unname(ev),
         derived_from = r$derived_from[[1]], author = r$author[1],
         previous_value = r$previous_value[1])
  }
  fields_of <- function(el) {
    nms <- unique(fvs$field[fvs$element_id == el])
    stats::setNames(lapply(nms, function(n) get_fv(el, n)), nms)
  }
  maps <- store_select(store, "mappings", w)
  maps <- maps[maps$removed == 0, , drop = FALSE]
  m <- store_select(store, "methods", w)
  methods <- lapply(seq_len(nrow(m)), function(i) {
    mm <- maps[maps$element_id == m$method_id[i], , drop = FALSE]
    list(element_id = m$method_id[i], fields = fields_of(m$method_id[i]),
         no_match = m$no_match[i] == 1,
         mappings = lapply(seq_len(nrow(mm)), function(k) list(
           kb = mm$kb[k], kb_version = mm$kb_version[k], external_id = mm$external_id[k],
           name = mm$name[k], provenance = mm$provenance[k], rationale = mm$rationale[k],
           evidence = lapply(mm$quotes[[k]], function(q) list(quote = q)))))
  })
  r <- store_select(store, "results", w)
  results <- lapply(seq_len(nrow(r)), function(i) list(
    element_id = r$result_id[i], method_id = r$method_id[i], fields = fields_of(r$result_id[i]),
    context_complete = r$context_complete[i] == 1))
  e <- store_select(store, "entities", w)
  entities <- lapply(seq_len(nrow(e)), function(i) {
    f <- fields_of(e$entity_id[i])
    # таблица entities хранит текущий тип; исходный — в истории значений
    type <- if (original && is.character(f$type$value)) f$type$value else e$type[i]
    list(element_id = e$entity_id[i], type = type, method_ids = e$method_ids[[i]],
         kb_ref = e$kb_ref[i], fields = f)
  })
  log <- store_select(store, "processing_log", list(arxiv_id = arxiv_id), final = FALSE)
  cond <- log$conditions[log$run_id == run_id & nzchar(log$conditions) & log$stage == "record"]
  affs <- tryCatch(from_json(pub$author_affiliations[1]), error = function(e) list())
  rec <- list(
    record_id = arxiv_key(arxiv_id, version), run_id = run_id,
    created_at = pub$updated_at[1],
    publication = list(arxiv_id = arxiv_id, version = as.integer(version), title = pub$title[1],
      authors = pub$authors[[1]], abstract = pub$abstract[1], categories = pub$categories[[1]],
      primary_category = pub$primary_category[1], published = pub$published[1],
      updated = pub$updated[1], doi = pub$doi[1],
      affiliations = lapply(affs, function(a) c(a, list(provenance = "reported", source = pub$source_type[1]))),
      topic = get_fv("P", "topic") %||% fv(pub$topic_category[1], "inferred"),
      relevant = pub$relevant[1] == 1,
      screening_rationale = pub$screening_rationale[1], summary = get_fv("P", "summary"),
      source = list(type = pub$source_type[1], sha256 = pub$source_sha256[1])),
    methods = methods, results = results, entities = entities,
    conditions = if (length(cond)) from_json(cond[length(cond)]) else list(),
    checks = list(), usage = list())
  class(rec) <- c("arxivcti_record", "list")
  rec
}

#' Сохранение справочников в хранилище (таблица techniques)
#'
#' Таблица содержит техники ATT&CK и ATLAS с эмбеддингами описаний и классы
#' CWE (столбец `kb`) для проверки идентификаторов.
#'
#' @param store хранилище.
#' @param kb справочники.
#' @export
store_put_techniques <- function(store, kb) {
  rows_of <- function(t, emb) lapply(seq_len(nrow(t)), function(i) list(
    kb = t$kb[i], kb_version = t$kb_version[i], external_id = t$external_id[i],
    name = t$name[i], description = t$description[i], tactics = t$tactics[[i]],
    url = t$url[i], embed_model = kb$embed_model %||% "",
    embedding = if (!is.null(emb)) emb[i, ] else numeric()))
  rows <- rows_of(kb$techniques, kb$emb)
  if (!is.null(kb$cwe)) rows <- c(rows, rows_of(kb$cwe, NULL))
  store_insert(store, "techniques", rows,
               token = paste("techniques", kb$sha256, kb$embed_model %||% ""))
}
