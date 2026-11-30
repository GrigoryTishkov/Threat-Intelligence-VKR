# Общие вспомогательные функции -------------------------------------------

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

compact <- function(x) x[!vapply(x, is.null, logical(1))]

# Время в UTC в формате, который принимает ClickHouse (DateTime64(3)).
now_utc <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%OS3", tz = "UTC")

# Время в формате STIX 2.1.
stix_time <- function(x = Sys.time()) {
  if (is.character(x)) x <- as.POSIXct(x, tz = "UTC", tryFormats = c(
    "%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d"))
  format(x, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}

log_info <- function(...) {
  if (isTRUE(getOption("arxivcti.quiet"))) return(invisible())
  message(format(Sys.time(), "%H:%M:%S"), " ", sprintf(...))
}

# UUID версии 4 (случайный) — идентификаторы прогонов и событий.
new_id <- function() {
  b <- openssl::rand_bytes(16)
  b[7] <- as.raw(bitwOr(bitwAnd(as.integer(b[7]), 0x0f), 0x40))
  b[9] <- as.raw(bitwOr(bitwAnd(as.integer(b[9]), 0x3f), 0x80))
  format_uuid(b)
}

format_uuid <- function(b) {
  h <- paste(format(as.hexmode(as.integer(b)), width = 2), collapse = "")
  paste(substr(h, 1, 8), substr(h, 9, 12), substr(h, 13, 16),
        substr(h, 17, 20), substr(h, 21, 32), sep = "-")
}

uuid_to_raw <- function(u) {
  h <- gsub("-", "", u, fixed = TRUE)
  as.raw(strtoi(substring(h, seq(1, 31, 2), seq(2, 32, 2)), 16L))
}

# UUID версии 5 (RFC 4122): детерминированные идентификаторы объектов STIX,
# чтобы повторный экспорт той же записи давал те же идентификаторы.
uuid5 <- function(namespace, name) {
  h <- openssl::sha1(c(uuid_to_raw(namespace), charToRaw(enc2utf8(name))))
  b <- as.raw(h)[1:16]
  b[7] <- as.raw(bitwOr(bitwAnd(as.integer(b[7]), 0x0f), 0x50))
  b[9] <- as.raw(bitwOr(bitwAnd(as.integer(b[9]), 0x3f), 0x80))
  format_uuid(b)
}

sha256_text <- function(x) {
  as.vector(unclass(as.character(openssl::sha256(enc2utf8(paste(x, collapse = "\n"))))))
}

sha256_file <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con))
  as.vector(unclass(as.character(openssl::sha256(con))))
}

# Канонический JSON: ключи упорядочены, без пробелов. Используется для
# хеш-сумм условий обработки и идентификаторов наблюдаемых объектов STIX.
sort_keys <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x)) && length(x) > 0) x <- x[order(names(x))]
    x[] <- lapply(x, sort_keys)
  }
  x
}

canonical_json <- function(x) {
  as.character(jsonlite::toJSON(sort_keys(x), auto_unbox = TRUE,
                                null = "null", digits = NA))
}

to_json <- function(x, pretty = FALSE) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
                                na = "null", digits = NA, pretty = pretty))
}

from_json <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

# Подстановка {{name}} в шаблон инструкции.
render_template <- function(template, vars) {
  used <- stringi::stri_extract_all_regex(template, "\\{\\{[a-z_]+\\}\\}")[[1]]
  used <- unique(gsub("[{}]", "", used[!is.na(used)]))
  miss <- setdiff(used, names(vars))
  if (length(miss)) cli::cli_abort(tr("msg.template_vars"))
  for (nm in used) {
    template <- gsub(paste0("{{", nm, "}}"), paste(as.character(vars[[nm]]), collapse = "\n"),
                     template, fixed = TRUE)
  }
  template
}

truncate_chars <- function(x, n) {
  ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)
}

# Число "длинной" строки в целое без предупреждений.
as_int <- function(x, default = 0L) {
  y <- suppressWarnings(as.integer(x))
  y[is.na(y)] <- default
  y
}

# Разбор идентификатора arXiv с версией: "2404.08144v2" -> list(id, version).
parse_arxiv_id <- function(x) {
  x <- sub("^.*(abs|pdf|html)/", "", x)
  x <- sub("^arXiv:", "", x, ignore.case = TRUE)
  m <- regmatches(x, regexec("^(.+?)(?:v(\\d+))?$", x))[[1]]
  list(id = m[2], version = if (nzchar(m[3])) as.integer(m[3]) else NA_integer_)
}

arxiv_key <- function(id, version) paste0(id, "v", version)

package_version_string <- function() {
  tryCatch(as.character(utils::packageVersion("arxivcti")),
           error = function(e) "dev")
}

# Хеш-сумма кода пакета: однозначно указывает версию исходного кода, даже
# если проект установлен из архива без git (условие обработки, подраздел 2.2).
.code_hash <- new.env(parent = emptyenv())
code_sha256 <- function() {
  if (!is.null(.code_hash$value)) return(.code_hash$value)
  ns <- asNamespace("arxivcti")
  nms <- sort(ls(ns, all.names = TRUE))
  nms <- nms[!startsWith(nms, ".__")]
  txt <- vapply(nms, function(n) paste(deparse(get(n, envir = ns)), collapse = "\n"), "")
  .code_hash$value <- sha256_text(c(nms, txt,
    vapply(PROMPT_FILES, prompt_template, "")))
  .code_hash$value
}

# Коммит исходного кода (условие обработки, подраздел 2.2).
git_commit <- function() {
  env <- Sys.getenv("ARXIVCTI_GIT_SHA", "")
  if (nzchar(env)) return(env)
  out <- tryCatch(suppressWarnings(system2("git", c("rev-parse", "HEAD"),
                                           stdout = TRUE, stderr = FALSE)),
                  error = function(e) character())
  if (length(out) == 1 && grepl("^[0-9a-f]{40}$", out)) out else "unknown"
}
