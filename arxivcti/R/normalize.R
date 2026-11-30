# Нормализация и проверка формата идентификаторов (этап 6, таблица 2.6) ----

RX <- list(
  cve = "CVE[-\u2010-\u2015 ]?\\d{4}[-\u2010-\u2015 ]?\\d{4,7}",
  cwe = "CWE[-\u2010-\u2015 ]?\\d{1,4}",
  technique = "(?:AML\\.)?T\\d{4}(?:\\.\\d{3})?",
  hash = "(?<![0-9A-Fa-f])(?:[0-9A-Fa-f]{128}|[0-9A-Fa-f]{64}|[0-9A-Fa-f]{40}|[0-9A-Fa-f]{32})(?![0-9A-Fa-f])"
)

unify_dashes <- function(x) gsub("[\u2010-\u2015\u2212 ]", "-", x)

normalize_cve <- function(x) {
  y <- toupper(unify_dashes(trimws(x)))
  ok <- grepl("^CVE-\\d{4}-\\d{4,7}$", y)
  list(valid = ok, normalized = if (ok) y else "",
       reason = if (!ok) "invalid CVE identifier format")
}

normalize_cwe <- function(x, kb = NULL) {
  y <- toupper(unify_dashes(trimws(x)))
  ok <- grepl("^CWE-\\d{1,4}$", y)
  if (!ok) return(list(valid = FALSE, normalized = "", reason = "invalid CWE identifier format"))
  y <- paste0("CWE-", as.integer(sub("CWE-", "", y)))
  # проверка по каталогу CWE (таблица 2.6), если он загружен
  if (!is.null(kb$cwe) && !(y %in% kb$cwe$external_id)) {
    return(list(valid = FALSE, normalized = "", reason = "CWE not found in the CWE catalog"))
  }
  list(valid = TRUE, normalized = y, kb_ref = if (!is.null(kb$cwe)) y else "", reason = NULL)
}

HASH_ALGS <- c(`32` = "MD5", `40` = "SHA-1", `64` = "SHA-256", `128` = "SHA-512")

normalize_hash <- function(x) {
  y <- tolower(gsub("\\s", "", x))
  alg <- HASH_ALGS[as.character(nchar(y))]
  ok <- grepl("^[0-9a-f]+$", y) && !is.na(alg)
  list(valid = ok, normalized = if (ok) y else "", algorithm = if (ok) unname(alg) else "",
       reason = if (!ok) "not an MD5/SHA-1/SHA-256/SHA-512 hex digest")
}

normalize_technique <- function(x, kb = NULL) {
  y <- toupper(trimws(x))
  y <- sub("^AML\\.T", "AML.T", y)
  ok <- grepl("^(AML\\.)?T\\d{4}(\\.\\d{3})?$", y)
  if (!ok) return(list(valid = FALSE, normalized = "", reason = "invalid technique identifier format"))
  if (!is.null(kb)) {
    hit <- kb$techniques[kb$techniques$external_id == y, , drop = FALSE]
    if (!nrow(hit)) return(list(valid = FALSE, normalized = "",
                                reason = "technique not found in ATT&CK/ATLAS"))
    return(list(valid = TRUE, normalized = y, kb_ref = y, kb = hit$kb[1],
                name = hit$name[1], reason = NULL))
  }
  list(valid = TRUE, normalized = y, reason = NULL)
}

# Названия семейств ВПО, продуктов и группировок сопоставляются с названиями и
# псевдонимами из справочника ATT&CK (S0xxx, G0xxx); иначе — строка без
# лишних пробелов в нижнем регистре.
normalize_name <- function(x, type, kb = NULL) {
  y <- squish(x)
  key <- tolower(y)
  ref <- ""
  if (!is.null(kb)) {
    tab <- if (type == "threat_actor") kb$groups else kb$software
    if (!is.null(tab) && nrow(tab)) {
      hit <- which(vapply(tab$aliases_lc, function(a) key %in% a, logical(1)))
      if (length(hit)) {
        y <- tab$name[hit[1]]
        ref <- tab$external_id[hit[1]]
      }
    }
  }
  list(valid = nzchar(y), normalized = if (nzchar(ref)) y else key, kb_ref = ref,
       reason = if (!nzchar(y)) "empty name")
}

#' Нормализация упоминаемой сущности
#'
#' @param type тип сущности (см. `ENTITY_TYPES`).
#' @param text значение в тексте.
#' @param kb справочники или `NULL`.
#' @return список `valid`, `normalized`, `kb_ref`, `reason`.
#' @export
normalize_entity <- function(type, text, kb = NULL) {
  r <- switch(type,
    vulnerability = normalize_cve(text),
    weakness = normalize_cwe(text, kb),
    file_hash = normalize_hash(text),
    attack_technique = normalize_technique(text, kb),
    malware_family = , software = , threat_actor = normalize_name(text, type, kb),
    list(valid = FALSE, normalized = "", reason = "unknown entity type"))
  r$kb_ref <- r$kb_ref %||% ""
  r
}

#' Поиск идентификаторов в тексте по шаблонам
#'
#' Находит CVE, CWE, хеш-суммы и идентификаторы техник во фрагментах.
#' Найденные значения передаются модели в запросе на извлечение сущностей,
#' а не упомянутые ею добавляются в запись с ролью "mention".
#'
#' @param fragments фрагменты публикации.
#' @return data.frame: `type`, `text`, `position`, `sentence`.
#' @export
find_identifiers <- function(fragments) {
  types <- c(cve = "vulnerability", cwe = "weakness", technique = "attack_technique",
             hash = "file_hash")
  out <- list()
  for (i in seq_len(nrow(fragments))) {
    txt <- fragments$text[i]
    sents <- stringi::stri_split_boundaries(txt, type = "sentence")[[1]]
    for (k in names(RX)) {
      for (s in sents) {
        hits <- stringi::stri_extract_all_regex(s, RX[[k]])[[1]]
        hits <- hits[!is.na(hits)]
        for (h in unique(hits)) {
          out[[length(out) + 1]] <- data.frame(
            type = types[[k]], text = h, position = fragments$position[i],
            sentence = squish(s), stringsAsFactors = FALSE)
        }
      }
    }
  }
  if (!length(out)) {
    return(data.frame(type = character(), text = character(), position = integer(),
                      sentence = character(), stringsAsFactors = FALSE))
  }
  d <- do.call(rbind, out)
  d[!duplicated(paste(d$type, toupper(d$text))), , drop = FALSE]
}
