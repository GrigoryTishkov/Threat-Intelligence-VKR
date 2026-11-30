# Справочники MITRE ATT&CK, MITRE ATLAS и CWE (подразделы 2.1, 2.2) -----------------
#
# ATT&CK распространяется в формате STIX 2.1 (репозиторий attack-stix-data),
# ATLAS — в формате YAML (репозиторий atlas-data, формат v6), CWE — в формате
# XML (каталог cwec). Версии справочников входят в условия обработки и в
# ключ таблиц mappings и techniques. Описания техник и классов слабостей
# переводятся в эмбеддинги для отбора кандидатов при соотнесении.

#' Загрузка справочников ATT&CK, ATLAS и CWE
#'
#' @param cfg конфигурация.
#' @return пути к загруженным файлам.
#' @export
kb_update <- function(cfg = load_config()) {
  dir <- cfg$mapping$kb_dir
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dl <- function(url, dest) {
    httr2::request(url) |> httr2::req_timeout(600) |>
      httr2::req_perform(path = dest)
    dest
  }
  attack <- dl(cfg$mapping$attack_url, file.path(dir, "enterprise-attack.json"))
  atlas <- dl(cfg$mapping$atlas_url, file.path(dir, "ATLAS.yaml"))
  # ATLAS-latest.yaml в репозитории может быть ссылкой на файл выпуска
  first <- readLines(atlas, n = 1, warn = FALSE)
  if (length(first) && grepl("^ATLAS-[0-9.]+\\.yaml$", trimws(first))) {
    atlas <- dl(paste0(dirname(cfg$mapping$atlas_url), "/", trimws(first)), atlas)
  }
  cwe <- tryCatch({
    z <- tempfile(fileext = ".zip")
    dl(cfg$mapping$cwe_url, z)
    tmp <- tempfile()
    utils::unzip(z, exdir = tmp)
    xml <- list.files(tmp, pattern = "\\.xml$", full.names = TRUE, recursive = TRUE)[1]
    dest <- file.path(dir, "cwec.xml")
    file.copy(xml, dest, overwrite = TRUE)
    unlink(c(z, tmp), recursive = TRUE)
    dest
  }, error = function(e) {
    cli::cli_warn(c(tr("msg.cwe_download_failed"), "x" = conditionMessage(e)))
    NA_character_
  })
  log_info(tr("msg.kb_downloaded"), dir)
  invisible(c(attack = attack, atlas = atlas, cwe = cwe))
}

#' Разбор бандла ATT&CK (STIX 2.1)
#'
#' @param path путь к enterprise-attack.json.
#' @return список `techniques`, `software`, `groups`, `version`.
#' @export
parse_attack_bundle <- function(path) {
  o <- jsonlite::fromJSON(path, simplifyVector = TRUE)$objects
  ver <- o$x_mitre_version[o$type == "x-mitre-collection"][1] %||% "unknown"
  ref <- function(refs) {
    if (is.data.frame(refs) && "source_name" %in% names(refs)) {
      r <- refs[refs$source_name %in% "mitre-attack", , drop = FALSE]
      if (nrow(r)) return(c(r$external_id[1], r$url[1] %||% ""))
    }
    c(NA_character_, NA_character_)
  }
  live <- !(o$revoked %in% TRUE) & !(o$x_mitre_deprecated %in% TRUE)
  ap <- o[o$type == "attack-pattern" & live, , drop = FALSE]
  refs <- t(vapply(ap$external_references, ref, character(2)))
  techniques <- data.frame(
    kb = "attack", kb_version = ver, external_id = refs[, 1], name = ap$name,
    description = ap$description %||% "", url = refs[, 2],
    stringsAsFactors = FALSE)
  techniques$tactics <- lapply(ap$kill_chain_phases, function(k) {
    if (is.data.frame(k)) unique(k$phase_name) else character()
  })
  techniques <- techniques[!is.na(techniques$external_id), , drop = FALSE]
  # подтехника: "Obtain Capabilities: Artificial Intelligence"
  sub <- grepl(".", techniques$external_id, fixed = TRUE)
  parent <- techniques$name[match(sub("\\..*$", "", techniques$external_id[sub]),
                                  techniques$external_id)]
  techniques$name[sub] <- ifelse(is.na(parent), techniques$name[sub],
                                 paste0(parent, ": ", techniques$name[sub]))
  sw <- o[o$type %in% c("malware", "tool") & live, , drop = FALSE]
  software <- data.frame(name = sw$name, type = sw$type,
                         external_id = t(vapply(sw$external_references, ref, character(2)))[, 1],
                         stringsAsFactors = FALSE)
  software$aliases_lc <- Map(function(n, a) unique(tolower(c(n, unlist(a)))),
                             sw$name, sw$x_mitre_aliases %||% vector("list", nrow(sw)))
  gr <- o[o$type == "intrusion-set" & live, , drop = FALSE]
  groups <- data.frame(name = gr$name,
                       external_id = t(vapply(gr$external_references, ref, character(2)))[, 1],
                       stringsAsFactors = FALSE)
  groups$aliases_lc <- Map(function(n, a) unique(tolower(c(n, unlist(a)))),
                           gr$name, gr$aliases %||% vector("list", nrow(gr)))
  list(techniques = techniques, software = software, groups = groups, version = ver)
}

#' Разбор данных ATLAS (YAML)
#'
#' Поддерживаются формат v6 (`techniques` — словарь по идентификаторам,
#' версия в `collection$version`) и прежний формат (`matrices`).
#'
#' @param path путь к YAML-файлу.
#' @export
parse_atlas_yaml <- function(path) {
  y <- yaml::read_yaml(path)
  if (is.character(y) && length(y) == 1) y <- yaml::read_yaml(file.path(dirname(path), y))
  if (!is.null(y$collection)) {
    tech <- unname(y$techniques)
    ver <- as.character(y$collection$version)
  } else {
    tech <- y$matrices[[1]]$techniques
    ver <- as.character(y$version)
  }
  tech <- Filter(function(t) !isTRUE(t$deprecated) &&
                   (t$`object-type` %||% "technique") == "technique", tech)
  d <- data.frame(
    kb = "atlas", kb_version = ver,
    external_id = vapply(tech, function(t) t$id, ""),
    name = vapply(tech, function(t) t$name, ""),
    description = vapply(tech, function(t) t$description %||% "", ""),
    url = paste0("https://atlas.mitre.org/techniques/", vapply(tech, function(t) t$id, "")),
    stringsAsFactors = FALSE)
  d$tactics <- replicate(nrow(d), character(), simplify = FALSE)
  d
}

#' Разбор каталога CWE (XML)
#'
#' Возвращает слабости каталога, кроме устаревших (`Status = "Deprecated"`).
#' Каталог нужен для проверки идентификаторов CWE, названных авторами
#' (упоминаемые сущности): существование проверяется по всему каталогу.
#' Столбец `usage` содержит указание MITRE о допустимости соотнесения
#' (`Mapping_Notes/Usage`) и сохраняется для справки.
#'
#' @param path путь к XML-файлу каталога (cwec_v*.xml).
#' @export
parse_cwe_xml <- function(path) {
  doc <- xml2::read_xml(path)
  ver <- xml2::xml_attr(xml2::xml_root(doc), "Version") %||% "unknown"
  w <- xml2::xml_find_all(doc, "//*[local-name()='Weaknesses']/*[local-name()='Weakness']")
  w <- w[!(xml2::xml_attr(w, "Status") %in% "Deprecated")]
  child <- function(n, xp) {
    x <- xml2::xml_find_first(n, xp)
    if (inherits(x, "xml_missing")) "" else squish(xml2::xml_text(x))
  }
  id <- xml2::xml_attr(w, "ID")
  d <- data.frame(
    kb = "cwe", kb_version = ver, external_id = paste0("CWE-", id),
    name = xml2::xml_attr(w, "Name"),
    description = vapply(w, child, "", "./*[local-name()='Description']"),
    url = sprintf("https://cwe.mitre.org/data/definitions/%s.html", id),
    abstraction = xml2::xml_attr(w, "Abstraction"),
    usage = vapply(w, child, "", "./*[local-name()='Mapping_Notes']/*[local-name()='Usage']"),
    stringsAsFactors = FALSE)
  d$tactics <- replicate(nrow(d), character(), simplify = FALSE)
  d
}

clean_kb_text <- function(x) {
  x <- gsub("\\(Citation:[^)]*\\)", "", x)
  x <- gsub("\\[([^]]+)\\]\\([^)]*\\)", "\\1", x)
  x <- gsub("<[^>]+>", "", x)
  squish(x)
}

kb_texts <- function(kb, table = "techniques") {
  t <- if (is.data.frame(kb)) kb else kb[[table]]
  paste0(t$external_id, " ", t$name, ". ", substr(clean_kb_text(t$description), 1, 700))
}

embed_cached <- function(cfg, dir, key, texts, what) {
  ekey <- substr(sha256_text(c(key, cfg$embeddings$model, cfg$embeddings$document_prefix)), 1, 16)
  ecache <- file.path(dir, paste0("kb-emb-", what, "-", ekey, ".rds"))
  if (file.exists(ecache)) return(readRDS(ecache))
  log_info(tr("msg.kb_embeddings"), length(texts))
  emb <- llm_embed(cfg, texts, "document")
  saveRDS(emb, ecache)
  emb
}

#' Загрузка справочников
#'
#' Разбирает файлы справочников (результат кэшируется в каталоге
#' справочников) и при `embed = TRUE` вычисляет эмбеддинги описаний техник
#' (кэшируются по модели эмбеддингов).
#'
#' @param cfg конфигурация.
#' @param embed вычислять ли эмбеддинги.
#' @export
load_kb <- function(cfg = load_config(), embed = identical(cfg$retrieval$method, "embeddings")) {
  dir <- cfg$mapping$kb_dir
  pa <- file.path(dir, "enterprise-attack.json")
  py <- file.path(dir, "ATLAS.yaml")
  if (!file.exists(pa) || !file.exists(py)) {
    cli::cli_abort(c(tr("msg.no_kb"), "i" = tr("msg.run_kb_update")))
  }
  pc <- file.path(dir, "cwec.xml")
  has_cwe <- file.exists(pc)
  if (!has_cwe) cli::cli_warn(tr("msg.no_cwe"))
  key <- sha256_text(c(sha256_file(pa), sha256_file(py), if (has_cwe) sha256_file(pc)))
  cache <- file.path(dir, paste0("kb-", substr(key, 1, 16), ".rds"))
  if (file.exists(cache)) {
    kb <- readRDS(cache)
  } else {
    a <- parse_attack_bundle(pa)
    atl <- parse_atlas_yaml(py)
    cwe <- if (has_cwe) parse_cwe_xml(pc)
    kb <- list(techniques = rbind(a$techniques, atl[names(a$techniques)]),
               cwe = cwe, software = a$software, groups = a$groups,
               versions = compact(list(attack = a$version,
                                       atlas = atl$kb_version[1] %||% "unknown",
                                       cwe = if (has_cwe) cwe$kb_version[1])),
               sha256 = key)
    saveRDS(kb, cache)
  }
  kb$emb <- NULL
  if (embed) {
    kb$emb <- embed_cached(cfg, dir, key, kb_texts(kb), "techniques")
    kb$embed_model <- cfg$embeddings$model
  }
  class(kb) <- c("arxivcti_kb", "list")
  kb
}

#' @export
print.arxivcti_kb <- function(x, ...) {
  cat(sprintf(tr("kb.print"),
              x$versions$attack, x$versions$atlas, nrow(x$techniques),
              nrow(x$software), nrow(x$groups),
              if (!is.null(x$emb)) tr("kb.with_emb") else ""))
  if (!is.null(x$cwe)) cat(sprintf(tr("kb.print_cwe"), x$versions$cwe, nrow(x$cwe)))
  invisible(x)
}
