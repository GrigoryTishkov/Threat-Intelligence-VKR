# Экспорт в STIX 2.1 (требование Ф12, таблица 2.4) --------------------------
#
# Публикация — объект report, ссылающийся на остальные объекты записи.
# Метод атаки — attack-pattern, метод и меры защиты — course-of-action с
# отношением mitigates, уязвимость — vulnerability (отношение targets),
# семейство ВПО — malware, средство нарушителя — tool (отношение uses),
# хеш-сумма исследованного образца — наблюдаемый объект file, связанный с
# malware через sample_refs (а не indicator: модель не предназначена для
# получения индикаторов обнаружения). Техники ATT&CK/ATLAS — внешние
# ссылки объекта метода. Требования к нарушителю, результаты с
# условиями, ограничения, тип проверки, происхождение и подтверждающие
# фрагменты передаются расширением extension-definition. Результат
# передаётся единым вложенным объектом, поэтому значение не может быть
# передано отдельно от условий.
#
# Идентификаторы — UUID версии 5 от содержательного ключа: повторный экспорт
# той же записи даёт те же идентификаторы, и TI-платформа обновляет объекты,
# а не дублирует их.

STIX_NS <- "6f1a7b2e-3c4d-5e6f-8a9b-0c1d2e3f4a5b"         # пространство имён системы
STIX_SCO_NS <- "00abedb4-aa42-466c-9c01-fed23315a9b7"     # из спецификации STIX 2.1
stix_extension_id <- function() {
  paste0("extension-definition--", uuid5(STIX_NS, "arxivcti-record-extension-v1"))
}
stix_system_identity <- function() paste0("identity--", uuid5(STIX_NS, "arxivcti-system"))

# STIX не допускает свойств со значением null и пустых списков.
stix_compact <- function(x) {
  Filter(function(v) !is.null(v) && length(v) > 0 && !(length(v) == 1 && !is.list(v) && is.na(v)), x)
}

# Связь исследованных образцов с семействами ВПО: хеш-сумма относится к
# семейству, названному в том же фрагменте текста; если в записи одно
# семейство — к нему. Неоднозначные хеш-суммы остаются только в object_refs
# отчёта (допускается таблицей 2.4).
link_samples <- function(entities) {
  pos <- function(e) vapply(e$fields$text$evidence %||% list(),
                            function(v) as.integer(v$position %||% NA), 0L)
  fams <- Filter(function(e) e$type == "malware_family", entities)
  out <- list()
  for (h in Filter(function(e) e$type == "file_hash", entities)) {
    near <- Filter(function(f) length(intersect(stats::na.omit(pos(f)), pos(h))) > 0, fams)
    target <- if (length(near) == 1) near[[1]] else if (!length(near) && length(fams) == 1) fams[[1]]
    if (!is.null(target)) out[[target$element_id]] <- c(out[[target$element_id]], h$element_id)
  }
  out
}

sid <- function(type, key) paste0(type, "--", uuid5(STIX_NS, paste(type, key, sep = "|")))
sco_id <- function(type, props) paste0(type, "--", uuid5(STIX_SCO_NS, canonical_json(props)))

stix_evidence <- function(v) {
  lapply(v$evidence %||% list(), function(e) stix_compact(list(
    quote = e$quote, version = as.integer(e$version %||% NA), section = e$section,
    position = as.integer(e$position %||% NA), label = if (nzchar(e$label %||% "")) e$label)))
}

stix_value <- function(v) {
  if (is.null(v)) return(NULL)
  stix_compact(list(value = v$value, provenance = v$provenance,
               evidence = stix_evidence(v),
               derived_from = if (length(v$derived_from)) as.list(v$derived_from)))
}

extension_definition <- function(created) {
  list(type = "extension-definition", spec_version = "2.1", id = stix_extension_id(),
       created_by_ref = stix_system_identity(), created = created, modified = created,
       name = "arxivcti publication record",
       description = paste("Properties of a method studied in a scientific publication:",
                           "attacker requirements, results with conditions, limitations,",
                           "validation type, provenance and supporting quotes."),
       schema = "https://example.org/arxivcti/stix-extension-schema-v1.json",
       version = "1.0.0", extension_types = list("property-extension"))
}

#' Экспорт записи в STIX 2.1
#'
#' @param record запись ([process_paper()] или [store_get_record()]).
#' @return бандл STIX 2.1 (список); [stix_to_json()] — в JSON.
#' @export
record_to_stix <- function(record) {
  p <- record$publication
  key <- record$record_id
  created <- stix_time(record$created_at %||% Sys.time())
  objs <- list()
  add <- function(o) { objs[[length(objs) + 1]] <<- o; o$id }
  sdo <- function(type, k, ...) stix_compact(c(list(type = type, spec_version = "2.1",
    id = sid(type, paste(key, k)), created = created, modified = created,
    created_by_ref = stix_system_identity()), list(...)))
  add(list(type = "identity", spec_version = "2.1", id = stix_system_identity(),
           created = created, modified = created, name = "arxivcti",
           identity_class = "system"))
  add(extension_definition(created))
  refs <- character()
  # авторы и организации
  for (a in unique(p$authors)) {
    refs <- c(refs, add(list(type = "identity", spec_version = "2.1",
      id = sid("identity", paste("individual", a)), created = created, modified = created,
      name = a, identity_class = "individual")))
  }
  for (o in unique(vapply(p$affiliations %||% list(), function(a) a$affiliation, ""))) {
    refs <- c(refs, add(list(type = "identity", spec_version = "2.1",
      id = sid("identity", paste("organization", o)), created = created, modified = created,
      name = o, identity_class = "organization")))
  }
  ext <- function(props) stats::setNames(list(c(list(extension_type = "property-extension"),
                                                stix_compact(props))), stix_extension_id())
  # сущности
  ent_ids <- list(); file_ids <- character(); sw_ids <- list()
  for (e in record$entities) {
    nv <- e$fields$normalized$value
    role <- e$fields$role$value
    id <- switch(e$type,
      vulnerability = add(sdo("vulnerability", nv, name = nv, external_references = list(
        list(source_name = "cve", external_id = nv,
             url = paste0("https://www.cve.org/CVERecord?id=", nv))))),
      malware_family = add(sdo("malware", nv, name = e$fields$text$value, is_family = TRUE,
        external_references = if (nzchar(e$kb_ref %||% "")) list(list(
          source_name = "mitre-attack", external_id = e$kb_ref)))),
      threat_actor = add(sdo("intrusion-set", nv, name = e$fields$text$value,
        external_references = if (nzchar(e$kb_ref %||% "")) list(list(
          source_name = "mitre-attack", external_id = e$kb_ref)))),
      file_hash = {
        alg <- normalize_hash(nv)$algorithm
        h <- stats::setNames(list(nv), alg)
        fid <- sco_id("file", list(hashes = h))
        file_ids <- c(file_ids, fid)
        add(list(type = "file", spec_version = "2.1", id = fid, hashes = h))
      },
      software = {
        if (identical(role, "instrument")) {
          add(sdo("tool", nv, name = e$fields$text$value))
        } else {
          swid <- sco_id("software", list(name = e$fields$text$value))
          sw_ids[[e$element_id]] <- swid
          add(list(type = "software", spec_version = "2.1", id = swid,
                   name = e$fields$text$value))
        }
      },
      NULL)
    if (!is.null(id)) {
      ent_ids[[e$element_id]] <- list(id = id, type = e$type, role = role,
                                      method_ids = e$method_ids)
      refs <- c(refs, id)
    }
  }
  # хеш-сумма -> sample_refs семейства ВПО (таблица 2.4)
  samples <- link_samples(record$entities)
  for (fam in names(samples)) {
    files <- vapply(samples[[fam]], function(h) ent_ids[[h]]$id, "")
    i <- which(vapply(objs, function(o) identical(o$id, ent_ids[[fam]]$id), logical(1)))
    if (length(i) && length(files)) objs[[i]]$sample_refs <- as.list(unique(files))
  }
  # методы
  attack_ids <- character()
  rels <- list()
  rel <- function(type, src, tgt) {
    rels[[length(rels) + 1]] <<- list(type = "relationship", spec_version = "2.1",
      id = sid("relationship", paste(key, type, src, tgt)), created = created,
      modified = created, created_by_ref = stix_system_identity(),
      relationship_type = type, source_ref = src, target_ref = tgt)
  }
  method_obj <- list()
  for (m in record$methods) {
    f <- m$fields
    is_def <- identical(f$method_type$value, "defense")
    # техники ATT&CK и ATLAS — внешние ссылки объекта метода
    ext_refs <- lapply(m$mappings %||% list(), function(x) stix_compact(list(
      source_name = switch(x$kb %||% "", atlas = "mitre-atlas", cwe = "cwe", "mitre-attack"),
      external_id = x$external_id, url = x$url,
      description = sprintf("provenance: %s%s", x$provenance,
                            if (nzchar(x$rationale %||% "")) paste0("; ", x$rationale) else ""))))
    targets_sw <- unlist(lapply(names(sw_ids), function(k) {
      e <- ent_ids[[k]]
      if (m$element_id %in% e$method_ids) sw_ids[[k]]
    }))
    results <- Filter(function(r) identical(r$method_id, m$element_id), record$results)
    props <- list(
      method_type = f$method_type$value,
      description_value = stix_value(f$description),
      target = stix_value(f$target),
      target_software_refs = if (length(targets_sw)) as.list(targets_sw),
      attacker_requirements = stix_value(f$attacker_requirements),
      intruder_level = stix_value(f$intruder_level),
      defenses = stix_value(f$defenses),
      limitations = stix_value(f$limitations),
      validation_type = stix_value(f$validation_type),
      mapping_no_match = isTRUE(m$no_match),
      results = lapply(results, function(r) stix_compact(list(
        result_id = r$element_id, metric = stix_value(r$fields$metric),
        value = stix_value(r$fields$value), unit = r$fields$unit$value,
        conditions = stix_value(r$fields$conditions),
        evaluation = stix_value(r$fields$evaluation),
        baseline = stix_value(r$fields$baseline),
        context_complete = isTRUE(r$context_complete)))))
    o <- sdo(if (is_def) "course-of-action" else "attack-pattern", m$element_id,
             name = f$name$value %||% m$element_id,
             description = f$description$value,
             external_references = if (length(ext_refs)) ext_refs,
             extensions = ext(props))
    id <- add(o)
    method_obj[[m$element_id]] <- id
    refs <- c(refs, id)
    if (!is_def) attack_ids <- c(attack_ids, id)
    # отдельные меры защиты для метода атаки
    if (!is_def && !is.null(f$defenses) && !isTRUE(f$defenses$not_reported)) {
      coa <- add(sdo("course-of-action", paste(m$element_id, "defenses"),
                     name = paste(tr("record.defenses_prefix"), f$name$value %||% m$element_id),
                     description = f$defenses$value,
                     extensions = ext(list(defenses = stix_value(f$defenses)))))
      refs <- c(refs, coa)
      rel("mitigates", coa, id)
    }
  }
  for (m in record$methods) {
    id <- method_obj[[m$element_id]]
    if (identical(m$fields$method_type$value, "defense")) {
      for (a in attack_ids) rel("mitigates", id, a)
      next
    }
    for (k in names(ent_ids)) {
      e <- ent_ids[[k]]
      linked <- m$element_id %in% e$method_ids || (!length(e$method_ids) && length(record$methods) == 1)
      if (!linked || identical(e$role, "mention")) next
      if (e$type == "vulnerability") rel("targets", id, e$id)
      if (e$type == "malware_family" || startsWith(e$id, "tool--")) rel("uses", id, e$id)
    }
  }
  for (r in rels) refs <- c(refs, add(r))
  report_id <- sid("report", key)
  if (!is.null(p$summary)) {
    refs <- c(refs, add(sdo("note", "summary", abstract = tr("record.summary_note"),
                            content = p$summary$value, object_refs = list(report_id))))
  }
  ext_refs <- list(list(source_name = "arxiv", external_id = key,
                        url = paste0("https://arxiv.org/abs/", key)))
  if (nzchar(p$doi %||% "")) ext_refs[[2]] <- list(source_name = "doi", external_id = p$doi,
                                                   url = paste0("https://doi.org/", p$doi))
  rtypes <- unique(c(if (length(attack_ids)) "attack-pattern",
                     if (any(vapply(record$entities, function(e) e$type == "vulnerability", logical(1)))) "vulnerability",
                     if (any(vapply(record$entities, function(e) e$type == "malware_family", logical(1)))) "malware"))
  add(list(type = "report", spec_version = "2.1", id = report_id, created = created,
           modified = created, created_by_ref = stix_system_identity(), name = p$title,
           description = p$abstract,
           published = if (nzchar(p$published %||% "")) stix_time(p$published) else created,
           report_types = as.list(rtypes %||% "threat-report"),
           labels = list(p$topic$value),
           object_refs = as.list(unique(refs)), external_references = ext_refs))
  list(type = "bundle", id = paste0("bundle--", uuid5(STIX_NS, paste("bundle", key, record$run_id))),
       objects = objs)
}

#' @rdname record_to_stix
#' @param bundle бандл STIX.
#' @param path путь к файлу или `NULL`.
#' @export
stix_to_json <- function(bundle, path = NULL) {
  js <- to_json(bundle, pretty = TRUE)
  if (is.null(path)) return(js)
  writeLines(js, path, useBytes = TRUE)
  invisible(path)
}

#' Проверка бандла STIX 2.1 официальным валидатором
#'
#' Бандл проверяется валидатором OASIS (stix2-validator): JSON-схемы
#' STIX 2.1 и обязательные требования спецификации. Рекомендации
#' спецификации возвращаются предупреждениями (например, UUID версии 4 вместо
#' детерминированных UUID версии 5, выбранных намеренно).
#'
#' @param bundle бандл ([record_to_stix()]) или его JSON.
#' @param cfg конфигурация.
#' @return список: `valid`, `errors`, `warnings`, `validator` (версия).
#' @export
stix_validate <- function(bundle, cfg = load_config()) {
  mod <- py_module(cfg, "stix2validator", "arxivcti_stix")
  js <- if (is.character(bundle)) paste(bundle, collapse = "\n") else stix_to_json(bundle)
  r <- reticulate::py_to_r(mod$validate(js, !isFALSE(cfg$stix$strict_types)))
  list(valid = isTRUE(r$valid), errors = as.character(unlist(r$errors)),
       warnings = as.character(unlist(r$warnings)), validator = r$validator)
}

#' Экспорт записи в STIX 2.1 с проверкой (требование Ф12)
#'
#' Бандл, не прошедший проверку [stix_validate()], не записывается: TI-платформа
#' его не примет.
#'
#' @param record запись.
#' @param path путь к файлу.
#' @param cfg конфигурация (`stix$validate = false` отключает проверку).
#' @return путь к файлу; результат проверки — в атрибуте `validation`.
#' @export
export_stix <- function(record, path, cfg = load_config()) {
  b <- record_to_stix(record)
  v <- NULL
  if (!isFALSE(cfg$stix$validate)) {
    v <- stix_validate(b, cfg)
    if (!v$valid) {
      cli::cli_abort(c(tr("msg.stix_invalid"),
                       stats::setNames(utils::head(v$errors, 10), rep("x", min(10, length(v$errors))))),
                     class = "arxivcti_stix_invalid")
    }
  }
  stix_to_json(b, path)
  invisible(structure(path, validation = v))
}
