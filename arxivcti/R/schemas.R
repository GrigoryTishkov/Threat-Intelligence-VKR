# JSON-схемы ответов модели (по таблице 2.2) и их проверка -------------------
#
# Схемы используют подмножество JSON Schema, которое поддерживает
# грамматика llama.cpp (через неё LM Studio ограничивает ответ схемой):
# object/array/string/number/boolean, properties, required,
# additionalProperties = false, enum, items, maxItems. Все поля обязательны:
# отсутствие сведений выражается явно (reported = false), а не пропуском поля.

s_obj <- function(...) {
  props <- list(...)
  list(type = "object", properties = props, required = as.list(names(props)),
       additionalProperties = FALSE)
}
s_str <- function(enum = NULL, max_length = NULL) {
  compact(list(type = "string", enum = if (!is.null(enum)) as.list(enum),
               maxLength = max_length))
}
s_bool <- function() list(type = "boolean")
s_arr <- function(items, max_items = NULL) {
  compact(list(type = "array", items = items, maxItems = max_items))
}

# Значение с подтверждающей цитатой (подраздел 2.1).
s_value_quote <- function(enum = NULL) s_obj(value = s_str(enum), quote = s_str())

METHOD_TYPES <- c("attack", "defense", "security_assessment")
VALIDATION_TYPES <- c("proposed_scenario", "lab_experiment",
                      "real_world_observation", "literature_synthesis")
ENTITY_TYPES <- c("malware_family", "software", "vulnerability", "weakness",
                  "file_hash", "attack_technique", "threat_actor")
ENTITY_ROLES <- c("object", "instrument", "mention")
INTRUDER_CATEGORIES <- c("external", "internal", "undetermined")
FSTEC_LEVELS <- c("N1", "N2", "N3", "N4", "undetermined")

method_ids_schema <- function(method_ids) {
  if (length(method_ids)) s_str(method_ids) else s_str()
}

#' JSON-схемы групп полей
#'
#' @param group группа полей: `screening`, `screening_review`, `screening_structured`, `screening_scope`, `methods`, `threat`, `results`,
#'   `limits`, `entities`, `affiliations`, `mapping`, `verify`, `summary`.
#' @param ... параметры схемы: `topics`, `assets`, `method_ids`, `candidates`, `refs`.
#' @export
response_schema <- function(group, ...) {
  a <- list(...)
  mid <- method_ids_schema(a$method_ids)
  switch(group,
    screening = s_obj(
      relevant = s_bool(),
      topic = s_str(c(a$topics, "none")),
      rationale = s_str(max_length = 600)),
    screening_review = s_obj(
      topic = s_str(c(a$topics, "none")),
      excerpt = s_str(max_length = 400),
      rationale = s_str(max_length = 600)),
    screening_scope = s_obj(
      profile_asset = if (length(a$assets)) s_str(unique(c(a$assets, "none"))) else s_str(),
      target_quote = s_str(max_length = 280),
      rationale = s_str(max_length = 450),
      applicability = s_str(c("direct", "transferable", "unclear", "excluded"))),
    screening_structured = , screening_structured_review = s_obj(
      security_contribution = s_str(c("attack", "defense", "assessment", "survey", "none")),
      target_system = s_str(max_length = 160),
      applicability = s_str(c("direct", "transferable", "unclear", "out_of_scope")),
      ai_role = s_str(c("target", "attacker_tool", "defender_tool", "mixed", "none")),
      topic = s_str(c(a$topics, "none")),
      exclusion = s_str(max_length = 180),
      contribution_quote = s_str(max_length = 280),
      target_quote = s_str(max_length = 280),
      decision = s_str(c("include", "exclude", "review")),
      rationale = s_str(max_length = 400)),
    methods = s_obj(methods = s_arr(s_obj(
      method_id = s_str(),
      name = s_str(max_length = 200),
      method_type = s_value_quote(METHOD_TYPES),
      description = s_value_quote(),
      target = s_value_quote()), max_items = 6)),
    threat = s_obj(items = s_arr(s_obj(
      method_id = mid,
      attacker = s_obj(
        stated_by_authors = s_bool(),
        access = s_str(), knowledge = s_str(), resources = s_str(),
        quotes = s_arr(s_str(), max_items = 3),
        intruder_category = s_str(INTRUDER_CATEGORIES),
        fstec_level = s_str(FSTEC_LEVELS)),
      defenses = s_obj(
        reported = s_bool(), value = s_str(),
        quotes = s_arr(s_str(), max_items = 3))), max_items = 6)),
    results = s_obj(results = s_arr(s_obj(
      method_id = mid,
      metric = s_str(max_length = 300),
      value = s_str(max_length = 60),
      unit = s_str(max_length = 40),
      quote = s_str(),
      header_quote = s_str(),
      column_header = s_str(),
      conditions = s_value_quote(),
      evaluation = s_value_quote(),
      baseline = s_value_quote()), max_items = 12)),
    limits = s_obj(items = s_arr(s_obj(
      method_id = mid,
      limitations = s_obj(reported = s_bool(), value = s_str(),
                          quotes = s_arr(s_str(), max_items = 3)),
      validation_type = s_value_quote(VALIDATION_TYPES)), max_items = 6)),
    entities = s_obj(entities = s_arr(s_obj(
      type = s_str(ENTITY_TYPES),
      text = s_str(max_length = 200),
      role = s_str(ENTITY_ROLES),
      method_ids = s_arr(mid, max_items = if (length(a$method_ids)) 6 else 0),
      quote = s_str()), max_items = 40)),
    affiliations = s_obj(authors = s_arr(s_obj(
      name = s_str(), affiliations = s_arr(s_str(), max_items = 4),
      quote = s_str()), max_items = 30)),
    mapping = s_obj(
      no_match = s_bool(),
      techniques = s_arr(s_obj(
        id = s_str(a$candidates), rationale = s_str(max_length = 600),
        quote = s_str()), max_items = a$max_items %||% 3)),
    verify = s_obj(supported = s_bool(), explanation = s_str(max_length = 600)),
    summary = s_obj(summary = s_str(max_length = 1500),
                    based_on = s_arr(s_str(a$refs), max_items = 20)),
    cli::cli_abort(tr("msg.unknown_group"))
  )
}

# Хеш-сумма всех схем (условие обработки "версия JSON-схемы").
schemas_sha256 <- function() {
  groups <- c("methods", "threat", "results", "limits", "entities",
              "affiliations", "verify")
  s <- lapply(groups, response_schema, method_ids = "M1")
  s <- c(s, list(response_schema("screening", topics = "t"),
                 response_schema("screening_review", topics = "t"),
                 response_schema("screening_structured", topics = "t"),
                 response_schema("screening_scope", assets = "a"),
                 response_schema("mapping", candidates = "T0000"),
                 response_schema("summary", refs = "M1.description")))
  sha256_text(canonical_json(s))
}

#' Проверка значения по JSON-схеме
#'
#' Проверяет разобранный JSON (списки R, полученные `jsonlite::fromJSON(...,
#' simplifyVector = FALSE)`) по подмножеству JSON Schema, используемому в
#' [response_schema()]. Возвращает описания нарушений с путём до поля; они же
#' передаются модели в повторном запросе.
#'
#' @param x значение.
#' @param schema схема.
#' @param path путь к значению (для сообщений).
#' @return символьный вектор нарушений (пустой, если значение соответствует).
#' @export
schema_errors <- function(x, schema, path = "$") {
  err <- character()
  type <- unlist(schema$type)
  ok_type <- function(t) switch(t,
    object = is.list(x) && !is.null(names(x)),
    array = is.list(x) && is.null(names(x)),
    string = is.character(x) && length(x) == 1,
    number = is.numeric(x) && length(x) == 1,
    integer = is.numeric(x) && length(x) == 1 && x == round(x),
    boolean = is.logical(x) && length(x) == 1 && !is.na(x),
    null = is.null(x),
    FALSE)
  if (!is.null(type) && !any(vapply(type, ok_type, logical(1)))) {
    return(sprintf("%s: expected %s", path, paste(type, collapse = "|")))
  }
  if (!is.null(schema$enum) && !is.null(x) && !(x %in% unlist(schema$enum))) {
    err <- c(err, sprintf("%s: value '%s' is not one of the allowed values",
                          path, x))
  }
  if (!is.null(schema$maxLength) && is.character(x) && nchar(x) > schema$maxLength) {
    err <- c(err, sprintf("%s: longer than %d characters", path, schema$maxLength))
  }
  if (identical("object", type) || (is.list(x) && !is.null(names(x)))) {
    req <- unlist(schema$required)
    miss <- setdiff(req, names(x))
    if (length(miss)) err <- c(err, sprintf("%s: missing field '%s'", path, miss))
    if (isFALSE(schema$additionalProperties)) {
      extra <- setdiff(names(x), names(schema$properties))
      if (length(extra)) err <- c(err, sprintf("%s: unexpected field '%s'", path, extra))
    }
    for (nm in intersect(names(x), names(schema$properties))) {
      err <- c(err, schema_errors(x[[nm]], schema$properties[[nm]],
                                  paste0(path, ".", nm)))
    }
  }
  if (identical("array", type)) {
    if (!is.null(schema$maxItems) && length(x) > schema$maxItems) {
      err <- c(err, sprintf("%s: more than %d items", path, schema$maxItems))
    }
    if (!is.null(schema$items)) {
      for (i in seq_along(x)) {
        err <- c(err, schema_errors(x[[i]], schema$items, sprintf("%s[%d]", path, i - 1)))
      }
    }
  }
  err
}
