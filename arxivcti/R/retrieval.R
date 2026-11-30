# Отбор фрагментов для групп полей (подраздел 2.2, RAG) -----------------------
#
# Полный текст может не помещаться в контекст, а сведения из середины
# длинного контекста используются моделями хуже. Поэтому для каждой группы
# полей модели передаются только относящиеся к ней фрагменты: отбор по
# смысловой близости к запросу группы с прибавкой для профильных разделов.

GROUP_SPECS <- list(
  methods = list(
    query = "proposed method or approach of this paper: what the attack or defense does, how it works, which system it targets",
    sections = c("abstract", "introduction", "method", "threat_model", "defense", "conclusion"),
    penalize = c("related_work", "background"), always = c("title", "abstract"),
    max_tokens = 2500),
  threat = list(
    query = "threat model: attacker assumptions, access, knowledge, capabilities and resources; proposed countermeasures, defenses and mitigations",
    sections = c("threat_model", "method", "defense", "discussion"),
    penalize = c("related_work"), always = c("title", "abstract"), max_tokens = 2500),
  results = list(
    query = "evaluation results: success rate, accuracy, percentage, numbers in tables, experimental setup, dataset, number of attempts, compared baseline",
    sections = c("experiment", "results", "conclusion"), tables = TRUE,
    penalize = c("related_work", "background"), always = c("abstract"), max_tokens = 5000),
  limits = list(
    query = "limitations of the approach, assumptions, threats to validity, future work; how the method was validated: experiment, testbed, real-world deployment or measurement",
    sections = c("limitations", "discussion", "conclusion", "ethics", "experiment"),
    penalize = c("related_work"), always = c("abstract"), max_tokens = 2000),
  entities = list(
    query = "CVE vulnerability identifiers, malware families, software products and versions, file hashes of samples, threat actor groups, ATT&CK techniques",
    sections = character(), penalize = character(), always = c("title", "abstract"),
    max_tokens = 3500),
  affiliations = list(first_n = 3, max_tokens = 1500)
)

query_embedding <- function(ctx, group) {
  ctx$qemb <- ctx$qemb %||% list()
  if (is.null(ctx$qemb[[group]])) {
    ctx$qemb[[group]] <- llm_embed(ctx$cfg, GROUP_SPECS[[group]]$query, "query")[1, ]
  }
  ctx$qemb[[group]]
}

keyword_scores <- function(texts, query) {
  terms <- unique(strsplit(tolower(gsub("[^A-Za-z0-9 ]", " ", query)), "\\s+")[[1]])
  terms <- terms[nchar(terms) >= 4]
  lt <- tolower(texts)
  vapply(lt, function(t) mean(vapply(terms, function(w) grepl(w, t, fixed = TRUE), logical(1))), 0)
}

#' Отбор фрагментов для группы полей
#'
#' @param ctx контекст обработки.
#' @param group группа полей.
#' @return позиции отобранных фрагментов в порядке следования в тексте.
#' @export
select_fragments <- function(ctx, group) {
  fr <- ctx$fragments
  spec <- GROUP_SPECS[[group]]
  budget <- ctx$cfg$retrieval$max_chars %||% 14000
  if (!is.null(spec$first_n)) return(fr$position[seq_len(min(spec$first_n, nrow(fr)))])
  score <- if (!is.null(ctx$emb) && identical(ctx$cfg$retrieval$method, "embeddings")) {
    as.numeric(ctx$emb %*% query_embedding(ctx, group))
  } else keyword_scores(fr$text, spec$query)
  bonus <- ctx$cfg$retrieval$section_bonus %||% 0.15
  score <- score + bonus * (fr$section_type %in% spec$sections) -
    bonus * (fr$section_type %in% spec$penalize)
  if (isTRUE(spec$tables)) score <- score + bonus * (fr$kind == "table")
  must <- fr$section_type %in% spec$always | (fr$kind == "title" & "title" %in% spec$always)
  if (group == "entities" && !is.null(ctx$identifiers)) {
    must <- must | fr$position %in% ctx$identifiers$position
  }
  ord <- c(which(must), setdiff(order(score, decreasing = TRUE), which(must)))
  take <- integer(); used <- 0
  for (i in ord) {
    n <- nchar(fr$text[i])
    if (used + n > budget && length(take) && !must[i]) next
    take <- c(take, i); used <- used + n
    if (used >= budget) break
  }
  sort(fr$position[take])
}

#' Текст фрагментов с метками позиции и раздела
#' @param fragments фрагменты.
#' @param positions позиции.
#' @export
format_fragments <- function(fragments, positions) {
  f <- fragments[fragments$position %in% positions, , drop = FALSE]
  lab <- ifelse(nzchar(f$label), paste0(" | ", f$label), "")
  paste(sprintf("[P%d | %s%s]\n%s", f$position, f$section, lab, f$text), collapse = "\n\n")
}
