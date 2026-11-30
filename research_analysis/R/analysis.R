# Run scripts from the project root. Core analysis uses only base R.
project_root <- normalizePath('.', winslash = '/', mustWork = TRUE)
read_project_csv <- function(path) {
  read.csv(file.path(project_root, path), fileEncoding = 'UTF-8',
           colClasses = 'character', na.strings = character(),
           check.names = FALSE, stringsAsFactors = FALSE)
}
read_table <- function(name) read_project_csv(file.path('data', name))
load_corpus <- function(topic) {
  if (!topic %in% c('ti', 'publications')) stop('Unknown topic')
  list(assessments = read_table(paste0(topic, '_assessments.csv')),
       criteria = read_table(paste0(topic, '_criteria.csv')),
       sources = read_table(paste0(topic, '_sources.csv')),
       solutions = read_table(paste0(topic, '_solutions.csv')))
}
nonempty <- function(x) !is.na(x) & nzchar(trimws(x))
pair_key <- function(x) paste(x$solution_id, x$criterion_id, sep = '::')
validate_corpus <- function(x, topic = 'corpus') {
  a <- x$assessments; criteria <- x$criteria; s <- x$sources; p <- x$solutions
  required <- list(assessments = c('solution_id', 'solution', 'criterion_id',
      'assessment', 'source_ids', 'evidence', 'scope', 'review_date', 'data_date', 'data_date_basis'),
    criteria = c('criterion_id', 'criterion', 'definition'),
    sources = c('source_id', 'title', 'url', 'locator'),
    solutions = c('solution_id', 'solution'))
  errors <- character()
  check <- function(test, msg) if (!isTRUE(test)) errors <<- c(errors, msg)
  for (nm in names(required)) {
    if (!all(required[[nm]] %in% names(x[[nm]])))
      stop(topic, ': missing columns in ', nm, call. = FALSE)
    check(nrow(x[[nm]]) > 0L, paste('Empty table:', nm))
    for (col in required[[nm]])
      check(all(nonempty(x[[nm]][[col]])), paste('Blank or NA:', nm, col))
  }
  key <- pair_key(a)
  expected <- as.vector(outer(p$solution_id, criteria$criterion_id, paste, sep = '::'))
  check(!anyDuplicated(key), 'Duplicate solution-criterion pair')
  check(!anyDuplicated(criteria$criterion_id), 'Duplicate criterion ID')
  check(!anyDuplicated(p$solution_id), 'Duplicate solution ID')
  check(!anyDuplicated(s$source_id), 'Duplicate source ID')
  check(setequal(key, expected), 'Missing or unexpected solution-criterion pairs')
  check(all(a$assessment %in% c('Да', 'Нет', 'Не установлено')), 'Invalid assessment')
  check(all(a$solution == p$solution[match(a$solution_id, p$solution_id)]), 'Solution label mismatch')
  refs_ok <- vapply(a$source_ids, function(ids) {
    if (!nonempty(ids) || grepl('(^;|;$|;;)', ids)) return(FALSE)
    refs <- trimws(strsplit(ids, ';', fixed = TRUE)[[1]])
    length(refs) > 0L && all(nonempty(refs)) && all(refs %in% s$source_id)
  }, logical(1))
  check(all(refs_ok), 'Missing or unknown source reference')
  check(all(grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$', a$data_date)), 'Invalid data date')
  check(all(a$data_date_basis %in% c('individual_review', 'dataset_snapshot')), 'Invalid data date basis')
  snapshot <- read_project_csv('config/research_dates.csv')
  snapshot <- snapshot$value[snapshot$field == 'dataset_snapshot']
  check(length(snapshot) == 1L, 'Missing dataset snapshot date')
  individual <- a$data_date_basis == 'individual_review'
  check(all(a$data_date[individual] == a$review_date[individual]), 'Individual date mismatch')
  check(all(a$data_date[!individual] == snapshot), 'Snapshot date mismatch')
  check(all(a$review_date[!individual] == 'НД'), 'Recorded review replaced by snapshot')
  if (length(errors)) stop(topic, ': ', paste(unique(errors), collapse = '; '), call. = FALSE)
  invisible(TRUE)
}
publication_mapping <- function() read_project_csv('config/publication_mapping.csv')
load_detailed <- function(pub = load_corpus('publications')) {
  detailed <- pub
  detailed$assessments <- read_table('publications_detailed_assessments.csv')
  # 15 detailed features plus 4 independent comparison features: 19, not 25.
  detailed$criteria <- rbind(read_table('publications_detailed_criteria.csv'),
    pub$criteria[pub$criteria$criterion_id %in% c('G05', 'G06', 'G07', 'G09'), ])
  detailed
}
derive_publications <- function(detailed, mapping, pub) {
  if (anyDuplicated(mapping$main_id) ||
      !setequal(mapping$main_id, pub$criteria$criterion_id) ||
      !all(mapping$source_id %in% detailed$criteria$criterion_id))
    stop('Invalid criterion mapping', call. = FALSE)
  rows <- lapply(pub$solutions$solution_id, function(sid) {
    ids <- mapping$source_id[match(pub$criteria$criterion_id, mapping$main_id)]
    idx <- match(paste(sid, ids, sep = '::'), pair_key(detailed$assessments))
    if (anyNA(idx)) stop('Missing detailed assessment', call. = FALSE)
    a <- detailed$assessments[idx, , drop = FALSE]
    a$criterion_id <- pub$criteria$criterion_id
    a
  })
  result <- do.call(rbind, rows); rownames(result) <- NULL
  result
}
validate_mapping <- function(pub, detailed, mapping = publication_mapping()) {
  validate_corpus(detailed, 'publications_detailed')
  derived <- derive_publications(detailed, mapping, pub)
  actual <- pub$assessments[match(pair_key(derived), pair_key(pub$assessments)), names(derived), drop = FALSE]
  rownames(actual) <- NULL
  if (!identical(derived, actual)) stop('Main and detailed publication records disagree', call. = FALSE)
  invisible(TRUE)
}
comparison <- function(x, ids = x$criteria$criterion_id, labels = NULL, compact = FALSE) {
  validate_corpus(x)
  if (!all(ids %in% x$criteria$criterion_id) || anyDuplicated(ids)) stop('Invalid table criteria')
  if (is.null(labels)) labels <- x$criteria$criterion[match(ids, x$criteria$criterion_id)]
  if (length(labels) != length(ids)) stop('Table label count mismatch')
  cols <- lapply(ids, function(id) {
    idx <- match(paste(x$solutions$solution_id, id, sep = '::'), pair_key(x$assessments))
    values <- x$assessments$assessment[idx]
    if (anyNA(values)) stop('Missing table value')
    if (compact) values[values == 'Не установлено'] <- 'НУ'
    values
  })
  out <- data.frame(Решение = x$solutions$solution, check.names = FALSE)
  for (i in seq_along(cols)) out[[labels[i]]] <- cols[[i]]
  out
}
criterion_summary <- function(x) {
  validate_corpus(x)
  counts <- t(vapply(x$criteria$criterion_id, function(id) {
    z <- x$assessments$assessment[x$assessments$criterion_id == id]
    c(Да = sum(z == 'Да'), Нет = sum(z == 'Нет'), "Не установлено" = sum(z == 'Не установлено'))
  }, numeric(3)))
  data.frame(Критерий = x$criteria$criterion, counts, check.names = FALSE, row.names = NULL)
}
md_table <- function(x) {
  clean <- function(v) gsub('[\r\n]+', ' ', gsub('|', '&#124;', as.character(v), fixed = TRUE))
  line <- function(v) paste0('| ', paste(clean(v), collapse = ' | '), ' |')
  paste(c(line(names(x)), line(rep('---', ncol(x))), apply(x, 1, line)), collapse = '\n')
}
table_spec <- function() {
  spec <- read_project_csv('config/report_tables.csv')
  spec[order(match(spec$table_id, unique(spec$table_id)), as.integer(spec$position)), , drop = FALSE]
}
split_ids <- function(x) trimws(unlist(strsplit(x, ';', fixed = TRUE), use.names = FALSE))
row_sources <- function(x, ids) {
  # Sources of the displayed assessments of each solution, in registry order.
  lapply(x$solutions$solution_id, function(sid) {
    a <- x$assessments[x$assessments$solution_id == sid & x$assessments$criterion_id %in% ids, ]
    keys <- unique(split_ids(a$source_ids))
    keys[order(match(keys, x$sources$source_id))]
  })
}
short_labels <- function() {
  x <- read_project_csv('config/short_labels.csv')
  if (anyDuplicated(paste(x$topic, x$criterion_id)) || !all(nonempty(x$short))) stop('Invalid short labels')
  x
}
spec_ids <- function(rows) unique(unlist(lapply(rows$criterion_id, split_ids), use.names = FALSE))
table_column <- function(x, ids, topic, shorts = short_labels()) {
  # One criterion: the compact flag. Several criteria: the confirmed ones are listed,
  # otherwise «Нет» when every criterion is excluded and «НУ» when evidence is insufficient.
  if (length(ids) == 1L) return(comparison(x, ids, compact = TRUE)[[2]])
  if (!all(ids %in% x$criteria$criterion_id)) stop('Invalid table criteria')
  lab <- shorts$short[match(paste(topic, ids), paste(shorts$topic, shorts$criterion_id))]
  if (anyNA(lab)) stop('Missing short label')
  vapply(x$solutions$solution_id, function(sid) {
    v <- x$assessments$assessment[match(paste(sid, ids, sep = '::'), pair_key(x$assessments))]
    if (anyNA(v)) stop('Missing table value')
    if (any(v == 'Да')) paste(lab[v == 'Да'], collapse = ', ') else if (all(v == 'Нет')) 'Нет' else 'НУ'
  }, character(1), USE.NAMES = FALSE)
}
report_tables <- function(ti, pub, refs = NULL) {
  spec <- table_spec()
  science <- unlist(lapply(spec$criterion_id[spec$topic == 'publications'], split_ids))
  if (anyDuplicated(science) || !setequal(science, pub$criteria$criterion_id))
    stop('Thematic tables must cover all publication criteria exactly once')
  corpora <- list(ti = ti, publications = pub)
  shorts <- short_labels()
  tables <- lapply(unique(spec$table_id), function(id) {
    rows <- spec[spec$table_id == id, , drop = FALSE]
    topics <- unique(rows$topic)
    if (length(topics) != 1L || !topics %in% names(corpora)) stop('Invalid table topic')
    x <- corpora[[topics]]
    validate_corpus(x)
    out <- data.frame(Решение = x$solutions$solution, check.names = FALSE)
    for (i in seq_len(nrow(rows)))
      out[[rows$label[i]]] <- table_column(x, split_ids(rows$criterion_id[i]), topics, shorts)
    if (!is.null(refs)) out[['Источники']] <- vapply(row_sources(x, spec_ids(rows)),
      function(k) cite_numbers(paste(topics, k, sep = ':'), refs), character(1))
    out
  })
  names(tables) <- unique(spec$table_id)
  tables
}
# ---- References: the narrative cites registry keys such as [[ti:K3]] or [[pub:S02; pub:S41]].
citation_pattern <- '\\[\\[((ti|pub):[A-Za-z0-9]+(; *(ti|pub):[A-Za-z0-9]+)*)\\]\\]'
normalize_key <- function(k) sub('^pub:', 'publications:', trimws(k))
load_references <- function() {
  r <- read_table('references.csv')
  if (!all(c('topic', 'source_id', 'citation') %in% names(r))) stop('Missing reference columns')
  if (anyDuplicated(paste(r$topic, r$source_id)) || !all(nonempty(r$citation)))
    stop('Duplicate or empty reference')
  r$key <- paste(r$topic, r$source_id, sep = ':')
  r
}
used_source_keys <- function(corpora) {
  unlist(lapply(names(corpora), function(topic) {
    x <- corpora[[topic]]
    k <- unique(split_ids(x$assessments$source_ids))
    paste(topic, k[order(match(k, x$sources$source_id))], sep = ':')
  }), use.names = FALSE)
}
narrative_text <- function() paste(readLines(file.path(project_root, 'reports/research_narrative.md'),
                                             encoding = 'UTF-8', warn = FALSE), collapse = '\n')
number_references <- function(corpora, text = narrative_text()) {
  # Numbers follow the first mention: prose citations and table rows in reading order,
  # then the remaining sources of the assessments (cited in the appendix).
  refs <- load_references()
  spec <- table_spec()
  events <- gregexpr(paste0(citation_pattern, '|<!-- TABLE:[a-z_]+ -->'), text, perl = TRUE)
  tokens <- regmatches(text, events)[[1]]
  order_keys <- character()
  for (tok in tokens) {
    if (startsWith(tok, '<!--')) {
      id <- sub('<!-- TABLE:([a-z_]+) -->', '\\1', tok)
      rows <- spec[spec$table_id == id, , drop = FALSE]
      if (!nrow(rows)) stop('Unknown table marker: ', id)
      topic <- rows$topic[1]
      keys <- unlist(row_sources(corpora[[topic]], spec_ids(rows)))
      order_keys <- c(order_keys, paste(topic, keys, sep = ':'))
    } else {
      order_keys <- c(order_keys, normalize_key(split_ids(gsub('^\\[\\[|\\]\\]$', '', tok))))
    }
  }
  order_keys <- unique(c(order_keys, used_source_keys(corpora)))
  unknown <- setdiff(order_keys, refs$key)
  if (length(unknown)) stop('Missing bibliographic description: ', paste(unknown, collapse = ', '))
  out <- refs[match(order_keys, refs$key), , drop = FALSE]
  out$n <- seq_len(nrow(out))
  out
}
cite_numbers <- function(keys, refs) {
  n <- refs$n[match(normalize_key(keys), refs$key)]
  if (!length(n) || anyNA(n)) stop('Unknown citation key')
  n <- sort(unique(n))
  link <- function(i) sprintf('[%d](#ref-%d)', i, i)
  runs <- split(n, cumsum(c(1, diff(n) != 1)))
  parts <- vapply(runs, function(r) if (length(r) >= 3) paste0(link(r[1]), '\u2013', link(r[length(r)]))
                  else paste(link(r), collapse = ', '), character(1))
  paste0('[', paste(parts, collapse = ', '), ']')
}
resolve_citations <- function(text, refs) {
  m <- gregexpr(citation_pattern, text, perl = TRUE)
  regmatches(text, m) <- lapply(regmatches(text, m), function(toks)
    vapply(toks, function(t) cite_numbers(split_ids(gsub('^\\[\\[|\\]\\]$', '', t)), refs), character(1)))
  text
}
evidence_appendix <- function(corpora, refs) {
  # Every criterion of every solution. Neighbouring criteria with the same assessment
  # and the same documents are joined in one row, so each assessment keeps its sources.
  titles <- c(ti = 'Источники сведений об угрозах', publications = 'Инструменты работы с публикациями')
  parts <- lapply(names(corpora), function(topic) {
    x <- corpora[[topic]]
    crit <- x$criteria
    out <- do.call(rbind, lapply(x$solutions$solution_id, function(sid) {
      a <- x$assessments[x$assessments$solution_id == sid, , drop = FALSE]
      a <- a[match(crit$criterion_id, a$criterion_id), , drop = FALSE]
      src <- vapply(a$source_ids, function(ids) {
        k <- split_ids(ids); paste(sort(k), collapse = ';')
      }, character(1), USE.NAMES = FALSE)
      key <- paste(a$assessment, src)
      grp <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
      do.call(rbind, lapply(split(seq_along(grp), grp), function(i)
        data.frame(Решение = x$solutions$solution[x$solutions$solution_id == sid],
                   Признаки = paste(crit$criterion[i], collapse = '; '),
                   Оценка = a$assessment[i[1]],
                   Источники = cite_numbers(paste(topic, split_ids(a$source_ids[i[1]]), sep = ':'), refs),
                   check.names = FALSE, stringsAsFactors = FALSE)))
    }))
    out$Решение[duplicated(out$Решение)] <- ''
    paste0('### ', titles[[topic]], '\n\n::: {.table-wrap .evidence .column-page-left}\n\n', md_table(out), '\n\n:::\n')
  })
  paste(parts, collapse = '\n')
}
bibliography_md <- function(refs) {
  paste(sprintf('<span id="ref-%d">[%d]</span> %s', refs$n, refs$n, refs$citation), collapse = '\n\n')
}
validate_evidence_quality <- function(ti, pub, quality = read_table('evidence_quality.csv')) {
  corpora <- list(ti = ti, publications = pub)
  required <- c('topic', 'solution_id', 'criterion_id', 'assessment', 'evidence_level',
                'review_status', 'checked_at', 'source_ids', 'checked_url', 'locator', 'classification_basis')
  if (!all(required %in% names(quality))) stop('Missing evidence quality columns')
  quality_key <- paste(quality$topic, pair_key(quality), sep = '::')
  expected <- unlist(lapply(names(corpora), function(topic)
    paste(topic, pair_key(corpora[[topic]]$assessments), sep = '::')), use.names = FALSE)
  if (anyDuplicated(quality_key) || !setequal(quality_key, expected))
    stop('Incomplete or duplicate evidence quality records')
  if (!all(quality$evidence_level %in% c('direct', 'indirect', 'insufficient', 'not_classified')))
    stop('Invalid evidence level')
  if (!all(quality$review_status %in% c('checked_document', 'saved_record_only')))
    stop('Invalid evidence review status')
  for (i in seq_len(nrow(quality))) {
    q <- quality[i, ]; x <- corpora[[q$topic]]
    a <- x$assessments[match(pair_key(q), pair_key(x$assessments)), , drop = FALSE]
    if (!identical(q$assessment, a$assessment)) stop('Evidence assessment mismatch')
    refs <- trimws(strsplit(q$source_ids, ';', fixed = TRUE)[[1]])
    if (!length(refs) || !all(nonempty(refs)) || !all(refs %in% x$sources$source_id))
      stop('Invalid evidence quality sources')
    if (!nonempty(q$classification_basis)) stop('Missing classification rationale')
    if (q$review_status == 'checked_document') {
      if (!grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$', q$checked_at) ||
          !grepl('^https?://', q$checked_url) || !nonempty(q$locator))
        stop('Document review needs date, URL and locator')
    } else {
      if (q$evidence_level %in% c('direct', 'indirect') || nonempty(q$checked_at))
        stop('Unreviewed evidence cannot be labelled as checked documentary support')
    }
  }
  invisible(TRUE)
}
check_report_claims <- function(ti, pub) {
  # Stop after data updates until the numerical prose has been reconciled.
  claims <- read_project_csv('config/report_claims.csv')
  corpora <- list(ti = ti, publications = pub)
  for (i in seq_len(nrow(claims))) {
    r <- claims[i, ]; x <- corpora[[r$topic]]
    if (is.null(x)) stop('Unknown claim topic')
    if (r$kind == 'solutions') {
      value <- nrow(x$solutions)
    } else if (r$kind == 'criteria') {
      value <- nrow(x$criteria)
    } else if (r$kind == 'assessments') {
      value <- nrow(x$assessments)
    } else if (r$kind == 'yes') {
      value <- sum(x$assessments$criterion_id == r$criterion_ids & x$assessments$assessment == 'Да')
    } else if (r$kind == 'joint_yes') {
      ids <- strsplit(r$criterion_ids, ';', fixed = TRUE)[[1]]
      m <- comparison(x, ids)[, -1, drop = FALSE]
      value <- sum(rowSums(m == 'Да') == length(ids))
    } else stop('Unknown claim kind')
    if (!identical(as.integer(value), as.integer(r$expected)))
      stop('Data changed: revise the narrative claim ', r$claim_id, call. = FALSE)
  }
  invisible(TRUE)
}
validate_project <- function() {
  ti <- load_corpus('ti'); pub <- load_corpus('publications')
  validate_corpus(ti, 'ti'); validate_corpus(pub, 'publications')
  validate_mapping(pub, load_detailed(pub))
  check_report_claims(ti, pub)
  validate_evidence_quality(ti, pub)
  corpora <- list(ti = ti, publications = pub)
  number_references(corpora)
  report_tables(ti, pub)
  corpora
}
evidence_quality_summary <- function(quality = read_table('evidence_quality.csv')) {
  levels <- c('direct', 'indirect', 'insufficient', 'not_classified')
  labels <- c('Прямое основание', 'Косвенное основание',
              'Недостаточно сведений', 'Не классифицировано')
  if (!all(quality$evidence_level %in% levels)) stop('Invalid evidence level')
  data.frame('Уровень основания' = labels,
             'Количество оценок' = as.character(vapply(levels, function(level)
               sum(quality$evidence_level == level), integer(1))),
             check.names = FALSE, row.names = NULL)
}
render_manuscript <- function(corpora = validate_project()) {
  text <- narrative_text()
  refs <- number_references(corpora, text)
  tables <- report_tables(corpora$ti, corpora$publications, refs)
  for (nm in names(tables)) {
    marker <- paste0('<!-- TABLE:', nm, ' -->')
    if (!grepl(marker, text, fixed = TRUE)) stop('Missing manuscript marker: ', nm)
    table_text <- paste0('::: {.table-wrap .column-page-left}\n\n', md_table(tables[[nm]]), '\n\n:::\n')
    text <- sub(marker, table_text, text, fixed = TRUE)
  }
  if (grepl('<!-- TABLE:', text, fixed = TRUE)) stop('Unresolved manuscript marker')
  text <- resolve_citations(text, refs)
  quality_marker <- '<!-- EVIDENCE_QUALITY_SUMMARY -->'
  if (!grepl(quality_marker, text, fixed = TRUE)) stop('Missing evidence quality marker')
  quality_text <- paste0('::: {.table-wrap .evidence-quality}\n\n',
                        md_table(evidence_quality_summary()), '\n\n:::\n')
  text <- sub(quality_marker, quality_text, text, fixed = TRUE)
  for (marker in c('<!-- APPENDIX:evidence -->', '<!-- REFERENCES -->'))
    if (!grepl(marker, text, fixed = TRUE)) stop('Missing manuscript marker: ', marker)
  text <- sub('<!-- APPENDIX:evidence -->', evidence_appendix(corpora, refs), text, fixed = TRUE)
  text <- sub('<!-- REFERENCES -->', bibliography_md(refs), text, fixed = TRUE)
  if (grepl('[[ti:', text, fixed = TRUE) || grepl('[[pub:', text, fixed = TRUE)) stop('Unresolved citation')
  text
}
write_csv <- function(x, filename) {
  write.csv(x, file.path(project_root, 'output', filename), row.names = FALSE, fileEncoding = 'UTF-8')
}
export_results <- function(corpora = validate_project()) {
  dir.create(file.path(project_root, 'output'), showWarnings = FALSE)
  for (topic in names(corpora)) {
    x <- corpora[[topic]]
    write_csv(comparison(x), paste0(topic, '_comparison.csv'))
    write_csv(criterion_summary(x), paste0(topic, '_criterion_summary.csv'))
  }
  refs <- number_references(corpora)
  tables <- report_tables(corpora$ti, corpora$publications, refs)
  for (nm in names(tables)) {
    tables[[nm]][['Источники']] <- gsub('\\[([0-9]+)\\]\\(#ref-[0-9]+\\)', '\\1', tables[[nm]][['Источники']])
    write_csv(tables[[nm]], paste0(nm, '.csv'))
  }
  write_csv(refs[, c('n', 'topic', 'source_id', 'citation')], 'references.csv')
  writeLines(render_manuscript(corpora), file.path(project_root, 'output/research_report.md'), useBytes = TRUE)
}
