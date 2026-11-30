testthat::test_that('Incomplete matrices fail rather than become unknown', {
  x <- load_corpus('ti'); x$assessments <- x$assessments[-1, ]
  testthat::expect_error(comparison(x), 'Missing or unexpected')
})
testthat::test_that('Blank, NA and unknown references fail', {
  for (value in c('', NA_character_, 'DOES_NOT_EXIST')) {
    x <- load_corpus('publications'); x$assessments$source_ids[1] <- value
    testthat::expect_error(validate_corpus(x))
  }
})
testthat::test_that('Duplicates and invalid assessments fail', {
  x <- load_corpus('ti'); x$assessments <- rbind(x$assessments, x$assessments[1, ])
  testthat::expect_error(validate_corpus(x), 'Duplicate')
  x <- load_corpus('ti'); x$assessments$assessment[1] <- 'probably'
  testthat::expect_error(validate_corpus(x), 'Invalid assessment')
})
testthat::test_that('The detailed register does not invent 66 missing values', {
  pub <- load_corpus('publications'); detailed <- load_detailed(pub)
  testthat::expect_equal(nrow(detailed$criteria), 19L)
  testthat::expect_equal(nrow(detailed$assessments), 209L)
  testthat::expect_silent(validate_mapping(pub, detailed))
  idx <- which(detailed$assessments$criterion_id == 'F01')[1]
  detailed$assessments$assessment[idx] <- 'Не установлено'
  testthat::expect_error(validate_mapping(pub, detailed), 'disagree')
})
testthat::test_that('Complete datasets and report claims validate', {
  testthat::expect_silent(validate_project())
})


testthat::test_that('A snapshot date cannot be presented as an individual check', {
  x <- load_corpus('ti')
  idx <- which(x$assessments$data_date_basis == 'dataset_snapshot')[1]
  x$assessments$data_date_basis[idx] <- 'individual_review'
  testthat::expect_error(validate_corpus(x), 'Individual date mismatch')
})
testthat::test_that('Evidence strength cannot be inferred from an assessment flag', {
  ti <- load_corpus('ti'); pub <- load_corpus('publications')
  quality <- read_table('evidence_quality.csv')
  idx <- which(quality$review_status == 'saved_record_only')[1]
  quality$evidence_level[idx] <- 'direct'
  testthat::expect_error(validate_evidence_quality(ti, pub, quality), 'Unreviewed evidence')
})
testthat::test_that('Citations must resolve to a bibliographic description', {
  corpora <- validate_project()
  refs <- number_references(corpora)
  testthat::expect_error(resolve_citations('Текст [[ti:NOPE]].', refs), 'Unknown citation key')
  testthat::expect_true(all(used_source_keys(corpora) %in% refs$key))
  testthat::expect_equal(refs$n, seq_len(nrow(refs)))
})
testthat::test_that('A combined column lists confirmed criteria and keeps «Нет» apart from «НУ»', {
  x <- load_corpus('ti')
  v <- table_column(x, c('T04', 'T05'), 'ti')
  names(v) <- x$solutions$solution_id
  testthat::expect_equal(unname(v['TI08']), 'Нет')
  testthat::expect_equal(unname(v['TI04']), 'НУ')
  testthat::expect_equal(unname(v['TI05']), 'STIX, TAXII')
  testthat::expect_error(table_column(x, c('I02', 'I03'), 'ti'), 'Missing short label')
})
