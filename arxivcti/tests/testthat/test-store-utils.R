test_that("UUID v5 совпадает с эталонным значением RFC 4122", {
  # uuid.uuid5(uuid.NAMESPACE_DNS, "python.org") в Python
  expect_equal(uuid5("6ba7b810-9dad-11d1-80b4-00c04fd430c8", "python.org"),
               "886313e1-3b8a-5372-9b90-0c9aee199e5d")
  expect_match(new_id(), "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$")
})

test_that("идентификатор arXiv разбирается с версией", {
  expect_equal(parse_arxiv_id("http://arxiv.org/abs/2404.08144v2"), list(id = "2404.08144", version = 2L))
  expect_equal(parse_arxiv_id("cs/0112017v1")$id, "cs/0112017")
  expect_true(is.na(parse_arxiv_id("2404.08144")$version))
})

test_that("локальное хранилище: добавление, текущая версия строки, дедупликация", {
  cfg <- test_config()
  s <- open_store(cfg)
  store_insert(s, "publications", list(list(arxiv_id = "1", version = 1, title = "a",
                                            authors = "X", updated_at = "2026-01-01 00:00:00.000")))
  store_insert(s, "publications", list(list(arxiv_id = "1", version = 1, title = "b",
                                            authors = c("X", "Y"), updated_at = "2026-01-02 00:00:00.000")))
  d <- store_select(s, "publications", list(arxiv_id = "1"))
  expect_equal(nrow(d), 1)
  expect_equal(d$title, "b")
  expect_equal(d$authors[[1]], c("X", "Y"))
  expect_equal(nrow(store_select(s, "publications", final = FALSE)), 2)
  row <- list(list(event_id = "e", arxiv_id = "1", stage = "s", state = "done"))
  store_insert(s, "processing_log", row, token = "t1")
  store_insert(s, "processing_log", row, token = "t1")
  expect_equal(nrow(store_select(s, "processing_log")), 1)
})

test_that("DDL ClickHouse содержит таблицы 2.10, индексы и дедупликацию", {
  ddl <- clickhouse_ddl("arxivcti", 768)
  expect_length(ddl, length(TABLES) + 1)
  fr <- ddl[grepl("arxivcti.fragments", ddl)]
  expect_match(fr, "vector_similarity('hnsw', 'cosineDistance', 768)", fixed = TRUE)
  expect_match(fr, "TYPE text(tokenizer = splitByNonAlpha", fixed = TRUE)
  expect_true(all(grepl("non_replicated_deduplication_window", ddl[-1])))
  expect_match(ddl[grepl("arxivcti.methods", ddl)], "ReplacingMergeTree(updated_at)", fixed = TRUE)
})
