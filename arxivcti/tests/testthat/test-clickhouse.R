# Тот же сквозной прогон с хранилищем ClickHouse. Требует сервера:
# ARXIVCTI_TEST_CLICKHOUSE_URL=http://127.0.0.1:8123 (пользователь — ARXIVCTI_TEST_CLICKHOUSE_USER,
# пароль — CLICKHOUSE_PASSWORD). Создаёт и удаляет базу arxivcti_test.

test_that("хранилище ClickHouse: запись, дедупликация, исправления, поиск", {
  url <- Sys.getenv("ARXIVCTI_TEST_CLICKHOUSE_URL")
  skip_if(!nzchar(url), "нет сервера ClickHouse")
  local_fake_llm()
  withr::local_options(arxivcti.quiet = TRUE)
  cfg <- test_config()
  cfg$storage$backend <- "clickhouse"
  cfg$clickhouse <- list(url = url, database = "arxivcti_test",
                         user = Sys.getenv("ARXIVCTI_TEST_CLICKHOUSE_USER", "default"),
                         password_env = "CLICKHOUSE_PASSWORD", vector_index = TRUE,
                         text_index = TRUE)
  store <- open_store(cfg)
  store_init(store, cfg)
  withr::defer(try(ch_exec(store, "DROP DATABASE IF EXISTS arxivcti_test", database = NULL),
                   silent = TRUE))
  kb <- load_kb(cfg)
  store_put_techniques(store, kb)
  rec <- process_paper("2404.08144v2", cfg = cfg, store = store, kb = kb, meta = test_pub(),
                       source = list(type = "html", path = fixture("2404.08144v2.html")))
  n1 <- ch_query(store, "SELECT count() AS n FROM arxivcti_test.field_values")$n
  store_put_record(store, rec)
  expect_equal(ch_query(store, "SELECT count() AS n FROM arxivcti_test.field_values")$n, n1)
  r2 <- store_get_record(store, "2404.08144", 2)
  expect_setequal(vapply(r2$results, function(r) r$fields$value$value, ""), c("86.7", "40", "7"))
  store_add_correction(store, "2404.08144", 2, rec$run_id, "method", "M1", "validation_type",
                       "real_world_observation", "tester")
  m <- ch_query(store, "SELECT validation_type FROM arxivcti_test.methods FINAL")
  expect_equal(m$validation_type, "real_world_observation")
  expect_equal(search_entity(store, "CVE-2024-21626")$role, "object")
  expect_true(nrow(search_fulltext(store, "sandboxed environment")) >= 1)
  expect_equal(nrow(search_semantic(store, cfg, "removing CVE description", k = 2)), 2)
  expect_equal(citation_precision(store)$total, rec$checks$quotes_total)
})
