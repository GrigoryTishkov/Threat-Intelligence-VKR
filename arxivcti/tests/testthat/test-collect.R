# Загрузка новых публикаций по профилю (требования Ф1, Ф2): запросы профиля,
# период от последнего сбора, предел на запрос, обработка и журнал.

fresh_meta <- function() {
  m <- arxiv_parse_atom(paste(readLines(fixture("arxiv_atom.xml")), collapse = "\n"))
  m$updated <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  m
}

test_that("метаданные запрашиваются по категориям и запросам профиля с пределом на запрос", {
  cfg <- test_config()
  cfg$arxiv$max_results <- 20
  calls <- list()
  testthat::local_mocked_bindings(arxiv_query = function(cfg, search_query = NULL, id_list = NULL,
                                                         start = 0, max_results = 100) {
    calls[[length(calls) + 1]] <<- list(q = search_query, start = start, max = max_results)
    if (start == 0) fresh_meta() else empty_meta()
  })
  prof <- load_profile(cfg$profile)
  meta <- arxiv_fetch_new(cfg, prof, open_store(cfg))
  qs <- vapply(calls, `[[`, "", "q")
  expect_equal(unique(qs), profile_queries(prof))
  expect_true("cat:cs.CR" %in% qs)
  expect_true(all(vapply(calls, `[[`, 0, "max") <= 20))
  expect_equal(nrow(meta), 1)   # одна и та же работа по нескольким запросам — один раз
})

test_that("период сбора начинается не позже последнего сбора", {
  cfg <- test_config()
  store <- open_store(cfg)
  s0 <- collect_since(cfg, store)
  expect_lt(abs(as.numeric(difftime(Sys.time() - cfg$arxiv$lookback_days * 86400, s0, units = "mins"))), 1)
  old <- format(Sys.time() - 10 * 86400, "%Y-%m-%d %H:%M:%OS3", tz = "UTC")
  store_insert(store, "processing_log", list(list(event_id = "e1", arxiv_id = "x", version = 1L,
    run_id = "r", stage = "collect", state = "done", ts = old)))
  s1 <- collect_since(cfg, store)
  expect_lt(abs(as.numeric(difftime(s1, Sys.time() - 11 * 86400, units = "hours"))), 1)
})

test_that("загрузка по профилю отбирает и обрабатывает работу, повторно не загружает", {
  local_fake_llm()
  withr::local_options(arxivcti.quiet = TRUE)
  cfg <- test_config()
  dir.create(file.path(cfg$storage$dir, "files"))
  file.copy(fixture("2404.08144v2.html"), file.path(cfg$storage$dir, "files", "2404.08144v2.html"))
  testthat::local_mocked_bindings(arxiv_query = function(cfg, search_query = NULL, id_list = NULL,
                                                         start = 0, max_results = 100) {
    if (start == 0) fresh_meta() else empty_meta()
  })
  prog <- withr::local_tempfile(fileext = ".json")
  st <- collect_new(cfg, "local", prog)
  expect_equal(st$state, "done")
  expect_equal(c(st$found, st$checked, st$records, st$rejected, st$failed), c(1, 1, 1, 0, 0))
  p <- read_collect_progress(prog)
  expect_equal(p$state, "done")
  expect_equal(p$queries, as.list(profile_queries(load_profile(cfg$profile))))
  store <- open_store(cfg)
  log <- store_select(store, "processing_log", final = FALSE)
  run <- log$run_id[log$stage == "collect"]
  expect_true(all(c("collect", "screening", "record") %in% log$stage[log$run_id == run]))
  expect_equal(queue_data(store)$arxiv_id, "2404.08144")
  # та же версия уже в хранилище — повторно не загружается
  expect_equal(collect_new(cfg, "local")$found, 0)
})

test_that("сбой отбора не теряет публикацию: она не отклонена и будет предложена снова", {
  local_fake_llm()
  withr::local_options(arxivcti.quiet = TRUE)
  cfg <- test_config()
  testthat::local_mocked_bindings(
    arxiv_query = function(cfg, search_query = NULL, id_list = NULL, start = 0, max_results = 100) {
      if (start == 0) fresh_meta() else empty_meta()
    },
    screen_publication = function(cfg, pub, profile, ctx = NULL) list(
      relevant = NA, topic = "unassigned", rationale = "schema errors: empty answer", schema_ok = FALSE))
  st <- collect_new(cfg, "local")
  expect_equal(c(st$found, st$failed, st$rejected, st$records), c(1, 1, 0, 0))
  store <- open_store(cfg)
  expect_equal(nrow(store_select(store, "publications")), 0)
  log <- store_select(store, "processing_log", final = FALSE)
  expect_true(any(log$stage == "screening" & log$state == "failed"))
  expect_equal(publication_status(store)$status, "failed")
  expect_equal(collect_new(cfg, "local")$found, 1)   # предложена снова
})

test_that("окно загрузки показывает профиль, запросы и период", {
  cfg <- test_config()
  prof <- load_profile(cfg$profile)
  html <- as.character(htmltools::renderTags(collect_modal(cfg, prof, open_store(cfg)))$html)
  for (q in profile_queries(prof)) expect_match(html, htmltools::htmlEscape(q), fixed = TRUE)
  expect_match(html, prof$topics[[1]]$name, fixed = TRUE)
  expect_match(html, tr("app.collect_first"), fixed = TRUE)
  s <- as.character(htmltools::renderTags(collect_status_ui(list(state = "done", mode = "local",
    found = 3, checked = 3, records = 1, rejected = 2, failed = 0, finished = "")))$html)
  expect_match(s, sprintf(tr("app.collect_counts"), 3L, 3L, 3L, 1L, 2L, 0L), fixed = TRUE)
})

test_that("профиль из файла конфигурации ищется рядом с ним", {
  dir <- withr::local_tempdir()
  file.copy(pkg_file("profile", "example_profile.yml"), file.path(dir, "profile.yml"))
  writeLines("profile: profile.yml", file.path(dir, "config.yml"))
  cfg <- load_config(file.path(dir, "config.yml"))
  expect_equal(normalizePath(cfg$profile), normalizePath(file.path(dir, "profile.yml")))
  expect_equal(load_profile(cfg$profile)$id, "example-soc")
})
