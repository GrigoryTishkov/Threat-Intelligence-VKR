# Профиль информационных потребностей: источники, сохранение с версиями,
# настройка во вкладке «Профиль», применение без перезапуска сервисов.

copy_profile <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  f <- file.path(dir, "profile.yml")
  file.copy(pkg_file("profile", "example_profile.yml"), f)
  f
}

test_that("запросы к arXiv составляются по категориям и ключевым словам", {
  expect_equal(source_query("cs.CR"), "cat:cs.CR")
  expect_equal(source_query("cs.SE", c("fuzzing", " ", "\"taint analysis\"")),
               "cat:cs.SE AND (ti:\"fuzzing\" OR abs:\"fuzzing\" OR ti:\"taint analysis\" OR abs:\"taint analysis\")")
  p <- load_profile(copy_profile())
  expect_equal(profile_queries(p), c("cat:cs.CR",
    "cat:cs.SE AND (ti:\"vulnerability\" OR abs:\"vulnerability\")",
    "cat:cs.LG AND (ti:\"adversarial attack\" OR abs:\"adversarial attack\")"))
  # прежняя запись профиля: categories и готовые запросы
  old <- list(arxiv = list(categories = list("cs.CR"), queries = list("cat:cs.AI AND abs:\"agent\"")))
  expect_equal(profile_queries(old), c("cat:cs.CR", "cat:cs.AI AND abs:\"agent\""))
})

test_that("сохранение увеличивает версию, хранит прежнюю, снятая тема не участвует в отборе", {
  f <- copy_profile()
  p <- load_profile(f)
  p$topics[[2]]$enabled <- FALSE
  p2 <- save_profile(p, f)
  expect_equal(p2$version, "1.2.0")
  expect_length(list.files(file.path(dirname(f), "profile-history"), pattern = "1\\.1\\.0"), 1)
  expect_false("ai_system_attacks" %in% profile_topic_ids(p2))
  expect_true("ai_system_attacks" %in% profile_topic_ids(p2, all = TRUE))
  expect_false(grepl("ai_system_attacks", profile_text(p2), fixed = TRUE))
  expect_equal(unlist(response_schema("screening", topics = profile_topic_ids(p2))$properties$topic$enum),
               c(profile_topic_ids(p2), "none"))
  # пустой профиль не сохраняется
  bad <- p2
  bad$arxiv <- list(sources = list(), queries = character())
  bad$topics <- lapply(bad$topics, function(t) { t$enabled <- FALSE; t })
  expect_error(save_profile(bad, f), class = "rlang_error")
  expect_equal(load_profile(f)$version, "1.2.0")
})

test_that("профиль собирается из отметок: темы и категории каталога, ключевые слова", {
  p <- load_profile(copy_profile())
  cat <- profile_catalog()
  inp <- list(prof_name = "SOC", prof_description = "Веб-сервисы и АСУ ТП",
              prof_topics = c("llm_offense", "ics_ot", "new_one"),
              prof_src_cs_CR = TRUE, prof_kw_cs_CR = "",
              prof_src_eess_SY = TRUE, prof_kw_eess_SY = "PLC, SCADA",
              prof_src_cs_SE = FALSE, prof_src_cs_LG = FALSE,
              prof_queries = "cat:cs.AI AND abs:\"agent\"\n",
              prof_systems = c("АСУ ТП", "Windows"), prof_techniques = c("T1190", "T0001"),
              prof_exclude = "")
  extra <- list(list(id = "new_one", name = "Новая тема", description = "", enabled = TRUE))
  p2 <- profile_from_inputs(p, inp, cat, extra)
  ids <- vapply(p2$topics, `[[`, "", "id")
  expect_true(all(c("llm_offense", "ics_ot", "new_one") %in% profile_topic_ids(p2)))
  expect_true("web_cloud" %in% ids)                       # тема профиля остаётся, но снята
  expect_false("web_cloud" %in% profile_topic_ids(p2))
  expect_false("mobile" %in% ids)                         # неотмеченная тема каталога не добавляется
  expect_equal(profile_queries(p2), c("cat:cs.CR",
    "cat:eess.SY AND (ti:\"PLC\" OR abs:\"PLC\" OR ti:\"SCADA\" OR abs:\"SCADA\")",
    "cat:cs.AI AND abs:\"agent\""))
  expect_equal(p2$techniques_of_interest, c("T1190", "T0001"))
  expect_equal(topic_slug("Атаки на беспилотники", "x"), "ataki_na_bespilotniki")
  expect_equal(topic_slug("Malware", "malware"), "malware_2")
})

test_that("вкладка «Профиль»: добавление темы и сохранение новой версии", {
  f <- copy_profile()
  cfg <- test_config()
  cfg$profile <- f
  p <- load_profile(f)
  saved <- NULL
  shiny::testServer(function(input, output, session) {
    prof <- shiny::reactiveVal(p)
    profile_server(input, output, session, cfg, prof, on_saved = function(x) saved <<- x)
  }, {
    session$setInputs(prof_name = "SOC", prof_description = "Организация с веб-сервисами",
                      prof_topics = c("llm_offense", "web_cloud"),
                      prof_src_cs_CR = TRUE, prof_kw_cs_CR = "",
                      prof_src_cs_SE = TRUE, prof_kw_cs_SE = "fuzzing",
                      prof_src_cs_LG = FALSE, prof_kw_cs_LG = "",
                      prof_queries = "", prof_systems = "Docker", prof_techniques = "T1190",
                      prof_exclude = "")
    session$setInputs(prof_new_topic_name = "Атаки на беспилотники",
                      prof_new_topic_desc = "БПЛА и их каналы управления", prof_add_topic = 1)
    session$setInputs(prof_topics = c("llm_offense", "web_cloud", "ataki_na_bespilotniki"))
    session$setInputs(prof_save = 1)
    expect_equal(prof()$version, "1.2.0")
    expect_equal(profile_topic_ids(prof()), c("llm_offense", "web_cloud", "ataki_na_bespilotniki"))
    expect_equal(profile_queries(prof()), c("cat:cs.CR",
      "cat:cs.SE AND (ti:\"fuzzing\" OR abs:\"fuzzing\")"))
  })
  expect_equal(saved$version, "1.2.0")
  expect_equal(load_profile(f)$name, "SOC")
})

test_that("profile.yml рядом с конфигурацией используется без указания; сервис подхватывает изменения", {
  dir <- withr::local_tempdir()
  file.copy(pkg_file("profile", "example_profile.yml"), file.path(dir, "profile.yml"))
  writeLines("lang: ru", file.path(dir, "config.yml"))
  cfg <- load_config(file.path(dir, "config.yml"))
  expect_equal(normalizePath(cfg$profile), normalizePath(file.path(dir, "profile.yml")))
  env <- new.env()
  env$cfg <- cfg
  env$profile <- load_profile(cfg$profile)
  testthat::local_mocked_bindings(llm_server_info = function(cfg) list())
  withr::local_options(arxivcti.quiet = TRUE)
  expect_false(reload_profile_if_changed(env))
  p <- env$profile
  p$name <- "Изменённый"
  save_profile(p, cfg$profile)
  expect_true(reload_profile_if_changed(env))
  expect_equal(env$profile$name, "Изменённый")
  expect_equal(env$conditions$profile$version, "1.2.0")
})
