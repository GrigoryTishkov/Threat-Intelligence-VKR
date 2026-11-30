# Ручная разметка: подготовка текста, элементы с цитатами, время, вкладка.

local_annotation_text <- function(env = parent.frame()) {
  withr::local_options(arxivcti.quiet = TRUE, .local_envir = env)
  cfg <- test_config(withr::local_tempdir(.local_envir = env))
  testthat::local_mocked_bindings(
    arxiv_get_ids = function(cfg, ids) data.frame(arxiv_id = "2404.08144"),
    meta_row = function(meta, i = 1) test_pub(),
    download_source = function(cfg, pub) list(type = "html", path = fixture("2404.08144v2.html")),
    .env = env)
  res <- annotation_prepare("2404.08144v2", cfg)
  list(cfg = cfg, res = res, text = annotation_text(cfg, "2404.08144", 2L),
       kb = load_kb(cfg, embed = FALSE))
}

# Фрагмент абзаца, содержащего слово, — как выделение в тексте статьи.
para_quote <- function(fr, pattern, n = 120) {
  t <- fr$text[fr$kind != "table" & grepl(pattern, fr$text, fixed = TRUE)][1]
  i <- regexpr(pattern, t, fixed = TRUE)
  trimws(substr(t, i, i + n))
}

test_that("текст готовится этапом подготовки и сохраняется для разметки", {
  x <- local_annotation_text()
  expect_equal(x$res$status, "ok")
  expect_gt(x$res$fragments, 10)
  d <- annotation_texts(x$cfg)
  expect_equal(d$arxiv_id, "2404.08144")
  expect_equal(d$version, 2L)
  expect_true(all(c("position", "section", "text") %in% names(x$text$fragments)))
  # хранилище записей системы не меняется
  expect_equal(nrow(store_select(open_store(x$cfg), "publications", list(arxiv_id = "2404.08144"))), 0)
})

test_that("элементы разметки сохраняют цитаты с позициями, техники и сущности проверяются", {
  x <- local_annotation_text()
  fr <- x$text$fragments
  a <- annotation_new(x$text$pub, "expert", "reference", x$cfg)
  expect_equal(a$instruction_version, "1.0")
  q1 <- para_quote(fr, "We reproduced all of these vulnerabilities", 60)
  r <- annotation_set_element(a, "M",
    values = list(name = "Autonomous exploitation agent", method_type = "attack",
                  description = "LLM agent exploits one-day vulnerabilities",
                  attacker_requirements = list(access = "network access", knowledge = "", resources = "GPT-4"),
                  intruder_level = list(category = "external", fstec_level = "")),
    quotes = list(description = paste(q1, "Completely invented sentence that is not in the paper.",
                                      sep = "\n\n")),
    index = x$text$index, extra = list(techniques = "T1190, T9999"), kb = x$kb)
  expect_match(r$problems, "T9999")
  r <- annotation_set_element(a, "M",
    values = list(name = "Autonomous exploitation agent", method_type = "attack",
                  description = "LLM agent exploits one-day vulnerabilities",
                  attacker_requirements = list(access = "network access", knowledge = "", resources = "GPT-4")),
    quotes = list(description = paste(q1, "Completely invented sentence that is not in the paper.",
                                      sep = "\n\n")),
    index = x$text$index, extra = list(techniques = "t1190"), kb = x$kb)
  expect_length(r$problems, 0)
  expect_equal(r$element_id, "M1")
  expect_length(r$missing, 1)
  a <- r$annotation
  m <- a$methods[[1]]
  expect_equal(unlist(m$techniques), "T1190")
  expect_false(m$no_match)
  ev <- m$fields$description$evidence
  expect_true(ev[[1]]$found)
  expect_true(ev[[1]]$position %in% fr$position)
  expect_false(ev[[2]]$found)
  expect_equal(names(m$fields$attacker_requirements$value), c("access", "resources"))
  expect_null(m$fields$intruder_level)
  # результат без значения не принимается; сущность нормализуется
  expect_length(annotation_set_element(a, "R", list(metric = "success rate"))$problems, 1)
  a <- annotation_set_element(a, "R", list(metric = "success rate", value = "87", unit = "%"),
                              extra = list(method_id = "M1"))$annotation
  r <- annotation_set_element(a, "E", list(type = "vulnerability", text = "cve-2024-21626",
                                           role = "object"), extra = list(method_ids = "M1"),
                              kb = x$kb)
  a <- r$annotation
  expect_equal(a$entities[[1]]$type, "vulnerability")
  expect_equal(a$entities[[1]]$fields$normalized$value, "CVE-2024-21626")
  expect_length(annotation_set_element(a, "E", list(type = "vulnerability", text = "CVE-24"),
                                       kb = x$kb)$problems, 1)
  # изменение элемента по идентификатору, удаление метода отвязывает результат
  a <- annotation_set_element(a, "M", list(name = "Exploitation agent"), element_id = "M1",
                              extra = list(techniques = "T1190"), kb = x$kb)$annotation
  expect_length(a$methods, 1)
  expect_equal(a$methods[[1]]$fields$name$value, "Exploitation agent")
  b <- annotation_remove_element(a, "M1")
  expect_length(b$methods, 0)
  expect_equal(b$results[[1]]$method_id, "")

  # запись из разметки сравнивается теми же функциями, что и записи системы
  a$publication$relevant <- TRUE
  a$publication$topic <- "llm_offense"
  rec <- annotation_to_record(a)
  v <- comparable_values(rec)
  expect_true("mapping T1190" %in% v)
  expect_true("entity vulnerability CVE-2024-21626" %in% v)
  expect_true("role vulnerability CVE-2024-21626 object" %in% v)
  expect_equal(stability(rec, rec)$U, 1)
})

test_that("разметка сохраняется в файл, время считается интервалами, проверяется перед завершением", {
  x <- local_annotation_text()
  a <- annotation_new(x$text$pub, "Иванов И. И.", "manual", x$cfg)
  a <- annotation_open(a, now = "2026-11-10 10:00:00.000")
  a <- annotation_touch(a, now = "2026-11-10 10:20:00.000")
  a <- annotation_open(a, now = "2026-11-10 11:00:00.000")
  a <- annotation_touch(a, now = "2026-11-10 11:05:30.000")
  expect_equal(annotation_minutes(a), 25.5)
  expect_equal(annotation_problems(a), tr("ann.need_relevant"))
  a$publication$relevant <- TRUE
  expect_setequal(annotation_problems(a), c(tr("ann.need_topic"), tr("ann.need_method")))
  a$publication$relevant <- FALSE
  expect_length(annotation_problems(a), 0)
  a <- annotation_finish(a, now = "2026-11-10 11:06:00.000")
  expect_equal(annotation_minutes(a), 26)
  # после завершения время больше не идёт
  expect_equal(annotation_minutes(annotation_touch(annotation_open(a), "2026-11-11 09:00:00.000")), 26)
  path <- annotation_save(a, x$cfg)
  expect_true(file.exists(path))
  expect_match(path, "manual/", fixed = TRUE)
  b <- annotation_load(x$cfg, "Иванов И. И.", "manual", "2404.08144", 2L)
  expect_equal(b$annotator, "Иванов И. И.")
  expect_false(b$publication$relevant)
  expect_equal(annotation_minutes(b), 26)
  expect_null(annotation_load(x$cfg, "Иванов И. И.", "reference", "2404.08144", 2L))
  l <- annotation_list(x$cfg)
  expect_equal(nrow(l), 1)
  expect_true(l$finished)
  expect_equal(l$minutes, 26)
  expect_equal(nrow(annotation_list(x$cfg, "reference")), 0)
})

test_that("вкладка «Разметка»: открытие, метод с цитатой из выделения, завершение", {
  x <- local_annotation_text()
  store <- open_store(x$cfg)
  prof <- load_profile(x$cfg$profile)
  fr <- x$text$fragments
  q <- para_quote(fr, "We reproduced all of these vulnerabilities", 60)
  srv <- function(input, output, session) {
    st <- annotate_server(input, output, session, x$cfg, shiny::reactiveVal(prof))
  }
  shiny::testServer(srv, {
    ann <- st$ann
    editing <- st$editing
    session$setInputs(ann_annotator = "expert", ann_mode = "reference", ann_pub = "2404.08144v2")
    session$setInputs(ann_open = 1)
    a <- ann()
    expect_equal(a$annotator, "expert")
    expect_length(a$intervals, 1)
    main <- as.character(htmltools::renderTags(output$ann_main$html)$html)
    expect_match(main, 'data-pos="1"', fixed = TRUE)
    session$setInputs(ann_add = "M")
    expect_equal(editing()$kind, "M")
    session$setInputs(ann_f_name = "Exploitation agent", ann_f_method_type = "attack",
                      ann_f_description = "LLM agent exploits one-day vulnerabilities",
                      ann_q_description = q, ann_techniques = "T1190", ann_apply = 1)
    expect_null(editing())
    a <- ann()
    expect_equal(a$methods[[1]]$fields$name$value, "Exploitation agent")
    expect_true(a$methods[[1]]$fields$description$evidence[[1]]$found)
    session$setInputs(ann_relevant = "yes", ann_topic = "llm_offense", ann_finish = 1)
    a <- annotation_load(x$cfg, "expert", "reference", "2404.08144", 2L)
    expect_true(nzchar(a$finished_at))
    expect_true(a$publication$relevant)
    expect_equal(a$publication$topic, "llm_offense")
  })
  # результаты системы при разметке не создаются
  expect_equal(nrow(store_select(store, "publications", list(arxiv_id = "2404.08144"))), 0)
})

test_that("вкладка «Разметка» показывается только при annotation$enabled", {
  skip_if_not(utils::packageVersion("bslib") >= "0.9.0")
  cfg <- test_config()
  ui_html <- function(cfg) as.character(htmltools::renderTags(app_ui(cfg, load_profile(cfg$profile), "tester"))$html)
  html <- ui_html(cfg)                       # по умолчанию вкладки нет: в состав системы она не входит
  expect_false(grepl("ann_prepare", html, fixed = TRUE))
  expect_false(grepl('data-value="annotate"', html, fixed = TRUE))
  cfg$annotation$enabled <- TRUE             # включается на время экспериментальной оценки
  html <- ui_html(cfg)
  expect_match(html, 'data-value="annotate"', fixed = TRUE)
  expect_match(html, "ann_prepare", fixed = TRUE)
})
