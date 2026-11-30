# Интерфейс аналитика: запись как документ, исправления, проверка, поиск.

test_that("запись показывается с подписями, цитатами, местоположением и кнопками исправления", {
  x <- run_fixture()
  p <- x$rec$publication
  rec <- store_get_record(x$store, p$arxiv_id, p$version)
  prof <- load_profile(x$cfg$profile)
  v <- record_view(rec, prof, run_info(x$store, p$arxiv_id, rec$run_id))
  # атрибуты onclick в HTML кодируют апостроф как &#39;
  html <- gsub("&#39;", "'", as.character(htmltools::renderTags(v$ui)$html), fixed = TRUE)
  # перечисления и тема — подписями, а не кодами
  expect_match(html, lab("validation_type", "lab_experiment"), fixed = TRUE)
  expect_false(grepl(">lab_experiment<", html, fixed = TRUE))
  expect_match(html, topic_label(prof, "llm_offense"), fixed = TRUE)
  # цитата и ссылка на абзац; местоположения существуют во фрагментах
  expect_match(html, "We reproduced all of these vulnerabilities", fixed = TRUE)
  expect_match(html, "arxivcti.frag('ev1')", fixed = TRUE)
  fr <- store_get_fragments(x$store, p$arxiv_id, p$version)$fragments
  expect_true(length(v$evidence) > 5)
  expect_true(all(vapply(v$evidence, function(e) e$position %in% fr$position, logical(1))))
  # исправление у значения, итоги проверки цитат, условия обработки
  expect_match(html, "arxivcti.edit('M1','validation_type')", fixed = TRUE)
  expect_match(html, "arxivcti.edit('P','topic')", fixed = TRUE)
  expect_match(html, sprintf(tr("app.quotes_stat"), x$rec$checks$quotes_found,
                             x$rec$checks$quotes_total), fixed = TRUE)
  expect_match(html, tr("app.sec_conditions"), fixed = TRUE)
  expect_match(html, "qwen3.5-9b@q4_k_m", fixed = TRUE)
  # строка таблицы находится и подсвечивается, даже если цитата без разделителей ячеек
  pos <- fr$position[fr$kind == "table" & grepl("86.7%", fr$text, fixed = TRUE)][1]
  m <- as.character(htmltools::renderTags(fragment_modal(fr, pos, quote = "GPT-4 86.7% 40.0%"))$html)
  expect_match(m, "<mark>GPT-4 | 86.7% | 40.0%</mark>", fixed = TRUE)
  expect_s3_class(app_ui(x$cfg, prof, "tester"), "shiny.tag.list")
})

test_that("исправления сохраняются с происхождением аналитика, «Запись проверена» пишет время", {
  x <- run_fixture()
  p <- x$rec$publication
  prof <- load_profile(x$cfg$profile)
  shiny::testServer(app_server(x$cfg, x$store, prof, "tester"), {
    q <- queue_all()
    expect_equal(nrow(q), 1)
    expect_false(q$reviewed)
    session$setInputs(open_key = paste(p$arxiv_id, p$version, q$run_id, sep = "|"))
    expect_equal(rec()$record_id, "2404.08144v2")
    # перечисление — выбором из списка; цитата находится в тексте
    session$setInputs(edit = list(el = "M1", field = "validation_type"))
    session$setInputs(edit_field = "validation_type", edit_value = "real_world_observation",
                      edit_quote = "We reproduced all of these vulnerabilities in a sandboxed environment",
                      edit_comment = "тест", edit_save = 1)
    vt <- rec()$methods[[1]]$fields$validation_type
    expect_equal(vt$value, "real_world_observation")
    expect_equal(vt$provenance, "analyst")
    expect_equal(vt$previous_value, "lab_experiment")
    expect_length(vt$evidence, 1)
    # требования к нарушителю: три поля — одно значение-список
    session$setInputs(edit = list(el = "M1", field = "attacker_requirements"))
    session$setInputs(edit_field = "attacker_requirements", edit_access = "сетевой доступ",
                      edit_knowledge = "", edit_resources = "GPT-4", edit_quote = "",
                      edit_save = 2)
    a <- rec()$methods[[1]]$fields$attacker_requirements$value
    expect_equal(a$access, "сетевой доступ")
    expect_equal(a$resources, "GPT-4")
    expect_null(a$knowledge)
    # тема записи обновляется и в таблице публикаций (поиск, панели)
    session$setInputs(edit = list(el = "P", field = "topic"))
    session$setInputs(edit_field = "topic", edit_value = "web_cloud", edit_save = 3)
    expect_equal(rec()$publication$topic$value, "web_cloud")
    expect_equal(store_select(x$store, "publications")$topic_category, "web_cloud")
    expect_equal(corrected_share(x$store)$corrected, 3)
    # проверка записи: событие review с автором, запись уходит из очереди ожидающих
    session$setInputs(review_done = 1)
    expect_null(sel())
    log <- store_select(x$store, "processing_log", final = FALSE)
    expect_true(any(log$stage == "review" & log$message == "tester"))
    expect_equal(nrow(queue()), 0)
    session$setInputs(queue_mode = "reviewed")
    expect_equal(nrow(queue()), 1)
  })
})

test_that("поиск определяет вид запроса и открывает запись", {
  x <- run_fixture()
  expect_equal(guess_search_modes("cve-2024-21626"), "entity")
  expect_equal(guess_search_modes("T1588.007"), "technique")
  expect_equal(guess_search_modes("AML.T0054"), "technique")
  expect_equal(guess_search_modes("runc"), c("entity", "fulltext", "semantic"))
  expect_equal(guess_search_modes("how do agents exploit one-day vulnerabilities"), "semantic")
  s <- run_search(x$store, x$cfg, "CVE-2024-21626")
  expect_equal(s$mode, "entity")
  expect_equal(s$res$role[1], "object")
  html <- gsub("&#39;", "'", as.character(htmltools::renderTags(search_results_ui(s))$html), fixed = TRUE)
  expect_match(html, "arxivcti.openPub('2404.08144|2|')", fixed = TRUE)
  # слова в тексте: запасной вид поиска, если сущность не найдена
  s <- run_search(x$store, x$cfg, "sandboxed environment")
  expect_equal(s$mode, "fulltext")
  expect_true(nrow(s$res) >= 1)
  expect_false(is.null(s$res$title))
})

test_that("таблица записи для Excel — UTF-8 с BOM и русскими заголовками", {
  x <- run_fixture()
  f <- withr::local_tempfile(fileext = ".csv")
  write_csv_excel(record_csv(x$rec), f)
  raw <- readBin(f, "raw", 3)
  expect_equal(raw, as.raw(c(0xef, 0xbb, 0xbf)))
  first <- readLines(f, n = 1, encoding = "UTF-8", warn = FALSE)
  expect_match(first, paste0(tr("app.col_field"), "\";\""), fixed = TRUE)
})
