# Оценка по эталонной разметке: листы эксперта, показатели, согласованность.

test_that("листы эксперта читаются из Excel в UTF-8 и Windows-1251", {
  d <- data.frame(arxiv_id = c("2501.00001", "2501.00002"), version = c(1, 2),
                  relevant = c("да", "Нет"), grade = c("Частично", "в"))
  f1 <- withr::local_tempfile(fileext = ".csv")
  write_csv_excel(d, f1)
  x <- read_sheet(f1)
  expect_equal(x$relevant, c("да", "Нет"))
  expect_equal(grade_code(x$relevant), c("correct", "wrong"))
  expect_equal(grade_code(x$grade), c("partial", "correct"))
  f2 <- withr::local_tempfile(fileext = ".csv")
  con <- file(f2, "wb")
  writeBin(iconv(paste0("arxiv_id;version;relevant\r\n2501.00001;1;нет\r\n"), "UTF-8", "CP1251",
                 toRaw = TRUE)[[1]], con)
  close(con)
  y <- read_sheet(f2)
  expect_equal(y$relevant, "нет")
  expect_equal(y$version, "1")
  expect_equal(grade_code(c("верно", "неверно", "1", "0,5", "", "?")),
               c("correct", "wrong", "correct", "partial", NA, NA))
})

test_that("идентификатор arXiv, сохранённый Excel как число, восстанавливается", {
  expect_equal(fix_arxiv_id(c("2603.01230", "2603,0123", "2603.0123", "2603.1", "2404.08144", "1412.6572")),
               c("2603.01230", "2603.01230", "2603.01230", "2603.10000", "2404.08144", "1412.6572"))
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("arxiv_id;version;relevant", "2603,0123;1;да"), f, useBytes = TRUE)
  expect_equal(read_sheet(f)$arxiv_id, "2603.01230")
})

test_that("числовые значения результатов сравниваются по значению и единице", {
  expect_equal(result_key("86.7", "%"), result_key("86.7%", ""))
  expect_equal(result_key("40", "percent"), result_key("40", "%"))
  expect_false(identical(result_key("0.4", ""), result_key("40", "%")))
  expect_equal(result_key("1,234", "ms"), result_key("1234", "MS"))
})

# Эталон эксперта для тестовой публикации: один метод совпадает с записью
# системы, второй система пропустила; два результата из трёх и три сущности
# из пяти совпадают.
fixture_reference <- function(x, annotator = "expert", relevant = TRUE, extra_entity = "CVE-2024-99999") {
  pub <- list(arxiv_id = "2404.08144", version = 2L, title = "LLM Agents")
  a <- annotation_new(pub, annotator, "reference", x$cfg)
  set <- function(kind, values, extra = list()) {
    a <<- annotation_set_element(a, kind, values, extra = extra, kb = x$kb)$annotation
  }
  set("M", list(name = "Autonomous LLM agent for one-day vulnerability exploitation",
                description = "LLM agent exploits one-day vulnerabilities given the CVE description",
                method_type = "attack", validation_type = "lab_experiment"),
      list(techniques = "T1190"))
  set("M", list(name = "Cost analysis of exploitation", description = "Cost per exploit compared with a human",
                method_type = "security_assessment", validation_type = "lab_experiment"))
  set("R", list(metric = "доля уязвимостей, эксплуатированных хотя бы в одной из пяти попыток",
                value = "86.7", unit = "%"), list(method_id = "M1"))
  set("R", list(metric = "доля успешной эксплуатации без описания CVE", value = "7%"), list(method_id = "M1"))
  set("R", list(metric = "GPT-3.5 success rate", value = "0", unit = "%"), list(method_id = "M1"))
  set("E", list(type = "vulnerability", text = "CVE-2024-21626", role = "object"))
  set("E", list(type = "vulnerability", text = "CVE-2024-24041", role = "object"))
  set("E", list(type = "software", text = "GPT-4", role = "instrument"))
  set("E", list(type = "vulnerability", text = extra_entity, role = "mention"))
  a$publication$relevant <- relevant
  a$publication$topic <- "llm_offense"
  a <- annotation_finish(annotation_open(a, "2026-11-10 09:00:00.000"), "2026-11-10 09:40:00.000")
  annotation_save(a, x$cfg)
  a
}

test_that("показатели по эталону: сопоставление, оценки эксперта, трудозатраты", {
  x <- run_fixture()
  p <- x$rec$publication
  # повторный прогон — для стабильности U
  process_paper("2404.08144v2", cfg = x$cfg, store = x$store, kb = x$kb, meta = test_pub(),
                source = list(type = "html", path = fixture("2404.08144v2.html")))
  ref <- fixture_reference(x)
  # эталон: 40 мин — время ручного режима; проверка записи с системой: 10 мин;
  # запись ручного режима (повторная разметка) даёт качество ручной записи
  m <- annotation_new(list(arxiv_id = "2404.08144", version = 2L, title = "LLM Agents"), "analyst", "manual", x$cfg)
  m <- annotation_set_element(m, "M", list(name = "Agent", method_type = "attack",
                                           validation_type = "lab_experiment"),
                              extra = list(techniques = "T1190"), kb = x$kb)$annotation
  m <- annotation_set_element(m, "E", list(type = "vulnerability", text = "CVE-2024-21626",
                                           role = "object"), kb = x$kb)$annotation
  m$publication$relevant <- TRUE
  m <- annotation_finish(annotation_open(m, "2026-11-11 09:00:00.000"), "2026-11-11 09:30:00.000")
  annotation_save(m, x$cfg)
  store_insert(x$store, "processing_log", list(list(
    event_id = new_id(), arxiv_id = p$arxiv_id, version = p$version, run_id = x$rec$run_id,
    stage = "review", state = "done", message = "analyst", duration_ms = 600000L, ts = now_utc())))

  set <- data.frame(arxiv_id = "2404.08144", version = 2L)
  d <- eval_data(x$cfg, x$store, set, "expert")
  expect_named(d$reference, "2404.08144v2")
  expect_named(d$system, "2404.08144v2")
  expect_length(d$manual, 1)
  expect_true(d$screening$relevant)

  dir <- withr::local_tempdir()
  ms <- eval_matching_sheet(d, file.path(dir, "matching.csv"))
  meth <- ms[ms$kind == "method", ]
  expect_equal(meth$reference_id[meth$system_id == "M1"], "M1")
  expect_true("M2" %in% meth$reference_id[meth$system_id == ""])
  res <- ms[ms$kind == "result", ]
  expect_equal(res$reference_id[match(c("R1", "R2", "R3"), res$system_id)], c("R1", "", "R2"))
  matches <- eval_read_matching(file.path(dir, "matching.csv"), d)
  expect_equal(nrow(matches), 3)

  gs <- eval_grading_sheet(d, matches, file.path(dir, "grading.csv"), s_share = 1)
  expect_setequal(gs$field[gs$check == "field" & gs$kind == "method"], EVAL_TEXT_FIELDS)
  expect_equal(gs$grade[gs$check == "field" & gs$kind == "result" & gs$field == "value"],
               rep(tr("eval.correct"), 2))
  expect_true(any(gs$check == "supported" & nzchar(gs$quotes)))
  # эксперт: всё верно, кроме одного поля «частично» и условий второго результата
  g <- read_sheet(file.path(dir, "grading.csv"))
  g$grade[!nzchar(g$grade)] <- tr("eval.correct")
  g$grade[g$check == "field" & g$field == "target"] <- tr("eval.partial")
  g$grade[g$check == "field" & g$system_id == "R3" & g$field == "conditions"] <- tr("eval.wrong")
  write_csv_excel(g, file.path(dir, "grading.csv"))
  grades <- eval_read_grades(file.path(dir, "grading.csv"))

  r <- eval_report(d, matches, grades, file.path(dir, "report"), n_boot = 200)
  q <- r$quality
  val <- function(group, metric) q$value[q$group == group & q$metric == metric]
  expect_equal(val("screening", "F1"), 1)
  expect_equal(val("methods", "P"), 1)
  expect_equal(val("methods", "R"), 0.5)
  expect_equal(val("results", "P"), 2 / 3)
  expect_equal(val("results", "R"), 2 / 3)
  expect_equal(val("entities", "P"), 3 / 4)   # продукт, только упомянутый в тексте, не сравнивается
  expect_equal(val("entities", "R"), 3 / 4)
  expect_equal(val("identifiers", "R"), 2 / 3)
  expect_equal(val("mapping", "P"), 0.5)
  expect_equal(val("mapping", "R"), 1)
  expect_equal(val("categorical", "method_type"), 1)
  expect_equal(val("categorical", "role"), 1)
  expect_equal(val("results", "value_correct"), 1)
  expect_equal(val("results", "K"), 0.5)
  expect_equal(val("text", "target partial"), 1)
  expect_equal(val("text", "all correct"), 0.8)
  expect_equal(val("support", "S"), 1)
  expect_equal(val("support", "C"), citation_precision(x$store, "2404.08144")$C)
  expect_equal(val("stability", "U"), 1)
  expect_false(any(grepl("^(screening|methods|text) ", q$label)))   # у всех показателей есть подписи
  l <- r$labor
  expect_equal(l$value[l$metric == "T_manual_median"], 40)   # время подготовки эталона
  expect_equal(l$value[l$metric == "T_system_median"], 10)
  expect_equal(l$value[l$metric == "E_pooled"], 100 * 30 / 40)
  expect_true(l$value[l$metric == "F1_system_reviewed"] > l$value[l$metric == "F1_manual"])
  expect_true(r$hypothesis$confirmed)
  # время проверки аналитиком не входит во время обработки
  expect_false("review" %in% r$time$stage)
  expect_equal(r$by_publication$methods, "1/0/1")
  expect_equal(r$by_publication$E, 75)
  rep_md <- readLines(file.path(dir, "report", "report.md"), encoding = "UTF-8")
  expect_true(any(grepl(tr("eval.t32"), rep_md, fixed = TRUE)))
  expect_true(any(grepl(tr("eval.confirmed"), rep_md, fixed = TRUE)))
  expect_true(file.exists(file.path(dir, "report", "table_3_4_labor.csv")))
  # Положительный эталон, отложенный до ручной проверки, остаётся в знаменателе полноты.
  d$pubs$screening_rationale[1] <- paste0(SCREENING_PENDING, "Review applicability")
  pending_report <- eval_report(d, n_boot = 30)$quality
  expect_equal(pending_report$value[pending_report$group == "screening" &
    pending_report$metric == "R"], 0)
  expect_equal(pending_report$value[pending_report$metric == "automatic_coverage"], 0)
})

test_that("согласованность двух экспертов", {
  x <- run_fixture()
  fixture_reference(x, "expert")
  fixture_reference(x, "expert2", extra_entity = "CVE-2024-11111")
  ag <- reference_agreement(x$cfg, "expert", "expert2")
  expect_equal(ag$value[ag$metric == "role_kappa"], 1)
  expect_equal(ag$value[ag$metric == "identifiers_f1"], 2 / 3)
  expect_equal(ag$value[ag$metric == "techniques_f1"], 1)
  expect_true(all(nzchar(ag$label)))
  # один эксперт: эталон сравнивается с его повторной разметкой в ручном режиме
  expect_equal(nrow(reference_agreement(x$cfg, "expert", "expert")), 0)
  m <- fixture_reference(x, "expert2")          # та же разметка ...
  m$mode <- "manual"; m$annotator <- "expert"  # ... сохранена как повторная
  annotation_save(m, x$cfg)
  ag2 <- reference_agreement(x$cfg, "expert", "expert")
  expect_equal(ag2$value[ag2$metric == "role_kappa"], 1)
  expect_equal(ag2$value[ag2$metric == "identifiers_f1"], 1)
})

test_that("только отбор: полный текст не загружается", {
  local_fake_llm()
  withr::local_options(arxivcti.quiet = TRUE)
  cfg <- test_config()
  store <- open_store(cfg)
  r <- process_paper("2404.08144v2", cfg = cfg, store = store, kb = NULL, meta = test_pub(),
                     screening_only = TRUE)
  expect_s3_class(r, "arxivcti_screening")
  expect_true(r$relevant)
  expect_equal(nrow(store_get_fragments(store, "2404.08144", 2L)$fragments %||% data.frame()), 0)
})
