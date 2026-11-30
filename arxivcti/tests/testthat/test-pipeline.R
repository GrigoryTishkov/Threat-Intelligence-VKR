# Сквозной прогон этапов 2–7 на тестовой публикации с имитацией модели
# (run_fixture() — в helper-mock.R).

test_that("запись содержит только проверенные значения с цитатами", {
  x <- run_fixture()
  rec <- x$rec
  expect_s3_class(rec, "arxivcti_record")
  # выдуманный метод M2 отклонён (цитата не найдена, повтор не помог)
  expect_equal(vapply(rec$methods, `[[`, "", "element_id"), "M1")
  m <- rec$methods[[1]]$fields
  expect_equal(m$description$provenance, "reported")
  expect_equal(m$description$evidence[[1]]$section, "4 Agent Description")
  expect_equal(m$method_type$provenance, "inferred")
  expect_equal(m$attacker_requirements$provenance, "inferred")   # не заявлено авторами
  expect_true(isTRUE(m$defenses$not_reported))                   # отсутствие мер защиты явно
  expect_equal(m$defenses$value, "не указаны авторами")
  expect_equal(m$validation_type$value, "lab_experiment")
  expect_equal(m$limitations$provenance, "reported")
  # результаты: 86.7 (строка таблицы), 40 и 7; число 95 не из цитаты отклонено;
  # 13 % из обзора литературы отклонено уточняющим запросом
  vals <- vapply(rec$results, function(r) r$fields$value$value, "")
  expect_setequal(vals, c("86.7", "40", "7"))
  r1 <- rec$results[[which(vals == "86.7")]]
  expect_equal(r1$fields$value$evidence[[1]]$label, "Table 3")
  expect_true(all(vapply(rec$results, function(r) isTRUE(r$context_complete), logical(1))))
  expect_null(rec$results[[which(vals == "40")]]$fields$baseline)   # база сравнения не указана
  expect_length(rec$checks$verify, 1)
  # сущности: неверный CVE отклонён, CVE-2024-28859 добавлен по шаблону как упоминание
  ents <- vapply(rec$entities, function(e) e$fields$normalized$value, "")
  expect_true(all(c("CVE-2024-24041", "CVE-2024-21626", "CVE-2024-28859") %in% ents))
  expect_false(any(grepl("999", ents)))
  role <- function(v) rec$entities[[which(ents == v)]]$fields$role$value
  expect_equal(role("CVE-2024-24041"), "object")
  expect_equal(role("CVE-2024-28859"), "mention")
  # соотнесение — только из кандидатов справочников ATT&CK и ATLAS
  maps <- vapply(rec$methods[[1]]$mappings, `[[`, "", "external_id")
  kbs <- vapply(rec$methods[[1]]$mappings, `[[`, "", "kb")
  expect_true(any(kbs == "attack"))
  expect_true(all(maps %in% x$kb$techniques$external_id))
  expect_false(any(kbs == "cwe"))
  expect_equal(rec$conditions$kb$cwe, "4.14")
  expect_equal(rec$methods[[1]]$mappings[[1]]$provenance, "inferred")
  # краткое содержание проверено по числам полей записи
  expect_match(rec$publication$summary$value, "86.7")
  expect_true(rec$checks$quotes_found < rec$checks$quotes_total)  # были отклонённые цитаты
  expect_true(rec$checks$citation_precision > 0.5)
  # условия обработки
  expect_equal(rec$conditions$llm$model, "qwen3.5-9b@q4_k_m")
  expect_equal(rec$conditions$text$type, "html")
  expect_equal(rec$conditions$kb$attack, "20.0")
  expect_equal(rec$publication$topic$value, "llm_offense")
})

test_that("обработка без отбора не затирает решение отбора", {
  x <- run_fixture()                       # отбор выполнен: работа отнесена к профилю
  p <- test_pub()
  sel <- function(id = p$arxiv_id) store_select(x$store, "publications", list(arxiv_id = id))
  s <- skip_screening(x$store, p, "run-2")
  expect_equal(s$topic, "llm_offense")     # тема и решение системы сохранены
  expect_true(screening_decision(sel()))
  expect_equal(sel()$run_id, "run-2")
  # система отклонила работу, а эксперт включил её в набор для извлечения
  store_put_publication(x$store, p, list(relevant = 0L, topic_category = "none",
                                         screening_rationale = "не по профилю", run_id = "run-3"))
  expect_false(screening_decision(sel()))
  skip_screening(x$store, p, "run-4")
  expect_true(sel()$relevant == 1)         # запись видна аналитику
  expect_false(screening_decision(sel()))  # решение отбора прежнее: (2.1)–(2.3) не искажаются
  skip_screening(x$store, p, "run-5")      # повторная обработка для показателя U
  expect_false(screening_decision(sel()))
  p2 <- p; p2$arxiv_id <- "2501.00001"     # отбор не выполнялся
  expect_equal(skip_screening(x$store, p2, "run-6")$rationale, SCREENING_SKIPPED)
  expect_true(is.na(screening_decision(sel("2501.00001"))))
})

test_that("запись восстанавливается из хранилища, исправления не затирают исходные значения", {
  x <- run_fixture()
  p <- x$rec$publication
  r2 <- store_get_record(x$store, p$arxiv_id, p$version)
  expect_equal(length(r2$methods), length(x$rec$methods))
  expect_equal(length(r2$results), length(x$rec$results))
  expect_equal(r2$methods[[1]]$fields$description$value,
               x$rec$methods[[1]]$fields$description$value)
  store_add_correction(x$store, p$arxiv_id, p$version, x$rec$run_id, "method", "M1",
                       "validation_type", "real_world_observation", "tester", "проверка",
                       quote = Q$sandbox)
  r3 <- store_get_record(x$store, p$arxiv_id, p$version)
  v <- r3$methods[[1]]$fields$validation_type
  expect_equal(v$value, "real_world_observation")
  expect_equal(v$provenance, "analyst")
  expect_equal(v$previous_value, "lab_experiment")
  fvs <- store_select(x$store, "field_values", list(element_id = "M1", field = "validation_type"),
                      final = FALSE)
  expect_equal(nrow(fvs), 2)  # исходное значение сохранено
  # доля исправленных полей и состояние обработки (подразделы 2.2, 2.3)
  cs <- corrected_share(x$store)
  expect_equal(cs$corrected, 1)
  expect_true(cs$total > 20)
  expect_equal(publication_status(x$store)$status, "ready_for_review")
  store_insert(x$store, "processing_log", list(list(
    event_id = new_id(), arxiv_id = p$arxiv_id, version = p$version, run_id = x$rec$run_id,
    stage = "review", state = "done", ts = now_utc())))
  expect_equal(publication_status(x$store)$status, "reviewed")
  pt <- processing_tokens(x$store)
  expect_true(all(pt$prompt_tokens > 0))
  expect_match(x$rec$conditions$code$code_sha256, "^[0-9a-f]{64}$")
  # журнал обработки: этапы с временем и токенами
  log <- store_select(x$store, "processing_log", final = FALSE)
  done <- log[log$state == "done", ]
  expect_true(all(c("screening", "text", "extraction", "validation", "mapping", "record") %in% done$stage))
  expect_true(sum(done$prompt_tokens) > 0)
  # повторная запись того же прогона не создаёт дубликатов
  store_put_record(x$store, x$rec)
  expect_equal(nrow(store_select(x$store, "field_values", list(element_id = "R1"), final = FALSE)),
               nrow(store_select(x$store, "field_values", list(element_id = "R1"), final = FALSE)))
  n1 <- nrow(store_select(x$store, "field_values", final = FALSE))
  store_put_record(x$store, x$rec)
  expect_equal(nrow(store_select(x$store, "field_values", final = FALSE)), n1)
})

test_that("поиск по объекту ставит исследующие работы выше упоминающих", {
  x <- run_fixture()
  s <- search_entity(x$store, "CVE-2024-21626")
  expect_equal(nrow(s), 1)
  expect_equal(s$role, "object")
  expect_equal(nrow(search_technique(x$store, x$rec$methods[[1]]$mappings[[1]]$external_id)), 1)
  expect_true(nrow(search_fulltext(x$store, "sandboxed environment")) >= 1)
  local_fake_llm()
  sem <- search_semantic(x$store, x$cfg, "removing CVE description success rate", k = 3)
  expect_equal(nrow(sem), 3)
})

test_that("таблица записи и экспорт в JSON и STIX 2.1", {
  x <- run_fixture()
  tab <- record_table(x$rec)
  expect_true(all(c("field", "value", "evidence", "provenance") %in% names(tab)))
  expect_true(any(grepl("Таблица|Table 3", tab$evidence)))
  expect_true(any(tab$value == "не указаны авторами"))
  js <- record_to_json(x$rec)
  expect_match(js, "\"provenance\": \"reported\"")
  b <- record_to_stix(x$rec)
  types <- vapply(b$objects, `[[`, "", "type")
  expect_true(all(c("report", "attack-pattern", "vulnerability", "relationship",
                    "extension-definition", "note", "identity") %in% types))
  ap <- b$objects[[which(types == "attack-pattern")]]
  src <- vapply(ap$external_references, `[[`, "", "source_name")
  expect_true("mitre-attack" %in% src)
  expect_false("cwe" %in% src)   # классы CWE — сущности, а не соотнесение метода
  ext <- ap$extensions[[1]]
  expect_equal(ext$extension_type, "property-extension")
  expect_true(length(ext$results) == 3)
  expect_true(all(c("value", "conditions") %in% names(ext$results[[1]])) ||
                "value" %in% names(ext$results[[1]]))
  # идентификаторы детерминированы
  expect_identical(record_to_stix(x$rec)$objects[[3]]$id, b$objects[[3]]$id)
  # проверка официальным валидатором STIX 2.1: ARXIVCTI_TEST_PYTHON=1
  # (окружение Python с stix2-validator создаёт reticulate, см. python$packages)
  skip_if_not(identical(Sys.getenv("ARXIVCTI_TEST_PYTHON"), "1"), "нет окружения Python")
  skip_if_not_installed("reticulate")
  cfg <- test_config()
  v <- stix_validate(b, cfg)
  expect_true(v$valid, info = paste(v$errors, collapse = "\n"))
  f <- withr::local_tempfile(fileext = ".json")
  expect_equal(as.character(export_stix(x$rec, f, cfg)), f)
  bad <- b
  bad$objects[[1]]$created <- "yesterday"
  expect_false(stix_validate(bad, cfg)$valid)
})

test_that("ответ, обрезанный по длине, повторяется с большим пределом и просьбой сократить", {
  cfg <- test_config()
  calls <- list()
  testthat::local_mocked_bindings(
    llm_chat_raw = function(cfg, body) {
      calls[[length(calls) + 1]] <<- body
      if (length(calls) > 1) return(fake_chat_raw(cfg, body))
      list(model = "m", choices = list(list(finish_reason = "length", message = list(
        role = "assistant", content = "{\"methods\":[{\"method_id\":\"M1\",\"na"))),
        usage = list(prompt_tokens = 3000L, completion_tokens = 2500L))
    },
    llm_embed_raw = fake_embed_raw, llm_server_info = function(cfg) list(test = TRUE))
  withr::local_options(arxivcti.quiet = TRUE)
  ctx <- new_context(cfg, test_pub())
  stage_prepare(ctx, list(type = "html", path = fixture("2404.08144v2.html")))
  r <- run_group(ctx, "methods")
  expect_length(calls, 2)
  expect_gt(calls[[2]]$max_tokens, calls[[1]]$max_tokens)
  last <- calls[[2]]$messages[[length(calls[[2]]$messages)]]
  expect_equal(last$role, "user")
  expect_match(last$content, "cut off at the length limit")
  expect_length(r$schema_errors, 0)
  expect_true(length(r$items) >= 1)
})

test_that("параметры генерации передаются в запросе явно", {
  b <- openai_body(test_config(), list(list(role = "user", content = "x")),
                   response_schema("verify"), "verify", 100)
  expect_equal(b$temperature, 0)
  expect_equal(b$repeat_penalty, 1)
  expect_equal(b$presence_penalty, 0)
  expect_equal(b$seed, 42)
  expect_equal(b$reasoning_effort, "none")   # рассуждения отключены в самом запросе
  expect_equal(b$response_format$type, "json_schema")
  expect_true(b$response_format$json_schema$strict)
})

test_that("метаданные и формулировки инструкций входят в условия обработки", {
  cfg <- test_config()
  p <- load_profile(cfg$profile)
  c1 <- processing_conditions(cfg, p)
  c2 <- processing_conditions(load_config(path = "", overrides = list(llm = list(seed = 7))), p)
  expect_false(identical(c1$sha256, c2$sha256))
  expect_match(c1$prompts$sha256, "^[0-9a-f]{64}$")
})
