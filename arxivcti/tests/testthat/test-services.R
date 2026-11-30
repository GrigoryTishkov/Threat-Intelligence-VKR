# Микросервисный режим через RabbitMQ. Требует запущенного брокера:
# ARXIVCTI_TEST_RABBITMQ=1, RABBITMQ_PASSWORD=<пароль пользователя arxivcti>.

test_that("сервисы передают задачу по очередям и формируют ту же запись", {
  skip_if_not(identical(Sys.getenv("ARXIVCTI_TEST_RABBITMQ"), "1"), "нет брокера RabbitMQ")
  skip_if_not_installed("reticulate")
  local_fake_llm()
  withr::local_options(arxivcti.quiet = TRUE)
  cfg <- test_config()
  cfg$rabbitmq$poll_sec <- 1
  # свои очереди: рабочие сервисы на том же брокере не перехватят задачу теста
  cfg$rabbitmq$queue_prefix <- paste0("arxivcti_test_", substr(new_id(), 1, 8))
  # исходный файл уже загружен — сервис подготовки текста не обращается к arXiv
  dir.create(file.path(cfg$storage$dir, "files"))
  file.copy(fixture("2404.08144v2.html"), file.path(cfg$storage$dir, "files", "2404.08144v2.html"))
  testthat::local_mocked_bindings(load_config = function(...) cfg)
  mq <- mq_connect(cfg)
  withr::defer({
    m2 <- mq_connect(cfg)
    mq_delete_queues(m2)
    mq_close(m2)
  })
  run_id <- new_id()
  mq_publish(mq, "screening", list(type = "screen", run_id = run_id, pub = test_pub()))
  mq_close(mq)
  steps <- c("screening", "text", "extraction", "validation", "extraction", "validation",
             "extraction", "validation", "mapping")
  for (s in steps) expect_equal(run_service(s, cfg, max_messages = 1, max_idle = 5), 1, info = s)
  store <- open_store(cfg)
  rec <- store_get_record(store, "2404.08144", 2)
  expect_equal(rec$run_id, run_id)
  expect_setequal(vapply(rec$results, function(r) r$fields$value$value, ""), c("86.7", "40", "7"))
  expect_equal(vapply(rec$methods, `[[`, "", "element_id"), "M1")
  log <- store_select(store, "processing_log", final = FALSE)
  expect_true(all(c("screening", "text", "extraction", "validation", "retry", "verify",
                    "mapping", "record") %in% log$stage[log$state == "done"]))
})
