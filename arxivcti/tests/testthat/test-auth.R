# Учётные записи интерфейса (требование Н6).

test_that("пароль хранится как хеш с солью и проверяется", {
  f <- withr::local_tempfile(fileext = ".yml")
  withr::local_options(arxivcti.quiet = TRUE)
  expect_error(user_set(f, "ivanov", "short"), class = "rlang_error")
  expect_error(user_set(f, "иванов", "long-enough-password"), class = "rlang_error")
  suppressMessages(user_set(f, "ivanov", "correct horse battery", name = "Иванов И. И."))
  suppressMessages(user_set(f, "petrov", "correct horse battery"))
  txt <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("correct horse", txt, fixed = TRUE))
  u <- users_read(f)
  expect_equal(u$ivanov$name, "Иванов И. И.")
  expect_false(identical(u$ivanov$password, u$petrov$password))   # разная соль
  expect_true(user_verify(u, "ivanov", "correct horse battery"))
  expect_false(user_verify(u, "ivanov", "wrong password"))
  expect_false(user_verify(u, "nobody", "correct horse battery"))
  expect_false(user_verify(u, "ivanov", ""))
  user_remove(f, "petrov")
  expect_named(users_read(f), "ivanov")
})

test_that("путь к файлу учётных записей — от папки конфигурации; без входа — только 127.0.0.1", {
  d <- withr::local_tempdir()
  writeLines("ui:\n  users_file: users.yml\n  host: 0.0.0.0", file.path(d, "config.yml"))
  cfg <- load_config(file.path(d, "config.yml"))
  expect_equal(normalizePath(cfg$ui$users_file, mustWork = FALSE),
               normalizePath(file.path(d, "users.yml"), mustWork = FALSE))
  expect_error(run_app(cfg, launch = FALSE), "user_set")
  cfg$ui$users_file <- ""
  expect_error(run_app(cfg, launch = FALSE), "ui\\$users_file")
})

test_that("до входа интерфейс ничего не показывает; автор исправлений — учётная запись", {
  skip_if_not(utils::packageVersion("shiny") >= "1.11.0")
  x <- run_fixture()
  f <- file.path(withr::local_tempdir(), "users.yml")
  suppressMessages(user_set(f, "ivanov", "correct horse battery", name = "Иванов И. И."))
  prof <- load_profile(x$cfg$profile)
  shiny::testServer(app_server(x$cfg, x$store, prof, "os-user", users = f), {
    expect_error(output$queue)
    expect_false(exists("rec", inherits = FALSE))
    session$setInputs(login_user = "ivanov", login_password = "wrong password", login_go = 1)
    expect_false(exists("rec", inherits = FALSE))
    session$setInputs(login_user = "ivanov", login_password = "correct horse battery", login_go = 2)
    expect_equal(output$analyst_name, "Иванов И. И.")
    # объекты сеанса созданы после входа — берутся из окружения сервера
    q <- get("queue_all", envir = session$env)()
    p <- x$rec$publication
    session$setInputs(open_key = paste(p$arxiv_id, p$version, q$run_id, sep = "|"))
    session$setInputs(review_done = 1)
    log <- store_select(x$store, "processing_log", final = FALSE)
    expect_true(any(log$stage == "review" & log$message == "ivanov"))
  })
})
