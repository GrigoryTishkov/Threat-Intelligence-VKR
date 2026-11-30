# Поиск файла конфигурации без ARXIVCTI_CONFIG.

test_that("config.yml находится в рабочей папке и рядом с папкой проекта", {
  root <- withr::local_tempdir()
  proj <- file.path(root, "arxivcti")
  dir.create(proj)
  writeLines(c("Package: arxivcti", "Version: 0.0.0"), file.path(proj, "DESCRIPTION"))
  writeLines("storage: {backend: clickhouse}", file.path(root, "config.yml"))
  withr::local_envvar(ARXIVCTI_CONFIG = "")
  withr::local_dir(proj)
  # из папки проекта — config.yml рядом с ней
  cfg <- load_config()
  expect_equal(cfg$storage$backend, "clickhouse")
  expect_equal(normalizePath(cfg$config_file), normalizePath(file.path(root, "config.yml")))
  # config.yml в рабочей папке важнее
  writeLines("storage: {backend: local}", "config.yml")
  expect_equal(load_config()$storage$backend, "local")
  # переменная окружения важнее всего
  other <- file.path(root, "other.yml")
  writeLines("llm: {seed: 7}", other)
  withr::local_envvar(ARXIVCTI_CONFIG = other)
  expect_equal(load_config()$llm$seed, 7)
})

test_that("без файла конфигурации — предупреждение и настройки по умолчанию", {
  withr::local_envvar(ARXIVCTI_CONFIG = "")
  withr::local_dir(withr::local_tempdir())
  expect_warning(cfg <- load_config(), "config.yml")
  expect_equal(cfg$storage$backend, "local")
  expect_null(cfg$config_file)
  # явный path = "" — без файла пользователя и без предупреждения
  expect_no_warning(load_config(path = ""))
})
