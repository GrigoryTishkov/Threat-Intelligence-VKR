# Окружение Python: клиент RabbitMQ и валидатор STIX 2.1 ---------------------
#
# Клиент брокера (pika) и официальный валидатор STIX 2.1 (stix2-validator:
# JSON-схемы OASIS и обязательные требования спецификации) — библиотеки
# Python, вызываемые через reticulate. Версии закреплены в конфигурации
# (python$packages); reticulate >= 1.41 создаёт для них окружение сам (uv).
# В одном процессе R окружение Python одно, поэтому все пакеты объявляются
# сразу, какой бы модуль ни понадобился первым.

py_setup <- function(cfg, module) {
  rlang::check_installed("reticulate")
  if (exists("py_require", envir = asNamespace("reticulate"))) {
    ver <- cfg$python$version %||% ""
    getExportedValue("reticulate", "py_require")(
      unlist(cfg$python$packages), python_version = if (nzchar(ver)) ver)
  } else if (!reticulate::py_module_available(module)) {
    cli::cli_abort(c(tr("msg.no_py_module"), "i" = tr("msg.no_py_module_hint")))
  }
  invisible()
}

py_module <- function(cfg, module, file) {
  py_setup(cfg, module)
  reticulate::import_from_path(file, path = pkg_file("python"), convert = FALSE)
}
