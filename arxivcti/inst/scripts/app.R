#!/usr/bin/env Rscript
# Интерфейс аналитика: Rscript inst/scripts/app.R из папки проекта (конфигурация —
# config.yml рядом с ней или ARXIVCTI_CONFIG; см. load_config()). Адрес и порт —
# ui$host и ui$port конфигурации (порт можно задать и переменной ARXIVCTI_PORT).
# Вход по учётным записям (Н6) включается файлом ui$users_file (см. user_set()).
port <- Sys.getenv("ARXIVCTI_PORT", "")
cfg <- arxivcti::load_config()
if (nzchar(port)) arxivcti::run_app(cfg, port = as.integer(port)) else arxivcti::run_app(cfg)
