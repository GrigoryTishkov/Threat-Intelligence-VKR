#!/usr/bin/env Rscript
# Запуск одного сервиса: Rscript inst/scripts/service.R <screening|text|extraction|validation|mapping>
# Каждый сервис — отдельный процесс (systemd, supervisord или tmux).
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) stop("Укажите сервис: screening, text, extraction, validation, mapping")
arxivcti::run_service(args[1], arxivcti::load_config())
